module Debug
    ( -- * Debug output functions
      debugOutput
    , debugSection
    , debugSubSection

    -- * Pipeline stage debugging
    , printTokens
    , printParsedGrammar
    , printNormalGrammar
    , printComparison

    -- * Single-rule pipeline trace
    , traceRuleTokens
    , traceGeneratedRuleTokens
    , traceRuleTokensUnavailable
    , traceRuleParsed
    , traceRuleNormal

    -- * Statistics and analysis
    , showGrammarStats
    , analyzeGrammarConflicts
    , printRuleList
    , printRuleGraph

    -- * Validation
    , runGrammarValidation
    , findUnusedRules
    , detectLeftRecursion
    , suggestGrammarShortcuts
    , showExpandedRule
    , tryShowExpandedRule

    -- * Performance profiling
    , timed
    , deepForce
    , TimingInfo(..)
    , showTimingInfo

    -- * Output utilities
    , withColor
    , Color(..)
    ) where

import qualified GrammarLexer as GL
import qualified GrammarParser as GP
import qualified Lexer as L
import Syntax
import Grammar (clauseRefs, literalTokenText, normalRules, sourceRuleName)
import GenAST (isAntiConstructor)
import System.IO (hPutStrLn, stderr)
import DebugOptions
import Diagnostics (showSourcePos)
import Frontend (grammarName, grammarRules, rulePos, ruleName, ruleTypeName)
import Text.Show.Pretty (ppShow)
import Control.Monad (unless, void, when)
import Data.Char (toLower)
import Data.Data (Data, gmapQ)
import Data.Time.Clock (getCurrentTime, diffUTCTime, UTCTime)
import Data.List (intercalate, isInfixOf, mapAccumL, nub, (\\))
import qualified Data.Map as M
import qualified Data.Set as S
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import Control.Exception (evaluate)

import qualified System.Console.ANSI as ANSI

-------------------------------------------------------------------------------
-- Color support
-------------------------------------------------------------------------------

data Color = Red | Green | Yellow | Blue | Magenta | Cyan | White
    deriving (Eq, Show)

-- | Output text with color if enabled
withColor :: Bool -> Color -> String -> IO ()
withColor useColor color text = do
    when' useColor $ ANSI.setSGR [ANSI.SetColor ANSI.Foreground ANSI.Vivid (toANSIColor color)]
    putStr text
    when' useColor $ ANSI.setSGR [ANSI.Reset]
  where
    when' True action = action
    when' False _ = return ()

    toANSIColor Red = ANSI.Red
    toANSIColor Green = ANSI.Green
    toANSIColor Yellow = ANSI.Yellow
    toANSIColor Blue = ANSI.Blue
    toANSIColor Magenta = ANSI.Magenta
    toANSIColor Cyan = ANSI.Cyan
    toANSIColor White = ANSI.White

-------------------------------------------------------------------------------
-- Debug output formatting
-------------------------------------------------------------------------------

-- | Output debug information under a section header
debugOutput :: DebugOptions -> String -> String -> IO ()
debugOutput opts title content = do
    debugSection opts title
    putStrLn content
    putStrLn ""

-- | Print a section header
debugSection :: DebugOptions -> String -> IO ()
debugSection opts title = do
    let separator = replicate 70 '='
    withColor (debugColor opts) Cyan $ separator ++ "\n"
    withColor (debugColor opts) Green $ "  " ++ title ++ "\n"
    withColor (debugColor opts) Cyan $ separator ++ "\n"

-- | Print a subsection header
debugSubSection :: DebugOptions -> String -> IO ()
debugSubSection opts title = do
    withColor (debugColor opts) Yellow $ "-- " ++ title ++ "\n"

-------------------------------------------------------------------------------
-- Pipeline stage debugging
-------------------------------------------------------------------------------

-- | Debug tokens output
printTokens :: DebugOptions -> [L.PosToken] -> IO ()
printTokens opts tokens = do
    debugSection opts "LEXER OUTPUT - TOKENS"
    putStrLn $ "Total tokens: " ++ show (length tokens)
    putStrLn ""
    putStrLn $ ppShow tokens

-- | Debug the parsed grammar (the generated AST, after parsing)
printParsedGrammar :: DebugOptions -> GP.Grammar -> IO ()
printParsedGrammar opts grammar = do
    debugSection opts "PARSER OUTPUT - PARSED GRAMMAR"
    putStrLn $ "Grammar name: " ++ grammarName grammar
    putStrLn $ "Number of rules: " ++ show (length $ grammarRules grammar)
    putStrLn ""
    putStrLn $ ppShow grammar

-- | Debug normalized grammar
printNormalGrammar :: DebugOptions -> String -> NormalGrammar -> IO ()
printNormalGrammar opts title grammar = do
    debugSection opts title
    putStrLn $ "Grammar name: " ++ getNGrammarName grammar
    putStrLn $ "Syntax rule groups: " ++ show (length $ getSyntaxRuleGroups grammar)
    putStrLn $ "Lexical rules: " ++ show (length $ getLexicalRules grammar)
    putStrLn $ "Anti-rules (QQ): " ++ show (length $ getAntiRules grammar)
    putStrLn ""
    putStrLn $ ppShow grammar

-- | Debug comparison between two values
printComparison :: (Show a, Eq a) => DebugOptions -> String -> a -> String -> a -> IO ()
printComparison opts title1 val1 title2 val2 = do
    debugSection opts $ "COMPARISON: " ++ title1 ++ " vs " ++ title2
    debugSubSection opts title1
    putStrLn $ ppShow val1
    putStrLn ""
    debugSubSection opts title2
    putStrLn $ ppShow val2
    putStrLn ""
    if val1 == val2
        then withColor (debugColor opts) Green "No differences found.\n"
        else withColor (debugColor opts) Yellow "Differences detected.\n"

-------------------------------------------------------------------------------
-- Single-rule pipeline trace (--debug-rule)
-------------------------------------------------------------------------------

-- | Header shared by all stages of a rule trace
traceSection :: DebugOptions -> String -> String -> IO ()
traceSection opts targetRule stage =
    debugSection opts $ "RULE TRACE: '" ++ targetRule ++ "' - " ++ stage

-- | Token-stage view of a rule trace: every place the rule name is mentioned
-- in the source, as Id tokens with their positions. Returns whether the rule
-- was found at this stage.
traceRuleTokens :: DebugOptions -> String -> [L.PosToken] -> IO Bool
traceRuleTokens opts targetRule tokens =
    traceIdentifiers opts targetRule
        [(n, line, col) | L.PosToken (L.AlexPn _ line col) (L.Id n) <- tokens]

traceGeneratedRuleTokens :: DebugOptions -> String -> [GL.PosToken] -> IO Bool
traceGeneratedRuleTokens opts targetRule tokens =
    traceIdentifiers opts targetRule
        [(n, line, col) | GL.PosToken (GL.AlexPn _ line col) (GL.Tk__id n) <- tokens]

traceIdentifiers :: DebugOptions -> String -> [(String, Int, Int)] -> IO Bool
traceIdentifiers opts targetRule ids = do
    traceSection opts targetRule "Tokens"
    let mentions = [(line, col) | (n, line, col) <- ids, n == targetRule]
    if null mentions
        then do
            reportNotFoundAtStage opts targetRule [n | (n, _, _) <- ids]
            return False
        else do
            putStrLn $ "Mentioned " ++ show (length mentions) ++ " time(s) in the token stream:"
            mapM_ (putStrLn . showMention) mentions
            putStrLn ""
            return True
  where
    showMention (line, col) =
        "  line " ++ show line ++ ", column " ++ show col ++ ": Id " ++ show targetRule

-- | Legacy fallback for callers without a token stream. The CLI now has
-- access to positioned identifiers from both front ends.
traceRuleTokensUnavailable :: DebugOptions -> String -> IO ()
traceRuleTokensUnavailable opts targetRule = do
    traceSection opts targetRule "Tokens"
    putStrLn "Token stream unavailable. The trace continues after parsing."
    putStrLn ""

-- | Parsed-grammar-stage view of a rule trace (after parse, after
-- string-norm): the rules whose rule name or data type name matches, each
-- headed by its source position.
traceRuleParsed :: DebugOptions -> String -> String -> GP.Grammar -> IO Bool
traceRuleParsed opts targetRule stage grammar = do
    traceSection opts targetRule stage
    let rules = grammarRules grammar
        matches = filter matchesRule rules
        matchesRule r = ruleName r == targetRule
                     || ruleTypeName r == Just targetRule
    if null matches
        then do
            reportNotFoundAtStage opts targetRule
                (map ruleName rules ++ mapMaybe ruleTypeName rules)
            return False
        else do
            mapM_ printMatch matches
            return True
  where
    printMatch rule = do
        debugSubSection opts $
            "Rule '" ++ ruleName rule ++ "' ("
            ++ maybe "no position" showSourcePos (rulePos rule) ++ ")"
        putStrLn $ ppShow rule
        putStrLn ""

-- | NormalGrammar-stage view of a rule trace (after clause-norm, after
-- constructor-fill): the syntax rule groups that define the rule (by data
-- type name or by a contained rule name) plus any matching lexical rule,
-- shown compactly, with the full structure in pretty format.
traceRuleNormal :: DebugOptions -> String -> String -> NormalGrammar -> IO Bool
traceRuleNormal opts targetRule stage grammar = do
    traceSection opts targetRule stage
    let groups = getSyntaxRuleGroups grammar
        lRules = getLexicalRules grammar
        proxyRules = getProxyRules (getGrammarInfo grammar)
        matchingGroups = filter groupMatches groups
        groupMatches g = getSDataTypeName g == targetRule
                      || any ((== targetRule) . getSRuleName) (getSRules g)
        matchingLexical = filter ((== targetRule) . getLRuleName) lRules
    if null matchingGroups && null matchingLexical
        then do
            reportNotFoundAtStage opts targetRule $
                map getSDataTypeName groups
                ++ concatMap (map getSRuleName . getSRules) groups
                ++ map getLRuleName lRules
            return False
        else do
            mapM_ (printGroup proxyRules) matchingGroups
            mapM_ printLexical matchingLexical
            return True
  where
    printGroup proxyRules grp = do
        showRuleGroup opts proxyRules grp
        printDetail grp
    printLexical rule = do
        showLexicalRule opts rule
        printDetail rule
    printDetail :: Show a => a -> IO ()
    printDetail x = do
        putStrLn $ ppShow x
        putStrLn ""

-- | Report a rule missing at one stage, with near matches: normalization
-- renames things (Rule_N, ListElem_*, tok_*), so suggestions keep the trace
-- usable across stages.
reportNotFoundAtStage :: DebugOptions -> String -> [String] -> IO ()
reportNotFoundAtStage opts targetRule names = do
    withColor (debugColor opts) Yellow $
        "Rule '" ++ targetRule ++ "' is not present at this stage.\n"
    let suggestions = take 5 (nearMatches targetRule names)
    when (not (null suggestions)) $ do
        putStrLn "Near matches:"
        mapM_ (putStrLn . ("  - " ++)) suggestions
    putStrLn ""

-- | Case-insensitive near matches: equal up to case, or one name contained
-- in the other (catches tok_foo, Foo_1, ListElem_Foo style renames)
nearMatches :: String -> [String] -> [String]
nearMatches query names = filter close (nub names)
  where
    q = lower query
    close name = let n = lower name in q `isInfixOf` n || n `isInfixOf` q
    lower = map toLower

-------------------------------------------------------------------------------
-- Statistics and analysis
-------------------------------------------------------------------------------

-- | Show comprehensive grammar statistics
showGrammarStats :: DebugOptions -> GP.Grammar -> NormalGrammar -> IO ()
showGrammarStats opts iGrammar nGrammar = do
    debugSection opts "GRAMMAR STATISTICS"

    let iRules = grammarRules iGrammar
        sRuleGroups = getSyntaxRuleGroups nGrammar
        lRules = getLexicalRules nGrammar
        aRules = getAntiRules nGrammar
        shortcuts = getShortcuts nGrammar
        info = getGrammarInfo nGrammar
        proxyRules = getProxyRules info

        totalSyntaxRules = sum $ map (length . getSRules) sRuleGroups

    putStrLn $ "Grammar name: " ++ getNGrammarName nGrammar
    putStrLn ""
    putStrLn "=== Rule Counts ==="
    putStrLn $ "  Parsed rules:         " ++ show (length iRules)
    putStrLn $ "  Syntax rule groups:   " ++ show (length sRuleGroups)
    putStrLn $ "  Total syntax rules:   " ++ show totalSyntaxRules
    putStrLn $ "  Lexical rules:        " ++ show (length lRules)
    putStrLn $ "  Anti-rules (QQ):      " ++ show (length aRules)
    putStrLn $ "  Proxy rules:          " ++ show (S.size proxyRules)
    putStrLn $ "  Shortcuts:            " ++ show (length shortcuts)
    putStrLn ""

    putStrLn "=== Constructor Information ==="
    let constructorCount = countConstructors sRuleGroups
    putStrLn $ "  Total constructors:   " ++ show constructorCount
    putStrLn ""

    putStrLn "=== Complexity Metrics ==="
    putStrLn $ "  Auto-generated rules: " ++ show (totalSyntaxRules - length iRules)
    putStrLn $ "  Name counter:         " ++ show (getNameCounter info)
    putStrLn ""

-- | Count constructors in syntax rules
countConstructors :: [SyntaxRuleGroup] -> Int
countConstructors groups = sum $ map countInGroup groups
  where
    countInGroup grp = sum $ map countInRule (getSRules grp)
    countInRule (SyntaxRule _ clause) = countInClause clause
    countInClause (STAltOfSeq seqs) = length seqs
    countInClause _ = 1

-- | Analyze grammar for potential conflicts
analyzeGrammarConflicts :: DebugOptions -> NormalGrammar -> IO ()
analyzeGrammarConflicts opts grammar = do
    debugSection opts "GRAMMAR CONFLICT ANALYSIS"

    let sRuleGroups = getSyntaxRuleGroups grammar
        lRules = getLexicalRules grammar

    debugSubSection opts "Potential Ambiguities"
    -- Check for rules with many alternatives
    let complexRules = filter hasManyAlternatives sRuleGroups
    if null complexRules
        then putStrLn "  No highly ambiguous rules found."
        else do
            putStrLn $ "  Found " ++ show (length complexRules) ++ " rules with many alternatives:"
            mapM_ (putStrLn . ("    - " ++) . getSDataTypeName) complexRules
    putStrLn ""

    debugSubSection opts "Lexical Token Conflicts"
    -- Check for overlapping string literals
    let stringLits = extractStringLiterals lRules
        duplicates = findDuplicates stringLits
    if null duplicates
        then putStrLn "  No duplicate string literals found."
        else do
            putStrLn $ "  Found " ++ show (length duplicates) ++ " duplicate literals:"
            mapM_ (putStrLn . ("    - " ++)) duplicates
    putStrLn ""

-- | Helper: Check if rule group has many alternatives
hasManyAlternatives :: SyntaxRuleGroup -> Bool
hasManyAlternatives grp = any checkRule (getSRules grp)
  where
    checkRule (SyntaxRule _ (STAltOfSeq seqs)) = length seqs > 10
    checkRule _ = False

-- | Helper: Extract string literals from lexical rules
extractStringLiterals :: [LexicalRule] -> [String]
extractStringLiterals = mapMaybe extractFromRule
  where
    extractFromRule (LexicalRule _ _ _ (GP.Lit _ (GP.Str _ s))) = Just s
    extractFromRule _ = Nothing

-- | Helper: Find duplicates in a list
findDuplicates :: Eq a => [a] -> [a]
findDuplicates xs = xs \\ nub xs

-- | Show list of all rules
printRuleList :: DebugOptions -> NormalGrammar -> IO ()
printRuleList opts grammar = do
    debugSection opts "RULE LISTING"

    let sRuleGroups = getSyntaxRuleGroups grammar
        lRules = getLexicalRules grammar
        info = getGrammarInfo grammar
        proxyRules = getProxyRules info

    debugSubSection opts $ "Syntax Rules (" ++ show (length sRuleGroups) ++ " groups)"
    mapM_ (showRuleGroup opts proxyRules) sRuleGroups
    putStrLn ""

    debugSubSection opts $ "Lexical Rules (" ++ show (length lRules) ++ ")"
    mapM_ (showLexicalRule opts) lRules
    putStrLn ""

-- | Show a single rule group
showRuleGroup :: DebugOptions -> S.Set String -> SyntaxRuleGroup -> IO ()
showRuleGroup opts proxyRules grp = do
    let typeName = getSDataTypeName grp
        isProxy = S.member typeName proxyRules
        prefix = if isProxy then "  [PROXY] " else "  "
    withColor (debugColor opts) (if isProxy then Magenta else White) $ prefix ++ typeName
    putStrLn $ " (" ++ show (length $ getSRules grp) ++ " rules)"
    mapM_ (showSyntaxRule opts) (getSRules grp)

-- | Show a single syntax rule
showSyntaxRule :: DebugOptions -> SyntaxRule -> IO ()
showSyntaxRule _ (SyntaxRule name clause) = do
    putStrLn $ "    - " ++ name ++ ": " ++ summarizeClause clause

-- | Summarize a clause
summarizeClause :: SyntaxTopClause -> String
summarizeClause (STMany STStar _ _) = "list (*)"
summarizeClause (STMany STPlus _ _) = "list (+)"
summarizeClause (STOpt _) = "optional (?)"
summarizeClause (STAltOfSeq seqs) = show (length seqs) ++ " alternatives"

-- | Show a lexical rule
showLexicalRule :: DebugOptions -> LexicalRule -> IO ()
showLexicalRule _ (LexicalRule dtype _ name _) =
    putStrLn $ "  - " ++ name ++ " :: " ++ dtype
showLexicalRule _ (MacroRule name _) =
    putStrLn $ "  - " ++ name ++ " [MACRO]"

-- The start wrapper shares the start rule's name. Remove its marked
-- alternatives before combining productions. Keep real paths through
-- generated covers, list elements and nested clauses.
parserRules :: NormalGrammar -> M.Map ID [SyntaxTopClause]
parserRules grammar = M.fromListWith (flip (++))
    [(name, [body]) | SyntaxRule name raw <- normalRules (getSyntaxRuleGroups grammar)
                    , let body = ordinary raw, body /= STAltOfSeq []]
  where
    starts = getRuleToStartInfo (getGrammarInfo grammar)
    ordinary (STAltOfSeq alts) = STAltOfSeq (filter keep alts)
    ordinary c = c
    keep (STSeq _ [SSIgnore l, SSId t, SSIgnore r])
        | l == r && M.lookup t starts == Just l = False
    keep (STSeq k _) = not (isAntiConstructor k)

dependencies :: [SyntaxTopClause] -> [ID]
dependencies = nub . concatMap clauseRefs

printRuleGraph :: DebugOptions -> NormalGrammar -> IO ()
printRuleGraph opts grammar = do
    debugSection opts "RULE DEPENDENCY GRAPH"
    let source = S.fromList (getSourceRuleNames (getGrammarInfo grammar))
        deps = M.map dependencies (parserRules grammar)
        (declared, generated) = M.partitionWithKey (\n _ -> S.member n source) deps
    debugSubSection opts "Source syntax rules"
    mapM_ (showDependency opts) (M.toList declared)
    unless (M.null generated) $ do
        debugSubSection opts "Generated syntax rules"
        mapM_ (showDependency opts) (M.toList generated)

-- | Show a single dependency
showDependency :: DebugOptions -> (String, [String]) -> IO ()
showDependency _ (rule, deps) = do
    putStr $ "  " ++ rule ++ " -> "
    if null deps
        then putStrLn "[no dependencies]"
        else putStrLn $ intercalate ", " deps

-------------------------------------------------------------------------------
-- Validation
-------------------------------------------------------------------------------

-- | Validate grammar and report issues
runGrammarValidation :: DebugOptions -> NormalGrammar -> IO Bool
runGrammarValidation opts grammar = do
    debugSection opts "GRAMMAR VALIDATION"

    let sRuleGroups = getSyntaxRuleGroups grammar
        lRules = getLexicalRules grammar
        allSyntaxRuleNames = S.fromList $ concatMap (map getSRuleName . getSRules) sRuleGroups
        allLexicalRuleNames = S.fromList $ map getLRuleName lRules

    issues <- sequence
        [ checkUndefinedReferences opts grammar (allSyntaxRuleNames `S.union` allLexicalRuleNames)
        , checkDuplicateConstructors opts sRuleGroups
        ]

    let totalIssues = sum issues
    putStrLn ""
    if totalIssues == 0
        then do
            withColor (debugColor opts) Green "[OK] Grammar validation passed!\n"
            return True
        else do
            withColor (debugColor opts) Red $ "[X] Found " ++ show totalIssues ++ " issue(s).\n"
            return False

-- | Check for undefined rule references
checkUndefinedReferences :: DebugOptions -> NormalGrammar -> S.Set String -> IO Int
checkUndefinedReferences opts grammar allRules = do
    debugSubSection opts "Undefined References"
    let rules = normalRules (getSyntaxRuleGroups grammar)
        owner = sourceRuleName (getProxyRules (getGrammarInfo grammar)) rules
        undefinedRefs = M.toList $ M.fromListWith S.union
            [(ref, S.singleton (owner r)) | SyntaxRule r c <- rules,
                                            ref <- clauseRefs c, S.notMember ref allRules]
    if null undefinedRefs
        then do
            putStrLn "  No undefined references."
            return 0
        else do
            putStrLn $ "  Found " ++ show (length undefinedRefs) ++ " undefined references:"
            mapM_ report undefinedRefs
            return (length undefinedRefs)
  where
    report (ref, owners) = putStrLn $
        "    - " ++ ref ++ " (referenced by " ++ intercalate ", " (S.toList owners) ++ ")"

-- | Check for duplicate constructor names
checkDuplicateConstructors :: DebugOptions -> [SyntaxRuleGroup] -> IO Int
checkDuplicateConstructors opts groups = do
    debugSubSection opts "Duplicate Constructors"
    let constructors = concatMap extractConstructors groups
        duplicates = findDuplicates constructors
    if null duplicates
        then do
            putStrLn "  No duplicate constructors."
            return 0
        else do
            putStrLn $ "  Found " ++ show (length duplicates) ++ " duplicate constructors:"
            mapM_ (putStrLn . ("    - " ++)) duplicates
            return (length duplicates)
  where
    extractConstructors grp = concatMap extractFromRule (getSRules grp)
    extractFromRule (SyntaxRule _ (STAltOfSeq seqs)) = map (\(STSeq name _) -> name) seqs
    extractFromRule _ = []

-- | Find unused rules
findUnusedRules :: DebugOptions -> NormalGrammar -> IO ()
findUnusedRules opts grammar = do
    debugSection opts "UNUSED RULES"

    let info = getGrammarInfo grammar
        deps = M.map dependencies (parserRules grammar)
        -- Happy enters the first nonterminal. For a typed start that can
        -- be a synthesized cover. Alias starts have no wrapper.
        root = getSRuleName <$> listToMaybe (normalRules (getSyntaxRuleGroups grammar))
        reachable = maybe S.empty (\start -> findReachable start deps) root
        unused = filter (`S.notMember` reachable) (getSourceRuleNames info)

    putStrLn "  Reachability excludes quasiquote entry points."
    if null unused
        then putStrLn "  All rules are reachable from start rule."
        else do
            putStrLn $ "  Found " ++ show (length unused) ++ " unused rules:"
            mapM_ (putStrLn . ("    - " ++)) unused

-- | Find all reachable rules from a start rule
findReachable :: String -> M.Map String [String] -> S.Set String
findReachable start deps = go (S.singleton start) (S.singleton start)
  where
    go visited frontier
        | S.null frontier = visited
        | otherwise =
            let newNodes = S.fromList $ concatMap (\r -> fromMaybe [] (M.lookup r deps)) (S.toList frontier)
                unvisited = newNodes `S.difference` visited
            in go (visited `S.union` unvisited) unvisited

-- | Check for left recursion
detectLeftRecursion :: DebugOptions -> NormalGrammar -> IO ()
detectLeftRecursion opts grammar = do
    debugSection opts "LEFT RECURSION CHECK"

    let sRuleGroups = getSyntaxRuleGroups grammar
        leftRecursive = filter (isLeftRecursive sRuleGroups) sRuleGroups

    if null leftRecursive
        then putStrLn "  No left-recursive rules detected."
        else do
            putStrLn $ "  Found " ++ show (length leftRecursive) ++ " potentially left-recursive rules:"
            mapM_ (putStrLn . ("    - " ++) . getSDataTypeName) leftRecursive

-- | Check if a rule group is left-recursive
isLeftRecursive :: [SyntaxRuleGroup] -> SyntaxRuleGroup -> Bool
isLeftRecursive _ grp =
    let typeName = getSDataTypeName grp
        firstSymbols = concatMap (getFirstSymbols . getSClause) (getSRules grp)
    in typeName `elem` firstSymbols
  where
    getFirstSymbols (STAltOfSeq seqs) = concatMap getFirstFromSeq seqs
    getFirstSymbols (STMany _ sc _) = getFirstFromSimple sc
    getFirstSymbols (STOpt _) = []
    getFirstFromSeq (STSeq _ []) = []
    getFirstFromSeq (STSeq _ (sc:_)) = getFirstFromSimple sc
    getFirstFromSimple (SSId ruleId) = [ruleId]
    getFirstFromSimple (SSLifted ruleId) = [ruleId]
    getFirstFromSimple (SSIgnore _) = []

-- | Suggest shortcuts for common patterns
suggestGrammarShortcuts :: DebugOptions -> NormalGrammar -> IO ()
suggestGrammarShortcuts opts grammar = do
    debugSection opts "SHORTCUT SUGGESTIONS"

    let lRules = getLexicalRules grammar
        stringLits = extractStringLiterals lRules
        freq = countFrequencies stringLits
        common = filter ((> 2) . snd) freq

    if null common
        then putStrLn "  No common patterns found for shortcuts."
        else do
            putStrLn "  Common string literals (used > 2 times):"
            mapM_ (\(s, n) -> putStrLn $ "    - \"" ++ s ++ "\" (used " ++ show n ++ " times)") common

-- | Count frequencies of elements
countFrequencies :: Eq a => [a] -> [(a, Int)]
countFrequencies xs = map (\x -> (x, length $ filter (== x) xs)) (nub xs)

-- | Expand each reachable syntax rule once, even for mutually recursive
-- grammars and diamonds. Lexical symbols stay in their parent production.
showExpandedRule :: DebugOptions -> NormalGrammar -> String -> IO ()
showExpandedRule opts grammar = void . tryShowExpandedRule opts grammar

-- | Report lookup failure to the CLI before generating any files.
tryShowExpandedRule :: DebugOptions -> NormalGrammar -> String -> IO Bool
tryShowExpandedRule opts grammar target = case roots of
    [] -> do
        let suggestions = take 5 $ nearMatches target (M.keys rules ++ M.keys groups)
        hPutStrLn stderr $ "rtk: unknown syntax rule or type '" ++ target ++ "'."
            ++ if null suggestions then " Use --list-rules to see available names."
               else " Near matches: " ++ intercalate ", " suggestions
        return False
    _ -> do
        debugSection opts $ "EXPANDED RULE: " ++ target
        when (M.member target groups) $
            putStrLn $ "  Type " ++ target ++ " includes: " ++ intercalate ", " roots
        mapM_ putStrLn (concat (snd (mapAccumL (visit 1) S.empty roots)))
        return True
  where
    rules = parserRules grammar
    declared = getSourceRuleNames (getGrammarInfo grammar)
    source = S.fromList declared
    ruleTypes = M.fromList [(getSRuleName r, ty) | SyntaxRuleGroup ty rs <- getSyntaxRuleGroups grammar, r <- rs]
    groups = M.fromListWith (flip (++))
        [(ty, [n]) | n <- declared, Just ty <- [M.lookup n ruleTypes]]
    literals = M.fromList [(n, show s) | LexicalRule "Keyword" _ n c <- getLexicalRules grammar,
                                       Just s <- [literalTokenText c]]
    roots = M.findWithDefault [target | M.member target rules] target groups
    visit depth seen name
        | S.member name seen = (seen, [indent ++ "[back-reference to " ++ name ++ "]"])
        | otherwise =
            let bodies = M.findWithDefault [] name rules
                children = filter (`M.member` rules) (dependencies bodies)
                (seen', subtrees) = mapAccumL (visit (depth + 1)) (S.insert name seen) children
                origin = if S.member name source then "" else "[generated] "
                line = indent ++ origin ++ name ++ " = " ++ intercalate " | " (map render bodies)
            in (seen', line : concat subtrees)
      where indent = replicate (2 * depth) ' '
    render (STAltOfSeq alts) = intercalate " | " (map alternative alts)
    render (STOpt c) = symbol c ++ "?"
    render (STMany op c sep) = symbol c ++ suffix ++ maybe "" ((" ~ " ++) . symbol) sep
      where suffix = if op == STStar then "*" else "+"
    alternative (STSeq _ []) = "<empty>"
    alternative (STSeq _ cs) = unwords (map symbol cs)
    symbol (SSId n) = n
    symbol (SSLifted n) = ',' : n
    symbol (SSIgnore n) = M.findWithDefault ('!' : n) n literals

-------------------------------------------------------------------------------
-- Performance profiling
-------------------------------------------------------------------------------

-- | Timing information for a stage
data TimingInfo = TimingInfo
    { stageName :: String
    , startTime :: UTCTime
    , endTime :: UTCTime
    } deriving (Show)

-- | Execute an action and time it
timed :: String -> IO a -> IO (a, TimingInfo)
timed name action = do
    start <- getCurrentTime
    result <- action
    _ <- evaluate result  -- Force evaluation
    end <- getCurrentTime
    return (result, TimingInfo name start end)

-- | Force a value to normal form, using its 'Data' instance to reach every
-- subterm. WHNF alone is not enough for stage timings: laziness would defer
-- most of a stage's work into whichever later stage happens to demand it.
deepForce :: Data a => a -> a
deepForce x = go x `seq` x
  where
    go :: Data b => b -> ()
    go y = foldr seq () (gmapQ go y)

-- | Show timing information
showTimingInfo :: DebugOptions -> [TimingInfo] -> IO ()
showTimingInfo opts timings = do
    debugSection opts "STAGE TIMING PROFILE"

    let totalTime = sum $ map (\t -> realToFrac $ diffUTCTime (endTime t) (startTime t)) timings

    putStrLn $ "  Total time: " ++ formatTime totalTime
    putStrLn ""
    putStrLn "  Stage breakdown:"
    mapM_ (showSingleTiming opts) timings
  where
    formatTime :: Double -> String
    formatTime t
        | t < 0.001 = show (round $ t * 1000000 :: Integer) ++ "us"
        | t < 1.0 = show (round $ t * 1000 :: Integer) ++ "ms"
        | otherwise = show (round t :: Integer) ++ "s"

    showSingleTiming _ timing = do
        let duration = realToFrac $ diffUTCTime (endTime timing) (startTime timing)
        putStrLn $ "    " ++ stageName timing ++ ": " ++ formatTime duration
