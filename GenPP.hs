-- | The pretty-printer generator: the "emit" third of "Rewrite ToolKit".
-- @--generate-pp@ runs this over a 'NormalGrammar' to produce @\<Name\>PP.hs@,
-- a module of @pp\<Type\>@ functions that turn the AST RTK generates for a
-- grammar back into source text.
--
-- Flat and block layout share the same grouping analysis. When the parser
-- erases parentheses through a lifted production, each child must still
-- parse in its original rule. We recover those constraints from NormalGrammar
-- before combining the constructors for each AST type.
--
-- The target is equality after reparsing, assuming unambiguous syntax,
-- recoverable tokens and whitespace-insensitive lexing. Comments and original
-- spacing are lost. The generated module only needs base and its parser.
--
-- The structure mirrors "GenAST": the same group-to-constructor view
-- ('normalRulesNamed'), the same rule-to-type map ('rulesMap') and the same
-- "this alternative produces a constructor" test ('needGenereateAlt'), so the
-- printer walks exactly the constructor set the AST declares. Terminal text
-- for fixed-literal tokens is reconstructed with the shared
-- 'literalTokenText' helper that "GenY" also uses.
module GenPP (genPP, PPLayout(..))
    where

import Data.List (intercalate)
import Text.PrettyPrint
import qualified Data.Map as Map
import qualified Data.Set as Set

import Syntax
import Grammar (literalTokenText, normalRules)
import GenAST (isAntiConstructor, normalRulesNamed, RulesMap, rulesMap,
               findRuleDataTypeName, needGenereateAlt)
import Diagnostics (Diagnostic(..))

-- | Layout selected at generation time (@--pp-layout=flat|block@).
data PPLayout = PPFlat | PPBlock
    deriving (Eq, Show)

-- | Token name -> its lexical rule, for reconstructing terminal text and for
-- telling a payload token (a leaf carrying a stored value) apart from a
-- nonterminal reference.
type LexMap = Map.Map String LexicalRule

genPP :: PPLayout -> NormalGrammar -> Either Diagnostic String
genPP PPFlat  grammar = genPPFlat grammar
genPP PPBlock grammar
    -- Forward guard (TODO(#95)/task 12): block layout assumes the lexer
    -- ignores whitespace. That holds for every grammar today; if a
    -- layout-sensitive (offside/indentation) lexer ever lands, block layout
    -- could change the token stream and thus the parse, so fall back to flat
    -- with a one-line note instead of silently emitting a wrong program.
    | layoutSensitive grammar = withNote <$> genPPFlat grammar
    | otherwise               = genPPBlock grammar
  where
    withNote = insertNote
        ("-- NOTE: block layout was requested but the grammar's lexer is "
         ++ "layout-sensitive; emitting flat layout (whitespace would change "
         ++ "the parse).")

-- | Whether the grammar's lexer is sensitive to whitespace/indentation. There
-- is no way to express offside or indentation lexing in the grammar language
-- yet (issue #95 / task 12), so this is always 'False' for now; the guard
-- above is the place to teach block layout to bow out once that changes.
layoutSensitive :: NormalGrammar -> Bool
layoutSensitive _ = False -- TODO(#95): detect offside/indentation-sensitive lexers

-- | Splice an extra comment line in right after the provenance banner (the
-- first line) of a generated module. Only used by the layout-sensitive
-- fallback, which is unreachable today.
insertNote :: String -> String -> String
insertNote note src = case lines src of
    (banner : rest) -> unlines (banner : note : rest)
    []              -> src

--------------------------------------------------------------------------------
-- Grouping shared by both layouts
--------------------------------------------------------------------------------

-- Printing a field requires its grammar rule, even when many rules share
-- one AST type. Each positive entry gives the number of pairs to put around
-- one constructor in that context. No lookup tables are emitted at runtime.
type Groupings = Map.Map ID (Map.Map ConstructorName Int)

data Plan = Plan
    { layout :: PPLayout
    , ruleTypes :: RulesMap
    , groupings :: Groupings
    , literals :: Map.Map ID String
    }

-- Ignored fields and list separators leave no value in the AST. Check their
-- spellings while we still have rule names and all the lifted alternatives.
checkDiscarded :: Map.Map ID String -> Set.Set ID -> [SyntaxRule] -> Either Diagnostic ()
checkDiscarded fixed proxies rules = mapM_ checkRule rules
  where
    checkRule (SyntaxRule r clause) = case clause of
        STAltOfSeq alts -> mapM_ (checkIgnored r) [n | STSeq _ cs <- alts, SSIgnore n <- cs]
        STMany _ _ (Just separator) -> checkSeparator r (clauseId separator)
        STMany _ _ Nothing -> Right ()
        STOpt _ -> Right ()
    checkIgnored r n = require r n symbol "Remove '!' to keep its value or use a literal."
      where symbol | Set.member n proxies = "ignored group '!(...)'"
                   | otherwise = "ignored symbol '!" ++ n ++ "'"
    checkSeparator r n = require r n symbol
        "Use a literal separator or keep the separator in the AST."
      where symbol | Set.member n proxies = "inline list separator"
                   | otherwise = "list separator '" ++ n ++ "'"
    require r n symbol hint
        | Map.member n fixed = Right ()
        | otherwise = Left $ Diagnostic Nothing (Just ("in rule '" ++ owner parents r ++ "'"))
            ("cannot generate a pretty-printer because " ++ symbol
             ++ " has no fixed literal spelling. " ++ hint)

    -- Normalization extracts nested clauses into private rules. Follow only
    -- those references back to the source rule when reporting an error.
    parents = Map.fromList [(n, r) | SyntaxRule r c <- rules, n <- refs c, Set.member n proxies]
    refs (STAltOfSeq alts) = [clauseId c | STSeq _ cs <- alts, c <- cs]
    refs (STMany _ c ms) = clauseId c : maybe [] (pure . clauseId) ms
    refs (STOpt c) = [clauseId c]
    owner links r = case Map.lookup r links of
        Nothing -> r
        Just parent -> owner (Map.delete r links) parent

makePlan :: PPLayout -> NormalGrammar -> LexMap -> Either Diagnostic Plan
makePlan ppLayout grammar tokens = do
    checkDiscarded fixed (getProxyRules info) (normalRules groups)
    return $ Plan ppLayout (rulesMap grammar) (Map.unions (map forGroup groups)) fixed
  where
    groups = getSyntaxRuleGroups grammar
    info = getGrammarInfo grammar
    starts = getRuleToStartInfo info
    fixed = Map.mapMaybe (literalTokenText . getLClause) tokens

    -- Only generate a helper for an actual entry point or child position.
    referenced = Set.fromList $
        map getSDataTypeName groups ++
        [ n | g <- groups, r <- getSRules g, n <- children (getSClause r) ]
    children (STAltOfSeq alts) = [n | STSeq _ cs <- alts, SSId n <- cs]
    children (STMany _ c _) = [clauseId c]
    children (STOpt c) = [clauseId c]

    keyword n = case Map.lookup n tokens of
        Just LexicalRule{getLRuleDataType = "Keyword"} -> Map.lookup n fixed
        _ -> Nothing
    liftEdge [SSLifted s] = Just (s, 0)
    liftEdge [SSIgnore l, SSLifted s, SSIgnore r]
        | keyword l == Just "(" && keyword r == Just ")" = Just (s, 1)
    liftEdge _ = Nothing
    isWrapper [SSIgnore l, SSId t, SSIgnore r] = l == r && Map.lookup t starts == Just l
    isWrapper _ = False

    -- Inspect individual rules before normalRulesNamed merges their arms.
    -- Do not overwrite the original rule when it shares a name with a QQ
    -- start wrapper. List proxies propagate their element rule's constraints.
    forGroup g
        | not (any (\(_, _, w) -> w == 1) edges) = Map.empty
        | otherwise = Map.fromListWith Map.union
            [(r, Map.singleton k d) | ((r, k), d) <- Map.toList distances,
                                      d > 0, Set.member r referenced]
      where
        names = Set.fromList (map getSRuleName (getSRules g))
        alts = [(getSRuleName r, a) | r <- getSRules g,
                STAltOfSeq as <- [getSClause r], a <- as]
        edges = [(r, s, w) | (r, STSeq _ cs) <- alts,
                 Just (s, w) <- [liftEdge cs], Set.member s names]
        direct = [(r, k) | (r, a@(STSeq k cs)) <- alts, needGenereateAlt a,
                  not (isAntiConstructor k || isWrapper cs)]
        distances = groupingCosts direct edges

-- A constructor starts at cost zero in the rule that builds it. Propagate
-- backwards through bare lifts (cost 0) and transparent parentheses (cost 1).
-- The first visit is cheapest, even with competing paths or cycles.
groupingCosts :: [(ID, ConstructorName)] -> [(ID, ID, Int)]
              -> Map.Map (ID, ConstructorName) Int
groupingCosts direct edges = visit Map.empty (Set.fromList [(0, r, k) | (r,k) <- direct])
  where
    incoming = Map.fromListWith (++) [(s, [(r,w)]) | (r,s,w) <- edges]
    visit seen queue = case Set.minView queue of
        Nothing -> seen
        Just ((d,r,k), rest)
            | Map.member (r,k) seen -> visit seen rest
            | otherwise ->
                let next = [(d+w, p, k) | (p,w) <- Map.findWithDefault [] r incoming]
                in visit (Map.insert (r,k) d seen) (Set.union rest (Set.fromList next))

-- A public entry rule can itself require parentheses. In that case give
-- its unwrapped body a separate name so helpers never call themselves.
entryName :: Plan -> ID -> String
entryName plan ty = case layout plan of
    PPFlat  -> "pp" ++ ty
    PPBlock -> "lay" ++ ty

bodyName :: Plan -> ID -> String
bodyName plan ty
    | Map.member ty (groupings plan)
    , Map.lookup ty (ruleTypes plan) == Just ty = "rtkBody_" ++ ty
    | otherwise = entryName plan ty

helperName :: ID -> String
helperName r = "rtkAt_" ++ r

printerFor :: Plan -> ID -> Either Diagnostic String
printerFor plan r = do
    ty <- findRuleDataTypeName (ruleTypes plan) r r
    return $ if Map.member r (groupings plan) then helperName r else bodyName plan ty

-- Keep a single constructor body per type. Each helper dispatches only on
-- the outer constructor and hands the same value to that body exactly once.
genData :: Plan -> LexMap -> ID -> [STSeq] -> Either Diagnostic Doc
genData plan lmap ty alts = do
    arms <- mapM genArm constructors
    return $ vcat (entry ++ alias ++ arms ++ helpers)
  where
    public = entryName plan ty
    body = bodyName plan ty
    constructors = filter needGenereateAlt alts
    genArm (STSeq ctor clauses) = do
        expr <- case layout plan of
            PPFlat -> unwordsExpr <$> genExprs plan lmap clauses
            PPBlock -> concatExpr <$> mapM (blockPiece plan lmap) (numberFields clauses)
        let lhs = text body <+> parens (armPattern ctor clauses)
        return $ lhs <+> text "=" <+> expr
    (entry, result) = case layout plan of
        PPFlat  -> ([ppSig ty], "String")
        PPBlock -> (blockEntry ty, "[PpItem]")
    signature f = text (f ++ " :: " ++ ty ++ " -> " ++ result)
    alias | body == public = []
          | otherwise = [text (public ++ " = " ++ helperName ty), signature body]
    helpers = [helper (helperName r) costs | (r, costs) <- Map.toAscList (groupings plan),
               Map.lookup r (ruleTypes plan) == Just ty]
    helper f costs = vcat $
        [text "", signature f] ++
        [text (f ++ " x@" ++ k ++ "{} = " ++ wrap d) | (k,d) <- Map.toAscList costs] ++
        [text (f ++ " x = " ++ body ++ " x") |
            any (\(STSeq k _) -> Map.notMember k costs) constructors]
    wrap d = case layout plan of
        PPFlat  -> "unwords [" ++ replicateTokens d "(" ++ ", " ++ body ++ " x, "
                   ++ replicateTokens d ")" ++ "]"
        PPBlock -> "[" ++ replicateTokens d "(" ++ "] ++ " ++ body ++ " x ++ ["
                   ++ replicateTokens d ")" ++ "]"
    replicateTokens d s = intercalate ", " (replicate d (prefix ++ show s))
    prefix = case layout plan of
        PPFlat  -> ""
        PPBlock -> "PpTok "

-- Keep existing module headers for grammars whose printers are unchanged.
ppHeader :: Plan -> NormalGrammar -> Doc
ppHeader plan grammar = vcat $ map text $
    [provenanceBanner name] ++ description ++
    ["module " ++ name ++ "PP where", "import " ++ name ++ "Parser"] ++
    ["import Data.List (intercalate)" | grammarHasList grammar]
  where
    name = getNGrammarName grammar
    description
        | not (Map.null (groupings plan)) =
            [ case layout plan of
                PPFlat  -> "-- Flat layout separates tokens with spaces."
                PPBlock -> "-- Block layout indents statement and declaration lists."
            , "-- Each child gets the parentheses required by its grammar rule."
            , "-- Ignored comments and original whitespace are lost."
            ]
        | otherwise = case layout plan of
            PPFlat ->
                [ "-- v1 pretty-printer (task 9): correctness-first, not pretty. Emits exactly"
                , "-- one space between tokens, with no indentation or alignment. The only"
                , "-- guarantee is the semantic round-trip parse (print ast) == ast; comments"
                , "-- and the original whitespace are not recovered (the AST is lossy)."
                ]
            PPBlock ->
                [ "-- Block-layout pretty-printer (task 9b): indentation and line breaks for"
                , "-- bracket-structured languages. Layout comes structurally from block lists"
                , "-- (statement/declaration lists), so it adds no parentheses and no charset is"
                , "-- baked in. The only guarantee is the semantic round-trip parse (print ast)"
                , "-- == ast; comments and the original whitespace are not recovered (lossy)."
                ]

--------------------------------------------------------------------------------
-- Flat layout
--------------------------------------------------------------------------------

genPPFlat :: NormalGrammar -> Either Diagnostic String
genPPFlat grammar = do
    plan <- makePlan PPFlat grammar lmap
    bodies <- mapM (genPPRule plan lmap) (normalRulesNamed (getSyntaxRuleGroups grammar))
    return $ render $ vcat (ppHeader plan grammar : map (\d -> text "" $$ d) bodies)
  where
    lmap = mkLexMap grammar

genPPRule :: Plan -> LexMap -> (ID, SyntaxTopClause) -> Either Diagnostic Doc
genPPRule plan lmap (typeName, clause) = case clause of
    STMany _ cl msep   -> genPPList plan lmap typeName cl msep
    STOpt cl           -> genPPOpt plan lmap typeName cl
    STAltOfSeq seqs    -> genData plan lmap typeName seqs

ppSig :: String -> Doc
ppSig typeName =
    text ("pp" ++ typeName) <+> text "::" <+> text typeName <+> text "->" <+> text "String"

-- A list alias (type T = [Elem]): join the element printer with the
-- separator's reconstructed literal (space-padded so it stays its own token),
-- or a plain space when the list has no separator.
genPPList :: Plan -> LexMap -> ID -> SyntaxSimpleClause
          -> Maybe SyntaxSimpleClause -> Either Diagnostic Doc
genPPList plan lmap typeName elemCl msep = do
    elemPP <- elemPrinter plan lmap elemCl
    separator <- traverse (fixedText plan . clauseId) msep
    let sepText = maybe " " (\s -> " " ++ s ++ " ") separator
        body = text ("pp" ++ typeName) <+> text "xs" <+> text "="
               <+> text "intercalate" <+> text (show sepText)
               <+> parens (text "map" <+> elemPP <+> text "xs")
    return $ vcat [ppSig typeName, body]

-- An optional alias (type T = Maybe Elem): print the element when present,
-- nothing when absent.
genPPOpt :: Plan -> LexMap -> ID -> SyntaxSimpleClause -> Either Diagnostic Doc
genPPOpt plan lmap typeName elemCl = do
    elemPP <- elemPrinter plan lmap elemCl
    let body = text ("pp" ++ typeName) <+> text "=" <+> text "maybe"
               <+> text (show "") <+> elemPP
    return $ vcat [ppSig typeName, body]

-- The expressions one alternative's clauses emit, left to right. Each is a
-- Haskell String expression; the arm 'unwords' them. SSId clauses consume a
-- field variable (x1, x2, ...) in order; SSIgnore clauses emit a fixed
-- literal and consume none.
genExprs :: Plan -> LexMap -> [SyntaxSimpleClause] -> Either Diagnostic [Doc]
genExprs plan lmap = go 1
  where
    go :: Int -> [SyntaxSimpleClause] -> Either Diagnostic [Doc]
    go _ []       = Right []
    go i (c : cs) = case c of
        SSIgnore x -> do spelling <- fixedText plan x
                         rest <- go i cs
                         return (text (show spelling) : rest)
        SSId x     -> do e    <- idExpr plan lmap x ("x" ++ show i)
                         rest <- go (i + 1) cs
                         return (e : rest)
        -- A lifted clause never reaches a constructor-producing alternative:
        -- an all-lifted sequence is filtered out by needGenereateAlt, and a
        -- sequence mixing a lifted clause with others is rejected upstream
        -- (Grammar.isClauseSeqLifted). So this is a pipeline bug, not a gap.
        SSLifted x -> Left (ppInternal ("lifted clause '" ++ x
                                        ++ "' survived into a printable constructor"))

-- The expression for one SSId field: a payload token contributes its stored
-- value; a nonterminal uses the printer for this rule position.
idExpr :: Plan -> LexMap -> ID -> String -> Either Diagnostic Doc
idExpr plan lmap x var = case Map.lookup x lmap of
    Just lr -> Right (leafExpr lr var)
    Nothing -> do
        fun <- printerFor plan x
        return $ parens (text fun <+> text var)

-- The printer to map/maybe over a list or optional element: the element is a
-- nonterminal (a list/option over a value-less token is rejected upstream),
-- so use the element rule including any grouping it requires.
elemPrinter :: Plan -> LexMap -> SyntaxSimpleClause -> Either Diagnostic Doc
elemPrinter plan lmap cl = case cl of
    SSId x     -> resolve x
    SSLifted x -> resolve x
    SSIgnore x -> Left (ppInternal ("list/optional element is the ignored token '"
                                    ++ x ++ "'"))
  where
    resolve x = case Map.lookup x lmap of
        Just lr -> Right (leafFun lr)
        Nothing -> text <$> printerFor plan x

-- A payload token leaf as an expression over its bound variable: a String
-- payload is emitted verbatim, anything else via 'show' (best effort; a
-- non-String token type round-trips only when 'show' reproduces its source).
leafExpr :: LexicalRule -> String -> Doc
leafExpr LexicalRule{ getLRuleDataType = "String" } var = text var
leafExpr LexicalRule{}                              var = parens (text "show" <+> text var)
leafExpr MacroRule{}                                var = text var

-- The same leaf as a function, for map/maybe over a token element.
leafFun :: LexicalRule -> Doc
leafFun LexicalRule{ getLRuleDataType = "String" } = text "id"
leafFun LexicalRule{}                              = text "show"
leafFun MacroRule{}                                = text "id"

unwordsExpr :: [Doc] -> Doc
unwordsExpr exprs = text "unwords" <+> brackets (hcat (punctuate (text ", ") exprs))

--------------------------------------------------------------------------------
-- Block layout (task 9b): indentation driven structurally by block lists.
--------------------------------------------------------------------------------

-- The set of types whose top clause is a block list (an STMany with no
-- separator or a ';' separator). A field of such a type renders as an
-- indented, line-broken block; this set is what lets the per-clause walk stay
-- delimiter-agnostic - it splices lay<Type> and the list type supplies the
-- indentation.
genPPBlock :: NormalGrammar -> Either Diagnostic String
genPPBlock grammar = do
    plan <- makePlan PPBlock grammar lmap
    let blocky = blockyTypes plan named
    bodies <- mapM (genBlockRule plan lmap blocky) named
    return $ render $ vcat (ppHeader plan grammar : engineDoc : map (\d -> text "" $$ d) bodies)
  where
    lmap = mkLexMap grammar
    named = normalRulesNamed (getSyntaxRuleGroups grammar)
    engineDoc = text "" $$ vcat (map text ppEngine)

genBlockRule :: Plan -> LexMap -> Set.Set ID -> (ID, SyntaxTopClause) -> Either Diagnostic Doc
genBlockRule plan lmap blocky (typeName, clause) = case clause of
    STMany _ cl msep -> genBlockList plan lmap blocky typeName cl msep
    STOpt cl         -> genBlockOpt plan lmap typeName cl
    STAltOfSeq seqs  -> genData plan lmap typeName seqs

-- The types whose values are statement/declaration-shaped: a type some of
-- whose constructors contain a statement-terminator literal (';'). A
-- no-separator list of such a type is a block list (each element wants its
-- own line); a no-separator list of anything else stays inline. This keeps
-- statement and field-declaration lists breaking while leaving inline
-- repetitions - modifier lists ('public' 'static' ...) and dotted-name
-- continuations ('.' id)* - on one line. (';' is the statement terminator
-- the layout heuristic already recognizes; ';'-separated lists are blocks
-- regardless, see isBlockSep.)
blockyTypes :: Plan -> [(ID, SyntaxTopClause)] -> Set.Set ID
blockyTypes plan named = Set.fromList
    [ ty | (ty, STAltOfSeq seqs) <- named
         , any hasTerminator (filter needGenereateAlt seqs) ]
  where
    hasTerminator (STSeq _ clauses) = any isTerminator clauses
    isTerminator (SSIgnore x) = maybe False (`elem` terminatorLiterals) (Map.lookup x (literals plan))
    isTerminator _            = False

-- Statement-terminator literals recognized by the block-layout heuristic.
terminatorLiterals :: [String]
terminatorLiterals = [";"]

-- The public String entry (ppRender . lay) plus the type's signature, shared
-- by every block-mode rule. lay<Type> :: <Type> -> [PpItem] does the work;
-- pp<Type> :: <Type> -> String renders it, so callers (and the round-trip
-- test) use the same pp<Type> name in either layout.
blockEntry :: String -> [Doc]
blockEntry typeName =
    [ ppSig typeName
    , text ("pp" ++ typeName) <+> text "=" <+> text "ppRender ." <+> text ("lay" ++ typeName)
    , laySig typeName
    ]

laySig :: String -> Doc
laySig typeName =
    text ("lay" ++ typeName) <+> text "::" <+> text typeName <+> text "-> [PpItem]"

-- A block list indents and line-breaks its elements; an inline list (any
-- other separator, e.g. ',') stays on one line like flat mode. An empty list
-- emits nothing in either case, so an empty '{ }'/'begin end' stays inline.
genBlockList :: Plan -> LexMap -> Set.Set ID -> ID -> SyntaxSimpleClause
             -> Maybe SyntaxSimpleClause -> Either Diagnostic Doc
genBlockList plan lmap blocky typeName elemCl msep = do
    elemFun <- blockElemFun plan lmap elemCl
    sepText <- traverse (fixedText plan . clauseId) msep
    let elemTy = Map.lookup (clauseId elemCl) (ruleTypes plan)
        elemBlocky = maybe False (`Set.member` blocky) elemTy
        elems    = "(map " ++ elemFun ++ " xs)"
        body
          | isBlockSep elemBlocky sepText =
              let between = case sepText of
                              Just s | s /= "" -> "[PpTok " ++ show s ++ ", PpBreak]"
                              _                -> "[PpBreak]"
              in "lay" ++ typeName ++ " xs = if null xs then [] else [PpOpen] ++ intercalate "
                 ++ between ++ " " ++ elems ++ " ++ [PpClose]"
          | otherwise =
              "lay" ++ typeName ++ " xs = intercalate [PpTok "
              ++ show (maybe "" id sepText) ++ "] " ++ elems
    return $ vcat (blockEntry typeName ++ [text body])

genBlockOpt :: Plan -> LexMap -> ID -> SyntaxSimpleClause -> Either Diagnostic Doc
genBlockOpt plan lmap typeName elemCl = do
    elemFun <- blockElemFun plan lmap elemCl
    return $ vcat (blockEntry typeName ++ [text ("lay" ++ typeName ++ " = maybe [] " ++ elemFun)])

-- The function to map/maybe over a list or optional element in block mode: a
-- nonterminal's lay<Type>, or a [PpItem]-producing lambda for a token leaf (a
-- list/option over a value-less token is rejected upstream).
blockElemFun :: Plan -> LexMap -> SyntaxSimpleClause -> Either Diagnostic String
blockElemFun plan lmap cl = case cl of
    SSId x     -> resolve x
    SSLifted x -> resolve x
    SSIgnore x -> Left (ppInternal ("list/optional element is the ignored token '"
                                    ++ x ++ "'"))
  where
    resolve x = case Map.lookup x lmap of
        Just LexicalRule{ getLRuleDataType = "String" } -> Right "(\\v -> [PpTok v])"
        Just LexicalRule{}                              -> Right "(\\v -> [PpTok (show v)])"
        Just MacroRule{}                                -> Right "(\\v -> [PpTok v])"
        Nothing -> printerFor plan x

-- Whether a list lays out as a block (indented, one element per line). A ';'
-- separator always means a statement list. A separatorless list is a block
-- only when its elements are themselves multi-token ('blockyTypes'); a
-- separatorless list of single-token keywords (modifiers) stays inline. Any
-- other separator (notably ',') stays inline.
isBlockSep :: Bool -> Maybe String -> Bool
isBlockSep _          (Just ";") = True
isBlockSep elemBlocky Nothing    = elemBlocky
isBlockSep _          _          = False

-- One clause as a [PpItem] expression for block mode (mirrors genExprs but
-- builds layout items): a fixed literal is a PpTok, a payload token its
-- stored value, a nonterminal a spliced lay<Type>.
blockPiece :: Plan -> LexMap -> (Int, SyntaxSimpleClause) -> Either Diagnostic Doc
blockPiece plan _ (_, SSIgnore x) = do
    spelling <- fixedText plan x
    return $ text ("[PpTok " ++ show spelling ++ "]")
blockPiece plan lmap (i, SSId x) = case Map.lookup x lmap of
    Just lr -> Right (leafItems lr ("x" ++ show i))
    Nothing -> do fun <- printerFor plan x
                  return $ text fun <+> text ("x" ++ show i)
blockPiece _ _ (_, SSLifted x) =
    Left (ppInternal ("lifted clause '" ++ x ++ "' survived into a printable constructor"))

-- A payload token leaf as a [PpItem]: String verbatim, otherwise via show.
leafItems :: LexicalRule -> String -> Doc
leafItems LexicalRule{ getLRuleDataType = "String" } var = text ("[PpTok " ++ var ++ "]")
leafItems LexicalRule{}                              var = text ("[PpTok (show " ++ var ++ ")]")
leafItems MacroRule{}                                var = text ("[PpTok " ++ var ++ "]")

concatExpr :: [Doc] -> Doc
concatExpr []     = text "[]"
concatExpr pieces = text "concat" <+> brackets (hcat (punctuate (text ", ") pieces))

-- The block-layout engine, emitted verbatim into the generated module. It
-- depends only on base. render walks the item stream once tracking indent
-- depth: PpOpen indents and arms a new line, PpClose dedents and arms a new
-- line, PpBreak arms a new line at the current indent. Directives only arm a
-- pending line (the indentation is written when the next token appears), so
-- consecutive directives collapse to one line break and a trailing directive
-- emits nothing - no blank lines, no trailing whitespace.
ppEngine :: [String]
ppEngine =
    [ "data PpItem = PpTok String | PpOpen | PpClose | PpBreak"
    , "ppRender :: [PpItem] -> String"
    , "ppRender = start"
    , "  where"
    , "    start []            = \"\""
    , "    start (PpTok s : r) = s ++ inLine 0 r"
    , "    start (PpOpen  : r) = fresh 1 r"
    , "    start (PpClose : r) = fresh 0 r"
    , "    start (PpBreak : r) = fresh 0 r"
    , "    inLine _ []            = \"\""
    , "    inLine n (PpTok s : r) = ' ' : s ++ inLine n r"
    , "    inLine n (PpOpen  : r) = fresh (n + 1) r"
    , "    inLine n (PpClose : r) = fresh (max 0 (n - 1)) r"
    , "    inLine n (PpBreak : r) = fresh n r"
    , "    fresh _ []            = \"\""
    , "    fresh n (PpTok s : r) = '\\n' : (replicate (n * 2) ' ' ++ s) ++ inLine n r"
    , "    fresh n (PpOpen  : r) = fresh (n + 1) r"
    , "    fresh n (PpClose : r) = fresh (max 0 (n - 1)) r"
    , "    fresh n (PpBreak : r) = fresh n r"
    ]

--------------------------------------------------------------------------------
-- Shared helpers
--------------------------------------------------------------------------------

mkLexMap :: NormalGrammar -> LexMap
mkLexMap grammar = Map.fromList [ (getLRuleName r, r) | r <- getLexicalRules grammar ]

grammarHasList :: NormalGrammar -> Bool
grammarHasList grammar = any isListClause (normalRulesNamed (getSyntaxRuleGroups grammar))
  where isListClause (_, STMany{}) = True
        isListClause _             = False

-- The constructor pattern for an alternative: the constructor, the leading
-- RtkPos wildcard (every non-Anti_ constructor has one) and a field variable
-- per SSId clause, in order.
armPattern :: ConstructorName -> [SyntaxSimpleClause] -> Doc
armPattern ctor clauses = hsep (text ctor : map text (posPat ++ vars))
  where nFields = length [ () | SSId{} <- clauses ]
        vars    = [ "x" ++ show i | i <- [1 .. nFields] ]
        posPat  = if isAntiConstructor ctor then [] else ["_"]

-- checkDiscarded has already checked all references before merging rules.
fixedText :: Plan -> ID -> Either Diagnostic String
fixedText plan x = case Map.lookup x (literals plan) of
    Just spelling -> Right spelling
    Nothing -> Left (ppInternal ("unchecked literal '" ++ x ++ "'"))

clauseId :: SyntaxSimpleClause -> ID
clauseId (SSId n)     = n
clauseId (SSLifted n) = n
clauseId (SSIgnore n) = n

numberFields :: [SyntaxSimpleClause] -> [(Int, SyntaxSimpleClause)]
numberFields = go 1
  where go _ []                 = []
        go i (c@SSId{} : cs)     = (i, c) : go (i + 1) cs
        go i (c        : cs)     = (i, c) : go i cs

ppInternal :: String -> Diagnostic
ppInternal msg = Diagnostic Nothing Nothing ("rtk internal error (GenPP): " ++ msg)
