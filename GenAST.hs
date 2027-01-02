module GenAST
    ( genAST
    , isAntiConstructor
    -- Shared with GenPP: the group->combined-clause view, the rule->type map
    -- and its lookup, and the "this alternative produces a constructor" test.
    -- GenPP walks the same constructor set as genAST, so it reuses the same
    -- primitives rather than re-deriving them.
    , normalRulesNamed
    , RulesMap
    , rulesMap
    , findRuleDataTypeName
    , needGenereateAlt
    )
    where

import Syntax
import Diagnostics (Diagnostic(..))
import Text.PrettyPrint
import Grammar
import qualified HaskellSource as HS
import qualified Data.Map as Map
import qualified Data.List as List
import Data.Maybe (mapMaybe)

-- Anti_* constructors are compile-time artifacts: they exist only so a
-- $Type:var quasi-quote splice has a constructor to reduce to, and they are
-- replaced by the spliced variable during Template Haskell expansion. They
-- never describe a source construct, so they are exempt from position
-- capture (no leading RtkPos field). The Anti_ naming convention is owned by
-- Normalize.addAntiRuleCached, which builds every such constructor name.
isAntiConstructor :: ConstructorName -> Bool
isAntiConstructor = List.isPrefixOf "Anti_"

normalRulesNamed :: [SyntaxRuleGroup] -> [(ID, SyntaxTopClause)]
normalRulesNamed groups = map (\g -> (getSDataTypeName g, combineClauses $ map getSClause $ getSRules g))
                          groups

combineClauses :: [SyntaxTopClause] -> SyntaxTopClause
combineClauses [a] = a
combineClauses alts = STAltOfSeq $ deduplicateByConstructor $ concat $ map extractSeqs alts
  where extractSeqs (STAltOfSeq seqs) = seqs
        -- A multi-rule group is all-alternatives by construction
        -- (postNormalizeGroup extracts everything else, and addStartGroup
        -- never injects the wrapper rule into an alias group). Silently
        -- dropping a repetition/option clause here is what used to emit a
        -- data declaration whose parser actions still built lists - code
        -- GHC rejects (issue #34) - so fail loudly if the invariant breaks.
        extractSeqs c = error $ "rtk internal error: rule group mixes a"
                                ++ " repetition/option clause with alternatives: " ++ show c
        -- Deduplicate alternatives with the same constructor name (e.g., Anti_Expression)
        -- This is necessary for shared types where the same anti-alternative is added to multiple rules
        deduplicateByConstructor seqs = List.nubBy sameConstructor seqs
        sameConstructor (STSeq c1 _) (STSeq c2 _) = c1 == c2

type RulesMap = Map.Map ID ID

rulesMap :: NormalGrammar -> RulesMap
rulesMap NormalGrammar{ getSyntaxRuleGroups = groups, getLexicalRules = lrules } = 
    Map.fromList $ concat 
            (mapMaybe lexRuleEntry lrules :
             map (\ g -> map (\r -> (getSRuleName r, getSDataTypeName g)) $ getSRules g) groups)

-- Macro rules are inlined into the lexer spec and carry no data type, so
-- they contribute nothing to the rules map.
lexRuleEntry :: LexicalRule -> Maybe (ID, ID)
lexRuleEntry LexicalRule{ getLRuleName = name, getLRuleDataType = dt } = Just (name, dt)
lexRuleEntry MacroRule{} = Nothing

genAST :: NormalGrammar -> Either Diagnostic String
genAST grammar = do
    docs <- mapM (genRule rules_map) (normalRulesNamed $ getSyntaxRuleGroups grammar)
    return $ render $ vcat docs
  where rules_map = rulesMap grammar

genRule :: RulesMap -> (ID, SyntaxTopClause) -> Either Diagnostic Doc
genRule rmap (name, clause) = case clause of
    STMany _ (SSId rule) _ -> genListType rmap name rule
    STMany{} -> Left $ Diagnostic Nothing (Just ("in type '" ++ name ++ "'"))
        "rtk internal error (GenAST): expected a list element rule after normalization"
    STOpt cl -> do
        item <- genSimpleItem rmap name cl
        return $ text "type" <+> text name <+> text "=" <+> parens (text "Maybe" <+> item)
    STAltOfSeq sequences -> genData rmap name sequences

-- Resolve the element rule (often a splice proxy) before building the
-- declaration. Its Haskell type can differ from the name of the rule.
genListType :: RulesMap -> ID -> ID -> Either Diagnostic Doc
genListType rmap name rule = do
    element <- findRuleDataTypeName rmap name rule
    lhs <- checkedName name
    item <- checkedName element
    return $ text $ HS.renderInline (HS.listAlias lhs item)
  where
    checkedName s = case HS.typeName s of
        Just ty -> Right ty
        Nothing -> Left $ Diagnostic Nothing (Just ("in type '" ++ name ++ "'"))
            ("invalid Haskell type constructor '" ++ s ++ "' in list declaration")

needGenereateAlt :: STSeq -> Bool
needGenereateAlt (STSeq _ seqs) = not $ isClauseSeqLifted seqs

genData :: RulesMap -> String -> [STSeq] -> Either Diagnostic Doc
genData rmap name sequences = do
    ctors <- mapM (genConstructor rmap name) sequences'
    return $ text "data" <+> text name <+> text "=" <+> (joinAlts ctors
                                                         $$ text "deriving (Ord, Eq, Show, Gen.Data, Gen.Typeable)")
             $$ genPosInstance name sequences'
    where sequences' = filter needGenereateAlt sequences

-- Every non-anti constructor stores its source position in its first field,
-- so projecting a node's position is one pattern match per constructor.
-- List and Maybe rules are type synonyms and are covered by the generic
-- [a]/Maybe instances emitted with the RtkPos definitions in GenY.
genPosInstance :: String -> [STSeq] -> Doc
genPosInstance name sequences =
    text "instance RtkPosOf" <+> text name <+> text "where"
    $$ nest 4 (vcat (map arm sequences))
    where arm (STSeq constructor clauses) =
            let wildcards = hsep (replicate (fieldCount clauses) (text "_")) in
              if isAntiConstructor constructor
                then text "rtkPosOf" <+> parens (text constructor <+> wildcards) <+> text "= rtkNoPos"
                else text "rtkPosOf" <+> parens (text constructor <+> text "p" <+> wildcards) <+> text "= p"
          fieldCount = length . filter isField
          isField SSId{} = True
          isField _      = False

genConstructor :: RulesMap -> String -> STSeq -> Either Diagnostic Doc
genConstructor rmap refType (STSeq constructor clauses) = do
    items <- mapM (genSimpleItem rmap refType) clauses
    let fields | isAntiConstructor constructor = items
               | otherwise                     = text "RtkPos" : items
    return $ text constructor <+> hsep fields

genSimpleItem :: RulesMap -> String -> SyntaxSimpleClause -> Either Diagnostic Doc
genSimpleItem rmap refType (SSId idName) = text <$> findRuleDataTypeName rmap refType idName
genSimpleItem _    _       (SSIgnore _) = Right empty
-- All-lifted alternatives are filtered out before constructor generation
-- (needGenereateAlt) and Normalize rejects every other lifted position, so a
-- lifted clause reaching this point is a pipeline bug, not a missing feature.
genSimpleItem _    _       (SSLifted _) = error "Internal error (GenAST): lifted clause survived normalization"

-- A reference to an unknown rule is a user error; name both the unknown
-- rule and the type that references it. A bare type name resolves only via
-- a rule of the same name - hand-written, or the cover rtk synthesizes for
-- a type declared by syntax rule annotations (Normalize.synthesizeTypeCovers,
-- issue #14). What remains here is a name that is no rule and no such type:
-- a typo, or a lexical rule's value type ("T : tok = ..." declares the
-- token payload's Haskell type, not a referable syntax type), which the
-- rules map knows as a type and deserves the more specific message.
findRuleDataTypeName :: RulesMap -> String -> ID -> Either Diagnostic ID
findRuleDataTypeName rmap refType idName = case Map.lookup idName rmap of
    Just r -> Right r
    _      -> Left $ Diagnostic Nothing (Just ("in type '" ++ refType ++ "'")) message
  where
    message
      | idName `elem` Map.elems rmap =
          "reference to '" ++ idName ++ "', which is a type but not a rule:"
          ++ " a type can be referenced by its bare name only when a rule of"
          ++ " that name exists or some syntax rule declares the type ('"
          ++ idName ++ " : SomeRule = ...', for which rtk synthesizes the"
          ++ " cover rule '" ++ idName ++ "' automatically); a lexical rule's"
          ++ " value type declares no such rule - reference the lexical rule"
          ++ " itself instead"
      | otherwise =
          "reference to unknown rule '" ++ idName ++ "' (no rule of that name"
          ++ " exists, and no syntax rule declares it as its type via '"
          ++ idName ++ " : SomeRule = ...')"

joinAlts :: [Doc] -> Doc
joinAlts alts = vcat $ punctuate (text " |") alts
