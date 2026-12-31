module Grammar where

import Syntax

import qualified Data.Map as Map
import qualified Data.Set as Set
import qualified GrammarParser as GP

-- | The verbatim source text of a fixed-literal lexical rule - a keyword or
-- punctuation token. String literals normalize to such rules, whose clause is
-- a bare 'GP.Lit', and that literal's content is the token's only spelling.
-- This is the one place terminal text is reconstructed from a lexical clause;
-- both the generated parser's error messages ('GenY.genShowToken') and the
-- generated pretty-printer ('GenPP') reuse it. For other clauses we return
-- 'Nothing'. A parser diagnostic can use the token name, but a printer
-- needs a known spelling for text discarded by the parser.
literalTokenText :: LClause -> Maybe String
literalTokenText (GP.Lit _ (GP.Str _ s)) = Just s
literalTokenText _                       = Nothing

normalRules :: [SyntaxRuleGroup] -> [SyntaxRule]
normalRules groups = concat $ map getSRules groups

clauseId :: SyntaxSimpleClause -> ID
clauseId (SSId n)     = n
clauseId (SSLifted n) = n
clauseId (SSIgnore n) = n

-- Include symbols consumed without storing a value, such as list separators.
clauseRefs :: SyntaxTopClause -> [ID]
clauseRefs (STAltOfSeq alts) = [clauseId c | STSeq _ cs <- alts, c <- cs]
clauseRefs (STMany _ c ms) = clauseId c : maybe [] (pure . clauseId) ms
clauseRefs (STOpt c) = [clauseId c]

-- Normalization extracts nested clauses into private rules. Follow only
-- those references back to the source rule when reporting an error.
sourceRuleName :: Set.Set ID -> [SyntaxRule] -> ID -> ID
sourceRuleName proxies rules = owner parents
  where
    parents = Map.fromList [(n, r) | SyntaxRule r c <- rules, n <- clauseRefs c, Set.member n proxies]
    owner links r = case Map.lookup r links of
        Nothing -> r
        Just parent -> owner (Map.delete r links) parent

tokenName :: String -> String
tokenName name = "Tk__" ++ name

isClauseSeqLifted :: [SyntaxSimpleClause] -> Bool
isClauseSeqLifted sseq = case filter isNotIgnored sseq of
                           [SSLifted{}] -> True
                           _ -> if any isLifted sseq
                                  then error $ "Lifted rule cannot be in the sequence" ++ show  sseq
                                  else False
    where isLifted SSLifted{} = True
          isLifted _          = False
isNotIgnored :: SyntaxSimpleClause -> Bool
isNotIgnored SSId{} = True
isNotIgnored SSLifted{} = True
isNotIgnored _ = False

isSymmacro :: LexicalRule -> Bool
isSymmacro (MacroRule _ _) = True
isSymmacro _               = False

removeSymmacros :: [LexicalRule] -> [LexicalRule]
removeSymmacros lst =  filter (not . isSymmacro) lst
