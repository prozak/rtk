-- | Generate the optional import and token filter in the Happy module.
-- The filter can import the lexer without introducing a module cycle.
module GenFilter (genFilter) where

import Data.Char (isAlphaNum, isSpace, isUpper)
import Data.List (nub)
import Diagnostics (Diagnostic(..))
import Grammar (literalTokenText, tokenName)
import Syntax

genFilter :: TokenFilter -> [LexicalRule] -> Either Diagnostic (String, String)
genFilter NoFilter _ = Right ("", "")
genFilter (FilterModule name) _
    | validModule name = Right
        ("import qualified " ++ name ++ " as RtkFilter\n",
         "rtkFilterTokens = Right . RtkFilter.filterTokens\n")
    | otherwise = invalid ("invalid Haskell module name for --token-filter: " ++ show name)
genFilter (LayoutKeywords wordsToOpen) rules = do
    let keywords = nub wordsToOpen
    if null keywords || any invalidKeyword keywords
        then invalid "--layout expects comma-separated keywords distinct from '{', '}' and ';'"
        else pure ()
    open <- constructor "{"
    close <- constructor "}"
    semi <- constructor ";"
    triggers <- mapM constructor keywords
    let code = unlines $
            [ "rtkFilterTokens = Layout.applyLayout Layout.Config"
            , "  { Layout.position = \\(L.PosToken (L.AlexPn _ l c) _) -> (l, c)"
            , "  , Layout.classify = \\(L.PosToken _ tok) -> case tok of"
            , "      L.EndOfFile -> Layout.End"
            , "      " ++ open ++ " -> Layout.Open"
            , "      " ++ close ++ " -> Layout.Close"
            , "      " ++ semi ++ " -> Layout.Semi"
            ] ++ ["      " ++ k ++ " -> Layout.Introducer" | k <- triggers] ++
            [ "      _ -> Layout.Other"
            , "  , Layout.openBrace = at " ++ open
            , "  , Layout.closeBrace = at " ++ close
            , "  , Layout.semicolon = at " ++ semi
            , "  }"
            , "  where at tok (L.PosToken p _) = L.PosToken p tok"
            ]
    return ("import qualified RTKLayout as Layout\n", code)
  where
    invalidKeyword k = null k || any isSpace k || k `elem` ["{", "}", ";"]
    -- Match the grammar's actual literals, never a guessed token number
    -- or an identifier payload whose text happens to match a keyword.
    constructor s = case [ "L." ++ tokenName n
                         | LexicalRule "Keyword" _ n cl <- rules
                         , literalTokenText cl == Just s ] of
        [k] -> Right k
        [] -> invalid ("--layout requires the literal " ++ show s ++ " in the grammar")
        _ -> invalid ("ambiguous literal " ++ show s ++ " for --layout")

invalid :: String -> Either Diagnostic a
invalid = Left . Diagnostic Nothing Nothing

validModule :: String -> Bool
validModule (c : cs) | isUpper c = case dropWhile isPart cs of
    [] -> True
    '.' : rest -> validModule rest
    _ -> False
  where isPart x = isAlphaNum x || x == '_' || x == '\''
validModule _ = False
