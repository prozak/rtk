{-# LANGUAGE QuasiQuotes #-}

import Control.Monad (unless)
import System.Environment (getArgs)
import System.Exit (die)

import GrammarLexer (scanTokens)
import GrammarParser
import GrammarQQ (clause, grammar, rule)

getGrammarFileName :: IO FilePath
getGrammarFileName = do
    args <- getArgs
    case args of
        file:_ -> pure file
        _ -> die "Usage: grammar-main <pg-file>"

-- The generated lexer and parser encode error positions as "LINE:COL:message"
-- (machine-splittable); render them back human-readably for the console
renderError :: String -> String
renderError err =
    case span (/= ':') err of
        (l, ':' : rest1) | [(line, "")] <- (reads l :: [(Int, String)]) ->
            case span (/= ':') rest1 of
                (c, ':' : msg) | [(col, "")] <- (reads c :: [(Int, String)]) ->
                    "line " ++ show line ++ ", column " ++ show col ++ ": " ++ msg
                _ -> err
        _ -> err

expect :: (Eq a, Show a) => String -> a -> a -> IO ()
expect label expected actual =
    unless (expected == actual) $
        die (label ++ " expected " ++ show expected ++ ", got " ++ show actual)

-- The grammar quote binds the whole rule list. RTK's own grammar also
-- has an imports block, which uses a different constructor.
grammarParts :: Grammar -> IO (String, RuleList)
grammarParts grm = case grm of
    [grammar| grammar $StrLit:str ; $ruleList |] -> parts str ruleList
    GrammarImports _ nm _ rules -> parts nm rules
    _ -> die "Expected a grammar with or without imports"
  where
    parts (Str _ nm) rules = pure (nm, rules)
    parts _ _ = die "Expected a literal grammar name"

checkGrammar :: String -> RuleList -> Grammar -> IO ()
checkGrammar expectedName expectedRules grm = do
    (nm, rules) <- grammarParts grm
    expect "grammar name" expectedName nm
    expect (nm ++ " rule count") (length expectedRules) (length rules)
    expect (nm ++ " rules") expectedRules rules

checkAlternatives :: Rule -> IO ()
checkAlternatives [rule| Rule = $cl1 | $clause2 | $clause3 | $clause4 ; |] = do
    expect "first alternative"  [clause| id '=' Clause ';' |] cl1
    expect "second alternative" [clause| id ':' id '=' Clause ';' |] clause2
    expect "third alternative"  [clause| id '.' id ':' id '=' Clause ';' |] clause3
    expect "fourth alternative" [clause| '.' id ':' id '=' Clause ';' |] clause4
checkAlternatives _ = die "Expected Rule with four alternatives"

checkLabel :: Rule -> IO ()
checkLabel [rule| R = $clNamed ; |] = case clNamed of
    Labeled _ (Ident _ label) body -> do
        expect "constructor label" "Mk" label
        expect "labeled body" [clause| id '=' Clause ';' |] body
    _ -> die ("Expected a labeled alternative, got " ++ show clNamed)
checkLabel _ = die "Expected a rule named R"

main :: IO ()
main = do
    file <- getGrammarFileName
    content <- readFile file
    grm <- either (die . renderError) pure (scanTokens content >>= parseGrammar)
    (nm, rules) <- grammarParts grm
    putStrLn ("Parsed " ++ nm ++ " with " ++ show (length rules) ++ " rules")

    -- Raw string tokens still carry their quotes at this stage.
    checkGrammar "'test'" [] [grammar| grammar 'test' ; |]
    checkGrammar "'Sample'" [[rule| S = id ; |], [rule| id = [a-z]+ ; |]]
        [grammar| grammar 'Sample'; S = id ; id = [a-z]+ ; |]
    checkGrammar "'WithImports'" [[rule| S = 'x' ; |]]
        [grammar| grammar 'WithImports'; imports """import Data.List""" S = 'x' ; |]

    checkAlternatives [rule| Rule = id '=' Clause ';'
                                  | id ':' id '=' Clause ';'
                                  | id '.' id ':' id '=' Clause ';'
                                  | '.' id ':' id '=' Clause ';' ; |]
    checkLabel [rule| R = Mk: id '=' Clause ';' ; |]
    putStrLn "Grammar quasi-quotation tests passed"
