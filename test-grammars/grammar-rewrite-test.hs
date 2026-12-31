{-# LANGUAGE QuasiQuotes #-}

-- make test-grammar-rewrite runs this program against three generated
-- front ends. The one with the old lexer rules performs the repair.
import Control.Monad (forM_, unless)
import Data.Generics (everything, everywhere, mkQ, mkT)
import Data.List (isInfixOf)
import System.Environment (getArgs)
import System.Exit (die)

import GrammarLexer (scanTokens)
import GrammarParser (Grammar, Rule, parseGrammar)
import GrammarPP (ppGrammar, ppRule)
import GrammarQQ (rule)

-- Keep the comment body bound by $clBody and drop the required final LF.
-- Also let the whitespace rule consume CR outside comments.
repair :: Rule -> Rule
repair [rule| Ignore: comment = $clBody [\n] ; |] =
       [rule| Ignore: comment = $clBody ; |]
repair [rule| Ignore: ws = [ \t\n]+ ; |] =
       [rule| Ignore: ws = [ \t\n\r]+ ; |]
repair r = r

-- Recreate the two historical rules in a copy of today's grammar. This
-- keeps the example runnable without a second grammar.pg or Git history.
historical :: Rule -> Rule
historical [rule| Ignore: comment = $Clause:_old ; |] =
           [rule| Ignore: comment = '#' .* [\n] ; |]
historical [rule| Ignore: ws = $Clause:_old ; |] =
           [rule| Ignore: ws = [ \t\n]+ ; |]
historical r = r

rewrite :: (Rule -> Rule) -> Grammar -> Grammar
rewrite f = everywhere (mkT f)

-- Use the same matcher for the preview and the actual rewrite.
showRepairs :: Grammar -> IO ()
showRepairs ast = do
    let changes r = [(r, new) | let new = repair r, r /= new]
        edits = everything (++) ([] `mkQ` changes) ast
    unless (length edits == 2) $ die ("Expected two rule changes, got " ++ show (length edits))
    forM_ edits $ \(old, new) -> do
        putStrLn ("- " ++ ppRule old)
        putStrLn ("+ " ++ ppRule new)

-- Print the raw AST, which still contains quotes and character class brackets.
parse :: String -> Either String Grammar
parse src = scanTokens src >>= parseGrammar

readGrammar :: FilePath -> IO Grammar
readGrammar path = do
    src <- readFile path
    either (\err -> die (path ++ ": " ++ err)) pure (parse src)

emit :: FilePath -> Grammar -> IO ()
emit path ast = do
    let printed = ppGrammar ast
    reparsed <- either die pure (parse printed)
    unless (reparsed == ast) $ die ("Changed tree after printing " ++ path)
    writeFile path printed

-- Both stages must parse the control. Only the repaired front end should
-- accept the two variants, and each must produce the same tree.
checkBehavior :: Bool -> IO ()
checkBehavior repaired = do
    let header = "grammar 'Demo';"
        body = "S = 'x';"
        control = header ++ "\n" ++ body
    expected <- either die pure (parse (control ++ " # end\n"))
    forM_ [ ("final comment without LF", control ++ " # end")
          , ("CRLF", header ++ "\r\n" ++ body)
          ] $ \(label, src) -> case parse src of
        Left err | not repaired && "lexical error" `isInfixOf` err ->
            putStrLn ("Original lexer rejected " ++ label)
        Left err -> die (label ++ ": " ++ err)
        Right ast | repaired && ast == expected ->
            putStrLn ("Repaired front end accepted " ++ label)
        Right _ -> die ("Unexpected parse for " ++ label)

main :: IO ()
main = do
    args <- getArgs
    case args of
        ["seed", current, before] ->
            readGrammar current >>= emit before . rewrite historical
        ["repair", before, after] -> do
            checkBehavior False
            original <- readGrammar before
            showRepairs original
            let fixed = rewrite repair original
            unless (rewrite repair fixed == fixed) $ die "A second repair changed the grammar"
            emit after fixed
        ["verify", after, current] -> do
            checkBehavior True
            actual <- readGrammar after
            expected <- readGrammar current
            unless (actual == expected) $ die "Repaired grammar differs from grammar.pg"
        _ -> die "Usage: grammar-rewrite-test (seed|repair|verify) INPUT OUTPUT_OR_REFERENCE"
