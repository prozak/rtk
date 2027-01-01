{-# LANGUAGE QuasiQuotes #-}

import System.Exit (die)
import TreesLexer (scanTokens)
import TreesParser (Tree(..), parseTrees)
import TreesQQ (tree)

matches :: Tree -> Bool
matches [tree|a|] = True
matches _ = False

main :: IO ()
main = case scanTokens "a" >>= parseTrees of
    Right parsed@(Leaf _ "ax") | parsed == [tree|a|] && matches parsed ->
        putStrLn "Custom token filter passed"
    result -> die ("expected one application of the filter: " ++ show result)
