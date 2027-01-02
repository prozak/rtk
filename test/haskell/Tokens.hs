module Main where

import Control.Monad (forM_, unless)
import HaskellLexer (PosToken(..), Token(..), scanTokens)
import System.Exit (die)

-- Check constructors as well as spelling. In particular, a hex digit is
-- also a perfectly good one-letter identifier outside an integer literal.
main :: IO ()
main = do
    forM_ ["RuleList", "Rule_12", "Foo", "A", "FACE"] $ \s ->
        expect s [Tk__conid s]
    forM_ ["abc", "_currentRule", "fooBar", "deadBEEF"] $ \s ->
        expect s [Tk__varid s]
    forM_ ["42", "07", "0o17", "0O7", "0xFF", "0Xabc"] $ \s ->
        expect s [Tk__integer s]
    expect "42abc" [Tk__integer "42", Tk__varid "abc"]
    putStrLn "Haskell token checks passed"

expect :: String -> [Token] -> IO ()
expect src expected = do
    tokens <- either die pure (scanTokens src)
    let got = map ptToken tokens
        wanted = expected ++ [EndOfFile]
    unless (show got == show wanted) $
        die (show src ++ " expected " ++ show wanted ++ ", got " ++ show got)
