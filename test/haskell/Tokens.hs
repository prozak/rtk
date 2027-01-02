{-# LANGUAGE QuasiQuotes #-}
module Tokens (checkTokens) where

import Control.Monad (forM_, unless)
import HaskellLexer (AlexPosn(..), PosToken(..), Token(..), scanTokens)
import HaskellQQ (topDecl)
import System.Exit (die)

-- Check constructors as well as spelling. In particular, a hex digit is
-- also a perfectly good one-letter identifier outside an integer literal.
checkTokens :: IO ()
checkTokens = do
    forM_ ["RuleList", "Rule_12", "Foo", "A", "FACE"] $ \s ->
        expect s [Tk__conid s]
    forM_ ["abc", "_currentRule", "fooBar", "deadBEEF"] $ \s ->
        expect s [Tk__varid s]
    forM_ ["42", "07", "0o17", "0O7", "0xFF", "0Xabc"] $ \s ->
        expect s [Tk__integer s]
    expect "42abc" [Tk__integer "42", Tk__varid "abc"]
    forM_ ["x", " \t\r\nx \f\v", "{-a-}x{-b-}", "{-a{-b-}c-}x", "x--no newline"] $ \s ->
        expect s [Tk__varid "x"]
    expect "a-- first\r\nb{- {- x -} -}c" (map Tk__varid ["a", "b", "c"])
    case scanTokens "{- one\n  {- two -}\n-}\tx" of
        Right [PosToken (AlexPn _ 3 9) (Tk__varid "x"), PosToken _ EndOfFile] -> pure ()
        result -> die ("lost position after comment: " ++ show result)
    case scanTokens "x\n  {- {- unfinished -}" of
        Left "2:3:lexical error: unterminated nested comment" -> pure ()
        result -> die ("expected outer comment position: " ++ show result)
    unless ([topDecl| type RuleList = [Rule] |] ==
            [topDecl| type {- note -} RuleList -- elements
                       = [ Rule ] |]) $
        die "comments or spacing changed a quoted declaration"
    putStrLn "Haskell token checks passed"

expect :: String -> [Token] -> IO ()
expect src expected = do
    tokens <- either die pure (scanTokens src)
    let got = map ptToken tokens
        wanted = expected ++ [EndOfFile]
    unless (show got == show wanted) $
        die (show src ++ " expected " ++ show wanted ++ ", got " ++ show got)
