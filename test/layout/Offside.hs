{-# LANGUAGE QuasiQuotes #-}

import Control.Monad (forM_, unless)
import Data.List (isPrefixOf)
import System.Exit (die)
import TreesLexer (AlexPosn(..), PosToken(..), scanTokens)
import TreesParser (Tree, parseTrees, rtkFilterTokens, showRtkToken)
import TreesPP (ppTree)
import TreesQQ (tree)

parse :: String -> Either String Tree
parse src = scanTokens src >>= parseTrees

equivalent :: String -> String -> IO ()
equivalent indented explicit = do
    actual <- either die pure (parse indented)
    expected <- either die pure (parse explicit)
    unless (actual == expected) $ die ("different trees for " ++ show indented)
    let printed = ppTree actual
    unless (words printed == words explicit && '\n' `notElem` printed
            && parse printed == Right actual) $
        die ("expected flat explicit output, got " ++ show printed)

-- The short first line tests that the opening quote marker cannot affect
-- alignment. The last implicit brace must precede the closing marker.
quoted :: Tree -> Tree
quoted t = [tree|do a
   $t # trailing comment|]

second :: Tree -> Maybe Tree
second [tree|do
  a
  $t|] = Just t
second _ = Nothing

main :: IO ()
main = do
    forM_ [ ("do a\n   b", "do { a ; b }")
          , ("do\n  a # first\n\n  # ignored\n  b\n", "do { a ; b }")
          , ("do\n  a {- *) {- ignored -} -}\n  (* -} (* nested *) *)\n  b", "do { a ; b }")
          , ("do\n  a;\n  b", "do { a ; b }")
          , ("do\n  where\n    do\n      a\n  b", "do { where { do { a } } ; b }")
          , ("do\n  a\n  where\n    b", "do { a ; where { b } }")
          , ("where {\na;\ndo\n  b }", "where { a ; do { b } }")
          , ("do\n  where\n  { a; b }\n  c", "do { where { a ; b } ; c }")
          ] $ uncurry equivalent

    let b = [tree|b|]
    unless (parse "do { a; b }" == Right (quoted b) && second (quoted b) == Just b) $
        die "expression/pattern layout or splice mismatch"

    -- A virtual token borrows the following token's position, including EOF.
    ts <- either die pure (scanTokens "do\n  a\n  b" >>= rtkFilterTokens)
    let positions = [(showRtkToken tok, line, col)
                    | PosToken (AlexPn _ line col) tok <- ts]
    case positions of
        [("'do'",1,1), ("'{'",2,3), (_,2,3), ("';'",3,3), (_,3,3),
         ("'}'",3,4), ("end of input",3,4)] -> pure ()
        _ -> die ("wrong virtual token positions: " ++ show positions)
    forM_ [ ("do\n  where\n  a", "3:3:layout error")
          , ("do", "1:3:layout error")
          , ("do { a", "1:7:layout error")
          , ("do { a\n     b }", "2:6:unexpected")
          , ("do\n  a\n  %", "3:3:lexical error")
          , ("do\n  a (* (* *)", "2:5:lexical error: unterminated nested comment")
          ] $ \(src, prefix) -> case parse src of
        Left err | prefix `isPrefixOf` err -> pure ()
        result -> die ("expected " ++ prefix ++ " for " ++ show src ++ ", got " ++ show result)
    putStrLn "Offside and explicit layout passed"
