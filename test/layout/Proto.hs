{-# LANGUAGE QuasiQuotes #-}

-- Use the tutorial grammar unchanged. Only the alternatives after "of"
-- use layout. The enclosing declaration still has its own semicolon.
import Control.Monad (unless)
import System.Exit (die)
import ProtoLexer (scanTokens)
import ProtoParser (Expr, parseProto)
import ProtoQQ (expr, proto)

-- Expanding $e to $Expr:e must not change the column of A relative to B.
withScrutinee :: Expr -> Expr
withScrutinee e = [expr|case $e of A -> 1
           B -> 2|]

main :: IO ()
main = do
    let parse s = scanTokens s >>= parseProto
        src = "case x of\n  A -> f\n    x\n  B -> 2\n;"
        explicit = "case x of { A -> f x ; B -> 2 };"
        quoted = [proto|case x of
  A -> f x
  B -> 2
;|]
    expected <- either die pure (parse explicit)
    unless (parse src == Right expected && quoted == expected) $
        die "Proto case layout changed the tree"
    unless (withScrutinee [expr|x|] == [expr|case x of { A -> 1; B -> 2 }|]) $
        die "shortcut expansion shifted layout columns"
    putStrLn "Proto case layout passed"
