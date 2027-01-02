{-# LANGUAGE QuasiQuotes #-}
module Main where

import Control.Monad (forM, forM_, unless)
import Data.List (isInfixOf, isPrefixOf, nub, (\\))
import qualified Data.Map as Map
import Frontend (parseWithGenerated)
import HaskellLexer (scanTokens)
import HaskellParser (TopDecl, TyCon(TypeName), parseHaskell)
import HaskellQQ (getTopDecl, topDecl)
import HaskellSource (listAlias, renderInline, typeName)
import Normalize (normalizeTopLevelClauses)
import StringLiterals (normalizeStringLiterals)
import Syntax (getGrammarInfo, getRuleToStartInfo)
import System.Environment (getArgs)
import System.Exit (die)
import System.FilePath (takeBaseName, (</>))
import Tokens (checkTokens)

-- Enter the same fragment as the quoter. The marker number can change
-- whenever a rule is added, so read it from the normalized grammar.
declarationParser :: IO (String -> Either String TopDecl)
declarationParser = do
    src <- readFile "test-grammars/haskell.pg"
    grammar <- either (die . show) pure $
        parseWithGenerated src >>= normalizeTopLevelClauses . normalizeStringLiterals
    let starts = getRuleToStartInfo (getGrammarInfo grammar)
    marker <- maybe (die "missing TopDecl entry") pure (Map.lookup "TopDecl" starts)
    pure $ \s -> getTopDecl <$> (scanTokens (marker ++ " " ++ s ++ " " ++ marker) >>= parseHaskell)

checkAlias :: (String -> Either String TopDecl) -> String -> String -> IO String
checkAlias parseDecl lhs item = do
    let name s = maybe (die ("invalid type name " ++ show s)) pure (typeName s)
    l <- name lhs
    r <- name item
    let tree = listAlias l r
        printed = renderInline tree
        expected = "type " ++ lhs ++ " = [" ++ item ++ "]"
    unless (printed == expected) $ die (show printed ++ " should be " ++ show expected)
    parsed <- either die pure (parseDecl printed)
    unless (tree == parsed) $ die ("round trip changed " ++ printed)
    case parsed of
        [topDecl| type $TyCon:a = [$TyCon:b] |] | (a, b) == (l, r) -> pure printed
        _ -> die ("failed to recover both names in " ++ printed)

-- Compile each grammar's emitted aliases together. Separate modules avoid
-- collisions between proxy names, and only non-alias types need stand-ins.
checkSnapshot :: (String -> Either String TopDecl) -> FilePath -> FilePath -> IO Int
checkSnapshot parseDecl out path = do
    src <- readFile path
    let aliases = [s | s <- lines src, "type " `isPrefixOf` s, "= [" `isInfixOf` s]
    pairs <- forM aliases $ \line -> case parseDecl line of
        Right [topDecl| type $TyCon:a = [$TyCon:b] |]
            | TypeName _ lhs <- a, TypeName _ item <- b -> pure (lhs, item)
        _ -> die (path ++ " expected a list alias in " ++ line)
    printed <- mapM (uncurry (checkAlias parseDecl)) pairs
    unless (printed == aliases) $ die ("changed alias spelling in " ++ path)
    let name = takeBaseName path ++ "Aliases"
        stubs = ["data " ++ t ++ " = Stub" ++ t | t <- nub (map snd pairs) \\ map fst pairs]
    writeFile (out </> name ++ ".hs") $ unlines (["module " ++ name ++ " where"] ++ stubs ++ printed)
    pure (length pairs)

main :: IO ()
main = do
    checkTokens
    parseDecl <- declarationParser
    _ <- checkAlias parseDecl "Independent" "Rule_12"
    forM_ ["", "lower", "A.B", "A B", "Rule ", "A{-x-}", "[B]"] $ \s ->
        unless (typeName s == Nothing) $ die ("accepted invalid type name " ++ show s)
    case parseDecl "type Broken = [Rule" of
        Left _ -> pure ()
        Right _ -> die "accepted an unclosed list type"
    (out:paths) <- getArgs
    total <- sum <$> mapM (checkSnapshot parseDecl out) paths
    unless (total > 0) $ die "no list aliases found"
    putStrLn ("Round-tripped " ++ show total ++ " Haskell list aliases")
