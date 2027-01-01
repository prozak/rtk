-- Compile this harness against each layout's generated modules separately.
-- Check both tree equality and stability of the second print.

import Control.Monad (forM_, unless)
import Data.Char (isSpace)
import System.Environment (getArgs)
import System.Exit (die)

import qualified PLexer       as PL
import qualified PParser      as PP
import qualified PPP          as PPp
import qualified SandboxLexer as SL
import qualified SandboxParser as SP
import qualified SandboxPP    as SPp
import qualified GrammarLexer  as GL
import qualified GrammarParser as GR
import qualified GrammarPP     as GPp
import qualified GroupingLexer as GLex
import qualified GroupingParser as GPar
import qualified GroupingPP as GPrint
import qualified BlockLexer  as BL
import qualified BlockParser as BP
import qualified BlockPP     as BPp
import qualified CLexer      as CL
import qualified CParser     as CP
import qualified CPP         as CPp

-- Use the actual parser in both directions. RtkPos equality ignores positions.
-- A second print must also be stable, including whitespace.
roundTrip :: Eq a => String -> (String -> Either String a) -> (a -> String)
          -> String -> IO String
roundTrip label parse pp src = do
    let check phase input = case parse input of
            Left err -> die (label ++ " " ++ phase ++ ": " ++ err ++ "\n" ++ take 400 input)
            Right tree -> pure tree
    ast <- check "input" src
    let printed = pp ast
    ast' <- check "reparse" printed
    unless (ast == ast') $ die (label ++ " changed the AST on reparse\n" ++ take 400 printed)
    unless (printed == pp ast') $ die (label ++ " changed on the second print")
    pure printed

-- Compare spacing-independent output only for these examples, where no
-- payload contains whitespace. This also catches unnecessary parentheses.
expectPrint :: Eq a => (String -> Either String a) -> (a -> String)
            -> String -> String -> IO ()
expectPrint parse pp src expected = do
    printed <- roundTrip src parse pp src
    unless (words printed == words expected) $
        die $ "Expected " ++ show expected ++ ", printed " ++ show printed

parseP :: String -> Either String PP.P
parseP src = PL.scanTokens src >>= PP.parseP

parseSandbox :: String -> Either String SP.Sandbox
parseSandbox src = SL.scanTokens src >>= SP.parseSandbox

parseGrammar :: String -> Either String GR.Grammar
parseGrammar src = GL.scanTokens src >>= GR.parseGrammar

parseBlock :: String -> Either String BP.Program
parseBlock src = BL.scanTokens src >>= BP.parseBlock

parseC :: String -> Either String CP.Program
parseC src = CL.scanTokens src >>= CP.parseC

pInputs :: [String]
pInputs =
    [ "(lambda (x) x)"
    , "(lambda (x) 0)"
    , "(lambda (x) (not x))"
    , "(lambda (x) (plus x 1))"
    , "(lambda (x) (if0 x 0 1))"
    , "(lambda (x) (and (shr16 x) (or x 1)))"
    , "(lambda (x) (fold x 0 (lambda (y z) (or y z))))"
    ]

-- Sandbox's only payload is the 'doccomment' token, stored verbatim and
-- emitted verbatim by the printer. The sandbox grammar lexes a content-bearing
-- comment as a doccomment only when it spans lines (a single-line "/** x */"
-- is shadowed by the ignored blockComment rule - a property of that grammar,
-- not of the printer), so the round-trip corpus uses multi-line comments.
sandboxInputs :: [String]
sandboxInputs =
    [ "/***/"
    , "/**\n*/"
    , "/**\n * a multi-line doc comment\n */"
    , "/**\n * doc with * stars and / slashes\n */"
    ]

grammarInputs :: [String]
grammarInputs =
    [ "grammar 'P';\nP = '(' 'lambda' '(' Id ')' E ')' ;\nId = id ;\nid = [a-z]+ ;\n"
    , "grammar 'G';\nA = Foo: Name '=' Clause ';' | ,B ;\nB = bar ;\nName = id ;\nInt: num = [0-9]+ ;\n"
    , "grammar 'G';\nA = B* ~ ',' ;\nB = C+ ;\nC = name? ;\nname = [a-z]+ ;\n"
    , "grammar 'G';\nimports \"\"\"\nimport Data.List\n\"\"\"\nA = a ;\na = [a]+ ;\n"
    ]

-- Bracket-structured programs with nested blocks.
blockInputs :: [String]
blockInputs =
    [ "fn main ( ) { }"
    , "fn main ( a , b ) { x = 1 ; return x ; }"
    , "fn f ( ) { x = 1 ; { y = 2 ; return y ; } return x ; }"
    ]

cInputs :: [String]
cInputs =
    [ "int main ( ) { return 2 ; }"
    , "int main ( ) { return 2 ; return 3 ; return 42 ; }"
    ]

-- A wrong module search path could silently test the same layout twice.
checkLayout :: String -> IO ()
checkLayout mode = do
    let src = "fn main ( x ) { return x ; }"
    expected <- case mode of
        "flat" -> pure src
        "block" -> pure "fn main ( x ) {\n  return x ;\n}"
        _ -> die ("Unknown layout " ++ mode)
    printed <- roundTrip src parseBlock BPp.ppProgram src
    unless (printed == expected) $ die ("Wrong " ++ mode ++ " layout: " ++ show printed)
    checkCLayout mode

-- Start with one line so the printer has to supply the structure. Compare
-- indentation and the contents of each significant line. Token spacing is
-- free to vary, and roundTrip checks the parse and second print separately.
checkCLayout :: String -> IO ()
checkCLayout mode = forM_ examples $ \block -> do
    let src = unwords (map (dropWhile isSpace) block)
        expected = if mode == "block" then block else [src]
    printed <- roundTrip src parseC CPp.ppProgram src
    unless (shape (lines printed) == shape expected) $
        die ("Wrong C " ++ mode ++ " layout\nExpected:\n" ++ unlines expected ++ "Printed:\n" ++ printed)
  where
    shape ls = [(length (takeWhile isSpace l), filter (not . isSpace) l)
               | l <- ls, not (all isSpace l)]
    examples =
        [ [ "int main() {"
          , "  int x = 1;"
          , "  {"
          , "    int y = 2;"
          , "    x = x + y;"
          , "  }"
          , "  return x;"
          , "}"
          ]
        , [ "int main() {"
          , "  int x = 0;"
          , "  if (x) {"
          , "    x = 1;"
          , "  } else {"
          , "    x = 2;"
          , "  }"
          , "  return x;"
          , "}"
          ]
        ]

-- The right operand of a left-associative operator can require grouping
-- even when both children have the same constructor.
groupingTests :: IO ()
groupingTests = do
    let grammarRule s = "grammar 'G' ; A = " ++ s ++ " ;"
        clause src expected = expectPrint parseGrammar GPp.ppGrammar
            (grammarRule src) (grammarRule expected)
        function s = "int main ( ) { return " ++ s ++ " ; }"
        expr src expected = expectPrint parseC CPp.ppProgram (function src) (function expected)
    clause "(A B) C" "A B C"
    clause "A (B C)" "A ( B C )"
    clause "A | (B | C)" "A | ( B | C )"
    clause "((A | B))*" "( A | B ) *"
    clause "(A B)+ ~ (C | D)" "( A B ) + ~ ( C | D )"
    clause "(A | B)?" "( A | B ) ?"
    clause "!(A B)" "! ( A B )"
    clause "A (K: B)" "A ( K : B )"
    expr "(a-b)-c" "a - b - c"
    expr "a-(b-c)" "a - ( b - c )"
    expr "(a+b)*c" "( a + b ) * c"
    expr "a+(b*c)" "a + b * c"
    expr "-(a+b)" "- ( a + b )"
    expr "a=(b=c)" "a = b = c"
    expr "x ? (a=b) : (c=d)" "x ? a = b : ( c = d )"
    expr "(a?b:c)?d:e" "( a ? b : c ) ? d : e"
    let grouping src = GLex.scanTokens src >>= GPar.parseGrouping
    expectPrint grouping GPrint.ppRoot "(((a+b),c;(a+b);(a+b)))"
        "( ( ( a + b ) , c ; ( a + b ) ; ( a + b ) ) )"
    expectPrint grouping GPrint.ppRoot "((a;;(b)))" "( ( a ; ; ( b ) ) )"

-- One example of each source-level Clause constructor in each Clause field.
-- Start with an explicit group so every combination is valid grammar syntax,
-- independently of whether it is meaningful to the normalizer.
clausePositions :: IO ()
clausePositions = do
    let children = ["a", "'a'", ".", "[a-z]", "a *", "a * ~ b", "a +", "a + ~ b",
                    "a ?", ",a", "!a", "a b", "K: a", "a | b"]
        positions = [("", " | b"), ("a | ", ""), ("K: ", ""), ("", " b"), ("a ", ""),
                     (",", ""), ("!", ""), ("", "*"), ("", "* ~ b"), ("a * ~ ", ""),
                     ("", "+"), ("", "+ ~ b"), ("a + ~ ", ""), ("", "?")]
    forM_ positions $ \(before, after) -> forM_ children $ \child -> do
        let src = "grammar 'G'; A = " ++ before ++ "(" ++ child ++ ")" ++ after ++ " ;"
        roundTrip src parseGrammar GPp.ppGrammar src
    putStrLn $ "Clause grouping cases: " ++ show (length children * length positions)

-- Use raw token spellings here. Frontend.cleanGrammarTokens strips the
-- delimiters of strings, character classes and imports before normalization.
-- Make will run RTK on the printed self-description and compare its output.
grammarCorpus :: String -> FilePath -> [FilePath] -> IO ()
grammarCorpus mode printedPath paths = do
    let spec = "test-grammars/grammar.pg"
        check path = readFile path >>= roundTrip (mode ++ " " ++ path) parseGrammar GPp.ppGrammar
    check spec >>= writeFile printedPath
    forM_ (filter (/= spec) paths) check
    putStrLn $ "Grammar files round-tripped: " ++ show (length paths)

main :: IO ()
main = do
    let cases inputs parse pp = forM_ inputs $ \src -> roundTrip src parse pp src
    cases pInputs parseP PPp.ppP
    cases sandboxInputs parseSandbox SPp.ppSandbox
    cases grammarInputs parseGrammar GPp.ppGrammar
    cases blockInputs parseBlock BPp.ppProgram
    cases cInputs parseC CPp.ppProgram
    groupingTests
    clausePositions
    args <- getArgs
    case args of
        mode : out : paths@(_ : _) -> checkLayout mode >> grammarCorpus mode out paths
        _ -> die "expected a layout, a path for the printed grammar and input .pg files"
    putStrLn "PP round-trip tests: PASS"
