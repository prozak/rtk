{-# LANGUAGE QuasiQuotes #-}

-- Comprehensive Java Quasi-Quotation Test Suite
-- Tests construction, splicing, and pattern matching with shared types

import qualified JavaQQ as J
import qualified JavaParser as JP
import Control.Exception (evaluate)
import Data.Generics (Data, everything)
import Data.List (isInfixOf)
import Text.Show.Pretty (ppShow)

main :: IO ()
main = do
    putStrLn "=========================================================="
    putStrLn "Java Quasi-Quotation Comprehensive Test Suite"
    putStrLn "=========================================================="
    putStrLn ""

    testConstruction
    putStrLn ""
    testSplicing
    putStrLn ""
    testPatternMatching
    putStrLn ""
    testDollarEscape
    putStrLn ""
    testSubExpressionSplices
    putStrLn ""

    putStrLn "=========================================================="
    putStrLn "All tests completed successfully!"
    putStrLn "=========================================================="

-- ========== PART 1: Construction Tests ==========
-- Quasi-quotes are parsed at compile time. Also evaluate the complete
-- constructed tree so a delayed exception fails the test.
checkConstructed :: Data a => a -> IO ()
checkConstructed ast = evaluate $ everything seq (\node -> node `seq` ()) ast

testConstruction :: IO ()
testConstruction = do
    putStrLn "========== PART 1: Construction Tests =========="
    putStrLn ""

    -- Basic expressions
    putStrLn "--- Expressions ---"
    checkConstructed [J.expression| x + y |]
    putStrLn "✅ [expression| x + y |]"

    checkConstructed [J.expression| a * b + c / d |]
    putStrLn "✅ [expression| a * b + c / d |]"

    checkConstructed [J.expression| (x + y) * z - 5 |]
    putStrLn "✅ [expression| (x + y) * z - 5 |]"

    checkConstructed [J.expression| x > 0 ? x : -x |]
    putStrLn "✅ [expression| x > 0 ? x : -x |] (ternary)"
    putStrLn ""

    -- Method calls
    putStrLn "--- Method Calls ---"
    checkConstructed [J.expression| obj.method(arg) |]
    putStrLn "✅ [expression| obj.method(arg) |]"

    checkConstructed [J.expression| obj.method(arg1, arg2, arg3) |]
    putStrLn "✅ [expression| obj.method(arg1, arg2, arg3) |]"

    checkConstructed [J.expression| obj1.method1(obj2.method2(arg)) |]
    putStrLn "✅ [expression| obj1.method1(obj2.method2(arg)) |] (nested)"
    putStrLn ""

    -- Arrays and objects
    putStrLn "--- Arrays & Objects ---"
    checkConstructed [J.expression| array[index] |]
    putStrLn "✅ [expression| array[index] |]"

    checkConstructed [J.expression| new ArrayList() |]
    putStrLn "✅ [expression| new ArrayList() |]"

    checkConstructed [J.expression| (int) value |]
    putStrLn "✅ [expression| (int) value |] (cast)"
    putStrLn ""

    -- Literals
    putStrLn "--- Literals ---"
    checkConstructed [J.expression| 42 |]
    putStrLn "✅ [expression| 42 |]"

    checkConstructed [J.expression| "hello world" |]
    putStrLn "✅ [expression| \"hello world\" |]"

    checkConstructed [J.literal| true |]
    putStrLn "✅ [literal| true |]"
    putStrLn ""

    -- Statements
    putStrLn "--- Statements ---"
    checkConstructed [J.statement| return x; |]
    putStrLn "✅ [statement| return x; |]"

    checkConstructed [J.statement| x = 5; |]
    putStrLn "✅ [statement| x = 5; |]"

    checkConstructed [J.statement| if (x > 0) { return x; } |]
    putStrLn "✅ [statement| if (x > 0) { return x; } |]"

    checkConstructed [J.statement| if (x > 0) { return x; } else { return -x; } |]
    putStrLn "✅ [statement| if-else |]"

    checkConstructed [J.statement| if (x > 0) if (y > 0) f(); else g(); |]
    putStrLn "✅ [statement| nested if without braces (dangling else) |]"

    checkConstructed [J.statement| while (x > 0) { x = x - 1; } |]
    putStrLn "✅ [statement| while loop |]"

    checkConstructed [J.statement| for (int i = 0; i < 10; i = i + 1) { sum = sum + i; } |]
    putStrLn "✅ [statement| for loop |]"
    putStrLn ""

    -- Statement blocks
    putStrLn "--- Statement Blocks ---"
    checkConstructed [J.statementBlock| { return x; } |]
    putStrLn "✅ [statementBlock| { return x; } |]"

    checkConstructed [J.statementBlock| { int x = 5; return x; } |]
    putStrLn "✅ [statementBlock| multi-statement |]"
    putStrLn ""

    -- Other constructs
    putStrLn "--- Other Constructs ---"
    checkConstructed [J.compoundName| java.util.List |]
    putStrLn "✅ [compoundName| java.util.List |]"

    checkConstructed [J.modifier| public |]
    putStrLn "✅ [modifier| public |]"

    checkConstructed [J.modifier| static |]
    putStrLn "✅ [modifier| static |]"

    putStrLn ""
    putStrLn "Construction tests: ALL PASSED ✅"

-- ========== PART 2: Splicing Tests ==========
-- Java's Expression splice attaches at PrimaryNoPostfix. Extract that node
-- from a quoted identifier or literal so that a splice adds the precedence
-- wrappers exactly once, as in the corresponding concrete Java expression.
primary :: JP.Expression -> JP.Expression
primary [J.expression| $Expression:e |] = e
primary other = error $ "Expected a primary expression, got " ++ ppShow other

expectEqual :: (Eq a, Show a) => String -> a -> a -> IO ()
expectEqual label expected actual
    | actual == expected = putStrLn $ "✅ " ++ label
    | otherwise = fail $ "FAILED: " ++ label
                       ++ "\nexpected: " ++ ppShow expected
                       ++ "\nactual:   " ++ ppShow actual

testSplicing :: IO ()
testSplicing = do
    putStrLn "========== PART 2: Splicing Tests (Shared Types) =========="
    let x = primary [J.expression| x |]
        one = primary [J.expression| 1 |]
        two = primary [J.expression| 2 |]

    expectEqual "addition" [J.expression| x + 1 |]
        [J.expression| $Expression:x + $Expression:one |]
    expectEqual "multiplication" [J.expression| x * 2 |]
        [J.expression| $Expression:x * $Expression:two |]
    expectEqual "operator precedence" [J.expression| x + 1 * 2 |]
        [J.expression| $Expression:x + $Expression:one * $Expression:two |]
    expectEqual "parenthesized addition" [J.expression| (x + 1) * 2 |]
        [J.expression| ($Expression:x + $Expression:one) * $Expression:two |]

-- ========== PART 3: Pattern Matching Tests ==========
testPatternMatching :: IO ()
testPatternMatching = do
    putStrLn "========== PART 3: Pattern Matching Tests =========="
    let operands [J.expression| $Expression:left + $Expression:right |] = Just (left, right)
        operands _ = Nothing

    expectEqual "addition binds both operands in order"
        (Just (primary [J.expression| a |], primary [J.expression| b |]))
        (operands [J.expression| a + b |])
    expectEqual "a literal does not match addition"
        Nothing (operands [J.expression| 42 |])

    let returnExpr [J.statement| return $OptExpression:expr; |] = Just expr
        returnExpr _ = Nothing

    expectEqual "return binds its expression"
        (Just [J.optExpression| x + 1 |])
        (returnExpr [J.statement| return x + 1; |])
    expectEqual "an assignment does not match return"
        Nothing (returnExpr [J.statement| x = 1; |])

-- ========== PART 4: Literal '$' ($$ escape) Tests ==========
testDollarEscape :: IO ()
testDollarEscape = do
    putStrLn "========== PART 4: Literal '$' ($$ escape) Tests =========="
    putStrLn ""
    putStrLn "$$name in a quote body escapes metavariable rewriting and"
    putStrLn "produces the literal text $name - needed for '$' inside the"
    putStrLn "quoted language's string literals."
    putStrLn ""

    putStrLn "--- Test: $$ inside a quoted Java string literal ---"
    let priceExpr = [J.expression| "price: $$total" |]
    expectInAST "string literal round-trips with a literal $total"
                "price: $total" (ppShow priceExpr)

    putStrLn "--- Test: $$ escape next to a real splice ---"
    let x = [J.expression| x |]
    let mixed = [J.expression| $Expression:x + "cost: $$amount" |]
    expectInAST "string keeps the literal $amount while $Expression:x splices"
                "cost: $amount" (ppShow mixed)

    putStrLn ""
    putStrLn "Dollar-escape tests: ALL PASSED ✅"

-- ========== PART 5: Sub-expression splice positions ==========
-- The splice alternative sits only on PrimaryNoPostfix, the bottom of the
-- expression precedence chain; a spliced expression climbs the chain's unit
-- productions up to whatever level its position demands. Each build here is
-- round-tripped through the equivalent pattern splice: the pattern anchors
-- at the same chain position, so it must hand back exactly the values that
-- were spliced in. Mismatches are fatal (they fail `make test-java-qq`).
testSubExpressionSplices :: IO ()
testSubExpressionSplices = do
    putStrLn "========== PART 5: Sub-expression splice positions =========="
    putStrLn ""
    let x   = [J.expression| x |]
        one = [J.expression| 1 |]
        two = [J.expression| 2 |]

    putStrLn "--- Test: operands of '+' ---"
    case [J.expression| $Expression:x + $Expression:one |] of
        [J.expression| $Expression:l + $Expression:r |]
            | l == x && r == one -> putStrLn "✅ splices as '+' operands round-trip"
        other -> error $ "FAILED: '+' operand splices did not round-trip:\n" ++ ppShow other

    putStrLn "--- Test: operand of a prefix operator ---"
    case [J.expression| - $Expression:x |] of
        [J.expression| - $Expression:e |]
            | e == x -> putStrLn "✅ splice as a prefix-operator operand round-trips"
        other -> error $ "FAILED: prefix operand splice did not round-trip:\n" ++ ppShow other

    putStrLn "--- Test: operand of a cast ---"
    case [J.expression| (int) $Expression:x |] of
        [J.expression| (int) $Expression:e |]
            | e == x -> putStrLn "✅ splice as a cast operand round-trips"
        other -> error $ "FAILED: cast operand splice did not round-trip:\n" ++ ppShow other

    putStrLn "--- Test: array base and index ---"
    case [J.expression| $Expression:x[$Expression:one] |] of
        [J.expression| $Expression:arr[$Expression:idx] |]
            | arr == x && idx == one -> putStrLn "✅ splices as array base and index round-trip"
        other -> error $ "FAILED: indexing splices did not round-trip:\n" ++ ppShow other

    putStrLn "--- Test: all three ternary positions ---"
    case [J.expression| $Expression:x ? $Expression:one : $Expression:two |] of
        [J.expression| $Expression:c ? $Expression:t : $Expression:e |]
            | c == x && t == one && e == two -> putStrLn "✅ splices in ternary positions round-trip"
        other -> error $ "FAILED: ternary splices did not round-trip:\n" ++ ppShow other

    putStrLn "--- Test: method call arguments ---"
    case [J.expression| f($Expression:x, $Expression:two) |] of
        [J.expression| f($Expression:a, $Expression:b) |]
            | a == x && b == two -> putStrLn "✅ splices as call arguments round-trip"
        other -> error $ "FAILED: call argument splices did not round-trip:\n" ++ ppShow other

    putStrLn "--- Test: several precedence levels at once ---"
    case [J.expression| $Expression:x * $Expression:two + $Expression:one |] of
        [J.expression| $Expression:a * $Expression:b + $Expression:c |]
            | a == x && b == two && c == one -> putStrLn "✅ splices across precedence levels round-trip"
        other -> error $ "FAILED: mixed-level splices did not round-trip:\n" ++ ppShow other

    putStrLn ""
    putStrLn "Sub-expression splice tests: ALL PASSED ✅"

expectInAST :: String -> String -> String -> IO ()
expectInAST what needle shown
    | not (needle `isInfixOf` shown) =
        error $ "FAILED: " ++ what ++ ": expected " ++ show needle
              ++ " in the AST:\n" ++ shown
    | "$$" `isInfixOf` shown =
        error $ "FAILED: " ++ what ++ ": the $$ escape was not collapsed"
              ++ " to a single $ in the AST:\n" ++ shown
    | otherwise = putStrLn $ "✅ " ++ what
