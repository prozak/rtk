{-# LANGUAGE QuasiQuotes #-}

-- Milestone-0 verification that the RTK quasi-quotation feature set works
-- end to end, for both generated grammars (C and assembly) living in one
-- program:
--
--   1. construction from concrete syntax
--   2. construction with scalar antiquote splices ($e, $src, $sym)
--   3. construction with list antiquote splices ($stmts, $items, also mixed
--      with literal syntax)
--   4. pattern matching with antiquote binders
--   5. pattern matching against literal syntax (non-matching case)
--   6. whole-list binding in patterns
--   7. quasi-quoted construction equals the file parser's output
--   8. assembly round trip: parsing emitted text yields the original AST
--   9. the full pipeline: parse C -> codegen -> emit -> parse Asm
--
-- AST equality is position-transparent (RtkPos compares equal by design),
-- which is what makes 7-9 possible: compile-time-parsed quotes match
-- runtime-parsed files.
module Main (main) where

import Prelude hiding (exp) -- the Exp quoter is named exp, like Prelude.exp

import Control.Monad (unless)
import System.Exit (exitFailure)

import CLexer (scanTokens)
import CParser
import CQQ

import qualified AsmLexer
import AsmParser hiding (rtkNoPos) -- both parsers export rtkNoPos (distinct types)
import qualified AsmParser as A
import AsmQQ

import Resolve (resolve)
import Codegen (codegen)
import Emit (emit)

check :: String -> Bool -> IO Bool
check label ok = do
  putStrLn $ (if ok then "PASS  " else "FAIL  ") ++ label
  return ok

main :: IO ()
main = do
  putStrLn "-- C grammar --"
  cResults <-
    sequence
      [ check "construction: [exp| 42 |]" $
          [exp| 42 |] == IntLit rtkNoPos 42
      , check "construction with scalar splice: [statement| return $e ; |]" $
          let e = [exp| 42 |]
          in [statement| return $e ; |]
               == Return rtkNoPos (IntLit rtkNoPos 42)
      , check "pattern with antiquote binder: [statement| return $e1 ; |]" $
          case [statement| return 7 ; |] of
            [statement| return $e1 ; |] -> e1 == [exp| 7 |]
      , check "pattern against literal syntax (incl. non-match)" $
          let classify s = case s of
                [statement| return 8 ; |] -> "eight"
                [statement| return $e1 ; |] -> "other " ++ show (expValue e1)
                _ -> "no match"
          in classify [statement| return 8 ; |] == "eight"
               && classify [statement| return 7 ; |] == "other 7"
      , check "whole-list pattern binding: { $stmts }" $
          case parse "int main() { return 1; return 2; }" of
            [program| int $name ( ) { $stmts } |] ->
              name == Name rtkNoPos "main" && length stmts == 2
            _ -> False
      , check "list splice in construction: { $stmts0 }" $
          let stmts0 = [[blockItem| return 1 ; |], [blockItem| return 2 ; |]]
          in [program| int main ( ) { $stmts0 } |]
               == parse "int main() { return 1; return 2; }"
      , check "mixed list splice: { $stmts0 return 9 ; }" $
          let stmts0 = [[blockItem| return 1 ; |]]
          in [program| int main ( ) { $stmts0 return 9 ; } |]
               == parse "int main() { return 1; return 9; }"
      , check "scalar and list splices of BlockItem: { $blockItem1 $stmts0 }" $
          let blockItem1 = [blockItem| int x ; |]
              stmts0 = [[blockItem| return 1 ; |]]
          in [program| int main ( ) { $blockItem1 $stmts0 } |]
               == parse "int main() { int x; return 1; }"
      , check "quasi-quoted construction == parsed file" $
          [program| int main ( ) { return 42 ; } |]
            == parse "int main() {\n  // a comment\n  return 42; /* another */\n}\n"
      , check "unary construction: [exp| -5 |]" $
          [exp| -5 |] == Unary rtkNoPos (Neg rtkNoPos) (IntLit rtkNoPos 5)
      , check "unary construction with operator splice: [exp| $op 7 |]" $
          let op = [unaryOp| ~ |]
          in [exp| $op 7 |]
               == Unary rtkNoPos (Complement rtkNoPos) (IntLit rtkNoPos 7)
      , check "unary pattern with antiquote binders: [exp| $op1 $e1 |]" $
          case [exp| -5 |] of
            [exp| $op1 $e1 |] -> op1 == [unaryOp| - |] && e1 == [exp| 5 |]
            _ -> False
      , check "nested unary construction: [exp| !-3 |]" $
          [exp| !-3 |]
            == Unary rtkNoPos (Not rtkNoPos)
                 (Unary rtkNoPos (Neg rtkNoPos) (IntLit rtkNoPos 3))
      , check "binary construction: [exp| 1 + 2 |]" $
          [exp| 1 + 2 |]
            == Add rtkNoPos (IntLit rtkNoPos 1) (Plus rtkNoPos) (IntLit rtkNoPos 2)
      , check "precedence baked into the AST: [exp| 2 + 3 * 4 |]" $
          [exp| 2 + 3 * 4 |]
            == Add rtkNoPos (IntLit rtkNoPos 2) (Plus rtkNoPos)
                 (Mul rtkNoPos (IntLit rtkNoPos 3) (Times rtkNoPos) (IntLit rtkNoPos 4))
      , check "parentheses regroup: [exp| (2 + 3) * 4 |]" $
          [exp| (2 + 3) * 4 |]
            == Mul rtkNoPos
                 (Add rtkNoPos (IntLit rtkNoPos 2) (Plus rtkNoPos) (IntLit rtkNoPos 3))
                 (Times rtkNoPos) (IntLit rtkNoPos 4)
      , check "binary pattern with operator binder: [exp| $e1 $aop $e2 |]" $
          case [exp| 7 - 4 |] of
            [exp| $e1 $aop $e2 |] ->
              e1 == [exp| 7 |] && e2 == [exp| 4 |] && aop == [addOp| - |]
            _ -> False
      , check "relational construction: [exp| 1 < 2 |]" $
          [exp| 1 < 2 |]
            == Rel rtkNoPos (IntLit rtkNoPos 1) (Lt rtkNoPos) (IntLit rtkNoPos 2)
      , check "logical and/or are control flow (no op sort): [exp| 1 && 0 |]" $
          [exp| 1 && 0 |]
            == And rtkNoPos (IntLit rtkNoPos 1) (IntLit rtkNoPos 0)
      , check "precedence: && binds tighter than ||: [exp| 1 || 0 && 2 |]" $
          [exp| 1 || 0 && 2 |]
            == Or rtkNoPos (IntLit rtkNoPos 1)
                 (And rtkNoPos (IntLit rtkNoPos 0) (IntLit rtkNoPos 2))
      , check "maximal munch: != is one token (NotEqual), not ! then =" $
          case [exp| 1 != 2 |] of
            [exp| $e1 $eqop $e2 |] -> eqop == [eqOp| != |] && e1 == [exp| 1 |]
            _ -> False
      , check "relational pattern with operator binder: [exp| $e1 $relop $e2 |]" $
          case [exp| 5 <= 9 |] of
            [exp| $e1 $relop $e2 |] -> e1 == [exp| 5 |] && relop == [relOp| <= |]
            _ -> False
      , check "variable reference is a Factor: [exp| foo |]" $
          [exp| foo |] == VarRef rtkNoPos (Name rtkNoPos "foo")
      , check "assignment is the lowest-precedence Exp: [exp| x = 1 + 2 |]" $
          [exp| x = 1 + 2 |]
            == Assign rtkNoPos (Name rtkNoPos "x")
                 (Add rtkNoPos (IntLit rtkNoPos 1) (Plus rtkNoPos) (IntLit rtkNoPos 2))
      , check "assignment is right-associative: [exp| a = b = c |]" $
          [exp| a = b = c |]
            == Assign rtkNoPos (Name rtkNoPos "a")
                 (Assign rtkNoPos (Name rtkNoPos "b") (VarRef rtkNoPos (Name rtkNoPos "c")))
      , check "declaration is its own sort now: [declaration| int x = 5 ; |]" $
          [declaration| int x = 5 ; |]
            == DeclInit rtkNoPos (Name rtkNoPos "x") (IntLit rtkNoPos 5)
      , check "a block item wraps either: [blockItem| int x ; |]" $
          [blockItem| int x ; |]
            == Decl rtkNoPos (Declare rtkNoPos (Name rtkNoPos "x"))
      , check "assignment pattern binds the target name: [exp| $name = $e |]" $
          case [exp| count = 0 |] of
            [exp| $name = $e |] -> name == [ident| count |] && e == [exp| 0 |]
            _ -> False
      , check "if construction: [statement| if ( 1 ) return 2 ; |]" $
          [statement| if ( 1 ) return 2 ; |]
            == If rtkNoPos (IntLit rtkNoPos 1) (Return rtkNoPos (IntLit rtkNoPos 2))
      , check "if/else pattern with SCALAR statement binders: $s1 / $s2" $
          case [statement| if ( 1 ) return 2 ; else return 3 ; |] of
            [statement| if ( $e ) $s1 else $s2 |] ->
              e == [exp| 1 |]
                && s1 == [statement| return 2 ; |]
                && s2 == [statement| return 3 ; |]
            _ -> False
      , check "dangling else binds to the NEAREST if" $
          [statement| if ( 0 ) if ( 0 ) return 1 ; else return 2 ; |]
            == If rtkNoPos (IntLit rtkNoPos 0)
                 (IfElse rtkNoPos (IntLit rtkNoPos 0)
                    (Return rtkNoPos (IntLit rtkNoPos 1))
                    (Return rtkNoPos (IntLit rtkNoPos 2)))
      , check "ternary construction and precedence: [exp| 1 || 0 ? 2 : 3 |]" $
          [exp| 1 || 0 ? 2 : 3 |]
            == Cond rtkNoPos
                 (Or rtkNoPos (IntLit rtkNoPos 1) (IntLit rtkNoPos 0))
                 (IntLit rtkNoPos 2) (IntLit rtkNoPos 3)
      , check "ternary is right-associative: [exp| 1 ? 2 : 3 ? 4 : 5 |]" $
          [exp| 1 ? 2 : 3 ? 4 : 5 |]
            == Cond rtkNoPos (IntLit rtkNoPos 1) (IntLit rtkNoPos 2)
                 (Cond rtkNoPos (IntLit rtkNoPos 3) (IntLit rtkNoPos 4) (IntLit rtkNoPos 5))
      , check "ternary pattern binders: [exp| $e1 ? $e2 : $e3 |]" $
          case [exp| a ? 1 : 2 |] of
            [exp| $e1 ? $e2 : $e3 |] ->
              e1 == [exp| a |] && e2 == [exp| 1 |] && e3 == [exp| 2 |]
            _ -> False
      , check "declaration as an if branch is a SYNTAX error" $
          rejects "int main() { if (5) int i = 0; return 0; }"
      , check "assignment in a ternary false branch is a SYNTAX error" $
          rejects "int main() { int a = 2; a > 1 ? a = 1 : a = 0; return a; }"
      , check "compound construction: [statement| { return 1 ; } |]" $
          [statement| { return 1 ; } |]
            == Compound rtkNoPos [Stmt rtkNoPos (Return rtkNoPos (IntLit rtkNoPos 1))]
      , check "compound pattern binds its item list: [statement| { $stmts } |]" $
          -- a LIST antiquote nested inside the (scalar) statement quoter
          case [statement| { int x ; x = 1 ; } |] of
            [statement| { $stmts } |] -> length stmts == 2
            _ -> False
      , check "mixed list splice inside a compound: { $stmts0 return 9 ; }" $
          let stmts0 = [[blockItem| int x ; |]]
          in [statement| { $stmts0 return 9 ; } |]
               == parseStmt "{ int x; return 9; }"
      , check "shadowing resolves; same-scope redeclaration does not" $
          resolves "int main() { int a = 2; { int a = 1; } return a; }"
            && not (resolves "int main() { { int a; int a; } return 0; }")
            && not (resolves "int main() { { int a = 2; } return a; }")
      ]

  putStrLn "-- assembly grammar --"
  asmResults <-
    sequence
      [ check "construction: [operand| $5 |] and [operand| %eax |]" $
          [operand| $5 |] == Imm A.rtkNoPos 5
            && [operand| %eax |]
                 == RegOp A.rtkNoPos (Eax A.rtkNoPos)
      , check "construction with scalar splice: movl $src, %eax" $
          let src = Imm A.rtkNoPos 7
          in [asmItem| movl $src, %eax |]
               == Movl A.rtkNoPos
                    (Imm A.rtkNoPos 7)
                    (RegOp A.rtkNoPos (Eax A.rtkNoPos))
      , check "pattern with antiquote binders: movl $src, $dst" $
          case [asmItem| movl $3, %eax |] of
            [asmItem| movl $src, $dst |] ->
              src == [operand| $3 |] && dst == [operand| %eax |]
            _ -> False
      , check "scalar + list splices: .globl $sym / $sym : / $items" $
          let sym = Sym A.rtkNoPos "main"
              items = [asmItems| movl $2, %eax
                                 ret |]
          in [asm| .globl $sym
                   $sym :
                   $items |]
               == parseAsmText "    .globl main\nmain:\n    movl    $2, %eax\n    ret\n"
      , check "memory operand: [operand| -4(%rbp) |]" $
          [operand| -4(%rbp) |] == Mem A.rtkNoPos (-4) (Rbp A.rtkNoPos)
      , check "round trip: parse (emit asm) == asm" $
          let prog = [asm| .globl main
                           main :
                           movl $42, %eax
                           ret |]
          in parseAsmText (emit prog) == prog
      , check "full pipeline: parse C -> resolve -> codegen -> emit -> parse Asm" $
          pipelineRoundTrips "int main() { int a = 2; return a; }"
      , check "full pipeline with if/else and ?: (stage 6 jump diamonds)" $
          pipelineRoundTrips "int main() { int a = 1; if (a) return a ? 2 : 3; else return 4; }"
      , check "full pipeline with blocks and shadowing (stage 7 renaming)" $
          pipelineRoundTrips "int main() { int a = 2; { int a = 1; a = a + 1; } return a; }"
      ]

  unless (and (cResults ++ asmResults)) exitFailure
  putStrLn "All quasi-quotation tests passed."

parse :: String -> Program
parse src = either error id (scanTokens src >>= parseC)

rejects :: String -> Bool
rejects src = either (const True) (const False) (scanTokens src >>= parseC)

-- parse a single statement by wrapping it in a main and unwrapping the body
parseStmt :: String -> Statement
parseStmt src = case parse ("int main() { " ++ src ++ " }") of
  [program| int $name ( ) { $stmts } |] | [Stmt _ s] <- stmts -> s
  _ -> error $ "parseStmt: not a single statement: " ++ src

-- resolve renames (stage 7), so codegen runs on the tree it returns
pipelineRoundTrips :: String -> Bool
pipelineRoundTrips src =
  let p = parse src
      (varmap, p2) = either error id (resolve p)
      a = codegen varmap p2
  in parseAsmText (emit a) == a

resolves :: String -> Bool
resolves src = either (const False) (const True) (resolve (parse src))

parseAsmText :: String -> Asm
parseAsmText src = either error id (AsmLexer.scanTokens src >>= parseAsm)

expValue :: Exp -> Int
expValue (IntLit _ n) = n
expValue other = error $ "expValue: unexpected expression node: " ++ show other
