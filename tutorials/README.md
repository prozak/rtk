# RTK tutorials

Start with [Let's Build a Compiler](lets-build-a-compiler/README.md) to see
how to evaluate arithmetic with quasiquote patterns. For a single rewrite
rule, see the [Java example](../README.md#rewrite-java-in-haskell).

## Choose a project

Each project README covers its current scope, build steps and tests.
[About this index](https://github.com/prozak/rtk/issues/200)

| What you want to do | Project | Start with |
| --- | --- | --- |
| Parse arithmetic and evaluate it with quasiquote patterns | [Let's Build a Compiler](lets-build-a-compiler/README.md) | [Expression grammar](lets-build-a-compiler/calc.pg) and [evaluator](lets-build-a-compiler/TestQQ.hs) |
| Build a Lisp interpreter and expand macros | [Norvig's lis.py in Haskell](lisp-interpreter/README.md) | [Scheme grammar](lisp-interpreter/scheme.pg) and [macro expansion](lisp-interpreter/README.md#6-macro-expansion-quasi-quotation-on-both-sides) |
| Validate PL/0 programs and report syntax errors | [Let's Write a Compiler](pl0-compiler/README.md) | [PL/0 grammar](pl0-compiler/pl0.pg) and [validator](pl0-compiler/Main.hs) |
| Compile a C subset to x86-64 assembly | [Writing a C Compiler](c-compiler/README.md) | [Step-by-step walkthrough](c-compiler/tutorial/README.md) and [code generation](c-compiler/Codegen.hs) |
| Implement type checking and Hindley–Milner inference | [Write You a Haskell](write-you-a-haskell/README.md) | [Typed lambda calculus](write-you-a-haskell/README.md#the-stlc-language-chapters-5-6) and [Poly](write-you-a-haskell/README.md#the-poly-language-chapter-7) |

## Run a tutorial

Follow the [toolchain setup](../README.md#run-the-example). From the RTK
repository root, run the calculator tests.

```sh
make -C tutorials/lets-build-a-compiler test
```

For an interactive session, start the Lisp interpreter.

```sh
make -C tutorials/lisp-interpreter repl
```

Each tutorial builds its own generated modules with RTK from the parent
checkout. See the [example grammars](../README.md#example-grammars)
for the languages used to test RTK itself.

## Original tutorials

These projects follow [Jack Crenshaw](https://compilers.iecc.com/crenshaw/),
[Peter Norvig](https://norvig.com/lispy.html),
[Brian Callahan](https://briancallahan.net/blog/20210814.html),
[Nora Sandler](https://norasandler.com/2017/11/29/Write-a-Compiler.html)
and [Stephen Diehl](https://github.com/sdiehl/write-you-a-haskell),
in the order shown above.
