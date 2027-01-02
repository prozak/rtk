# RTK — Rewrite ToolKit for Haskell

[![Hackage](https://img.shields.io/hackage/v/rtk.svg)](https://hackage.haskell.org/package/rtk)

RTK is a Haskell parser generator and metaprogramming toolkit for
transforming source code. Write patterns and replacements in the language's
own syntax. For example, you can match Java null checks and swap the operands, or
[translate unsigned C arithmetic into Rust](test-grammars/bpf-rewrite-test.hs).

From one `.pg` grammar, RTK generates an Alex lexer, a Happy parser,
abstract syntax tree (AST) types and quasiquoters. The quasiquoters let
you embed code patterns in Haskell. GHC checks the types of the subtrees
you reuse in each rewrite. Add `--generate-pp` for a pretty-printer.

## Rewrite Java in Haskell

The [executable example](test-grammars/java-rewrite-test.hs) rewrites two
conditions in a Java block using Haskell. It needs no JDK.

| Condition | Before | After |
| --- | --- | --- |
| `if` | `name == null` | `null == name` |
| `while` | `cursor != null` | `null != cursor` |

The `[J.expression| … |]` brackets let you write a Java expression directly
in a Haskell rule. RTK generates this notation from the
[Java grammar](test-grammars/java.pg).

```haskell
{-# LANGUAGE QuasiQuotes #-}

import qualified JavaQQ as J
import qualified JavaParser as JP

yoda :: JP.Expression -> JP.Expression
yoda [J.expression| $Expression:x == null |] = [J.expression| null == $Expression:x |]
yoda [J.expression| $Expression:x != null |] = [J.expression| null != $Expression:x |]
yoda e = e
```

On the left, `$Expression:x` captures the operand. On the right, it inserts
the same subtree into the new comparison.

The example uses `everywhere (mkT yoda)` to visit each expression in the
block. The query counts comparisons with `null` on the right. It finds
**two matches before the rewrite and zero after**. Both comparisons remain,
with `null` on the left. The test also checks the entire tree against the
expected Java block.

### Run the example

You'll need Git, GNU Make, `awk`, GHC and cabal-install on a Unix-like system.
The commands below use the [CI toolchain](.github/workflows/ci.yml)
(GHC 9.6.4 and cabal-install 3.10.2.0). Put Cabal's executable directory
on your `PATH` and start outside any Cabal project.

```sh
cabal update
cabal install alex-3.5.4.2 happy-2.2
git clone https://github.com/prozak/rtk.git
cd rtk
make test-java-rewrite
```

If you already have the checkout and tools, run `make test-java-rewrite`
from the repository root. It builds RTK locally and runs the test. Look for
`All rewrite recipe tests passed!`.

The [walkthrough](docs/java-quasi-quotation-tests.md#rewriting-parsed-java-qq-patterns--syb)
explains how to visit every expression and which operands the pattern matches.
[Background on the example](https://github.com/prozak/rtk/issues/199)

To see RTK [rewrite its own grammar](BOOTSTRAP.md#rewrite-rtks-own-grammar),
run `make test-grammar-rewrite`. The demo repairs two lexer rules in a
temporary copy and shows the regenerated parser accepting inputs that
failed before the rewrite.

To try another language, [build a Lisp interpreter](tutorials/lisp-interpreter/README.md),
[compile a C subset to x86-64](tutorials/c-compiler/README.md) or
[browse the tutorials](tutorials/README.md).

## Install the generator

For your own project, install [RTK from Hackage](https://hackage.haskell.org/package/rtk)
outside the source checkout. To compile the generated files, you also need
[Alex and Happy](#run-the-example) on your `PATH`.

```sh
cabal update
cabal install rtk
```

### Generate a parser

Save the [example grammar](#grammar-format) as `Calc.pg`. The grammar
header supplies the module prefix `Calc`. Use Alex and Happy to compile
the generated specifications.

```sh
rtk Calc.pg gen
alex -g gen/CalcLexer.x -o gen/CalcLexer.hs
happy gen/CalcParser.y --ghc -o gen/CalcParser.hs
```

In general, use `rtk <grammar-file>.pg <output-directory>`. Here RTK also
writes `gen/CalcQQ.hs` for quasi-quotation. The AST types live in the parser
module.

### Accept indented blocks

Keep braces and semicolons in the grammar. With `--layout=of`, the
generated parser and quasiquoters also accept indented alternatives.
For example, generate the [ProtoHaskell parser](tutorials/write-you-a-haskell/proto.pg)
with the following command.

```sh
rtk --layout=of tutorials/write-you-a-haskell/proto.pg gen
```

This expression parses like `case x of { A -> 1 ; B -> 2 }`.

```haskell
case x of
  A -> 1
  B -> 2
```

The [executable example](test/layout/Proto.hs) also supplies the outer
declaration's terminating semicolon. Run `make test-layout` to check both
forms. See [token filters](DEBUG_OPTIONS.md#token-filters) for nesting,
error positions and the custom `--token-filter=MODULE` hook.

### Print an AST as source

`rtk --generate-pp Calc.pg gen` also writes `gen/CalcPP.hs`. Its
`pp<Type>` functions turn ASTs back into source. When a rule such as
`Expr: Atom = '(' ,Expr ')' | ident ;` discards parentheses, the printer uses the
rule required at each child to restore them where needed. For example,
the [C printer](tutorials/c-compiler/c.pg) keeps the grouping in
`a - (b - c)` and prints `(a - b) - c` as `a - b - c`.
Ignored comments and original spacing are lost.

If an ignored field (`!`) or list separator (`~`) has no fixed literal
spelling, printer generation reports the rule and symbol. Keep variable
text in the AST or use a literal such as `','` for the separator.

Choose `--pp-layout=flat` (the default) for space-separated tokens or
`--pp-layout=block` to indent statement lists in languages such as C and
PL/0. See the [round-trip tests](test-grammars/pp-roundtrip-test.hs) for
examples.

### Using the generated code

Compile the generated modules in your own project with these dependencies.

- `array` — runtime support for the Alex lexer and the Happy parser tables
- `syb` — the generated parser and quasi-quoter use `Data.Generics`
- `containers` — the quasi-quoter keeps its shortcut table in a `Data.Map`
- `template-haskell` — the quasi-quoter builds `Language.Haskell.TH` splices

By default the lexer and parser need only `array` and `syb`. For all
three modules, use this Cabal dependency list.

```
build-depends: base, array, syb, containers, template-haskell
```

With `--layout`, also add the `rtk` library to `build-depends` or compile
the standalone [RTKLayout.hs](RTKLayout.hs) alongside the parser.
With `--token-filter`, supply your filter module.

## Grammar Format

Grammar files use a simple specification format. Each file starts with a
`grammar 'Name';` header. A rule is a syntax rule if its name begins with an
uppercase letter and a lexical rule if it begins with a lowercase letter.
A rule may carry an optional `Type:` data-type annotation before its name
(in `Int: num = …` below, `num` is the rule name and `Int` is the
annotation). `'…'` matches a string literal, `[…]` a character class, and
`* + ?` denote repetition. Constructors for the AST are generated
automatically without inline semantic actions.

```
grammar 'Calc';

# Syntax rules: name starts with an uppercase letter
Expr = Term ('+' Term)* ;
Term = num ;

# Lexical rules: name starts with a lowercase letter
# ('Int:' and 'Ignore:' are data-type annotations, not rule names)
Int:    num = [0-9]+ ;
Ignore: ws  = [ \t\n]+ ;
```

### Nested comments

Use `Ignore.nested` to skip a block comment that can contain another
comment of the same kind. The two literals specify the opening and
closing delimiters. For example, RTK uses the first form in its own
[grammar](test-grammars/grammar.pg).

```text
Ignore.nested: comment = '/*' '*/' ;
Ignore.nested: other = '{-' '-}' ;
```

Each pair must contain distinct, nonempty literals. Inside a comment
only its own delimiters are active. For example, `/* {- */` is complete.
If the file ends before the outer comment closes, the lexer reports its
opening line and column. Use an ordinary `Ignore:` rule for languages
where comments end at the first closing delimiter.

### Named constructors

By default the constructor generated for an alternative is positional
(`Ctr__<Rule>__<index>`), so inserting or reordering alternatives silently
renames constructors. An alternative may opt in to a stable name with a
leading label. Here `Add` and `Sub` name the first two alternatives.

```
Expr = Add: Expr '+' Term
     | Sub: Expr '-' Term
     | Term ;
```

RTK generates `data Expr = Add RtkPos Expr Term | Sub RtkPos Expr Term | ...`.
Patterns written against `Add` and `Sub` survive reordering. A label binds
tighter than `|` and names one alternative. It also works inside parenthesized
groups (`(Pair: key '=' value)*` names the extracted group's constructor).
Unlabeled alternatives keep their generated names. Explicit names must
start with an uppercase letter, must be unique across the whole grammar
(all constructors share one generated module), must avoid the reserved
`Ctr__`/`Anti_` prefixes, and cannot name a lifted (`,Rule`) alternative —
it passes a value through and produces no constructor. rtk rejects each of
these with a positioned diagnostic.

## Example Grammars

- [Java](test-grammars/java.pg) supplies the syntax for the rewrite above.
- [BPF arithmetic](test-grammars/bpf-rewrite.pg) pairs a small subset of
  normalized C expressions with their Rust translations. Run
  `make test-bpf-rewrite` to check all four rewrites and verify that printing
  and reparsing preserves their syntax trees.
- [Haskell subset](test-grammars/haskell.pg) shows a smaller grammar.
- [RTK's own grammar](test-grammars/grammar.pg) defines the `.pg` format.
  RTK parses grammar files with its own generated parser by default.
  See [self-hosting](BOOTSTRAP.md) for the handwritten reference parser
  and the `--use-handwritten` switch.

## Building from Source

Use GHC 9.4 through 9.14, cabal-install 3.8 or later, Alex 3.5.x and Happy
2.2.x. See [the example setup](#run-the-example) for the versions used in
CI. Run these commands at the repository root.

```bash
cabal build
cabal test
```

## Contributing

Use [GitHub Issues](https://github.com/prozak/rtk/issues) for tasks, design
decisions and progress updates. Link to the issue from relevant documentation.
To get started, browse
[good first issues](https://github.com/prozak/rtk/labels/good%20first%20issue)
or [help wanted](https://github.com/prozak/rtk/labels/help%20wanted).

## License

MIT License - see [LICENSE](LICENSE) for details.

Generated code (lexers, parsers, quasi-quoters) produced by RTK is exempt from this license and may be used without restriction.
