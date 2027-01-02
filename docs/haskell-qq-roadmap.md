# Generate Haskell declarations with RTK's own quasiquoters

[GenAST.genListType](../GenAST.hs) uses `HaskellQQ` and `HaskellPP` to emit
list type synonyms. RTK exercises this path when it regenerates both its
grammar parser and the Haskell parser. Each migration should make a
generator easier to read or catch mistakes earlier, while preserving
the behavior of generated code.

[Parsing Normalize.hs (#30)](https://github.com/prozak/rtk/issues/30) is a
later milestone for the same [Haskell grammar](../test-grammars/haskell.pg).
The list generator needs only the grammar for one declaration.

## The first declaration

[GrammarParser.y](../test/golden/grammar/GrammarParser.y) contains
`type RuleList = [Rule]`. GenAST looks up the element rule's Haskell type
and checks both names before passing syntax nodes to
[HaskellSource.listAlias](../HaskellSource.hs).

```haskell
{-# LANGUAGE QuasiQuotes #-}
import HaskellParser (TyCon, TopDecl)
import HaskellQQ (topDecl)

listAlias :: TyCon -> TyCon -> TopDecl
listAlias lhs item = [topDecl| type $TyCon:lhs = [$TyCon:item] |]
```

The quoter checks the template against RTK's Haskell grammar at compile
time. [HaskellSource.typeName](../HaskellSource.hs) accepts a dynamic name
only if the scanner recognizes the entire string as one constructor
identifier. The splices take `TyCon` values. GHC checks the final module,
including names and types.

The flat printer originally produced `type RuleList  =  [   Rule  ]` with
a trailing space. `renderInline` uses the generated block printer’s
`layTopDecl` token stream to put spaces between tokens and keep brackets
tight. Token contents stay intact.

## Declaration checks

Run `make test-haskell-qq` to generate the Haskell tools and run
[the declaration tests](../test/haskell/Declarations.hs). The first run
covered 70 list aliases across nine parser snapshots, including `IdList`,
`OptionList` and `RuleList` in RTK’s own parser. Each alias must print
byte for byte, parse back to the quoted tree and expose the two names
through a pattern quote. GHC checks the printed aliases in separate
modules with stand-in element types. `make test-compile-goldens` checks
the complete generated parsers with their actual types.

## First five PRs

| PR | Change | Verification |
|---|---|---|
| [#338](https://github.com/prozak/rtk/pull/338) | [Separate identifiers and numeric tokens (#209)](https://github.com/prozak/rtk/issues/209) | Check `RuleList`, `Rule_12`, `Foo`, `A`, `abc`, `_currentRule`, `42` and `0xFF` by token kind. Numeric helper rules must leave ordinary names alone. |
| [#339](https://github.com/prozak/rtk/pull/339) | [Skip whitespace and comments (#210)](https://github.com/prozak/rtk/issues/210) | Use `Ignore.nested` for `{- … -}`. Check two comments with code between them, nesting, a final line comment and positions after comments. Test a spaced declaration with the `topDecl` quoter. |
| [#340](https://github.com/prozak/rtk/pull/340) | Exercise the declaration from quote to printed source | Splice two independently chosen names, pattern-match them back, print and reparse the result, compare trees and compile the declaration with GHC. Reject an unclosed list type. Establish exact spacing for list aliases before switching the generator. |
| [#342](https://github.com/prozak/rtk/pull/342) | Bootstrap Haskell generation | Compile the checked-in Haskell lexer, parser, quoter and printer in a private Cabal library. Rebuild RTK from a clean checkout and have it reproduce the four inputs byte for byte. Measure the clean build cost. |
| 5 | Generate list synonyms with `GenAST.genListType` | Exercise normal generation, including `grammar.pg` and `haskell.pg`. Preserve existing error locations and output bytes. Compile the full generated parsers. Remove the replaced list formatting code. |

Source rules, including forward references and synthesized type covers,
can have a different type name from their rule name. Normalization
creates list splices only for known rules and extracted groups. A missing
element rule reaches the usual lookup diagnostic in GenAST. This prevents
`Values = Nope*;` from introducing a type for an undefined `Nope`.

### Bootstrap and compatibility

- The [bootstrap guide](../BOOTSTRAP.md) describes the private Haskell
  library and how to regenerate the two snapshots. The printer layout is
  pinned in [TestSupport](../test/TestSupport.hs). Generated parsers
  remain usable without installing the private library.
- Reparse the pilot at the declaration level. Keep internal quote markers
  out of generator code. Test that the declaration still works inside the
  full Happy output, which also contains syntax specific to Happy.
- Review intentional Haskell grammar snapshot changes separately from
  the generator migration. Run `make test`, `make test-compile-goldens`,
  `make test-grammar-rewrite` and `make test-pp` for the migration.
  Compare both front ends. Track Happy conflict deltas with
  [#242](https://github.com/prozak/rtk/issues/242) and a small input
  that exercises each changed ambiguity.

## What to generate next

1. **Data declarations in [GenAST](../GenAST.hs).** Add the Haskell syntax
   needed by real constructors and deriving clauses. Test nullary and
   multi-field constructors, lifted alternatives and `Anti_*` constructors
   that omit the position field. Keep grouping and type resolution in RTK.
2. **Token helpers in [GenY](../GenY.hs).** Generate a `tkVal_*` signature
   and its equations together. Exercise qualified names, constructor
   patterns, applications and the error branch. Verify the result after
   Happy runs on a complete parser.
3. **Generated functions in [GenX](../GenX.hs) and [GenQ](../GenQ.hs).**
   Migrate one Haskell definition at a time when the quote removes manual
   assembly or catches an error earlier. Keep Alex patterns, Happy
   productions and user-supplied import text in their existing formats.

At each step, compare the new code with the original emitter for clarity,
build cost and diagnostic quality. If the quote needs a second hand-written
emitter to work, resolve that limitation before converting more code.

## The Normalize.hs milestone

Use [#30](https://github.com/prozak/rtk/issues/30) to track how well the
same grammar handles real RTK code. Add small regressions as each generator
needs a construct. Keep the full-file probe separate until it passes.

| Milestone | What to verify |
|---|---|
| Modules and imports | [#276](https://github.com/prozak/rtk/issues/276) and [#277](https://github.com/prozak/rtk/issues/277) give us a driver that forces the parse result, accepts a small module and rejects a lexable syntax error. |
| Definitions and types | [#278](https://github.com/prozak/rtk/issues/278), [#279](https://github.com/prozak/rtk/issues/279) and [#280](https://github.com/prozak/rtk/issues/280) cover expression base cases, patterns, operators and tuples. Prioritize the forms used in the next generated declaration. |
| Real source | Cover `<-` in `do` blocks, qualified imports, records, guards, layout, language pragmas, the `makeLenses` splice and embedded grammar quasiquotes. Use [RTKLayout](../RTKLayout.hs) to compare explicit and indented variants. Test any cases that still need parser feedback separately. |

The [first verified lexical error](https://github.com/prozak/rtk/issues/30#issuecomment-8299338502) in [Normalize.hs](../Normalize.hs)
is `<-` on line 78. The identifier `_currentRule` already scans correctly.
The [current driver](../test-grammars/haskell-main.hs) can exit successfully
after printing tokens without evaluating the parse.

The milestone passes when CI parses the unmodified file through EOF,
finds representative declarations such as `normalizeTopLevelClauses`,
and rejects a deliberately broken copy with a useful position. A final
demonstration can then use Haskell QQ to inspect a declaration in RTK
itself. The production generators remain the measure of progress.
