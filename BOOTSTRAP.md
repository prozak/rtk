# RTK Bootstrap Self-Hosting

## Status: self-hosting achieved — grammar.pg is the specification

RTK parses grammar files **by default** with the lexer and parser it generated
from its own grammar description, `test-grammars/grammar.pg`. Like a C
compiler compiled by itself, RTK is self-hosting:

- **`test-grammars/grammar.pg` is the authoritative definition of the grammar
  language.** Changes to the grammar language land in grammar.pg (and the
  regenerated goldens) FIRST.
- **The generated front end is the default.** `GrammarLexer.x` /
  `GrammarParser.y` / `GrammarQQ.hs` — RTK's own output for grammar.pg — are
  compiled into rtk straight from the golden snapshot in `test/golden/grammar/`.
  Since task 8c the pipeline computes DIRECTLY over the generated AST
  (`GP.Grammar`/`GP.Rule`/`GP.Clause`): there is no separate pipeline
  representation and no conversion layer. `src/generated/Frontend.hs` hosts
  the parse entry points, the shared token-text cleanup
  (`cleanGrammarTokens`) and the accessors the pipeline uses.
  `--use-generated` is still accepted as an explicit choice. (The compiled-in
  quasi-quoter quotes fragments as the same generated AST types the pipeline
  computes over; the unit suite smoke-tests it.)
- **The hand-written `Lexer.x` / `Parser.y` are the reference oracle.** They
  are selected with `rtk --use-handwritten`, and `Parser.y`'s semantic
  actions build the very same generated-AST values (same constructors, same
  binary `Alt`/`Seq` spines, same first-symbol positions). They exist to
  keep the equivalence harness honest: they follow grammar.pg, not the other
  way round, and change only to keep the harness green.

The snapshot in `test/golden/grammar/` is the checked-in bootstrap stage: it
was produced by the *previous* rtk binary, exactly like the stage files of any
self-hosting compiler, and `make accept-golden` advances it.

RTK also builds a private `generated-haskell` library from
`test/golden/haskell/`. It supplies the syntax trees, quasiquoters and
printer used by [HaskellSource](HaskellSource.hs). [GenAST](GenAST.hs)
uses them to emit list synonyms such as `type RuleList = [Rule]` when
regenerating the grammar parser itself. Both private libraries
build directly from the checked-in snapshots with Alex, Happy and GHC.
A clean build needs no earlier RTK executable. See the
[Haskell QQ roadmap](docs/haskell-qq-roadmap.md) for the declaration
examples and the separate milestone of parsing `Normalize.hs`.

## The fixed point

A default invocation regenerates RTK's own front end byte-for-byte:

```bash
cabal run rtk -- test-grammars/grammar.pg /tmp/out
diff /tmp/out/GrammarLexer.x  test/golden/grammar/GrammarLexer.x   # identical
diff /tmp/out/GrammarParser.y test/golden/grammar/GrammarParser.y  # identical
diff /tmp/out/GrammarQQ.hs    test/golden/grammar/GrammarQQ.hs     # identical
```

RTK parses its own grammar with the parser it generated from that grammar and
reproduces that parser exactly.

The Haskell snapshot includes a fourth file. Use block layout to expose
the printer’s token stream for Haskell-specific spacing.

```sh
out=$(mktemp -d)
cabal run rtk -- --generate-pp --pp-layout=block test-grammars/haskell.pg "$out"
for file in HaskellLexer.x HaskellParser.y HaskellQQ.hs HaskellPP.hs; do
    cmp "$out/$file" "test/golden/haskell/$file" || exit 1
done
```

After an intentional grammar or generator change, run `make accept-golden`
with the existing snapshots, review the diff, then run `make test` again.
The rebuilt libraries must reproduce the same files through both front
ends. `make test-haskell-qq` also generates a fresh copy in `test-out/`
and compiles the declaration tests against it.

To verify all seven files with an installed executable against a release tag, use
`./test-installed-bootstrap.sh /path/to/rtk /path/to/release-checkout`.
The [release checklist](docs/releasing.md#5-verify-and-close-out) explains
how to keep the installation and comparison separate from local builds.

`make test-pp` also checks this fixed point through the generated printer.
It parses every `test-grammars/*.pg` and `tutorials/*/*.pg` with the generated
lexer and parser, before `cleanGrammarTokens` strips the delimiters from
token spellings. Each printed file must parse to the same tree and print
identically a second time. RTK then generates the three files above from
the printed `grammar.pg` and compares them byte for byte with the snapshot.
The regenerated `GrammarPP.hs` must also match the printer that produced
the input.
Run `make test-pp-flat` or `make test-pp-block` to check one layout. Each
builds its own modules under `test-out/pp-flat` or `test-out/pp-block`.

## Rewrite RTK's own grammar

Run the [executable example](test-grammars/grammar-rewrite-test.hs) from
the repository root with the [build tools](README.md#building-from-source).

```sh
make test-grammar-rewrite
```

The demo replays the fixes for [a final comment without a newline](https://github.com/prozak/rtk/issues/188)
and [CRLF line endings](https://github.com/prozak/rtk/issues/208).
It starts from the current `grammar.pg` and restores just the two old
rules in a temporary copy. All output stays in `test-out/grammar-rewrite/`.

1. **Reproduce the failures.** RTK generates a front end from `before.pg`.
   It accepts a grammar with a newline after a final `#` comment, then
   rejects the same grammar without that newline. It also rejects CRLF.
2. **Apply the repair.** That front end parses its own `before.pg`.
   Its generated `GrammarQQ` matches the old rules and builds replacements.
   The program prints each change, checks that a second pass makes no
   further edits, and uses `GrammarPP` to write `after.pg`.
3. **Verify the result.** RTK generates another front end from `after.pg`.
   Both previously rejected inputs must now produce the same tree as the
   newline-terminated example. The repaired grammar must parse to the same
   tree as the checked-in `grammar.pg`. The lexer, parser and
   quasiquoter must match the bootstrap snapshots byte for byte, and the
   printer must match the one generated from the original source.

Here is the comment repair. The pattern binds `$clBody` to `'#' .*`.
The replacement reuses that subtree, leaving the newline to the whitespace
rule. A final comment can now end without a newline.

```haskell
repair [rule| Ignore: comment = $clBody [\n] ; |] =
       [rule| Ignore: comment = $clBody ; |]
```

Compare `before.pg` and `after.pg` to see only the two rule changes.
Both files are printed from raw syntax trees, so literal delimiters
survive but ignored comments and original formatting are lost.

## The equivalence harness (the standing oracle)

Both front ends are exercised on every test run; the harness is what makes the
hand-written front end a usable reference:

- `cabal test golden` runs **every** grammar in `test-grammars/` through both
  front ends; both must reproduce the snapshots in `test/golden/`
  byte-for-byte.
- `cabal test unit` parses every grammar with both front ends and asserts
  the `GP.Grammar`s are equal AND that the projected (line, column) of every
  AST node agrees — `RtkPos` is equality-transparent, so equality alone
  cannot see positions and the suite projects them explicitly. It also
  asserts front-end error parity: lexical errors render identically under
  both front ends, and parse errors carry the same structured position.
- `TestSupport.frontEndDivergentGrammars` is the pin list for grammars whose
  front ends are temporarily allowed to diverge. **It is empty.** Should a
  divergence ever have to be tolerated again, a pinned grammar is checked with
  the reference front end only, and both suites fail as soon as it stops
  diverging so the pin gets dropped.

(The earlier `compare-bootstrap.sh` textual comparison of the generated
`.x`/`.y` against the hand-written ones is retired: behavioral equivalence is
enforced by the harness above, and full textual identity was never the goal.)

## Changing the grammar language

The coupling is **structural** since task 8c: the pipeline's own source code
(`Frontend`, `StringLiterals`, `Normalize`, `GenX`, the hand-written
`Parser.y`, parts of the test suites) is typed against the AST compiled from
the snapshot. A grammar.pg change that alters the generated AST's shape or
constructor names therefore breaks the in-tree BUILD — not just a test —
until the snapshot is re-accepted and the pipeline's pattern matches are
updated. The workflow is two-phase:

1. Edit `test-grammars/grammar.pg` — the spec.
2. `make accept-golden` and review the diff of `test/golden/` (this also
   advances the bootstrap stage that the default front end is compiled
   from). If the checked-in stage cannot parse the new grammar.pg (a change
   to syntax the stage itself doesn't know yet), bootstrap via
   `rtk --use-handwritten` first.
3. Rebuild. If the change altered the generated AST's shape or constructor
   names, fix every pipeline module that pattern-matches the changed
   constructors until the build is clean again — the compiler enumerates the
   sites. grammar.pg names every constructor-producing alternative
   (`RuleSimple`, `Star`, `Labeled`, …), so these matches are stable prose
   names: reordering or inserting alternatives does not rename constructors.
4. Update the hand-written `Lexer.x` / `Parser.y` so the reference follows the
   spec (its actions construct the changed AST) and the equivalence harness
   is green again.
5. `cabal test` — both suites must pass — and re-check the fixed point.

## Error reporting parity

Lexer and parser errors carry structured positions under both front ends and
render in GNU one-line style. The same broken grammar produces the SAME stderr
line through either front end for lexical errors:

```
$ rtk broken.pg out                    # default (generated) front end
broken.pg:2:5: error: lexical error. Following chars: % ;
$ rtk --use-handwritten broken.pg out  # reference front end
broken.pg:2:5: error: lexical error. Following chars: % ;
```

Mechanically: generated lexers/parsers (and the hand-written lexer) encode
errors as `LINE:COL:message`; `Diagnostics.diagnosticFromPositioned` splits
the encoding back into a positioned diagnostic. Generated quasi-quoters and
standalone drivers re-render the encoding human-readably (`line L, column C:
…`) for their `fail`/console paths.

## Imports

Both front ends accept one triple-quoted block after `imports`. Put all
Haskell imports in that block, as in [grammar.pg](test-grammars/grammar.pg).
An adjacent second block is a syntax error at its opening delimiter.

## Known divergences (accepted and documented)

Both front ends reject empty alternatives, lift parenthesized groups
and handle nested comments. The remaining documented difference is
parse-error wording. Both report the same structured position. The
reference parser uses grammar-specific token names such as
`unexpected identifier 'Foo'`. Generated parsers render tokens
generically, for example `unexpected id "Foo"`. Lexical errors agree.

## Nested block comments

Both front ends accept nested `/* ... */` comments. The specification
uses `Ignore.nested: comment1 = '/*' '*/' ;` in `grammar.pg`. GenX
selects the Alex user-state wrapper only when a grammar needs it.
The generated scanner counts open delimiters and resumes normal token
matching when the outer comment closes. EOF inside a comment reports
the position of its outer opener.

The reference lexer uses its own rules for the same delimiters.
`make test` compares the resulting trees, positions and errors, and
compiles a nested comment inside a `GrammarQQ` expression.

## History: the path that got here

1. ✅ Grammar completeness: grammar.pg parses the whole corpus
2. ✅ Artifact equivalence for every corpus grammar
3. ✅ Dual-mode entry point (`--use-generated`)
4. ✅ Bootstrap fixed point (`rtk --use-generated grammar.pg` regenerated its
   own parser byte-for-byte)
5. ✅ Structured positions in the generated path (position-transparent
   `RtkPos` on every node)
6. ✅ Front-end error parity (`LINE:COL:` encoding split into diagnostics)
7. ✅ **Generated front end made the default**; hand-written files demoted to
   reference; pinned-divergence list emptied
8. ✅ **Pipeline migrated onto the generated AST** (task 8c): the historic
   `InitialGrammar`/`IRule`/`IClause` types and the AST adapter retired; the
   reference `Parser.y` ported to construct generated-AST values

## Files

- `test-grammars/grammar.pg` — the grammar language specification
- `test/golden/grammar/` — grammar front end compiled into RTK
- `test/golden/haskell/` — Haskell fragment tools compiled into RTK
- `src/generated/Frontend.hs` — front-end entry points, shared token-text
  cleanup, generated-AST helpers
- `Lexer.x`, `Parser.y` — hand-written reference front end
  (`--use-handwritten`); the parser's actions build generated-AST values
- `test/TestSupport.hs` — equivalence-harness support (pin list, both
  pipelines)

## Further Reading

- [Bootstrapping Compilers](https://en.wikipedia.org/wiki/Bootstrapping_(compilers))
- Self-hosting examples: GCC, Rust compiler, TypeScript
