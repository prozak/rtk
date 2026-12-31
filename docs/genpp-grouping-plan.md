# GenPP — recovering parentheses from the grammar

Design notes for [#264](https://github.com/prozak/rtk/issues/264) · 2026-12-29

**Print each child in the rule its parent expects.** The grammar already
describes precedence, associativity and the places where parentheses are legal.
Keep that information until the printer has decided how to render the child.
Use the same decision for flat and block layout.

This design keeps the existing `--generate-pp`, `--pp-layout`, `genPP` and
`pp<Type>` interfaces. It requires no new grammar annotation, runtime
dependency or change to the generated AST.

## Why the child rule matters

In [the grammar language](../test-grammars/grammar.pg), all six rules from
`Clause` through `Clause5` return the Haskell type `Clause`. The parser throws
away parentheses when it reduces `'(' ,Clause ')'`. Looking up only the
child's type would always select `ppClause`. This loses the difference
between the two operands of
`Seq: Clause2 Clause3`.

| Tree or source | Rule required by the parent | Output |
| --- | --- | --- |
| `Seq (Seq A B) C` | Left child uses `Clause2`, which accepts `Seq` | `A B C` |
| `Seq A (Seq B C)` | Right child uses `Clause3`, which needs a group for `Seq` | `A ( B C )` |
| `Star (Alt A B)` | Operand uses `Clause5`, which needs a group for `Alt` | `( A \| B ) *` |
| `((A))` | A reference already fits `Clause5` | `A` |
| C expression `a - (b - c)` | Right operand of `Add` uses `MulExp` | `a - ( b - c )` |
| C expression `x ? a : (b = c)` | Last operand of `Cond` uses `CondExp` | `x ? a : ( b = c )` |

In [C](../tutorials/c-compiler/c.pg), the middle operand of the same conditional
accepts a full `Exp`. Assignment there needs no parentheses. The rule at each
field handles this asymmetry without a table of operator precedences.

## Compute a plan once per grammar

Work in [`GenPP.hs`](../GenPP.hs) on the `NormalGrammar` passed to `genPP`
after `fillConstructorNames`. Use two views of the same input.

1. Read individual `SyntaxRule`s from `getSyntaxRuleGroups` for the analysis.
   Union alternatives with the same rule name. The synthetic start rule and
   the user's start rule can share a name.
2. Continue to use `GenAST.normalRulesNamed` to emit each constructor body once.
   Its merged view alone cannot tell us which rule introduced a constructor.

For each data type, build a directed graph. A vertex is a **syntax rule**
returning that type. Inspect the clauses of each `STSeq` in `STAltOfSeq`.

| Normalized production in rule R | Meaning for the plan |
| --- | --- |
| Constructor-producing alternative K | R can print K directly at cost 0 |
| `[SSLifted s]` | Edge R → s with cost 0 |
| `[SSIgnore l, SSLifted s, SSIgnore r]` for literal `(` and `)` | Edge R → s with cost 1 |
| Any other lifted production | No inference for this production |

Use `needGenereateAlt` for the first row. A plain `SSId` can build a real
constructor even if its type is shared. Never treat it as a lift. Only add
edges between syntax rules of the same type. Confirm both delimiters with
`Grammar.literalTokenText` on fixed keyword rules. A fallback rule name from
`ignoreLiteral` is insufficient evidence. A production like `'(' Expr ')'`
already owns a constructor and prints its own parentheses.

Keep real pass-throughs in list proxies and synthesized type covers. Ignore
splice constructors via `isAntiConstructor` and identify synthetic start
wrappers by the exact dummy tokens in `getRuleToStartInfo`. Keep their existing
printer equations. This avoids assumptions about how many splice constructors
a type has or how [PR #167](https://github.com/prozak/rtk/pull/167) names them.

### Minimum number of pairs

Let `d[R,K]` be the fewest pairs needed to print constructor K in rule R.
An absent entry means there is no known derivation. Seed direct constructors
with zero. For each edge R → S of cost w, propagate every finite entry for S.

```text
d[R,K] = min(d[R,K], w + d[S,K])
```

[`groupingCosts`](../GenPP.hs) uses a set of pending entries ordered by
cost. The first time a pair of rule and constructor leaves the queue, its
cost is minimal. Skip subsequent visits. Zero-cost cycles terminate, and a
bare path always wins even if it passes through more rules. Skip groups without a
parenthesized lift. Once propagation finishes, keep only positive costs for
code generation.

For example, `Clause3 → Clause4 → Clause5 → Clause → Clause1 → Clause2`
reaches `Seq`. Only `Clause5 → Clause` adds parentheses, so the cost is one.
From `Clause2` the cost is zero. Two mandatory nested grouping productions
would cost two. The generator can emit that many literal pairs directly.

**Why this works.** A bare lift passes the same value through. A grouped
lift passes the same value through after consuming one pair. Following a
finite path gives a spelling accepted by that rule, provided each child
prints in its own required rule. The generated printer recurses only into
children. It never follows a cycle of grammar rules at runtime.

## Generate small helpers for affected rules

Both layouts use a shared generation-time lookup of type
`Map ID (Map ConstructorName Int)`, keyed by the required rule. Emit helpers
only for referenced rules with positive costs. Use stable rule and constructor
order. All maps stay in RTK. Generated code only needs constructor patterns
and literal tokens. Each rule can add at most one pattern per constructor
of its type. The helper tests the outer constructor once and prints the
subtree once.

For example, the right side of `Alt: Clause '|' Clause1` needs a helper
because `Clause1` accepts every ordinary clause constructor except `Alt`
without grouping. The flat printer emits these equations.

```haskell
ppClause (Alt _ x1 x2) = unwords [(ppClause x1), "|", (rtkAt_Clause1 x2)]

rtkAt_Clause1 :: Clause -> String
rtkAt_Clause1 x@Alt{} = unwords ["(", ppClause x, ")"]
rtkAt_Clause1 x = ppClause x
```

The corresponding block helper inserts tokens before layout runs.

```haskell
rtkAt_Clause1 :: Clause -> [PpItem]
rtkAt_Clause1 x@Alt{} = [PpTok "("] ++ layClause x ++ [PpTok ")"]
rtkAt_Clause1 x = layClause x
```

- **Separate the body from the entry point.** In this example `ppClause`
  already prints the unwrapped body. If the public entry rule itself requires
  grouping, give the body a separate name. The public function enters through
  the rule helper, and that helper always calls the body on the same value.
  This handles a start rule like `Root = '(' ,Inner ')' ;` with
  `Root: Inner = id ;` without recursion or double wrapping. Use the actual
  start rule, then the same-named rule for other types when present. A type
  with no corresponding entry rule retains its unconstrained body printer.
- **Resolve by rule at every child.** Share the lookup across `idExpr` and
  `blockPiece` for fields, and `elemPrinter` and `blockElemFun` for elements of
  lists and optionals. Preserve lexical leaf printing, ignored literals, list
  separators and indentation. An option desugared to two constructor arms
  already follows the field path. For a list such as `Terms = Term* ;`, use
  the normalized element rule. Its generated list proxy inherits the
  constraints of `Term` through a bare lift.
- **Keep a total fallback.** Zero-cost children print directly. A missing
  path retains the old rendering for unsupported lifts or hand-built trees
  outside that rule's language. Avoid redundant wildcard arms if all
  constructors were covered. No guessed parentheses or new runtime errors.

## Boundaries

This targets unambiguous precedence hierarchies with transparent literal
parentheses. It requires the lexer to recover the printed tokens. It cannot
recover discarded comments, invert arbitrary token conversions, resolve
ambiguous parses such as dangling `else`, or preserve every tree a Haskell
caller could construct. Other erased delimiters and assembly line layout
([#266](https://github.com/prozak/rtk/issues/266)) are separate work.

Flat `.pg` output also exposed a lexer bug. The old `regexplit` rule could
read the last backslash of `[\\]` and its closing bracket as one escape
when a later `]` appeared on the same line. Both lexers now consume each
backslash and the following character together. In `[\\][a]` this leaves
the first closing bracket free to end the class. In `[\]]` the first
bracket belongs to the class.

## Testing the design

The grouping discussion is in [#264](https://github.com/prozak/rtk/issues/264). Related issues cover
[printing the full grammar](https://github.com/prozak/rtk/issues/294),
[testing both layouts](https://github.com/prozak/rtk/issues/295)
and [character class boundaries](https://github.com/prozak/rtk/issues/204).

The [round-trip harness](../test-grammars/pp-roundtrip-test.hs) uses the
raw tree from `GrammarLexer.scanTokens` and `GrammarParser.parseGrammar`.
The normal pipeline's `cleanGrammarTokens` removes delimiters the printer
needs. The two layouts generate identically named `GrammarPP` modules, so
sharing a build directory can mask a difference between them. See the
[two-phase bootstrap](../BOOTSTRAP.md) for the snapshot procedure.

### Native checks

`make test-pp` builds and runs both layouts in separate directories. On
the baseline including #167, each passed the 196 clause combinations and
all 20 test and tutorial grammars. Each reparse produced an equal tree,
and a second print reproduced the first output exactly. Regenerating from
each printed `grammar.pg` reproduced `GrammarLexer.x`, `GrammarParser.y`
and `GrammarQQ.hs` byte for byte, along with each layout's own
`GrammarPP.hs`. The [grouping fixture](../test/pp-grouping.pg)
also exercises two mandatory pairs at the public entry, list elements,
optional fields and constructor-owned parentheses.

### Evidence from the design experiment

An independent Python model at revision `a3cc847` found 11 groups using
transparent parentheses across eight grammar files. It tried each of 14
ordinary clause constructors in each of 14 clause-valued child positions.
All 196 examples reparsed to the same tree. In 88 cases, omitting the
parentheses changed the tree or caused a parse failure. To reproduce this in
the native harness, start with one small tree per constructor, substitute
each tree into every single `Clause` field in turn, and wrap the resulting
clause in a grammar rule for parsing. Check syntax before normalization,
since some examples are legal only in lexical rules.

| Modeled grammar-language output | Files with equal trees |
| --- | ---: |
| Flat behavior at `a3cc847` | 9/19 |
| Grouping alone | 17/19 |
| Grouping plus rule breaks | 19/19 |
| Grouping plus atomic escape handling, still flat | 19/19 |

The model reads source productions and approximates lexing and rule breaks.
The model does not establish how the normalized grammar, generated Haskell
and actual Alex and Happy output behave.
