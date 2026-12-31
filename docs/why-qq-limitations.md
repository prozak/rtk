# Java quasi-quotation in RTK

RTK's Java quasiquoters support construction, pattern matching and
anti-quotation (splicing). The same Java syntax can match a subtree on
the left of a Haskell equation and build its replacement on the right.

```haskell
{-# LANGUAGE QuasiQuotes #-}

import qualified JavaQQ as J
import qualified JavaParser as JP

yoda :: JP.Expression -> JP.Expression
yoda [J.expression| $Expression:x == null |] = [J.expression| null == $Expression:x |]
yoda [J.expression| $Expression:x != null |] = [J.expression| null != $Expression:x |]
yoda e = e
```

In each pattern, `$Expression:x` binds the operand to `x`. In the result,
it inserts that same AST into the new comparison. The [Java rewrite
walkthrough](java-quasi-quotation-tests.md#rewriting-parsed-java-qq-patterns--syb)
shows how to apply `everywhere (mkT yoda)` to a whole block.

## Which operands match?

The [Java grammar](../test-grammars/java.pg) has several precedence levels
that share the `Expression` type. RTK places the splice at
`PrimaryNoPostfix`, at the bottom of that chain. Identifiers, method calls
and parenthesized expressions can match there. An unparenthesized sum
forms higher in the chain, so it falls through to `yoda e = e`.

| Input | Result |
| --- | --- |
| `name == null` | `null == name` |
| `cursor != null` | `null != cursor` |
| `getName() == null` | `null == getName()` |
| `a + b == null` | `a + b == null` (unchanged) |

Run `make test-java-rewrite` from the repository root to check these
[cases](../test-grammars/java-rewrite-test.hs). The test also counts
comparisons with `null` on the right in the sample block. It finds two
before the rewrite and zero afterward.

## Metavariable names and literal dollar signs

Use `$Type:name` to specify the type explicitly. RTK expands shorthand
using the longest matching shortcut prefix, so `$expression1` becomes
`$Expression:expression1`. If no prefix matches, the error lists the
available shortcuts. For repeated elements, see [scalar and list
metavariables](java-quasi-quotation-tests.md#scalar-vs-list-metavariables).

The generated [`replaceAllPatterns`](../GenQ.hs) function expands shorthand
before the Java lexer runs, even inside string literals. Write `$$name` to
keep the literal text `$name`. This example produces a Java string containing
`price: $total`.

```haskell
priceExpr = [J.expression| "price: $$total" |]
```

Each `$$` pair before a shorthand metavariable contributes one literal
`$`. For example, `$$$x` leaves a literal `$` followed by the expansion
of `$x` when the grammar defines that shortcut. A lone dollar sign in
`"cost: $"` needs no escape.

Run `make test-java-qq` to check [literal dollar signs and splices in
the same quote](../test-grammars/java-qq-test.hs).

## History

Early versions of the Java grammar rejected splices in expressions such
as `$expression1 + $expression2`. The [hierarchical grammar fix](https://github.com/prozak/rtk/commit/fe0ccd81fb8bb56e71a6a13a000ca15e17112566)
enabled pattern matching and splicing across precedence levels. The
current implementation in [`computeQQAttachPoints`](../Normalize.hs)
chooses where to place splices to avoid duplicate parser reductions.
