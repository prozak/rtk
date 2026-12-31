# Let's Build a Compiler — with RTK

An implementation of Jack Crenshaw's classic tutorial
["Let's Build a Compiler"](https://compilers.iecc.com/crenshaw/) (1988-1995)
where the hand-rolled recursive descent parser — the bulk of the tutorial's
code — is replaced by an RTK grammar, and the later passes work on the
generated AST with quasi-quotation pattern matching and antiquote splices.

Crenshaw's compiler is single-pass by design: it emits code *while* parsing
and never builds a syntax tree. This project deliberately departs from that:
the grammar produces an AST, and what the tutorial does in seven chapters of
scanner/parser mechanics (parts 2-3, 6-7, 11-12) collapses into one `.pg`
file. The freed-up AST is what enables the pieces the original can't do,
like source-to-source rewrites written in concrete syntax.

## Status: milestone 0 (tutorial parts 2-4)

| File | Role |
|------|------|
| `calc.pg` | The expression/assignment language of parts 2-3 as an RTK grammar: precedence cascade, unary minus, parentheses, `{ }` comments |
| `TestQQ.hs` | Part 4's interpreter in miniature, written entirely with QQ patterns, plus the full quasi-quotation feature checklist (construction, scalar/list splices, pattern matching, whole-list binders) |

```sh
cd ../.. && cabal build      # build the RTK toolchain first
cd tutorials/lets-build-a-compiler
make test
```

## Contributing

See the [open calculator and TINY issues](https://github.com/prozak/rtk/issues?q=is%3Aissue+is%3Aopen+in%3Abody+%22tutorials%2Flets-build-a-compiler%22)
for upcoming milestones and their prerequisites.

## RTK idioms this tutorial leans on

- **Precedence cascades**: every level (`Expr`/`Term`/`Factor`) shares one
  AST type and chains down with a `,`-lifted pass-through, so there are no
  wrapper constructors and `[expr| $e1 + $e2 |]` pattern-matches any
  addition node regardless of nesting depth.
- **Quoter vs. shortcut naming**: the quasi-quoter is the lowercased *type*
  name (`[expr| ... |]`, `[stmt| ... |]`); `@shortcuts` declarations only
  control how `$`-variable prefixes resolve (`$e1` → `Expr`, `$body` →
  `StmtList`).
- **Elements and lists** use separate rules. `$s1` binds one `Stmt` and
  `$body` binds a `[Stmt]`, regardless of rule order. The pattern
  `print($e1, $e2)` matches exactly two arguments, while
  `print($ExprList:args)` binds the entire argument list.
- **Leaf destructors**: token payloads can't be bound by antiquotes, so
  literals go through one hand-written accessor (`litVal`) over the
  generated constructor; everything else is QQ.
