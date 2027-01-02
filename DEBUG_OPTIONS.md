# RTK Debug Options

This document describes all debugging options available in RTK (Rewrite Toolkit) to simplify grammar development and debugging.

## Usage

```bash
rtk <grammar-file> <output-dir> [OPTIONS]
```

## Front-End Selection

By default RTK parses grammars with its **self-hosted front end**: the
lexer/parser RTK generated from `test-grammars/grammar.pg` (the authoritative
definition of the grammar language), compiled from the checked-in snapshot in
`test/golden/grammar/`. The pipeline computes directly over that generated
AST (the reference front end builds the very same AST), and everything after
parsing is the same shared pipeline, so the generated files are
byte-identical whichever front end parsed the grammar. See `BOOTSTRAP.md`.

### `--use-generated`
Explicitly select the self-hosted front end. This is the default, so the flag
is a no-op kept for compatibility and for being explicit in scripts.

### `--use-handwritten`
Parse the grammar with the hand-written reference `Lexer.x`/`Parser.y`
instead. The reference front end exists as the oracle for the self-hosting
equivalence harness; output artifacts are identical to the default's.

**Example:**
```bash
rtk test-grammars/grammar.pg test-out                    # generated (default)
rtk --use-handwritten test-grammars/grammar.pg test-out  # reference
```

**Notes:** lexical and parse errors carry a structured `FILE:LINE:COL:`
prefix under both front ends (parse-error *wording* differs slightly: the
generated parser renders tokens generically). Both front ends scan once and share the
result with token output, rule tracing and parsing. `--debug-tokens`
shows the raw tokens in the selected lexer's own representation.

## Pipeline Stage Inspection Options

### `--debug-tokens` / `-t`
Print all tokens after lexical analysis.

**Example:**
```bash
rtk test-grammars/java.rtk test-out --debug-tokens
```

**Output:** Pretty-printed list of tokens with counts.

### `--debug-parse` / `-p`
Print the parsed grammar (the generated AST) after parsing.

**Example:**
```bash
rtk test-grammars/java.rtk test-out --debug-parse
```

**Use case:** Verify parser correctly interprets grammar rules.

### `--debug-string-norm`
Print grammar before and after string literal normalization.

**Example:**
```bash
rtk test-grammars/java.rtk test-out --debug-string-norm
```

**Use case:** Debug string literal handling issues.

### `--debug-clause-norm`
Print NormalGrammar after clause normalization.

**Example:**
```bash
rtk test-grammars/java.rtk test-out --debug-clause-norm
```

**Use case:** Understand how complex clauses are simplified.

### `--debug-constructors` / `-c`
Print grammar after constructor name generation.

**Example:**
```bash
rtk test-grammars/java.rtk test-out --debug-constructors
```

**Use case:** Verify constructor naming, debug name collisions.

## Output Stage Inspection Options

### `--debug-parser-spec`
Print generated Happy parser specification (`.y` file content).

**Example:**
```bash
rtk test-grammars/java.rtk test-out --debug-parser-spec > java-parser.y
```

**Use case:** Debug parser conflicts, understand generated parser.

### `--debug-lexer-spec`
Print generated Alex lexer specification (`.x` file content).

**Example:**
```bash
rtk test-grammars/java.rtk test-out --debug-lexer-spec > java-lexer.x
```

**Use case:** Debug lexer rules, verify token definitions.

### `--debug-qq-spec`
Print generated quasiquoter code (`.hs` file content).

**Example:**
```bash
rtk test-grammars/java.rtk test-out --debug-qq-spec
```

**Use case:** Debug quasiquoter generation issues.

### `--debug-pp-spec`
Print generated pretty-printer code (`<Name>PP.hs` content) without writing
the file. Implies generation of the printer for the dump only.

**Example:**
```bash
rtk test-grammars/p.pg test-out --debug-pp-spec
```

**Use case:** Inspect the generated `pp<Type>` functions for a grammar.

## Token filters

Choose at most one of the following options when generating a parser.
Both keep `scanTokens` and `alexScanTokens` raw. The generated parser
applies the filter once, so callers still use `scanTokens src >>= parseTrees`
for the [Trees grammar](test/layout/trees.pg). Expression and pattern
quasiquotes apply the same filter to the body after expanding shortcuts.
The filter sees the original source positions, even after a shorthand
splice such as `$e`. RTK adds the internal start and end markers afterwards,
so they cannot shift the first token or keep a block open.

### `--layout=KEYWORD[,KEYWORD...]`

```sh
rtk --layout=do,where test/layout/trees.pg gen
```

Keep the layout keywords and the three literals `{`, `;` and `}` in the
grammar. RTK resolves them to token constructors at generation time.
The generated parser imports [RTKLayout](RTKLayout.hs). Compile that
base-only module alongside the generated code or depend on the `rtk`
library. The lexer should skip whitespace, including line endings.

For example, these lines parse as `do { a ; where { b ; c } ; d }`.

```text
do
  a
  where
    b
    c
  d
```

- After a keyword, a literal `{` starts an explicit block. Its separators
  and closing brace must be written out. A nested keyword can start a
  new indented block inside it.
- Otherwise the first item sets the block's column. Another token starting
  a later line at that column starts a sibling. Deeper indentation continues
  the current item. A nested implicit block must start farther right.
- Dedenting closes implicit blocks. An explicit closing brace closes any
  intervening implicit blocks. End of input closes all remaining implicit
  blocks. Inserted tokens take the position of the following token or EOF.
- The filter uses token positions only. It does not infer top-level blocks
  or consult the parser to end a block before a same-line token such as
  `in`. Use explicit braces in those cases.

With `--layout`, a request for `--pp-layout=block` produces flat output
with explicit delimiters. The generated printer includes a note explaining
the fallback.

### `--token-filter=MODULE`

Supply a Haskell module exporting `filterTokens :: [PosToken] -> [PosToken]`.
Import the generated lexer for its token types. The parser imports your
module, so importing the parser from the filter would create a cycle.
Preserve positions and the single final `EndOfFile` token.

```sh
rtk --token-filter=Filter test/layout/trees.pg gen
```

See [Filter.hs](test/layout/Filter.hs) and its [compiled test](test/layout/Custom.hs).
The filter runs for every ordinary parse and when GHC compiles a quote.
For a custom filter that changes whitespace semantics, select the printer
layout explicitly. RTK cannot infer such behavior from a module name.

Library callers should pass the same `Syntax.TokenFilter` value to
`genXWithFilter`, `genYWithFilter`, `genQWithFilter` and `genPPWithFilter`.
The existing `genX`, `genY`, `genQ` and `genPP` use `NoFilter`. Run `make test-layout` to
build and exercise both options.

## Optional Generators

### `--generate-pp`
Also write `<Name>PP.hs`, a pretty-printer over the AST RTK generates for the
grammar (the "emit" third of "Rewrite ToolKit"). Off by default: without this
flag the output is exactly the usual `<Name>Lexer.x` / `<Name>Parser.y` /
`<Name>QQ.hs`, byte-for-byte unchanged.

The generated module depends only on `base` (it imports its grammar's
`<Name>Parser` AST types and `Data.List`). It defines one `pp<Type>` per
rule-group type; for the start type that is the printer you call on a parsed
AST.

Both layouts infer parentheses from the grammar. A bare lift such as
`,Term` passes a value through unchanged. A lift such as `'(' ,Expr ')'`
does the same while consuming one pair of parentheses. Within a shared
AST type, the printer chooses the fewest such pairs needed to fit each
child into its parent's rule. This preserves the grouping in `(A | B)*`
and `A (B C)` in the grammar language. If `'(' Expr ')'` builds its own
constructor, that constructor's printer emits the delimiters directly.

The parser discards fields marked with `!` and separators after `~`.
Both layouts can reconstruct a literal such as `','` or a named token
defined by a single literal, such as `comma = ',' ;`. For other spellings,
`--generate-pp` and `--debug-pp-spec` report the rule and symbol that
would lose text. For example, keep `ident` as a field by removing `!`
from `!ident`. If `sep = ',' | ';' ;`, use a fixed separator in
`Items = Item+ ~ ',' ;` or store the choice in the tree.
Lexer `Ignore:` rules and generation without a printer are unaffected.

The target is `parse (print ast) == ast`. Check this on your own inputs,
especially for ambiguous grammars, other discarded delimiters or token
conversions that lose the original spelling. Ignored comments and original
spacing are lost. Run `make test-pp` to exercise both layouts on RTK's
[round-trip corpus](test-grammars/pp-roundtrip-test.hs).

**Example:**
```bash
rtk test-grammars/p.pg test-out --generate-pp   # also writes test-out/PPP.hs
```

### `--pp-layout=flat|block`
Choose the pretty-printer's layout (only meaningful with `--generate-pp` or
`--debug-pp-spec`).

- `flat` (default) separates tokens with spaces and adds no indentation.
- `block` — indents and line-breaks bracket-structured languages so output
  reads like hand-written source. Indentation comes purely from *block lists*
  (statement/declaration lists), so the `{` `}` / `begin` `end` delimiters
  need no special handling and a grammar with no block lists degrades to flat.

Block mode puts each item of a `;`-separated list on its own line. For
lists without a separator, it looks for a `;` in an element constructor
or in a rule that the constructor wraps as its only symbol. For example,
the C grammar's `BlockItem` wraps a `Statement` or a `Declaration`, so
both kinds of item get indented. Comma-separated lists stay inline.

The generated layout engine assumes that whitespace between tokens does
not affect the parse. Preambles may run together.

**Example:**
```bash
rtk tutorials/c-compiler/c.pg out --generate-pp --pp-layout=block
```

## Analysis and Statistics Options

### `--stats` / `-s`
Print comprehensive compilation statistics.

**Example:**
```bash
rtk test-grammars/java.rtk test-out --stats
```

**Output:**
```
Grammar Statistics:
  - Rules: 127
  - Syntax rule groups: 15
  - Lexical rules: 42
  - Proxy rules: 8
  - Auto-generated constructors: 234
```

### `--analyze-conflicts`
Analyze grammar for potential parser conflicts.

**Example:**
```bash
rtk test-grammars/java.rtk test-out --analyze-conflicts
```

**Use case:** Proactively identify grammar issues before compilation.

### `--show-rule-graph`
Show one row per syntax rule. Rules sharing an AST type have distinct
edges. Lifted and ignored symbols, list elements and separators all count.
The second section lists generated rules, including the rules RTK adds
for nested clauses, lists and shared types. Quasiquote markers and splice
alternatives are excluded.

**Example:**
```bash
rtk test-grammars/i14.pg test-out --show-rule-graph
```

**Output:** Text representation showing which rules reference which.

### `--list-rules`
List all rule names by category.

**Example:**
```bash
rtk test-grammars/java.rtk test-out --list-rules
```

**Output:** Organized list of syntax rules, lexical rules, and macros.

## Selective Debug Options

### `--debug-rule=RULENAME`
Trace a single rule through the transformation pipeline. After each stage
(tokens, parse, string normalization, clause normalization, constructor
fill) only that rule's representation is printed instead of a full-grammar
dump. Where `--expand-rule` shows a rule's *final* expanded form, this flag
shows its *evolution* — e.g. string normalization rewriting literals into
`!tok_*` references, or clause normalization adding generated rules to the
rule's group.

If the rule is missing at some stage, the trace says so and lists up to
five case-insensitive near matches present at that stage (normalization
renames things — `Rule_N`, `ListElem_*`, `tok_*`). A rule that matches at
no stage at all fails the run with exit code 1, so typos are caught in
scripts. Both front ends trace the line and column of each matching
identifier. Use `--debug-stage lex` to see those positions even when the
grammar has a syntax error.

**Example:**
```bash
rtk test-grammars/grammar.pg test-out --debug-rule=Clause
```

**Output (abridged):**
```
======================================================================
  RULE TRACE: 'Clause' - Tokens
======================================================================
Mentioned 12 time(s) in the token stream:
  line 33, column 36: Id "Clause"
  line 46, column 1: Id "Clause"
  ...

======================================================================
  RULE TRACE: 'Clause' - After Parse
======================================================================
-- Rule 'Clause' (line 46, column 1)
RuleWithOptions
  (RtkPos (AlexPn ...))
  [ Shortcuts (RtkPos ...) [ Ident (RtkPos ...) "cl" ] ]
  (RuleSimple
     (RtkPos ...)
     (Ident (RtkPos ...) "Clause")
     (Alt
        (RtkPos ...)
        (Labeled (RtkPos ...) (Ident (RtkPos ...) "Alt")
           (Seq (RtkPos ...)
              (Seq (RtkPos ...) (Ref ... "Clause") (Lit ... "|"))
              (Ref ... "Clause1")))
        (Lifted (RtkPos ...) (Ref ... "Clause1"))))
-- Rule 'Clause1' (line 53, column 1)  [matches via its 'Clause' data type]
...

======================================================================
  RULE TRACE: 'Clause' - After String Normalization
======================================================================
-- Rule 'Clause' (line 46, column 1)
...
     (Alt
        (RtkPos ...)
        (Labeled ... "Alt"
           (Seq ...
              (Seq ... (Ref ... "Clause")
                       (Ignored ... (Ref ... "tok__pipe__11")))  -- was Lit "|"
              (Ref ... "Clause1")))
        ...)
...

======================================================================
  RULE TRACE: 'Clause' - After Clause Normalization
======================================================================
  Clause (6 rules)
    - Clause5: 6 alternatives
    - Clause4: 6 alternatives
    - Clause3: 3 alternatives
    - Clause2: 2 alternatives
    - Clause1: 2 alternatives
    - Clause: 2 alternatives
SyntaxRuleGroup
  { getSDataTypeName = "Clause"
  , getSRules =
      [ SyntaxRule
          { getSRuleName = "Clause5"
          , getSClause =
              STAltOfSeq
                { getAltOfSeq =
                    [ STSeq "Anti_Clause" [ SSId "qq_Clause" ]
                    , ... ] } }
      , ... ] }

======================================================================
  RULE TRACE: 'Clause' - After Constructor Fill
======================================================================
  ...same group; named alternatives keep their labels and the unnamed
  (here: lifted) ones get generated names filled in:
                    [ STSeq "Anti_Clause" [ SSId "qq_Clause" ]
                    , STSeq
                        "Ctr__Clause__0"
                        [ SSIgnore "tok__lparen__7"
                        , SSLifted "Clause"
                        , SSIgnore "tok__rparen__8"
                        ]
                    , STSeq "Ref" [ SSId "Name" ]
                    , STSeq "Lit" [ SSId "StrLit" ]
                    , ... ]
```

**Use case:** Deep-dive debugging of problematic rules.

### `--debug-stage=STAGE`
Stop after a specific stage and dump state.

**Stages:** `lex`, `parse`, `string-norm`, `clause-norm`, `fill-names`, `gen`

With either front end, `--debug-stage lex` scans through EOF and exits
before parsing or writing generated files. Lexical errors still exit 1.
Use `--debug-stage parse` to check grammar syntax as well.

**Example:**
```bash
rtk test-grammars/java.rtk test-out --debug-stage=clause-norm
```

**Use case:** Incremental debugging of transformation pipeline.

## Validation Options

### `--validate-grammar`
Run validation checks without generating output files.

**Checks:**
- Undefined rule references, including list separators, with the names of the rules that use them
- Duplicate constructor names
- Unused rules
- Ambiguous patterns

**Example:**
```bash
rtk test-grammars/java.rtk test-out --validate-grammar
```

### `--unused-rules`
List source syntax rules unreachable from the ordinary parser start.
Reachability follows generated helpers and shared-type rules, including
lifted references. A quoter entry point alone does not make a rule live.
For example, `i14.pg` reaches both `Circle` and `Square` through `Shape`,
but only the `Label` quoter can reach `Note`. Expect `Note` in the report.

**Example:**
```bash
rtk test-grammars/i14.pg test-out --unused-rules
```

**Use case:** Grammar cleanup.

### `--check-left-recursion`
Detect left-recursive rules that might cause issues.

**Example:**
```bash
rtk test-grammars/java.rtk test-out --check-left-recursion
```

### `--suggest-shortcuts`
Analyze grammar and suggest common patterns for `@shortcuts`.

**Example:**
```bash
rtk test-grammars/java.rtk test-out --suggest-shortcuts
```

**Use case:** Optimize repetitive patterns.

### `--expand-rule=RULENAME`
Expand a syntax rule such as `Clause3` or a type such as `Clause`.
A type name includes all its declared rules, even when one has the
same name as the type. RTK prints each reachable normalized production
once, marks repeated visits with a back-reference and leaves lexical
symbols unexpanded. An unknown name exits 1 before code generation.

**Example:**
```bash
rtk test-grammars/grammar.pg test-out --expand-rule=Clause3
rtk test-grammars/grammar.pg test-out --expand-rule=Clause
```

**Use case:** Understand complex nested rules.

## Output Format Options

Debug output is always pretty-printed. (An earlier `--debug-format` option
offered a `compact` mode that merely stripped newlines into an unreadable
single line, and at one point advertised never-implemented `json`/`tree`
modes that silently fell back to pretty; the option was removed rather than
kept as a one-value choice.)

### `--debug-color`
Enable colored output for better readability (enabled by default).

**Example:**
```bash
rtk test-grammars/java.rtk test-out --stats --debug-color
```

## Performance and Profiling Options

### `--profile-stages`
Show timing for each compilation stage.

**Example:**
```bash
rtk test-grammars/java.rtk test-out --profile-stages
```

**Output:**
```
Stage Timings:
  Lexical Analysis:    12ms
  Parsing:             45ms
  String Normalization: 3ms
  Clause Normalization: 127ms
  Constructor Fill:     8ms
  Code Generation:     89ms
  Total:              284ms
```

Each stage result is forced to normal form while being timed, so the
reported durations reflect the work of that stage rather than work
deferred by lazy evaluation.

## Common Workflows

### Quick Grammar Validation
```bash
rtk grammar.rtk out --validate-grammar --stats
```

### Debug Parser Conflicts
```bash
rtk grammar.rtk out --analyze-conflicts --debug-parser-spec
```

### Performance Optimization
```bash
rtk grammar.rtk out --profile-stages
```

### Complete Grammar Analysis
```bash
rtk grammar.rtk out --stats --list-rules --show-rule-graph --unused-rules --check-left-recursion
```

### Deep Debugging a Specific Rule
```bash
rtk grammar.rtk out --debug-rule=myRule --expand-rule=myRule
```

## Tips

1. **Start with `--stats`** to get a quick overview of your grammar
2. **Use `--validate-grammar`** early to catch common mistakes
3. **Combine options** for comprehensive analysis: `--stats --analyze-conflicts --unused-rules`
4. **Use `--debug-stage`** for incremental debugging when the full pipeline is slow
5. **Redirect output** to files for large grammars: `rtk grammar.rtk out --debug-parse > parse-output.txt`

## Implementation Status

All options documented above are fully implemented. Earlier placeholder
options that were advertised but never implemented (`--compare-stages`,
`--memory-stats`, `--debug-output-dir`, `--debug-log`, `--interactive`,
and the whole `--debug-format` option with its `json`/`tree`/`compact`
formats) have been removed from the CLI; they can be reintroduced together
with real implementations, as `--debug-rule` has been.

## See Also

- Main README for general RTK usage
- Grammar syntax documentation
- Examples in `test-grammars/` directory
