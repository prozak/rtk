# Java Test Suite

Testing the RTK Java grammar against real-world Java 8 codebases.

## Quick Start

The corpus runner and failure analyzer both require **Bash 4 or later** for
associative arrays ([#232](https://github.com/prozak/rtk/issues/232)). If
`bash --version` reports 3.2 on macOS, select a newer Bash in the terminal
where you run `make`:

```bash
brew install bash
export PATH="$(brew --prefix bash)/bin:$PATH"
bash --version
```

```bash
# 1. Clone and build RTK
git clone <repo-url>
cd rtk
make build

# 2. Initialize test suites (git submodules)
git submodule update --init --recursive

# 3. Run the same parsing checks as CI
make test-parse-commons-lang-all

# 4. Analyze failures
make analyze-failures DIR=test-results/commons-lang-parse-main
```

## Test Suites

### Apache Commons Lang
- **Location**: `test-suites/commons-lang`
- **Files**: 259 main source files, 267 test files
- **Version**: Java 8 compatible (3.19.0+)
- **Description**: High-quality utility library testing core Java features

## Usage

### Run Tests

```bash
# Parse all files and fail on regressions
make test-parse-commons-lang-all

# Explore all failures, including known ones (any failure exits nonzero)
make test-suite-commons-lang           # Main sources (259 files)
make test-suite-commons-lang-all       # All sources (526 files)

# Lexical parsing tests (required - fails on errors)
make test-lex-commons-lang             # Main sources (259 files)
make test-lex-commons-lang-all         # All sources (526 files)

# Analyze failures
make analyze-failures DIR=test-results/commons-lang-parse-main
```

### Test Scripts

- **test-java-suite.sh** runs the corpus with Bash 4 or later.
  - `--blacklist FILE` skips the listed paths.
  - `--expect-failures FILE` tests the listed paths and reports any that now pass.
  - `--lex-only` checks tokenization alone.
  - The default driver uses `java-main --check-only` to evaluate the entire
    syntax tree without printing it. Run `test-out/java-main <file.java>`
    to inspect the tree for one file.
- **analyze-failures.sh**: Categorizes errors and generates reports

### Adding New Test Suites

```bash
# 1. Add as git submodule
git submodule add <url> test-suites/<name>

# 2. Add Makefile target
test-suite-<name>: test-out/java-main
	./test-java-suite.sh test-suites/<name>/src/main/java test-results/<name>

# 3. Update .PHONY
.PHONY: test-suite-<name>
```

## Test Results Format

Results are saved to `test-results/<suite-name>/`:
```
test-results/commons-lang-parse-main/
├── report.txt              # Summary statistics
├── succeeded/              # Successful parses
│   └── list.txt
└── failed/                 # Failed parses
    ├── list.txt
    └── [files].java.err
```

## CI Integration

### Lexical Parsing Tests (Required)

Lexical parsing tests run as **required** tests in CI and will fail the build if errors occur:
```yaml
run_test "Apache Commons Lexical Tests" "make test-lex-commons-lang-all"
```

This ensures that the Java lexer can tokenize all Apache Commons Java files without errors.

### Full Parsing Tests (Required)

`make test-parse-commons-lang-all` parses the main and test sources once
each. The reports in `test-results/commons-lang-parse-{main,tests}/` include
known failures so the totals show coverage across the entire corpus.

An unlisted failure fails the job. When a listed file starts passing,
remove its path from [the main list](../test-suites/commons-lang-parser-blacklist.txt)
or [the test list](../test-suites/commons-lang-parser-blacklist-tests.txt).
Both lists describe the remaining grammar limitations.
