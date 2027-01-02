#!/usr/bin/env bash
# Keep running after a failed test, then fail the job after reporting all results.
set -euo pipefail

failed=0
results=()

run_test() {
    local name=$1 result
    shift
    echo "::group::$name"
    if "$@"; then
        result=PASS
    else
        result=FAIL
        failed=1
    fi
    echo "::endgroup::"
    echo "$name: $result"
    results+=("| $name | $result |")
}

case "${1:-}" in
    core)
        run_test "Cabal Test Suites" make test
        # Group parallel output by grammar on CI. macOS Make 3.81 lacks --output-sync.
        run_test "Golden Compile Gate" make -j4 ${GITHUB_ACTIONS:+--output-sync=target} test-compile-goldens
        run_test "Bootstrap snapshots" ./test-installed-bootstrap.sh "$(cabal list-bin rtk:exe:rtk)" .
        run_test "Base Grammar Test" make test-grammar
        run_test "Grammar Rewrite" make test-grammar-rewrite
        run_test "Layout and Token Filters" make test-layout
        run_test "Haskell Tokens and Quasiquotes" make test-haskell-qq
        run_test "Java QQ Tests" make test-java-qq
        run_test "Java QQ Rewrite Recipe" make test-java-rewrite
        run_test "BPF to Rust Rewrites" make test-bpf-rewrite
        run_test "Issue 14 QQ Tests" make test-i14-qq
        run_test "P QQ Pattern Matching Tests" make test-p
        run_test "Incremental generation" bash test-generation.sh
        run_test "PP Round-Trip Tests" make test-pp
        run_test "Automated Debug Options" make test-debug-options
        ;;
    corpus)
        run_test "Java Test Suite" make test-all-java
        run_test "Java Lexer Golden Tests" make test-lex-java
        run_test "Apache Commons Lexical Tests" make test-lex-commons-lang-all
        run_test "Apache Commons Parser Tests" make test-parse-commons-lang-all
        ;;
    *)
        echo "Usage: $0 {core|corpus}" >&2
        exit 2
        ;;
esac

printf '%s\n' "| Test | Result |" "| --- | --- |" "${results[@]}" |
    tee -a "${GITHUB_STEP_SUMMARY:-/dev/null}"
exit "$failed"
