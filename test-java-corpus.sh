#!/usr/bin/env bash
# Exercise the quiet parser and the corpus gate without the submodule.
set -euo pipefail

tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT
mkdir "$tmp/src"
unset JAVA_PARSER
echo 'class A {}' > "$tmp/src/A.java"
echo 'class B { int = 1; }' > "$tmp/src/B.java"
echo 'B.java' > "$tmp/known"

test-out/java-main --check-only "$tmp/src/A.java" > "$tmp/out"
test ! -s "$tmp/out"
test-out/java-main "$tmp/src/A.java" > "$tmp/out"
grep -q 'Parsed Java AST' "$tmp/out"

# This file lexes successfully but the parser must reject it.
test-out/java-main --lex-only "$tmp/src/B.java" > /dev/null
./test-java-suite.sh --expect-failures "$tmp/known" "$tmp/src" "$tmp/first" > "$tmp/log"
grep -q 'Expected failures: 1' "$tmp/first/report.txt"
grep -q 'line ' "$tmp/first/failed/B.java.err"
./test-java-suite.sh --blacklist "$tmp/known" "$tmp/src" "$tmp/skipped" > "$tmp/log"
grep -qx 'B.java' "$tmp/skipped/blacklisted.txt"
test ! -s "$tmp/skipped/failed/list.txt"

# The number of failures is unchanged. The failing file has changed.
echo 'class A { int = 1; }' > "$tmp/src/A.java"
echo 'class B {}' > "$tmp/src/B.java"
if ./test-java-suite.sh --expect-failures "$tmp/known" "$tmp/src" "$tmp/second" > "$tmp/log"; then
    echo "A new parse failure must fail the corpus check" >&2
    exit 1
fi
grep -q 'Now passes: B.java' "$tmp/log"
grep -q 'Unexpected failure: A.java' "$tmp/log"
grep -q 'Unexpected failures: 1' "$tmp/second/report.txt"

# These paths used to share a_b_C.java.err. Fail on different lines so
# two copies of the same diagnostic cannot pass the check.
mkdir -p "$tmp/paths/a_b" "$tmp/paths/a"
echo 'class C { int = 1; }' > "$tmp/paths/a_b/C.java"
printf 'class b_C {\n int = 2; }\n' > "$tmp/paths/a/b_C.java"
printf '%s\n' a_b/C.java a/b_C.java > "$tmp/known"
results="$tmp/collisions"
./test-java-suite.sh --expect-failures "$tmp/known" "$tmp/paths" "$results" > "$tmp/log"
for path in a_b/C.java a/b_C.java; do
    grep -Fxq "$path" "$results/report.txt"
    grep -Fxq "$path" "$results/failed/list.txt"
done
errors=("$results"/failed/*.err)
test "${#errors[@]}" -eq 2
grep -q 'line 1,' "$results/failed/a_b%2FC.java.err"
grep -q 'line 2,' "$results/failed/a%2Fb_C.java.err"
./analyze-failures.sh "$results" > "$tmp/analysis"
grep -Eq 'Unexpected token +: +2 files' "$tmp/analysis"

echo "Java corpus runner tests passed."
