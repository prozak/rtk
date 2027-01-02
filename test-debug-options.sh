#!/bin/bash

# Comprehensive test script for all RTK debug options
# Tests each option to ensure it produces expected output
# Note: set -e is NOT used so all tests run even if some fail

GRAMMAR="test-grammars/grammar.pg"
OUT_DIR="test-out"
RTK_EXEC="cabal exec rtk --"

# Colors for output
GREEN='\033[0;32m'
RED='\033[0;31m'
YELLOW='\033[1;33m'
NC='\033[0m' # No Color

passed=0
failed=0

# Function to run a test
test_option() {
    local test_name="$1"
    local option="$2"
    local expected_pattern="$3"

    echo -n "Testing $test_name... "

    # Run rtk with the option and capture output
    if output=$($RTK_EXEC "$GRAMMAR" "$OUT_DIR" $option 2>&1); then
        # Check if expected pattern is in output
        if echo "$output" | grep -q "$expected_pattern"; then
            echo -e "${GREEN}PASS${NC}"
            ((passed++))
            return 0
        else
            echo -e "${RED}FAIL${NC} - Expected pattern '$expected_pattern' not found in output"
            ((failed++))
            return 1
        fi
    else
        echo -e "${RED}FAIL${NC} - Command failed with exit code $?"
        ((failed++))
        return 1
    fi
}

# Function to test an option that must fail (non-zero exit) with a pattern
test_option_fails() {
    local test_name="$1"
    local option="$2"
    local expected_pattern="$3"

    echo -n "Testing $test_name... "

    # Run rtk with the option and capture output (expecting failure)
    if output=$($RTK_EXEC "$GRAMMAR" "$OUT_DIR" $option 2>&1); then
        echo -e "${RED}FAIL${NC} - Expected non-zero exit code"
        ((failed++))
        return 1
    fi

    if echo "$output" | grep -q "$expected_pattern"; then
        echo -e "${GREEN}PASS${NC}"
        ((passed++))
        return 0
    else
        echo -e "${RED}FAIL${NC} - Expected pattern '$expected_pattern' not found in output"
        ((failed++))
        return 1
    fi
}

# Function to test an option whose output must contain several patterns
test_option_multi() {
    local test_name="$1"
    local option="$2"
    shift 2

    echo -n "Testing $test_name... "

    if ! output=$($RTK_EXEC "$GRAMMAR" "$OUT_DIR" $option 2>&1); then
        echo -e "${RED}FAIL${NC} - Command failed with exit code $?"
        ((failed++))
        return 1
    fi

    local pattern
    for pattern in "$@"; do
        if ! echo "$output" | grep -qF "$pattern"; then
            echo -e "${RED}FAIL${NC} - Expected pattern '$pattern' not found in output"
            ((failed++))
            return 1
        fi
    done

    echo -e "${GREEN}PASS${NC}"
    ((passed++))
    return 0
}

# Function to test option with file output
test_option_file() {
    local test_name="$1"
    local option="$2"
    local check_file="$3"

    echo -n "Testing $test_name... "

    # Clean up old output file
    rm -f "$check_file"

    # Run rtk with the option
    if $RTK_EXEC "$GRAMMAR" "$OUT_DIR" $option > "$check_file" 2>&1; then
        # Check if file was created and has content
        if [ -f "$check_file" ] && [ -s "$check_file" ]; then
            echo -e "${GREEN}PASS${NC}"
            ((passed++))
            return 0
        else
            echo -e "${RED}FAIL${NC} - Output file empty or not created"
            ((failed++))
            return 1
        fi
    else
        echo -e "${RED}FAIL${NC} - Command failed"
        ((failed++))
        return 1
    fi
}

echo "======================================"
echo "RTK Debug Options Test Suite"
echo "======================================"
echo ""
echo "Using grammar: $GRAMMAR"
echo ""

# Ensure output directory exists
mkdir -p "$OUT_DIR"

echo "=== Front-End Selection ==="
# The self-hosted (generated) front end is the default; --use-generated is
# still accepted, and --use-handwritten selects the reference front end.
test_option "default (generated front end)" "" "Successfully generated"
test_option "--use-generated" "--use-generated" "Successfully generated"
test_option "--use-handwritten" "--use-handwritten" "Successfully generated"

# Both front ends must report a broken grammar with the same GNU-style
# FILE:LINE:COL: error line and exit 1.
echo -n "Testing front-end error parity... "
BROKEN_PG="$OUT_DIR/broken-parity.pg"
printf "grammar 'Broken';\nA = %% ;\n" > "$BROKEN_PG"
default_err=$($RTK_EXEC "$BROKEN_PG" "$OUT_DIR" 2>&1 >/dev/null)
default_rc=$?
hand_err=$($RTK_EXEC "$BROKEN_PG" "$OUT_DIR" --use-handwritten 2>&1 >/dev/null)
hand_rc=$?
if [ "$default_rc" -eq 1 ] && [ "$hand_rc" -eq 1 ] && [ "$default_err" = "$hand_err" ] \
   && echo "$default_err" | grep -q "$BROKEN_PG:2:5: error:"; then
    echo -e "${GREEN}PASS${NC}"
    ((passed++))
else
    echo -e "${RED}FAIL${NC} - default: rc=$default_rc '$default_err' vs handwritten: rc=$hand_rc '$hand_err'"
    ((failed++))
fi
echo ""

echo "=== Pipeline Stage Inspection ==="
test_option "--debug-tokens" "--debug-tokens" "LEXER OUTPUT"
test_option "--use-handwritten --debug-tokens" "--use-handwritten --debug-tokens" "LEXER OUTPUT"
test_option "--debug-parse" "--debug-parse" "PARSER OUTPUT"
test_option "--debug-string-norm" "--debug-string-norm" "String Normalization"
test_option "--debug-clause-norm" "--debug-clause-norm" "CLAUSE NORMALIZATION"
test_option "--debug-constructors" "--debug-constructors" "FINAL GRAMMAR"
echo ""

echo "=== Output Inspection ==="
test_option_file "--debug-parser-spec" "--debug-parser-spec" "$OUT_DIR/test-parser-spec.txt"
test_option_file "--debug-lexer-spec" "--debug-lexer-spec" "$OUT_DIR/test-lexer-spec.txt"
test_option_file "--debug-qq-spec" "--debug-qq-spec" "$OUT_DIR/test-qq-spec.txt"
echo ""

echo "=== Statistics and Analysis ==="
test_option "--stats" "--stats" "GRAMMAR STATISTICS"
test_option "--analyze-conflicts" "--analyze-conflicts" "CONFLICT ANALYSIS"
test_option "--show-rule-graph" "--show-rule-graph" "RULE DEPENDENCY GRAPH"
test_option "--list-rules" "--list-rules" "RULE LISTING"
echo ""

echo "=== Validation ==="
test_option "--validate-grammar" "--validate-grammar" "GRAMMAR VALIDATION"

# Separators are dependencies even though the parser drops their values.
# Check the validation text independently of the CLI exit policy.
check_separator() {
    local label="$1" rules="$2" edge="$3" diagnostic="$4" source="${5:-Items}" output
    local spec="$OUT_DIR/separators.pg"
    echo -n "Testing $label... "
    printf "%s\n" "grammar 'Separators';" "Root = Items ;" "$rules" "Item = 'x' ;" > "$spec"
    output=$($RTK_EXEC "$spec" "$OUT_DIR" --show-rule-graph --validate-grammar 2>&1)
    if grep -Eq "^  $source -> .*[, ]$edge(,|$)" <<< "$output" &&
       grep -Fq "$diagnostic" <<< "$output"; then
        echo -e "${GREEN}PASS${NC}"
        ((passed++))
    else
        echo -e "${RED}FAIL${NC} - $output"
        ((failed++))
    fi
}
check_separator "missing separator" "Items = Item+ ~ Missing ;" Missing "Missing (referenced by Items)"
check_separator "nested list" "Items = '[' Item* ~ Missing ']' ;" Missing "Missing (referenced by Items)" 'Rule_[0-9]+'
check_separator "defined separator" "Items = Item* ~ Sep ; Sep = ',' ;" Sep "No undefined references."
check_separator "literal separator" "Items = Item+ ~ ',' ;" 'tok_[^, ]+' "No undefined references."

test_option "--unused-rules" "--unused-rules" "UNUSED RULES"

# A direct reference to Entry must not pull in every rule of type Node.
# A reference to the synthesized Extra cover must reach Member, however.
check_rule_analysis() {
    local dir="$1" pg="$1/graph.pg" report="$1/report"
    cat > "$pg" <<'GRAMMAR'
grammar 'Analysis';
Root = Entry Extra ;
Node: Entry = ,Live ;
Node: Spare = Target ;
Node: Live = atom | '(' ,Entry ')' ;
Extra: Member = atom ;
Target = atom ;
atom = [a-z]+ ;
GRAMMAR
    $RTK_EXEC "$pg" "$dir/out" --show-rule-graph --unused-rules --expand-rule Node >"$report" || return 1
    grep -Fxq '  Root -> Entry, Extra' "$report" &&
        grep -Fxq '  Entry -> Live' "$report" &&
        grep -Fxq '  Spare -> Target' "$report" &&
        grep -Fxq -- '-- Generated syntax rules' "$report" &&
        grep -Fxq '  Extra -> Member' "$report" &&
        grep -Fq 'Found 2 unused rules' "$report" &&
        grep -Fxq '    - Spare' "$report" &&
        grep -Fxq '    - Target' "$report" &&
        grep -Fq 'Type Node includes: Entry, Spare, Live' "$report" &&
        grep -Fq '[back-reference to Entry]' "$report" &&
        [ "$(grep -c ' Entry = ' "$report")" -eq 1 ] || return 1

    # The default start also has a generated wrapper for Label. Its only
    # member Note is unreachable, while both Shape alternatives are live.
    $RTK_EXEC test-grammars/i14.pg "$dir/out" --unused-rules >"$dir/i14" &&
        grep -Fq 'Found 1 unused rule' "$dir/i14" &&
        grep -Fxq '    - Note' "$dir/i14" || return 1
    # A list start goes through an element proxy and has no quote wrapper.
    $RTK_EXEC test-grammars/debug-test.pg "$dir/out" --unused-rules >"$dir/list" &&
        grep -Fq 'Found 2 unused rules' "$dir/list" &&
        grep -Fxq '    - UnusedRule1' "$dir/list" &&
        grep -Fxq '    - UnusedRule2' "$dir/list" || return 1

    $RTK_EXEC "$GRAMMAR" "$dir/missing" --expand-rule clause3 >"$dir/stdout" 2>"$dir/stderr"
    [ "$?" -eq 1 ] && [ ! -e "$dir/missing" ] &&
        grep -Fq "unknown syntax rule or type 'clause3'" "$dir/stderr" &&
        grep -Fq 'Clause3' "$dir/stderr"
}
echo -n "Testing shared types, generated rules and ordinary reachability... "
if analysis_dir=$(mktemp -d "$OUT_DIR/analysis.XXXXXX") && check_rule_analysis "$analysis_dir"; then
    echo -e "${GREEN}PASS${NC}"
    ((passed++))
else
    echo -e "${RED}FAIL${NC} - Inspect $analysis_dir"
    ((failed++))
fi
test_option_multi "--expand-rule=Clause3" "--expand-rule=Clause3" \
    "Clause3 = " ",Clause4" "[back-reference to Clause3]"
test_option "--check-left-recursion" "--check-left-recursion" "LEFT RECURSION"
test_option "--suggest-shortcuts" "--suggest-shortcuts" "SHORTCUT SUGGESTIONS"
echo ""

echo "=== Selective Debug ==="
# --debug-stage stops the pipeline early and must exit successfully
test_option "--debug-stage=lex" "--debug-stage=lex" "Stopped after requested debug stage"
test_option "--debug-stage=parse" "--debug-stage=parse" "Stopped after requested debug stage"
# A tokenizable source can still have a syntax error. A late lexical
# error must fail even when the requested rule has already been seen.
check_lex_stage() {
    local dir="$1" pg="$1/probe.pg" dest="$1/out" stdout="$1/stdout" stderr="$1/stderr"
    shift
    printf '%s\n' "grammar 'Probe';" 'A = ;' > "$pg" || return 1
    $RTK_EXEC "$pg" "$dest" "$@" --debug-stage lex --debug-tokens --debug-rule A \
        >"$stdout" 2>"$stderr" || return 1
    [ ! -s "$stderr" ] && [ ! -e "$dest" ] &&
        grep -Fq "LEXER OUTPUT" "$stdout" &&
        grep -Fq 'line 2, column 1: Id "A"' "$stdout" &&
        grep -Fq "Stopped after requested debug stage" "$stdout" &&
        ! grep -Fq "After Parse" "$stdout" || return 1

    $RTK_EXEC "$pg" "$dest" "$@" --debug-stage parse >"$stdout" 2>"$stderr"
    [ "$?" -eq 1 ] && [ ! -s "$stdout" ] && [ ! -e "$dest" ] &&
        grep -Fq "$pg:2:5: error:" "$stderr" || return 1

    printf '%s\n' "grammar 'Probe';" 'A = B;' 'B = % ;' > "$pg" || return 1
    $RTK_EXEC "$pg" "$dest" "$@" --debug-stage lex --debug-rule A >"$stdout" 2>"$stderr"
    [ "$?" -eq 1 ] && [ ! -s "$stdout" ] && [ ! -e "$dest" ] &&
        grep -Fq "$pg:3:5: error: lexical error" "$stderr"
}

echo -n "Testing lexer-only exit, traces, diagnostics and output files... "
if lex_dir=$(mktemp -d "$OUT_DIR/lex-stage.XXXXXX") &&
   check_lex_stage "$lex_dir" && check_lex_stage "$lex_dir" --use-handwritten; then
    echo -e "${GREEN}PASS${NC}"
    ((passed++))
else
    echo -e "${RED}FAIL${NC} - Inspect $lex_dir"
    ((failed++))
fi

# --debug-rule traces one rule through the pipeline: one block per stage.
test_option_multi "--debug-rule=Clause" "--debug-rule=Clause" \
    "RULE TRACE: 'Clause' - Tokens" \
    'time(s) in the token stream:' \
    "RULE TRACE: 'Clause' - After Parse" \
    "RULE TRACE: 'Clause' - After String Normalization" \
    "RULE TRACE: 'Clause' - After Clause Normalization" \
    "RULE TRACE: 'Clause' - After Constructor Fill"
test_option_multi "--use-handwritten --debug-rule=Clause" "--use-handwritten --debug-rule=Clause" \
    "RULE TRACE: 'Clause' - Tokens" \
    "RULE TRACE: 'Clause' - After Parse" \
    "RULE TRACE: 'Clause' - After Constructor Fill"
# an unknown rule must fail the run and suggest near matches
test_option_fails "--debug-rule=clause (unknown, suggests)" "--debug-rule=clause" "Near matches"
test_option_fails "--debug-rule=NoSuchRule (unknown)" "--debug-rule=NoSuchRule" "not found at any pipeline stage"
# --debug-rule composes with --debug-stage: stop early, exit 0
test_option_multi "--debug-rule=Clause --debug-stage=parse" "--debug-rule=Clause --debug-stage=parse" \
    "RULE TRACE: 'Clause' - After Parse" \
    "Stopped after requested debug stage"
echo ""

echo "=== Output Format ==="
test_option "--debug-color --stats" "--debug-color --stats" "GRAMMAR STATISTICS"
# --debug-format was removed (its only real format is the pretty default);
# the option must be rejected rather than silently accepted
echo -n "Testing --debug-format is gone... "
if $RTK_EXEC "$GRAMMAR" "$OUT_DIR" --debug-format=compact --stats > /dev/null 2>&1; then
    echo -e "${RED}FAIL${NC} - removed option was accepted"
    ((failed++))
else
    echo -e "${GREEN}PASS${NC}"
    ((passed++))
fi
echo ""

echo "=== Performance Profiling ==="
test_option "--profile-stages" "--profile-stages" "STAGE TIMING PROFILE"
echo ""

echo "=== Combined Options ==="
test_option "--stats --validate-grammar" "--stats --validate-grammar" "GRAMMAR STATISTICS"
test_option "--list-rules --show-rule-graph" "--list-rules --show-rule-graph" "RULE LISTING"
echo ""

echo "======================================"
echo "Test Results Summary"
echo "======================================"
echo -e "Passed: ${GREEN}$passed${NC}"
echo -e "Failed: ${RED}$failed${NC}"
echo "Total:  $((passed + failed))"
echo ""

if [ $failed -eq 0 ]; then
    echo -e "${GREEN}All tests passed!${NC}"
    exit 0
else
    echo -e "${RED}Some tests failed!${NC}"
    exit 1
fi
