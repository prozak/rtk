#!/usr/bin/env bash
# Check Make's dependency graph without changing source or build timestamps.
set -euo pipefail

tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT
tutorial=tutorials/lets-build-a-compiler
mkdir -p "$tmp"/{app,src/generated,test/golden/grammar,test/golden/haskell,test-grammars,test-out} "$tmp/$tutorial/gen"
cp makefile rtk.mk "$tmp/"
cp "$tutorial/Makefile" "$tmp/$tutorial/"
cd "$tmp"

# Simulate a warm checkout. Fixed timestamps also work on coarse filesystems.
inputs=(GenQ.hs Lexer.x Parser.y app/main.hs src/generated/Frontend.hs
        test/golden/grammar/Grammar{Lexer.x,Parser.y,QQ.hs}
        test/golden/haskell/Haskell{Lexer.x,Parser.y,QQ.hs,PP.hs} rtk.cabal rtk.mk)
touch -t 200001010000 makefile "${inputs[@]}" \
    test-grammars/p.pg test-grammars/p-main.hs "$tutorial"/{Makefile,calc.pg,TestQQ.hs}
touch -t 200101010000 test-out/P{Lexer.x,Parser.y,QQ.hs,Lexer.hs,Parser.hs} \
    "$tutorial"/gen/Calc{Lexer.x,Parser.y,QQ.hs,Lexer.hs,Parser.hs}

check_generation() {
    local expected=$1
    shift
    "${MAKE:-make}" -n "$@" > plan
    if [ "$(grep -c 'cabal exec rtk --' plan || true)" != "$expected" ]; then
        echo "Expected $expected RTK invocations for make $*" >&2
        cat plan >&2
        exit 1
    fi
}

check_generation 0 test-p
check_generation 0 -C "$tutorial" test
for input in "${inputs[@]}"; do
    check_generation 1 -W "$input" test-p
    check_generation 1 -C "$tutorial" -W "../../$input" test
done
check_generation 1 -W test-grammars/p.pg test-p
mv test-out/PQQ.hs old-qq.hs
check_generation 1 test-p
echo "Incremental generation checks passed."
