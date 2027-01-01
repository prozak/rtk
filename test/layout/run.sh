#!/usr/bin/env bash
# Run from the repository root. Keep the two Trees builds isolated so a
# stale parser or quoter cannot make the wrong filter appear to work.
set -euo pipefail
rtk=$(cabal list-bin rtk:exe:rtk)
root=test-out/layout

check_parser() {
    local driver=$1 name=$2 grammar=$3
    local out="$root/$driver"
    shift 3
    "$rtk" "$grammar" "$out" "$@"
    cabal exec alex -- -g "$out/${name}Lexer.x" -o "$out/${name}Lexer.hs"
    cabal exec happy -- "$out/${name}Parser.y" --ghc -o "$out/${name}Parser.hs"
    cabal exec -- ghc --make -package rtk -i -i"$out" -itest/layout -outputdir "$out" \
        "test/layout/$driver.hs" -o "$out/check"
    "$out/check"
}

check_parser Offside Trees test/layout/trees.pg --layout=do,where --generate-pp --pp-layout=block
grep -q 'layout-sensitive' "$root/Offside/TreesPP.hs"
check_parser Custom Trees test/layout/trees.pg --token-filter=Filter
check_parser Proto Proto tutorials/write-you-a-haskell/proto.pg --layout=of

reject() {
    local expected=$1 grammar=$2
    shift 2
    if "$rtk" "$grammar" "$root/invalid" "$@" >"$root/error" 2>&1; then
        echo "Unexpected success generating $grammar with $*" >&2
        exit 1
    fi
    grep -Fq -- "$expected" "$root/error" || { cat "$root/error" >&2; exit 1; }
}
reject '"missing"' test/layout/trees.pg --layout=missing
reject "requires the literal" test-grammars/p.pg --layout=lambda
reject "comma-separated keywords" test/layout/trees.pg --layout=do,
reject "invalid Haskell module" test/layout/trees.pg --token-filter=Filter..Bad
reject "Invalid option" test/layout/trees.pg --layout=do --token-filter=Filter
