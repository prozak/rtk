#!/usr/bin/env bash
# Compare an explicitly installed RTK with a checkout of the matching tag.
set -euo pipefail
unset CDPATH

if [[ $# -ne 2 ]]; then
    echo "Usage: $0 PATH_TO_RTK RELEASE_CHECKOUT" >&2
    exit 2
fi

fail() {
    echo "Bootstrap check failed: $*" >&2
    exit 1
}

# Resolve paths before leaving the caller's directory. Never search PATH for
# rtk or let Cabal select the local package.
rtk=$1
[[ $rtk == /* ]] || rtk=$PWD/$rtk
[[ -f $rtk && -x $rtk ]] || fail "not an executable: $rtk"
[[ -d $2 ]] || fail "invalid checkout: $2"
checkout=$(cd -- "$2" && pwd -P)
grammar=$checkout/test-grammars/grammar.pg
snapshots=$checkout/test/golden/grammar
[[ -f $grammar ]] || fail "missing grammar: $grammar"

base=$(cd -- "${TMPDIR:-/tmp}" && pwd -P)
[[ $base/ != "$checkout/"* ]] || fail "set TMPDIR outside the release checkout"
work=$(mktemp -d "$base/rtk-bootstrap.XXXXXXXX")
trap 'rm -rf "$work"' EXIT
cd "$work"
cp "$grammar" grammar.pg
"$rtk" grammar.pg generated

for file in GrammarLexer.x GrammarParser.y GrammarQQ.hs; do
    [[ -f $snapshots/$file ]] || fail "missing snapshot: $snapshots/$file"
    [[ -f generated/$file ]] || fail "RTK did not generate $file"
    cmp -s "$snapshots/$file" "generated/$file" || fail "$file differs from $snapshots/$file"
done
echo "Installed RTK reproduced all three bootstrap snapshots byte for byte."
