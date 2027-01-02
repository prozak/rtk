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
base=$(cd -- "${TMPDIR:-/tmp}" && pwd -P)
[[ $base/ != "$checkout/"* ]] || fail "set TMPDIR outside the release checkout"
work=$(mktemp -d "$base/rtk-bootstrap.XXXXXXXX")
trap 'rm -rf "$work"' EXIT
cd "$work"
check_snapshot() {
    local grammar=$1 file
    shift
    local src="$checkout/test-grammars/$grammar.pg"
    local snapshots="$checkout/test/golden/$grammar"
    [[ -f $src ]] || fail "missing grammar: $src"
    cp "$src" "$grammar.pg"
    if [[ $grammar == haskell ]]; then
        "$rtk" --generate-pp --pp-layout=block "$grammar.pg" "$grammar"
    else
        "$rtk" "$grammar.pg" "$grammar"
    fi

    for file in "$@"; do
        [[ -f $snapshots/$file ]] || fail "missing snapshot: $snapshots/$file"
        [[ -f $grammar/$file ]] || fail "RTK did not generate $file"
        cmp -s "$snapshots/$file" "$grammar/$file" || fail "$file differs from $snapshots/$file"
    done
}

check_snapshot grammar GrammarLexer.x GrammarParser.y GrammarQQ.hs
check_snapshot haskell HaskellLexer.x HaskellParser.y HaskellQQ.hs HaskellPP.hs
echo "Installed RTK reproduced all seven bootstrap files byte for byte."
