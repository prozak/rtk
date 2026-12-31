#!/usr/bin/env bash
# GHC 9.6.4's hsc2hs invokes GCC with -fuse-ld=gold for dependencies
# such as network. Ubuntu 26.04 packages ld.gold separately from binutils.
set -euo pipefail

if ! command -v ld.gold >/dev/null; then
    sudo apt-get update -qq
    sudo apt-get install -y --no-install-recommends binutils-gold
fi
ld.gold --version
