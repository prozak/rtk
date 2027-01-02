# Releasing rtk to Hackage

The protocol that shipped 0.11 and 0.12 (2026-07). Every step was needed at
least once; the caveats at the bottom all actually happened.

## 1. Release-prep PR

- `rtk.cabal`: confirm the version; widen dependency bounds only to what CI
  actually tests (the pinned toolchain and the newest-GHC canary are the
  endpoints — check the canary's GHC release for its boot-library versions).
  Bounds are stated ONCE per dependency (Hackage trustee guidance); the
  executable and test suites use bare names for packages the libraries bound.
- `CHANGELOG.md`: retitle `[Unreleased]` to `[<version>] - <date>`.
- Merge via PR with CI green, then tag: `git tag -a v<V> <sha> && git push
  origin v<V>`.

## 2. Pre-flight

For a clean build on GitHub, open **Actions → Release check → Run workflow**
and select the branch to verify. To check the exact tag from step 1, set
`V` to the release version without the leading `v` and run

```bash
gh workflow run release-check.yml --ref "v${V}"
```

Verify the commit on the run page, then download `rtk-<V>.tar.gz` and
`rtk-<V>-docs.tar.gz` from **Artifacts**.
The workflow runs only on manual request and never publishes to Hackage.

The release check uses the same Ubuntu 26.04, GHC 9.6.4 and Cabal 3.10.2.0
as the required CI jobs. Both workflows install `binutils-gold` for
`hsc2hs` links that use `-fuse-ld=gold`. When upgrading GHC, verify a clean
build and both archives before removing that step.

To run the same checks locally, use

```bash
make release-check
```

Both paths run `cabal check`, build the sdist, rebuild and run both Cabal
test suites from the unpacked tarball, and build Hackage-format Haddocks.
Inspect the source archive for release-specific files with
`tar tzf rtk-<V>.tar.gz`.

## 3. Candidate → review → publish

`cabal upload` hangs on this machine (its curl invocation stalls; see
caveats) — upload with curl directly. `-u <user>` with no password prompts
interactively; basic auth over HTTPS is fine and accepted by Hackage.

```bash
# candidate (deletable, re-uploadable — mistakes are free here)
curl -u <hackage-user> -F "package=@rtk-<V>.tar.gz" \
     https://hackage.haskell.org/packages/candidates/

# review https://hackage.haskell.org/package/rtk-<V>/candidate :
#   bounds render, changelog top section, module list, zero page warnings

# publish (PERMANENT — a published version can never be re-uploaded)
curl -u <hackage-user> -X POST \
     https://hackage.haskell.org/package/rtk-<V>/candidate/publish
```

## 4. Docs

Hackage's doc builder cannot build rtk (its nix environment ships happy
1.20.x; rtk pins `happy == 2.2.*`), so the build report stays red and docs
must be self-uploaded — the tarball from `make release-check`:

```bash
curl -u <hackage-user> -X PUT --data-binary @rtk-<V>-docs.tar.gz \
     -H "Content-Type: application/x-tar" -H "Content-Encoding: gzip" \
     https://hackage.haskell.org/package/rtk-<V>/docs
```

## 5. Verify and close out

Set `V` to the published version without the leading `v`. Install from
outside the repository so the local package cannot shadow Hackage. The
index can lag publication by a few minutes. Run `cabal update` again if
the version is missing.

```bash
release_dir=$(mktemp -d)
mkdir "$release_dir/bin"
(
  cd "$release_dir" &&
  cabal update &&
  cabal install "rtk-$V" --installdir="$release_dir/bin"
)
```

From the repository root, run the [offline bootstrap check](../test-installed-bootstrap.sh).
Pass the installed executable and a clean checkout of the matching release
tag. Use `.` for the second argument if this checkout is already at that tag.

```bash
./test-installed-bootstrap.sh "$release_dir/bin/rtk" /path/to/release-checkout
```

The check runs the supplied executable in a fresh temporary directory.
It compares the three files generated from `grammar.pg` and the four
generated from `haskell.pg` with their respective snapshots in
`test/golden/`. The Haskell check uses `--generate-pp --pp-layout=block`
to include the printer. The script exits nonzero on the first missing or
different file. It leaves the checkout untouched and needs no credentials.

After verification, open a PR to bump `rtk.cabal` to the next development
version, reopen `[Unreleased]` in CHANGELOG.md and update the version in
CLAUDE.md.

## Caveats that actually happened

- **`cabal upload` (3.8) hangs for ~9 minutes** then fails with curl error
  56: its curl child sends the request headers and waits for a server
  response that never comes (the tarball body is never transmitted). Direct
  curl against the same endpoint completes in ~1 second.
- **Index lag**: `cabal update` run within a minute of publishing did not see
  the new version; a later update did.
- **Local package shadowing**: `cabal install rtk-<V>` run from inside the
  repo tries to satisfy `rtk` from the working tree and fails on the version
  mismatch.
- **Doc builder**: report says `Install: PlanningFailed` (bounds exclude its
  GHC) or `ConfigureFailed` (happy too old). Reports are immutable history;
  they do not update after a docs upload, and that is fine.
