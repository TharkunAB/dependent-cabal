# Build the optional `cabal-dh` executable

This recipe builds Cabal-install 3.18.2.0 with the published
`Cabal-syntax` overlay. The resulting `cabal-dh check` recognizes the
fork's extension names. The companion command `cabal dependent` is a
separate package. Central Hackage still validates uploads on its
server.

The freeze file records the Linux x86-64 build plan for stock GHC
9.14.1 and Cabal-install 3.18.1.0. Use Python 3 and Bash. Put the four
archives from [the source manifest](sources.tsv) in an input directory.
Use a private Cabal package cache populated from Hackage at the pinned
index state, with the archives selected by the dry-run plan. The
script verifies the four source hashes before creating the plan and
keeps the build and store in a new output directory. Both `CABAL` and
`GHC` select executables. Use a stock GHC and its matching `ghc-pkg`
in the same directory.

```sh
bash build.sh --dry-run "$cabal" "$stock_ghc" "$archives" "$cache" "$scratch/plan"
```

The cache argument is the root containing `hackage.haskell.org/`.
The dry run reports any selected archive absent from that cache. The
build checks that all archives are available before compiling.
On Linux, use a network-disabled namespace for a build without network
access. Cabal 3.18.1's `--offline` build guard can reject repository
packages even when the archives are in the cache.

```sh
unshare --user --map-current-user --net -- bash build.sh --build \
    "$cabal" "$stock_ghc" "$archives" "$cache" "$scratch/build"
"$scratch/build/bin/cabal-dh" --version
# Run from the directory containing the package manifest.
"$scratch/build/bin/cabal-dh" check
```
