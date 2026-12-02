#!/usr/bin/env bash
set -euo pipefail

if [[ $# != 6 || ( $1 != --dry-run && $1 != --build ) ]]; then
    echo "Usage: $0 --dry-run|--build CABAL GHC ARCHIVES PACKAGE_CACHE OUTPUT" >&2
    exit 2
fi
mode=$1
cabal=$(command -v "$2")
ghc=$(command -v "$3")
# Resolve these paths before entering the private project.
cabal=$(cd "$(dirname "$cabal")" && pwd -P)/$(basename "$cabal")
ghc=$(cd "$(dirname "$ghc")" && pwd -P)/$(basename "$ghc")
archives=$(cd "$4" && pwd -P)
cache=$(cd "$5" && pwd -P)
recipe=$(cd "$(dirname "$0")" && pwd -P)
mkdir -- "$6"
out=$(cd "$6" && pwd -P)
mkdir "$out/src"

python3 - "$recipe/sources.tsv" "$archives" "$out/src" <<'PY'
import csv
import hashlib
from pathlib import Path
import shutil
import sys

pins, sources, target = map(Path, sys.argv[1:])
with pins.open() as stream:
    for row in csv.DictReader(stream, delimiter="\t"):
        archive = row["archive"]
        source = sources / archive
        if not source.is_file():
            raise SystemExit(f"Missing {archive}; expected source: {row['url']}")
        if hashlib.sha256(source.read_bytes()).hexdigest() != row["sha256"]:
            raise SystemExit(f"Wrong SHA-256 for {archive}; expected {row['sha256']}")
        shutil.copyfile(source, target / archive)
PY

cp "$recipe"/cabal.project{,.freeze} "$out/"
cat > "$out/cabal.config" <<CONFIG
repository hackage.haskell.org
  url: https://hackage.haskell.org/
  secure: True
remote-repo-cache: $cache
logs-dir: $out/logs
world-file: $out/world
CONFIG

export GHC_ENVIRONMENT=-
unset CABAL_CONFIG GHC_PACKAGE_PATH GHCRTS LD_PRELOAD LD_LIBRARY_PATH
cd "$out"
cli=("$cabal" "--config-file=$out/cabal.config" "--store-dir=$out/store")
flags=(--builddir="$out/dist" --with-compiler="$ghc" --with-hc-pkg="${ghc%/*}/ghc-pkg"
       -O0 --disable-shared)

"${cli[@]}" build "${flags[@]}" --offline --dry-run -j1 exe:cabal | tee "$out/plan.log"
if [[ $mode == --dry-run ]]; then
    exit
fi
if grep -Fq 'requires download' "$out/plan.log"; then
    echo 'Populate the private Cabal package cache before building.' >&2
    exit 1
fi

# Cabal 3.18.1 can reject cached repository packages with --offline.
"${cli[@]}" build "${flags[@]}" -j1 exe:cabal
binary=$("${cli[@]}" list-bin "${flags[@]}" --offline exe:cabal)
mkdir "$out/bin"
install -m 755 "$binary" "$out/bin/cabal-dh"
"$out/bin/cabal-dh" --version
