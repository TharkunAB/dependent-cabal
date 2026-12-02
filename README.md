# Dependent Cabal

`cabal dependent` reads totality verdicts from Dependent Haskell interfaces.
It can read a single interface or follow an export through a Cabal plan to
its defining module. The compiler checks totality. The command reports what
the producer recorded with `-fwrite-totality`.

## Install

Version 0.1.0.0 targets version-84 interfaces. Use the same compiler build
for the provider and this tool. Two compiler builds can have the same
numeric version and different interface formats. Give each build its own
Cabal store and build directory.

Build from this checkout with Cabal-install. Set `ghc` to the absolute
path of the matching Dependent Haskell compiler. The `cabal-dependent`
executable includes the typed interface reader and the package resolver.
It needs no separate readers or Python runtime.

```sh
prefix=$(mktemp -d)
mkdir "$prefix/bin"
cabal --store-dir="$prefix/store" install exe:cabal-dependent \
  --with-compiler="$ghc" --with-hc-pkg="$(dirname "$ghc")/ghc-pkg" \
  --enable-executable-dynamic --install-method=copy --installdir="$prefix/bin" \
  --builddir="$prefix/build"
export PATH="$prefix/bin:$PATH"
cabal dependent doctor -w "$ghc"
```

`doctor` checks advertised compiler capabilities. Read a fresh interface
to verify that the selected compiler produced a format the reader accepts.
If you used the earlier `dependent-cabal-companion` prototype, omit
`--reader` and `--registration-reader`. Keep its version-83 executable
and store in a separate prefix for older builds.

## Verify an export

Run the inspection after a successful consumer build. Set `plan` to its
`dist-newstyle/cache/plan.json`. Pass `--store-db` for dependencies
installed in a store. Omit it for an ordinary local component. The tool
checks the selected unit, library component and module before reading the
interface. It follows a reexport only to a supported defining library in
the plan.

```sh
cabal dependent inspect -w "$ghc" --require-total "$export" "$interface"
cabal dependent locate -w "$ghc" --plan "$plan" --store-db "$store_db" \
  --package "$provider" --component lib --module "$module" \
  --require-total -- "$export"
```

Schema 2 reports `checked-total`, `assumed`, `not-total` or `unknown` for
values with a verdict. A value with no recorded verdict is `unchecked`.
`--require-total` accepts either origin of unconditional totality. The
verdict's `origin.kind` is `builtin` or `plugin`. Plugin origins carry
the sorted `names` list. A consumer that requires the built-in checker
can apply this check to a successful `locate --require-total` report.

```sh
jq -e '.schema == 2 and .metadata.verdict.origin.kind == "builtin"' receipt.json
```

The `origin_interface` identifies the module that defines a reexport.
`metadata.verdict.origin` describes how its verdict was established.
An `assumed` verdict remains conditional if the writer omits every
private assumption name.

## Optional manifest checker

The separate [`cabal-dh` recipe](cabal-dh/README.md) builds Cabal-install
with the overlay parser. Use it when `cabal check` needs to recognize
Dependent Haskell extension names. The `cabal-dependent` command can run
under stock Cabal-install. Hackage still validates uploads on its server.
