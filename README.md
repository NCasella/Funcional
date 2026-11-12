# Funcional

## Requirements

- Linux on x86-64.
- GHC 9.10.3 and cabal-install 3.16.1.0. Install both with `ghcup`.
- `build-essential` (`gcc`, `g++`, `make`). The GHC install from `ghcup` needs it.
- `bash`, `python3`, `objcopy`, and `strip` (from `binutils`). The test suite needs these tools to build the test binaries.

## Build

1. Load the `ghcup` environment:

   ```
   . ~/.ghcup/env
   ```

2. Make sure that `ghc --version` shows 9.10.3. If it shows an older version, put `~/.ghcup/bin` first on `PATH`.
3. Build the project:

   ```
   cabal build
   ```

## Run

Give the path of one ELF64 file:

```
cabal run elf-audit -- <FILE>
```

Example:

```
cabal run elf-audit -- /bin/ls
```

## Test

```
cabal test
```

The test suite runs `test/fixtures/build.sh` first. This script builds the test binaries in `test/fixtures/`.
