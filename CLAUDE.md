# elf-audit — working conventions

## Build & test
```
cabal build
cabal test
```
`-Wall -Wincomplete-patterns -Werror` is enforced project-wide, so any
warning, including a non-exhaustive pattern match, fails the build.

## Toolchain
- `cabal-install`, not `stack`. GHC 9.10.3 + cabal-install 3.16.1.0 + HLS
  2.14.0.0, all via `ghcup` (its GHC install needs `build-essential` for
  `g++`/`make`).
- apt's older `ghc` 9.4.7 / `cabal` 3.8.1.0 are still in `/usr/bin`, so
  `~/.ghcup/bin` must come first on `PATH`. `~/.bashrc` sources
  `~/.ghcup/env`, but non-interactive shells skip it — run `. ~/.ghcup/env`
  first there, or builds silently use 9.4.7. Check with `ghc --version`.
- `cabal test` also needs `bash`, `gcc`, binutils (`objcopy`, `strip`,
  `readelf`) and `python3`: it builds the fixtures and compares parser output
  against `readelf`.

## Project layout
```
Main.hs                           -- CLI entry point (optparse-applicative), thin
src/Elf/Types.hs
src/Elf/Parser.hs                 -- facade: re-exports Elf.Parser.*, hosts parseElf
src/Elf/Parser/Internal.hs        -- ParserErr, withinBounds, sliceAt, readCString, entry sizes -- shared, no sibling deps
src/Elf/Parser/{Header,ProgramHeader,SectionHeader,Dynamic,Symbol,Overlay}.hs
src/Elf/Dump.hs                   -- dumpTables, renderTables: structure and layout
src/Indicators/{Types,Static}.hs
src/Report.hs                     -- renderReport: joins indicators onto the dump tables
test/Spec.hs                      -- test entry point: builds the fixtures, then runs the tasty tree
test/Fixtures.hs                  -- craftedFixtures list, withFixtureElf
test/**/*Spec.hs                  -- mirrors src/, one per logic module
test/Elf/Parser/SpecSupport.hs    -- shared parser-test helpers (readelf reference values, default records)
test/fixtures/                    -- C sources + build.sh; outputs are *.out (gitignored)
```
Package/executable name: `elf-audit`. Library + thin executable + test-suite:
logic lives in the library so the test-suite can import it.

## Module conventions
- **Shared types live in dedicated `*.Types` modules per domain** (`Elf.Types`,
  `Indicators.Types`), so sibling logic modules never import each other just
  to reach a type.
- **`Err` ADTs are per-subsystem, not shared**: one closed, enumerated ADT per
  subsystem, defined on the *logic* side, next to the functions that return
  it. Not in the `Types` module, not one `Err` for everything, not free-text
  `Err Text`. When a subsystem is split into submodules, the ADT goes in its
  `Internal` module and the facade re-exports it (`ParserErr`).
- **`Elf.Parser` is a facade**: substructure submodules import
  `Elf.Parser.Internal` and `Elf.Types`, never a sibling. `Elf.Parser`
  re-exports their public functions unchanged. Everything else, tests
  included, gets parser functions and `ParserErr` from `Elf.Parser`.
- **Parse slices, not one stream**: `Get` is forward-only but ELF offsets can
  point anywhere. Each binary structure runs its own `runGet` on a slice of
  the original `ByteString`, or on segment/section contents already sliced
  from it. `parseElf` is pure `Either` orchestration, not a `Get` action.
- **`Elf.Dump` never imports `Indicators.*`**: annotations reach it through
  the `Locus -> [Text]` function passed to `renderTables`. `Report` does the
  join; `Main` stays thin.
- **CLI parsing:** `optparse-applicative`.

## Test conventions
- **Write tests before each piece**, not after.
- **Framework:** `tasty` + `tasty-quickcheck` + `tasty-hunit`, one runner for
  both property and unit tests.
- **Parser inputs:** real binaries from `/usr/bin`, plus fixtures crafted from
  small C programs for cases those binaries won't naturally contain (WX
  segment, stripped, high-entropy section, ...). Small hand-built records and
  bytes are fine for edge cases, but there is no synthetic ELF generator or
  re-serializer.
- **Corpus assertions:** check totality (never crashes) and internal
  consistency, not byte-exact round-trips.

## Code Conventions

- **Prefer the simplest solution that fully solves the problem**: Among correct, complete approaches, choose the one with the least code and fewest moving parts — the best change often *removes* code. Brevity is a tiebreaker, never a goal: never drop edge cases, error handling, or clarity to shrink code. Scalability comes from clean, decoupled boundaries that keep future change *cheap* — not from flexibility built ahead of a concrete need; add the abstraction (an SRP split, a real second caller) when that need actually arrives.
- **Single responsibility (the real rule)**: A function does one thing, and its name says what — if it's hard to name, or you'd describe it with an "and", it's doing too much. This is the target; the length guidance below is just a tripwire for it.
- **Keep functions small — length is a tripwire, not a law**: The common failure, especially in generated code, is the sprawling 40–100-line function that quietly bundles several steps. When a function's logic grows past ~15 lines, stop and decompose it along the natural seams (each extracted piece must earn a real name). But never fragment a clean linear read just to hit a number — guard hardest against sprawl, not against a function that's a few lines over.
- **Comments**: Do not add any comments. Comments should not explain what the code is doing. The code should be self explanatory.