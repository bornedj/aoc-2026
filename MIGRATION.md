# Migrating to a polyglot Nix flake layout

The goal is to solve each day in a different language. Every day lives in its
own self-contained directory, built with that language's normal tooling, and a
single root `flake.nix` discovers the days automatically. Each day contributes:

- a package (`nix run .#day01 -- inputs/01.txt`)
- a dev shell with that language's toolchain (`nix develop .#day01`)
- a check, so `nix flake check` builds and tests every day

Adding a new day in a new language means adding a directory. `flake.nix` does
not change.

## Target layout

```
aoc-2026/
├── flake.nix
├── flake.lock
├── README.md              # table of day -> language
├── MIGRATION.md
├── inputs/                # gitignored, personal puzzle inputs
│   └── 01.txt
└── days/
    ├── 01-haskell/
    │   ├── default.nix    # returns a derivation
    │   ├── day01.cabal
    │   ├── app/Main.hs
    │   ├── src/DayOne.hs
    │   └── test/
    │       ├── Main.hs
    │       └── example.txt
    ├── 02-rust/
    │   ├── default.nix
    │   ├── Cargo.toml
    │   ├── Cargo.lock
    │   └── src/main.rs
    └── ...
```

The `NN-language` suffix is for browsing on GitHub. The flake only reads the
leading two digits when naming attributes (`01-haskell` becomes `day01`).

## Design decisions

- **Inputs are passed at runtime, not built in.** Flakes only see git-tracked
  files, and the Advent of Code author asks that personal puzzle inputs not be
  published. Each binary takes the input path as its first argument. This also
  means editing an input never triggers a rebuild.
- **Tests run against the example input from the puzzle text.** That example
  is public, so it can be committed as a fixture. Because `checks` builds every
  day, `nix flake check` becomes a regression suite across all languages.
- **Dev shells derive from the package.** `mkShell { inputsFrom = [ drv ]; }`
  inherits the build dependencies of the day's derivation, so each toolchain is
  declared once. Editor tooling (LSPs, linters) is added through
  `passthru.devTools` on the derivation.

## Migration steps

### 1. Stop tracking the puzzle input

```sh
mkdir -p inputs
git mv src/assets/day-one-input.txt inputs/01.txt
git rm --cached inputs/01.txt
printf 'inputs/\n' >> .gitignore
```

The file stays on disk but leaves the index. It still exists in git history
(commit `e26926c`). If that matters to you, rewrite history with
`git filter-repo --path src/assets/day-one-input.txt --invert-paths` before
pushing anywhere public; otherwise leave it.

### 2. Move day one into its own directory

```sh
mkdir -p days/01-haskell/app
git mv aoc2026.cabal days/01-haskell/day01.cabal
git mv src days/01-haskell/src
git mv test days/01-haskell/test
git rm days/01-haskell/src/MyLib.hs
rmdir days/01-haskell/src/assets 2>/dev/null || true
rm -rf dist-newstyle
```

`MyLib.hs` is the `cabal init` placeholder and nothing uses it.

`CHANGELOG.md` stays at the root. Remove it from `extra-doc-files` in the
cabal file (step 3), since it is no longer inside the package directory.

### 3. Rewrite the cabal file

The current package has only a library and a test suite, so there is nothing
to `nix run`. The test suite also cannot compile as written, for two reasons:

- `DayOne` is listed under `other-modules`, so the test suite cannot import it.
- `multiplyThreeMostCommonCodes `shouldBe` return 52416072` compares two
  `IO Int` values, and `IO` has no `Eq` instance.

Replace `days/01-haskell/day01.cabal` with:

```cabal
cabal-version:      3.4
name:               day01
version:            0.1.0.0
synopsis:           Advent of Code 2026, day one
homepage:           https://github.com/bornedj/aoc-2026
license:            BSD-3-Clause
author:             Daniel Borne
build-type:         Simple

common shared
    default-language: GHC2021
    ghc-options:      -Wall -Widentities
    build-depends:    base ^>=4.21.3.0

library
    import:           shared
    exposed-modules:  DayOne
    build-depends:    containers
    hs-source-dirs:   src

executable day01
    import:           shared
    main-is:          Main.hs
    hs-source-dirs:   app
    build-depends:    day01

test-suite day01-test
    import:           shared
    type:             exitcode-stdio-1.0
    main-is:          Main.hs
    hs-source-dirs:   test
    ghc-options:      -rtsopts -threaded "-with-rtsopts=-N"
    build-depends:    day01, hspec
```

`license-file` is dropped because `LICENSE` stays at the repo root and applies
to every day.

### 4. Separate the pure solution from IO

`days/01-haskell/src/DayOne.hs` drops the hardcoded file path and exports only
the pure function:

```haskell
module DayOne (solve) where

import qualified Data.IntMap.Strict as IntMap
import Data.List (sortOn)
import Data.Ord (Down (..))

solve :: String -> Int
solve =
  product
    . take 3
    . map fst
    . sortOn (Down . snd)
    . IntMap.toList
    . IntMap.fromListWith (+)
    . map ((,1 :: Int) . read)
    . lines
```

`days/01-haskell/app/Main.hs` owns the IO:

```haskell
module Main (main) where

import DayOne (solve)
import System.Environment (getArgs)
import System.Exit (die)

main :: IO ()
main = getArgs >>= run

run :: [String] -> IO ()
run [path] = readFile path >>= print . solve
run _ = die "usage: day01 <input-file>"
```

`days/01-haskell/test/Main.hs` tests against the puzzle's example:

```haskell
module Main (main) where

import DayOne (solve)
import Test.Hspec

main :: IO ()
main = hspec $
  describe "day one" $
    it "solves the example from the puzzle text" $ do
      example <- readFile "test/example.txt"
      solve example `shouldBe` expectedExampleAnswer
  where
    expectedExampleAnswer = 0 -- replace with the answer given in the puzzle
```

Paste the example input from the puzzle description into
`days/01-haskell/test/example.txt` and fill in its answer.

The test reads a relative path. That works under both `cabal test` and the Nix
build, since both run the suite from the package directory.

### 5. Add the day's `default.nix`

`days/01-haskell/default.nix`:

```nix
{ haskellPackages, haskell-language-server, cabal-install }:
(haskellPackages.callCabal2nix "day01" ./. { }).overrideAttrs (old: {
  passthru = (old.passthru or { }) // {
    devTools = [ cabal-install haskell-language-server ];
  };
})
```

The nixpkgs default `haskellPackages` currently ships GHC 9.12, which matches
the `base ^>=4.21` bound. If a nixpkgs bump moves the default GHC and the bound
stops resolving, either relax the bound or pin a compiler with
`haskell.packages.ghc912`.

### 6. Add the root `flake.nix`

```nix
{
  description = "Advent of Code 2026, one language per day";

  inputs.nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";

  outputs = { self, nixpkgs }:
    let
      inherit (nixpkgs) lib;

      systems = [ "x86_64-linux" "aarch64-linux" "aarch64-darwin" ];
      forAllSystems = f:
        lib.genAttrs systems (system: f nixpkgs.legacyPackages.${system});

      dayDirs = lib.filterAttrs (_: type: type == "directory")
        (builtins.readDir ./days);

      dayName = dir: "day" + builtins.substring 0 2 dir;

      mkDays = pkgs: lib.mapAttrs'
        (dir: _: {
          name = dayName dir;
          value = pkgs.callPackage ./days/${dir} { };
        })
        dayDirs;

      mkDayShell = pkgs: drv: pkgs.mkShell {
        inputsFrom = [ drv ];
        packages = drv.passthru.devTools or [ ];
      };
    in
    {
      packages = forAllSystems mkDays;

      checks = forAllSystems mkDays;

      devShells = forAllSystems (pkgs:
        lib.mapAttrs (_: mkDayShell pkgs) (mkDays pkgs)
        // { default = pkgs.mkShell { packages = [ pkgs.nixfmt ]; }; });
    };
}
```

### 7. Lock and verify

New files must be tracked before the flake can see them:

```sh
git add -A
nix flake lock
nix flake check
nix run .#day01 -- inputs/01.txt
```

The `nix run` output should match the answer already accepted for day one
(`52416072`).

### 8. Update the README

Replace the cabal instructions with the Nix commands and a progress table:

```markdown
| Day | Language | Directory          |
| --- | -------- | ------------------ |
| 01  | Haskell  | `days/01-haskell`  |
```

### 9. Optional: direnv

Add `days/01-haskell/.envrc` containing `use flake ../..#day01`, then run
`direnv allow` there. The shell switches toolchains as you `cd` between days.

## Adding a new day

1. Create `days/NN-language/` with the language's native project files.
2. Add a `default.nix` that takes its dependencies as arguments (so
   `callPackage` can supply them) and returns a derivation. Put editor tooling
   in `passthru.devTools`.
3. Have the binary read the input path from its first argument.
4. Commit the puzzle's example as a test fixture and run it in the build's
   check phase.
5. `git add` the directory, then `nix run .#dayNN -- inputs/NN.txt`.

Builders for common languages:

| Language | nixpkgs builder                                   |
| -------- | ------------------------------------------------- |
| Haskell  | `haskellPackages.callCabal2nix`                   |
| Rust     | `rustPlatform.buildRustPackage` with `cargoLock`  |
| Go       | `buildGoModule`                                   |
| Zig      | `stdenv.mkDerivation` with `zig.hook`             |
| OCaml    | `ocamlPackages.buildDunePackage`                  |
| Other    | `stdenv.mkDerivation` with explicit build/install |

Rust example:

```nix
{ rustPlatform, rust-analyzer, clippy }:
rustPlatform.buildRustPackage {
  pname = "day02";
  version = "0.1.0";
  src = ./.;
  cargoLock.lockFile = ./Cargo.lock;
  passthru.devTools = [ rust-analyzer clippy ];
}
```
