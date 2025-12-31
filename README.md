# `hledger-ukcgt`

https://gemini.google.com/app/7a93017196ebbbeb

Calculate Capital Gains Tax due from a hledger journal according to UK rules.

See https://gov.uk/capital-gains-tax.

This is for educational purposes only, get professional tax advice before filing your Self Assessment.

Initial version just outputs a CSV for use with https://cgtcalculator.com/example.htm

TODO:

- disclaimers
- https://cgtcalculator.com CSV output and tests
- actual calculations:
  - S104
  - B&B
  - same-day
  - allowances per tax year
- multi-commodity
- splits and spinoffs

## Development

There are two primary ways to build and run this project: with a local Cabal installation or with Nix.

### Using Cabal

If you have a local Haskell toolchain (GHC and Cabal) installed, you can use the standard commands:

- **Build**: `cabal build`
- **Test**: `cabal test`
- **Run**: `cabal run hledger-ukcgt -- --file your.journal --commodity GOOG --account assets:broker`

### Using Nix

The provided `flake.nix` defines a complete development environment.

#### With `direnv` (Recommended)

If you have `nix` and `direnv` installed (specifically, [nix-direnv](https://github.com/nix-community/nix-direnv) for seamless Nix integration), run `direnv allow` in the project root. This will automatically load the development environment whenever you enter the directory. You can then use the standard Cabal commands as shown above.

#### With `nix` commands

If you prefer to use `nix` commands directly:

- **Build**: `nix build`
- **Test**: `nix develop --command cabal test`
- **Run**: The `--file` option is optional. If not provided, the application will look for the journal file in the `LEDGER_FILE` environment variable or at `~/.hledger.journal`.
  ```shell
  # With all options
  nix run . -- --file your.journal --commodity GOOG --account assets:broker

  # Relying on default journal file location
  nix run . -- --commodity GOOG --account assets:broker
  ```
