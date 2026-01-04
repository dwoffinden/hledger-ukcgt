# `hledger-ukcgt`

**WARNING: The authors are not financial advisors nor tax professionals. This
repository is provided for educational and entertainment purposes only. Using
this tool does not constitute tax advice. You are responsible for the
calculations that go into your own Self Assessment.**

Calculate Capital Gains Tax due from a hledger journal according to UK rules.

See https://gov.uk/capital-gains-tax.

This tool outputs a CSV file compatible with https://cgtcalculator.com.

TODO:

- output compatible with https://github.com/mattjgalloway/cgtcalc
- perform the actual calculations, including:
  - S104 holding
  - "Bed & Breakfast" matching
  - same-day matching
  - allowances per tax year
- multi-commodity output
- corporate spinoffs (e.g. GE spinning off GEV and GEHC)

## Usage

The application is run with the `hledger-ukcgt` command, followed by options. It
will look for a journal file in the `LEDGER_FILE` environment variable or at
`~/.hledger.journal` if the `--file` option is not provided.

### Options

- `-f, --file FILE`
  - Path to your hledger journal file.
  - Optional. Defaults to `LEDGER_FILE` env var or `~/.hledger.journal`.
- `-c, --commodity SYMBOL`
  - The commodity symbol to calculate gains for (e.g., `GOOG`).
  - **Required**.
- `--target-currency SYMBOL`
  - Target currency for all calculations.
  - Default: `£`
- `-a, --account ACCOUNT_REGEX`
  - A regular expression to identify the asset accounts holding the commodity.
  - Default: `^assets`
- `--fees FEES_REGEX`
  - A regular expression to identify transaction fees accounts.
  - Default: `^expenses:fees`
- `--stamp-duty STAMP_DUTY_REGEX`
  - A regular expression to identify stamp duty (tax) accounts.
  - Default: `^expenses:taxes`

### Journal Examples

Here are some minimal examples of how to structure your journal entries.

#### Buy

A straightforward purchase of a stock. The price can be specified with `@`.

```journal
2023-01-15 buy AZN
  assets:broker      10 AZN @ £100
  assets:cash    -£1000
```

#### Sell

A sale of a stock.

```journal
2023-02-20 sell HSBC
  assets:broker    -10 HSBC @ £200
  assets:cash    £2000
```

#### Fees and Stamp Duty

When buying shares, fees and taxes are recorded in separate expense accounts.
The tool will identify these based on the `--fees` and `--stamp-duty` regular
expressions.

```journal
2023-04-01 Stock purchase with fees and stamp duty
  assets:broker            10 ULVR @ £100
  expenses:fees            £5
  expenses:taxes:sdrt      £5  ; Stamp Duty Reserve Tax
  assets:bank          -£1010
```

#### Stock Splits and Consolidations

Stock splits or consolidations are represented as transactions that change the
number of shares without any cash movement, using an `equity:splits` account.

**Split (e.g., 2-for-1)**

If you hold 100 shares and a 2-for-1 split occurs, you receive another 100
shares.

```journal
2023-03-01 2-for-1 Split
  assets:broker:GOOG   100 GOOG
  equity:splits        -100 GOOG
```

**Consolidation (e.g., 1-for-10)**

If you hold 100 shares and a 1-for-10 consolidation occurs, your holding becomes
10 shares.

```journal
2023-03-01 1-for-10 Consolidation
  assets:broker:GOOG   -90 GOOG
  equity:splits        90 GOOG
```

## Development

There are two primary ways to build and run this project: with a local Cabal
installation or with Nix.

### Using Cabal

If you have a local Haskell toolchain (GHC and Cabal) installed, you can use the
standard commands:

- **Build**: `cabal build`
- **Test**: `cabal test`
- **Run**: `cabal run hledger-ukcgt -- [OPTIONS]`

Example:

```shell
cabal run hledger-ukcgt -- --commodity GOOG
```

### Using Nix

The provided `flake.nix` defines a complete development environment.

#### With `direnv` (Recommended)

If you have `nix` and `direnv` installed (specifically,
[nix-direnv](https://github.com/nix-community/nix-direnv) for seamless Nix
integration), run `direnv allow` in the project root. This will automatically
load the development environment whenever you enter the directory. You can then
use the standard Cabal commands as shown above.

#### With `nix` commands

If you prefer to use `nix` commands directly:

- **Build**: `nix build`
- **Test**: `nix develop --command cabal test`
- **Run**: `nix run . -- [OPTIONS]`

Example:

```shell
nix run . -- --commodity GOOG --account "assets:broker"
```
