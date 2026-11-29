# Changelog

All notable changes to `hledger-ukcgt` will be documented in this file.
This project adheres to the [Haskell Package Versioning Policy (PVP)](https://pvp.haskell.org/).

<a id="v0.7.0"></a>

## [0.7.0](https://github.com/dwoffinden/hledger-ukcgt/compare/v0.6.0.1...v0.7.0) — 2026-11-29

### Features

- **Opt-in tax-year dividend, ERI, interest & foreign withholding tax reporting (`--income`)**:
  - Adds `--income`, `--dividends` (default `^income:dividends`), `--interest` (default `^income:interest`), and `--withholding-tax` (default `^expenses:(taxes:withholding|government:deductible)`), respecting `--account` wrapper filtering and converting foreign-currency payments via `P` directives on the payment date.
  - Combines cash dividends with offshore reporting fund ERI per UK tax year (including current tax year YTD) and classifies UK (`SA100`) vs. foreign dividends by country (`SA106`, with paired withholding tax for FTCR) via `; country:` / `; isin:` / `; ticker:` tags.
  - Updates Freetrade, Trading 212, Vanguard, and MSSB broker examples to tag dividend transactions with `; isin:` and `; ticker:`.
- **Structured journal warnings & `--strict` mode**:
  - Surfaces validation warnings (malformed `; isin:` / `; country:` tags, missing `P` FX/market prices on foreign trades or unpriced vests instead of silently defaulting to `£0`, and unclassified dividends under `--income`) in a `Warnings:` block at the bottom of `-o text` reports and on `stderr` for piped external calculator exports.
  - Adds `--strict` to enable extra hygiene checks (active commodities missing `; isin:`, offshore `IE`/`LU` ISINs absent from loaded ERI tables) and exit non-zero when warnings are emitted.

### Breaking Changes

- Validated domain types (`Isin` with ISO 6166 12-character + Luhn check-digit validation, `CountryCode`, and `Market`) replace raw `Text` fields on `CommodityMeta` and `IncomeOrigin`; `Options` and `ExtractedPortfolio` gain new fields for `--income`, `--strict`, and structured `JournalWarning`s.

<a id="v0.6.0.1"></a>

## [0.6.0.1](https://github.com/dwoffinden/hledger-ukcgt/compare/v0.6.0...v0.6.0.1) — 2026-11-28

### Fixes

- Respect `HOME` when set before falling back to `getHomeDirectory` in `resolveJournalPath`, fixing `~/.hledger.journal` lookup in Windows Git Bash / MSYS2 and the Windows `cabal test` suite.
- Guard `LOCALE_ARCHIVE` behind `pkgs.stdenv.isLinux` in `nix/integration-checks.nix` so `nix flake check` evaluates and passes on `aarch64-darwin` (macOS).
- Add cross-platform GitHub Actions CI matrix covering Nix (`x86_64-linux`, `aarch64-linux`, `aarch64-darwin`) and non-Nix Cabal builds (Linux, macOS, Windows).

<a id="v0.6.0"></a>

## [0.6.0](https://github.com/dwoffinden/hledger-ukcgt/releases/tag/v0.6.0) — 2026-11-28

Initial public release (calculating UK Capital Gains Tax from [`hledger`](https://hledger.org) journals).

### Features

- **Native UK Capital Gains Tax engine (`-o text`, default)**:
  - Exact rational calculation of same-day matching ([TCGA 1992](https://legislation.gov.uk/ukpga/1992/12/contents) [s.105](https://legislation.gov.uk/ukpga/1992/12/section/105)), 30-day "Bed & Breakfast" matching ([s.106A(5)–(6)](https://legislation.gov.uk/ukpga/1992/12/section/106A), including restructurings inside the 30-day window and cross-tax-year windows), and Section 104 pooling ([s.104](https://legislation.gov.uk/ukpga/1992/12/section/104)).
  - Stock splits and consolidations (`equity:splits`, including two-row close/open pairs), plus corporate spin-offs and demergers ([s.127](https://legislation.gov.uk/ukpga/1992/12/section/127), [s.129](https://legislation.gov.uk/ukpga/1992/12/section/129)–[s.130](https://legislation.gov.uk/ukpga/1992/12/section/130) market-value apportionment via `; spinoff: PARENT` tags or `equity:splits:PARENT` subaccounts).
  - Offshore reporting fund Excess Reported Income (ERI) cost-basis uplifts and per-tax-year income reporting (`--eri-file` / `--no-eri`; [Offshore Funds (Tax) Regulations 2009](https://legislation.gov.uk/uksi/2009/3001/contents), [reg 94](https://legislation.gov.uk/uksi/2009/3001/regulation/94) & [reg 99](https://legislation.gov.uk/uksi/2009/3001/regulation/99)), with [`cgt-calc`'s ERI CSV tables](https://github.com/cgt-calc/capital-gains-calculator/tree/v4.0.0/cgt_calc/resources/eri) bundled automatically in the Nix build.
  - Multi-commodity portfolio auto-discovery across taxable accounts (`--account` [`hledger` query](https://hledger.org/hledger.html#queries) excluding `ISA`/`LISA`/`JISA`/`SIPP`/`pension` wrappers by default), cross-commodity [Annual Exempt Amounts](https://gov.uk/capital-gains-tax/allowances) (`2008/09`–`2026/27`), `2024/25` pre-/post-[30 October 2024 Autumn Budget](https://gov.uk/government/publications/changes-to-the-rates-of-capital-gains-tax) split, and closing `P`-directive market valuations / unrealised gains and losses.
- **External UK CGT calculator exports & direct `--exec` (`-x`) streaming**:
  - `-o cgt-calc`: [`cgt-calc`](https://github.com/cgt-calc/capital-gains-calculator) RAW CSV format (including `SPIN_OFF`, optional `Market` column, and automatic `--spin-offs-file`, `--isin-translation-file`, and `--prices-file` streamed over a POSIX FIFO pipe — falling back to a temporary file on Windows or when built with `-f-fifo` — when invoked with `-x`).
  - `-o cgtcalc`: [`mattjgalloway/cgtcalc`](https://github.com/mattjgalloway/cgtcalc) and [`LateGenXer/finance`](https://github.com/LateGenXer/finance) format (supports `-x`).
  - `-o cgtcalculator.com`: [`cgtcalculator.com`](https://cgtcalculator.com) tab-separated format (with pre-rebased split quantities/prices).
- **Broker guides, synthetic examples & end-to-end integration tests (`examples/`)**:
  - Freetrade ([`examples/freetrade/`](examples/freetrade/README.md)), Trading 212 ([`examples/trading212/`](examples/trading212/README.md)), Vanguard UK Personal Investor ([`examples/vanguard/`](examples/vanguard/README.md)), Morgan Stanley StockPlan Connect ([`examples/mssb/`](examples/mssb/README.md)), and standalone [ECB](https://ecb.europa.eu/stats/policy_and_exchange_rates/euro_reference_exchange_rates/html/index.en.html) FX / [Tiingo](https://tiingo.com/) price helper scripts ([`fx.py`](examples/scripts/fx.py), [`tiingo.py`](examples/scripts/tiingo.py)).
