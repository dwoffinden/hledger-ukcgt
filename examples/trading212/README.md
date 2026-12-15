# Trading 212 Guide (UK Invest / GIA)

This directory contains a self-contained synthetic example and `hledger` CSV import rules for a **Trading 212** GBP Invest (General Investment Account) CSV export.

## Files in This Example

| File | Purpose |
| :--- | :--- |
| [`trading212.csv`](trading212.csv) | 100% synthetic Trading 212 CSV export (19-column schema, oldest-first). |
| [`trading212.csv.rules`](trading212.csv.rules) | `hledger` CSV import rules mapping Trading 212 rows to `hledger-ukcgt`-compatible accounts. |
| [`auto_trading212.journal`](auto_trading212.journal) | Chronological journal generated via `hledger print --infer-costs -f trading212.csv`. |
| [`trading212.journal`](trading212.journal) | Top-level strict journal declaring accounts, commodities (with `; isin:` and `; market:` tags), and FX rates for ERI. |

## Quick Start

1. Export your transaction history CSV from Trading 212 (Menu -> History -> Export).

1. Check the header row of your downloaded CSV and update the `fields` list in `trading212.csv.rules` if your export omits optional columns (Trading 212 only includes columns such as `Withholding tax`, `Stamp duty reserve tax`, or `Currency conversion fee` when at least one row in the exported period populates them).

1. Convert the CSV into `auto_trading212.journal` (`--infer-costs` computes exact pre-fee `@@` costs from the GBP cash total and any broken-out stamp duty or FX fee):

   ```shell
   hledger print --infer-costs -f examples/trading212/trading212.csv > examples/trading212/auto_trading212.journal
   ```

1. Verify strict account/commodity declarations and ending balances (`1,200 LLOY`, `10 NVDA`, `2 SAP`, `6 VUAG`, `£3,924.28` cash):

   ```shell
   hledger -s -f examples/trading212/trading212.journal check
   hledger -s -f examples/trading212/trading212.journal bal assets:broker:trading212
   ```

1. Run `hledger-ukcgt` on the combined journal:

   ```shell
   # Native UK CGT report across all GIA holdings (including NVDA 10:1 split & VUAG ERI uplift):
   hledger-ukcgt -f examples/trading212/trading212.journal

   # Pipe into cgt-calc:
   hledger-ukcgt -f examples/trading212/trading212.journal -o cgt-calc -x -- --year 2024 --no-report

   # Pipe into cgtcalc (note: cgtcalc does not model offshore fund ERI):
   hledger-ukcgt -f examples/trading212/trading212.journal -o cgtcalc -x
   ```

## Design Notes & Quirks

- **Taxable Invest (GIA) vs Stocks & Shares ISA**: These rules target `assets:broker:trading212`, which `hledger-ukcgt` includes by default. For a Trading 212 ISA export, change `account1` (and `account2` on buys/sells) to `assets:broker:trading212:ISA` — `hledger-ukcgt`'s default `--account` query excludes ISA accounts automatically.
- **Breaking out SDRT and FX fees without rounding errors**: Trading 212 quotes `Price / share` in the listing currency (`GBX`, `EUR`, `USD`) and `Total` in `GBP` inclusive of `Stamp duty reserve tax` and `Currency conversion fee`. Omitting `@ %shareprice %pricecurrency` and running `hledger print --infer-costs` lets `hledger` infer the exact pre-fee `@@ £...` total cost/proceeds alongside `expenses:taxes:stamp-duty` and `expenses:fees:trading212`, passing `hledger -s check` with zero rounding drift on both buys and sells.
- **Stock splits (`Stock split close` / `Stock split open`)**: Trading 212 exports share splits and consolidations as two same-day rows — `Stock split close` removes the pre-split holding and `Stock split open` adds the post-split holding. Both rows map to `equity:splits` in `trading212.csv.rules`, and `hledger-ukcgt` automatically coalesces the same-day pair into a single restructuring event (preserving the Section 104 pool cost).
- **Dynamic CSV columns & timestamps**: Trading 212 exports vary over time — older files name the timestamp column `Time` (without `+00:00`) and omit unused fee/tax columns. Adjust `date-format` (`%Y-%m-%d %T%Q`) and `fields` to match your export header.
- **Free Shares Promotion**: Trading 212 records promotional referral shares as a `Deposit` (`Notes = "Free Shares Promotion"`) immediately followed by a `Market buy` for the same GBP amount. The rules route the deposit to `income:referrals:trading212`, giving the acquired share its GBP market-value cost basis (matching `cgt-calc --trading212-dir`).
- **Stamp duty refunds (`Result adjustment`)**: Trading 212 occasionally credits back over-collected SDRT on a later date as a `Result adjustment` cash entry, which the rules offset against `expenses:taxes:stamp-duty`. Note that `hledger-ukcgt` does not retroactively reduce allowable costs on an earlier purchase from a separate cash-only adjustment row; adjust the original trade's stamp duty posting manually if a refunded SDRT amount is material to your CGT return.
- **Offshore reporting fund ERI (`VUAG`)**: Declaring `; isin: IE00BFMXXD54` and `; market: LSE` on `commodity ... VUAG` (plus the December USD/GBP `P` rate) enables automatic Excess Reported Income cost-basis uplifts in both native `-o text` and `-o cgt-calc -x`.
- **Foreign dividend withholding tax**: `Total` on `Dividend (...)` rows is the net GBP cash credited, `Withholding tax` is reported in the stock's dividend currency (`GBX`/`EUR`/`USD`), and `Exchange rate` is `1 <whtcurrency> = £<fxrate>`. When WHT is non-zero, `trading212.csv.rules` posts `Withholding tax` at `@ £%fxrate` to `expenses:taxes:withholding` and elides `amount2` so `hledger` infers the gross GBP dividend automatically for `hledger-ukcgt --income`.
