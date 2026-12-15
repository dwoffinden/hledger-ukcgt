# Freetrade Guide (UK GIA)

This directory contains a self-contained synthetic example and `hledger` CSV import rules for a **Freetrade** GBP General Investment Account (GIA) Activity Feed export.

## Files in This Example

| File | Purpose |
| :--- | :--- |
| [`freetrade.csv`](freetrade.csv) | 100% synthetic Freetrade Activity Feed CSV export (current 44-column schema, newest-first). |
| [`freetrade.csv.rules`](freetrade.csv.rules) | `hledger` CSV import rules mapping Freetrade rows to `hledger-ukcgt`-compatible accounts. |
| [`auto_freetrade.journal`](auto_freetrade.journal) | Chronological journal generated via `hledger print --infer-costs -f freetrade.csv`. |
| [`freetrade.journal`](freetrade.journal) | Top-level strict journal declaring accounts, commodities (with `; isin:` and `; market:` tags), and FX rates for ERI. |

## Quick Start

1. Export your **Activity Feed** CSV from the Freetrade app (Profile -> Activity -> Export).

1. Convert the CSV into `auto_freetrade.journal` (`hledger` automatically discovers the `.csv.rules` sidecar, reverses Freetrade's newest-first order via `newest-first`, and `--infer-costs` computes exact pre-fee `@@` costs from the cash and fee/stamp-duty postings):

   ```shell
   hledger print --infer-costs -f examples/freetrade/freetrade.csv > examples/freetrade/auto_freetrade.journal
   ```

1. Verify strict account/commodity declarations and ending balances (`150 "3IN"`, `600 "BT.A"`, `5 SWDA`, `£2,424.67` cash, `0 AAPL`):

   ```shell
   hledger -s -f examples/freetrade/freetrade.journal check
   hledger -s -f examples/freetrade/freetrade.journal bal assets:broker:freetrade
   ```

1. Run `hledger-ukcgt` on the combined journal:

   ```shell
   # Native UK CGT report across all GIA holdings (including SWDA ERI uplift):
   hledger-ukcgt -f examples/freetrade/freetrade.journal

   # Pipe into cgt-calc:
   hledger-ukcgt -f examples/freetrade/freetrade.journal -o cgt-calc -x -- --year 2024 --no-report

   # Pipe into cgtcalc (note: cgtcalc does not model offshore fund ERI):
   hledger-ukcgt -f examples/freetrade/freetrade.journal -o cgtcalc -x
   ```

## Design Notes & Quirks

- **Taxable GIA vs ISA/SIPP**: These rules target `assets:broker:freetrade`, which `hledger-ukcgt` includes by default. For a Freetrade ISA or SIPP export, change the broker account in `freetrade.csv.rules` to `assets:broker:freetrade:ISA` or `assets:broker:freetrade:SIPP` — `hledger-ukcgt`'s default `--account` query excludes ISA/SIPP accounts automatically.
- **No fractional-share rounding errors**: Buy and sell rules intentionally omit `@ £%pricepershareinaccountcurrency` and instead post the exact GBP cash movement (`Total Amount in Account Currency`) alongside any `Stamp Duty` (`expenses:taxes:stamp-duty`) or `FX Fee Amount` (`expenses:fees:freetrade`). Passing `--infer-costs` to `hledger print` computes the exact pre-fee `@@` total cost/proceeds for every trade so strict `hledger -s check` passes with zero rounding drift.
- **Quoted tickers (`"3IN"`, `"BT.A"`)**: Quoting `"%ticker"` in the rules ensures tickers starting with digits or containing punctuation parse cleanly in `hledger`, while plain tickers (`AAPL`, `SWDA`) are printed unquoted.
- **Referral free shares (`FREESHARE_ORDER`)**: `freetrade.csv.rules` books promotional referral shares at `@@ £0.00` CGT acquisition cost (matching `cgt-calc --freetrade-file`). If you prefer to book them at market value instead, remove `@@ £0.00` and set `amount2 -£%totalamount`.
- **Offshore reporting fund ERI (`SWDA`)**: Declaring `; isin: IE00B4L5Y983` and `; market: LSE` on `commodity ... SWDA` (plus the December USD/GBP `P` rate) enables automatic Excess Reported Income cost-basis uplifts in both native `-o text` (with `--eri-file` / Nix default) and `-o cgt-calc -x`.
- **Skipped rows**: Non-transaction rows (`MONTHLY_STATEMENT`, `MONTHLY_SHARE_LENDING_STATEMENT`, `TAX_CERTIFICATE`) are skipped automatically.
- **Foreign dividend withholding tax**: Freetrade's `Total Amount in Account Currency` on a `DIVIDEND` row is the net GBP cash received, while `Dividend Withheld Tax Amount` is quoted in the instrument currency. When WHT is non-zero, `freetrade.csv.rules` books WHT to `expenses:taxes:withholding` (eliding `amount2` for GBP dividends so `hledger` infers gross GBP income, and using `@@` on the cash leg for `USD`/`EUR` dividends so gross income and WHT are recorded in the instrument currency and converted by `hledger-ukcgt --income` via `P` FX directives). For dual-resident or re-domiciled stocks whose ISIN prefix differs from their tax residency, override `comment` with `, country:XX` on the relevant dividend rows.
