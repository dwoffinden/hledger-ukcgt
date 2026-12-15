#!/usr/bin/env bash
# End-to-end integration test for the Trading 212 GBP Invest (GIA) synthetic
# example and hledger CSV import rules:
#   1. Convert trading212.csv + trading212.csv.rules via `hledger print --infer-costs`
#      and verify auto_trading212.journal matches the checked-in file
#   2. Verify strict `hledger -s check` and ending balances (LLOY, NVDA, SAP, VUAG, GBP cash)
#   3. Cross-check identical UK CGT results across all three pipelines:
#        a) Direct Trading 212 CSV -> `cgt-calc --trading212-dir`
#        b) CSV rules -> hledger -> `hledger-ukcgt -o cgt-calc -x` (RAW)
#        c) CSV rules -> hledger -> native `hledger-ukcgt -o text`
#   4. Verify `hledger-ukcgt -o cgtcalc -x` on non-ERI stocks (LLOY, NVDA, SAP)
set -euo pipefail

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
# shellcheck source=common.sh
source "$SCRIPT_DIR/common.sh"

usage() {
  cat << EOF
Usage: $(basename "$0") [TRADING212_DIR] [HLEDGER_UKCGT_CMD]

Run end-to-end Trading 212 CSV -> hledger -> hledger-ukcgt integration tests.

Arguments:
  TRADING212_DIR     Directory containing Trading 212 example CSV, .csv.rules, and journals
                     (default: ../../examples/trading212 relative to this script)
  HLEDGER_UKCGT_CMD  hledger-ukcgt executable or command
                     (default: 'hledger-ukcgt' if on PATH, otherwise 'cabal run -v0 hledger-ukcgt --')

Options:
  -h, --help         Show this help message and exit
EOF
}

if [[ "${1:-}" == "-h" || "${1:-}" == "--help" ]]; then
  usage
  exit 0
fi

TRADING212_DIR="${1:-$SCRIPT_DIR/../../examples/trading212}"
resolve_hledger_ukcgt "${2:-}"
require_tools hledger cgtcalc cgt-calc
setup_cgt_calc_env
work_dir="$WORK_DIR"

# ── 1. CSV + .csv.rules -> auto_trading212.journal via hledger print ─

echo "=== Trading 212 Step 1: CSV conversion via hledger print --infer-costs ==="
cp -r "$TRADING212_DIR"/. "$work_dir/trading212"
chmod -R u+w "$work_dir/trading212"
rm -f "$work_dir/trading212/auto_trading212.journal"

hledger print --infer-costs \
  -f "$work_dir/trading212/trading212.csv" \
  > "$work_dir/trading212/auto_trading212.journal"

if diff -u <(sed -e :a -e '/^\n*$/{$d;N;ba' -e '}' "$TRADING212_DIR/auto_trading212.journal") \
           <(sed -e :a -e '/^\n*$/{$d;N;ba' -e '}' "$work_dir/trading212/auto_trading212.journal"); then
  pass "Generated auto_trading212.journal matches checked-in examples/trading212/auto_trading212.journal"
else
  fail "Generated auto_trading212.journal differs from examples/trading212/auto_trading212.journal"
fi

# ── 2. hledger strict check & ending balance reconciliation ───────────

echo "=== Trading 212 Step 2: hledger strict (-s) check & balance verification ==="
top_journal="$work_dir/trading212/trading212.journal"

if hledger -s -f "$top_journal" check; then
  pass "hledger -s check passed on trading212.journal"
else
  fail "hledger -s check failed on $top_journal"
fi

bal_out="$(hledger -s -f "$top_journal" bal assets:broker:trading212)"
assert_contains "Trading 212 ends with 1,200 LLOY" "1,200.0000000000 LLOY" "$bal_out"
assert_contains "Trading 212 ends with 10 NVDA" "10.0000000000 NVDA" "$bal_out"
assert_contains "Trading 212 ends with 2 SAP" "2.0000000000 SAP" "$bal_out"
assert_contains "Trading 212 ends with 6 VUAG" "6.0000000000 VUAG" "$bal_out"
assert_contains "Trading 212 ends with £3,924.28 cash" "£3,924.28 assets:broker:trading212" "$bal_out"

# ── 3. Direct Trading 212 CSV -> cgt-calc --trading212-dir ──────────

echo "=== Trading 212 Step 3: Direct CSV -> cgt-calc --trading212-dir ==="
mkdir -p "$work_dir/t212-csv-only"
cp "$work_dir/trading212/trading212.csv" "$work_dir/t212-csv-only/"
if direct_out=$(cgt-calc --trading212-dir "$work_dir/t212-csv-only" \
    --exchange-rates-file "$DUMMY_FX" --no-report --year 2024 2>&1); then
  assert_contains "Direct cgt-calc: cash balance £3,924.28" "Trading212: 3924.28 (GBP)" "$direct_out"
  assert_contains "Direct cgt-calc: LLOY B&B match" "Bed & breakfast match: LLOY disposed 2024-11-15, re-acquired 2024-11-25" "$direct_out"
  assert_contains "Direct cgt-calc: 4 disposals" "Disposals: 4" "$direct_out"
  assert_contains "Direct cgt-calc: proceeds £2,680.00" "Disposal proceeds: £2,680.00" "$direct_out"
  assert_contains "Direct cgt-calc: allowable costs £2,170.88" "Allowable costs: £2,170.88" "$direct_out"
  assert_contains "Direct cgt-calc: total gain £509.12" "Total gain: £509.12" "$direct_out"
  assert_contains "Direct cgt-calc: VUAG ERI £8.87" "VUAG: £8.87" "$direct_out"
  assert_contains "Direct cgt-calc: closing LLOY pool 1,200.00 (£603.00)" "LLOY: 1,200.00, £603.00" "$direct_out"
  assert_contains "Direct cgt-calc: closing NVDA pool 10.00 (£721.08)" "NVDA: 10.00, £721.08" "$direct_out"
  assert_contains "Direct cgt-calc: closing SAP pool 2.00 (£320.48)" "SAP: 2.00, £320.48" "$direct_out"
  assert_contains "Direct cgt-calc: closing VUAG pool 6.00 (£485.32)" "VUAG: 6.00, £485.32" "$direct_out"
else
  echo "$direct_out" >&2
  fail "Direct cgt-calc --trading212-dir failed"
fi

# ── 4. CSV rules -> hledger -> hledger-ukcgt -o cgt-calc -x (RAW) ───

echo "=== Trading 212 Step 4: hledger -> hledger-ukcgt -o cgt-calc -x ==="
if raw_out=$(run_cgt_calc "$top_journal" "" 2024); then
  assert_contains "RAW cgt-calc: LLOY B&B match" "Bed & breakfast match: LLOY disposed 2024-11-15, re-acquired 2024-11-25" "$raw_out"
  assert_contains "RAW cgt-calc: 4 disposals" "Disposals: 4" "$raw_out"
  assert_contains "RAW cgt-calc: proceeds £2,680.00" "Disposal proceeds: £2,680.00" "$raw_out"
  assert_contains "RAW cgt-calc: allowable costs £2,170.88" "Allowable costs: £2,170.88" "$raw_out"
  assert_contains "RAW cgt-calc: total gain £509.12" "Total gain: £509.12" "$raw_out"
  assert_contains "RAW cgt-calc: VUAG ERI £8.87" "VUAG: £8.87" "$raw_out"
  assert_contains "RAW cgt-calc: closing LLOY pool 1,200.00 (£603.00)" "LLOY: 1,200.00, £603.00" "$raw_out"
  assert_contains "RAW cgt-calc: closing NVDA pool 10.00 (£721.08)" "NVDA: 10.00, £721.08" "$raw_out"
  assert_contains "RAW cgt-calc: closing SAP pool 2.00 (£320.48)" "SAP: 2.00, £320.48" "$raw_out"
  assert_contains "RAW cgt-calc: closing VUAG pool 6.00 (£485.32)" "VUAG: 6.00, £485.32" "$raw_out"
else
  echo "$raw_out" >&2
  fail "hledger-ukcgt -o cgt-calc -x failed on Trading 212"
fi

# ── 5. CSV rules -> hledger -> native hledger-ukcgt -o text ─────────

echo "=== Trading 212 Step 5: hledger -> native hledger-ukcgt -o text ==="
eri_args=()
if [[ "${HLEDGER_UKCGT[0]}" == "cabal" && -n "${CGT_CALC_ERI_DIR:-}" ]]; then
  eri_args=(--eri-file "$CGT_CALC_ERI_DIR")
fi
text_out="$("${HLEDGER_UKCGT[@]}" -f "$top_journal" "${eri_args[@]}" --income -o text)"
assert_contains "Native text: auto-discovers LLOY, NVDA, SAP, VUAG" "Commodities (4): LLOY, NVDA, SAP, VUAG" "$text_out"
assert_contains "Native text: 4 disposals" "Disposals: 4" "$text_out"
assert_contains "Native text: proceeds £2,680.00" "Disposal proceeds: £2,680.00" "$text_out"
assert_contains "Native text: allowable costs £2,170.88" "Allowable costs: £2,170.88" "$text_out"
assert_contains "Native text: total gains £509.12" "Gains before losses: £509.12" "$text_out"
assert_contains "Native text: pre-Budget gain £98.35" "to 29 Oct 2024: £98.35 (pre-Budget rate period)" "$text_out"
assert_contains "Native text: post-Budget gain £410.77" "from 30 Oct 2024: £410.77 (post-Budget rate period)" "$text_out"
assert_contains "Native text: NVDA 10:1 split corporate action" "2024-06-10: 10:1 split (S104 pool: 2 -> 20 NVDA, cost £1,442.16 unchanged)" "$text_out"
assert_contains "Native text: SAP same-day s.105 match" "Same-day (s.105): 1 SAP (cost £180.27)" "$text_out"
assert_contains "Native text: LLOY 30-day B&B match" "30-day B&B (2024-11-25): 400 LLOY (cost £221.10)" "$text_out"
assert_contains "Native text: NVDA post-split gain £277.42" "Allowable cost: £722.58 | Gain: £277.42" "$text_out"
assert_contains "Native text: VUAG 2024/25 ERI £8.87" "Total ERI for 2024/25: £8.87" "$text_out"
assert_contains "Native text: SAP DE foreign dividend £7.33 with £1.10 WHT" "£7.33" "$text_out"
assert_contains "Native text: SAP DE withholding tax £1.10" "£1.10" "$text_out"
assert_contains "Native text: closing LLOY pool 1200 (£603.00)" "- 1200 LLOY (cost £603.00)" "$text_out"
assert_contains "Native text: closing NVDA pool 10 (£721.08)" "- 10 NVDA (cost £721.08)" "$text_out"
assert_contains "Native text: closing SAP pool 2 (£320.48)" "- 2 SAP (cost £320.48)" "$text_out"
assert_contains "Native text: closing VUAG pool 6 (£485.32)" "- 6 VUAG (cost £485.32)" "$text_out"

# ── 6. cgtcalc verification on non-ERI stocks (LLOY, NVDA, SAP) ─────

echo "=== Trading 212 Step 6: hledger-ukcgt -o cgtcalc -x (non-ERI stocks) ==="
cgtcalc_out="$("${HLEDGER_UKCGT[@]}" -f "$top_journal" -c LLOY -c NVDA -c SAP -o cgtcalc -x)"
assert_contains "cgtcalc: NVDA 10:1 split" "10/06/2024 NVDA SPLIT by 10" "$cgtcalc_out"
assert_contains "cgtcalc: SAP same-day gain £98" "SOLD 3 of SAP on 10/09/2024 for GAIN of £98" "$cgtcalc_out"
assert_contains "cgtcalc: LLOY B&B match" "BED & BREAKFAST: 400 bought on 25/11/2024" "$cgtcalc_out"
assert_contains "cgtcalc: LLOY gain £96" "SOLD 1200 of LLOY on 15/11/2024 for GAIN of £96" "$cgtcalc_out"
assert_contains "cgtcalc: NVDA post-split gain £277" "SOLD 10 of NVDA on 20/01/2025 for GAIN of £277" "$cgtcalc_out"

finish_tests "All Trading 212 integration tests passed."
