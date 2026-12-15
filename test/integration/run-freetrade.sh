#!/usr/bin/env bash
# End-to-end integration test for the Freetrade GBP GIA synthetic example and
# hledger CSV import rules:
#   1. Convert freetrade.csv + freetrade.csv.rules via `hledger print --infer-costs`
#      and verify auto_freetrade.journal matches the checked-in file
#   2. Verify strict `hledger -s check` and ending balances ("3IN", "BT.A", SWDA, GBP cash)
#   3. Cross-check identical UK CGT results across all three pipelines:
#        a) Direct Freetrade CSV -> `cgt-calc --freetrade-file`
#        b) CSV rules -> hledger -> `hledger-ukcgt -o cgt-calc -x` (RAW)
#        c) CSV rules -> hledger -> native `hledger-ukcgt -o text`
#   4. Verify `hledger-ukcgt -o cgtcalc -x` on non-ERI stocks (3IN, AAPL, BT.A)
set -euo pipefail

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
# shellcheck source=common.sh
source "$SCRIPT_DIR/common.sh"

usage() {
  cat << EOF
Usage: $(basename "$0") [FREETRADE_DIR] [HLEDGER_UKCGT_CMD]

Run end-to-end Freetrade CSV -> hledger -> hledger-ukcgt integration tests.

Arguments:
  FREETRADE_DIR      Directory containing Freetrade example CSV, .csv.rules, and journals
                     (default: ../../examples/freetrade relative to this script)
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

FREETRADE_DIR="${1:-$SCRIPT_DIR/../../examples/freetrade}"
resolve_hledger_ukcgt "${2:-}"
require_tools hledger cgtcalc cgt-calc
setup_cgt_calc_env
work_dir="$WORK_DIR"

# ── 1. CSV + .csv.rules -> auto_freetrade.journal via hledger print ──

echo "=== Freetrade Step 1: CSV conversion via hledger print --infer-costs ==="
cp -r "$FREETRADE_DIR"/. "$work_dir/freetrade"
chmod -R u+w "$work_dir/freetrade"
rm -f "$work_dir/freetrade/auto_freetrade.journal"

hledger print --infer-costs \
  -f "$work_dir/freetrade/freetrade.csv" \
  > "$work_dir/freetrade/auto_freetrade.journal"

if diff -u <(sed -e :a -e '/^\n*$/{$d;N;ba' -e '}' "$FREETRADE_DIR/auto_freetrade.journal") \
           <(sed -e :a -e '/^\n*$/{$d;N;ba' -e '}' "$work_dir/freetrade/auto_freetrade.journal"); then
  pass "Generated auto_freetrade.journal matches checked-in examples/freetrade/auto_freetrade.journal"
else
  fail "Generated auto_freetrade.journal differs from examples/freetrade/auto_freetrade.journal"
fi

# ── 2. hledger strict check & ending balance reconciliation ───────────

echo "=== Freetrade Step 2: hledger strict (-s) check & balance verification ==="
top_journal="$work_dir/freetrade/freetrade.journal"

if hledger -s -f "$top_journal" check; then
  pass "hledger -s check passed on freetrade.journal"
else
  fail "hledger -s check failed on $top_journal"
fi

bal_out="$(hledger -s -f "$top_journal" bal assets:broker:freetrade)"
assert_contains "Freetrade ends with 150 \"3IN\"" '150.00000000 "3IN"' "$bal_out"
assert_contains "Freetrade ends with 600 \"BT.A\"" '600.00000000 "BT.A"' "$bal_out"
assert_contains "Freetrade ends with 5 SWDA" "5.00000000 SWDA" "$bal_out"
assert_contains "Freetrade ends with £2,431.87 cash" "£2,431.87 assets:broker:freetrade" "$bal_out"

# ── 3. Direct Freetrade CSV -> cgt-calc --freetrade-file ────────────

echo "=== Freetrade Step 3: Direct CSV -> cgt-calc --freetrade-file ==="
if direct_out=$(cgt-calc --freetrade-file "$work_dir/freetrade/freetrade.csv" \
    --exchange-rates-file "$DUMMY_FX" --no-report --year 2024 2>&1); then
  assert_contains "Direct cgt-calc: cash balance £2,431.87" "Freetrade: 2431.87 (GBP)" "$direct_out"
  assert_contains "Direct cgt-calc: BT.A B&B match" "Bed & breakfast match: BT.A disposed 2024-10-10, re-acquired 2024-10-20" "$direct_out"
  assert_contains "Direct cgt-calc: 4 disposals" "Disposals: 4" "$direct_out"
  assert_contains "Direct cgt-calc: proceeds £2,340.00" "Disposal proceeds: £2,340.00" "$direct_out"
  assert_contains "Direct cgt-calc: allowable costs £1,902.67" "Allowable costs: £1,902.67" "$direct_out"
  assert_contains "Direct cgt-calc: total gain £437.33" "Total gain: £437.33" "$direct_out"
  assert_contains "Direct cgt-calc: SWDA ERI £11.51" "SWDA: £11.51" "$direct_out"
  assert_contains "Direct cgt-calc: closing 3IN pool 150.00 (£450.00)" "3IN: 150.00, £450.00" "$direct_out"
  assert_contains "Direct cgt-calc: closing BT.A pool 600.00 (£723.60)" "BT.A: 600.00, £723.60" "$direct_out"
  assert_contains "Direct cgt-calc: closing SWDA pool 5.00 (£405.76)" "SWDA: 5.00, £405.76" "$direct_out"
else
  echo "$direct_out" >&2
  fail "Direct cgt-calc --freetrade-file failed"
fi

# ── 4. CSV rules -> hledger -> hledger-ukcgt -o cgt-calc -x (RAW) ───

echo "=== Freetrade Step 4: hledger -> hledger-ukcgt -o cgt-calc -x ==="
if raw_out=$(run_cgt_calc "$top_journal" "" 2024); then
  assert_contains "RAW cgt-calc: BT.A B&B match" "Bed & breakfast match: BT.A disposed 2024-10-10, re-acquired 2024-10-20" "$raw_out"
  assert_contains "RAW cgt-calc: 4 disposals" "Disposals: 4" "$raw_out"
  assert_contains "RAW cgt-calc: proceeds £2,340.00" "Disposal proceeds: £2,340.00" "$raw_out"
  assert_contains "RAW cgt-calc: allowable costs £1,902.67" "Allowable costs: £1,902.67" "$raw_out"
  assert_contains "RAW cgt-calc: total gain £437.33" "Total gain: £437.33" "$raw_out"
  assert_contains "RAW cgt-calc: SWDA ERI £11.51" "SWDA: £11.51" "$raw_out"
  assert_contains "RAW cgt-calc: closing 3IN pool 150.00 (£450.00)" "3IN: 150.00, £450.00" "$raw_out"
  assert_contains "RAW cgt-calc: closing BT.A pool 600.00 (£723.60)" "BT.A: 600.00, £723.60" "$raw_out"
  assert_contains "RAW cgt-calc: closing SWDA pool 5.00 (£405.76)" "SWDA: 5.00, £405.76" "$raw_out"
else
  echo "$raw_out" >&2
  fail "hledger-ukcgt -o cgt-calc -x failed on Freetrade"
fi

# ── 5. CSV rules -> hledger -> native hledger-ukcgt -o text ─────────

echo "=== Freetrade Step 5: hledger -> native hledger-ukcgt -o text ==="
eri_args=()
if [[ "${HLEDGER_UKCGT[0]}" == "cabal" && -n "${CGT_CALC_ERI_DIR:-}" ]]; then
  eri_args=(--eri-file "$CGT_CALC_ERI_DIR")
fi
text_out="$("${HLEDGER_UKCGT[@]}" -f "$top_journal" "${eri_args[@]}" --income -o text)"
assert_contains "Native text: auto-discovers 3IN, AAPL, BT.A, SWDA" "Commodities (4): 3IN, AAPL, BT.A, SWDA" "$text_out"
assert_contains "Native text: 4 disposals" "Disposals: 4" "$text_out"
assert_contains "Native text: proceeds £2,340.00" "Disposal proceeds: £2,340.00" "$text_out"
assert_contains "Native text: allowable costs £1,902.67" "Allowable costs: £1,902.67" "$text_out"
assert_contains "Native text: total gains £437.33" "Gains before losses: £437.33" "$text_out"
assert_contains "Native text: pre-Budget gain £186.20" "to 29 Oct 2024: £186.20 (pre-Budget rate period)" "$text_out"
assert_contains "Native text: post-Budget gain £251.13" "from 30 Oct 2024: £251.13 (post-Budget rate period)" "$text_out"
assert_contains "Native text: 3IN same-day s.105 match" "Same-day (s.105): 100 3IN (cost £340.00)" "$text_out"
assert_contains "Native text: BT.A 30-day B&B match" "30-day B&B (2024-10-20): 200 BT.A (cost £281.40)" "$text_out"
assert_contains "Native text: AAPL disposal fee £2.03 & gain £206.89" "Allowable cost: £243.11 | Gain: £206.89" "$text_out"
assert_contains "Native text: SWDA 2024/25 ERI £11.51" "Total ERI for 2024/25: £11.51" "$text_out"
assert_contains "Native text: UK dividends £50.00" "£50.00" "$text_out"
assert_contains "Native text: JE GBP foreign dividend £9.00 with £1.80 WHT" "£1.80" "$text_out"
assert_contains "Native text: US USD foreign dividend £0.80 with £0.12 WHT" "£0.12" "$text_out"
assert_contains "Native text: closing 3IN pool 150 (£450.00)" "- 150 3IN (cost £450.00)" "$text_out"
assert_contains "Native text: closing BT.A pool 600 (£723.60)" "- 600 BT.A (cost £723.60)" "$text_out"
assert_contains "Native text: closing SWDA pool 5 (£405.76)" "- 5 SWDA (cost £405.76)" "$text_out"

# ── 6. cgtcalc verification on non-ERI stocks (3IN, AAPL, BT.A) ─────

echo "=== Freetrade Step 6: hledger-ukcgt -o cgtcalc -x (non-ERI stocks) ==="
cgtcalc_out="$("${HLEDGER_UKCGT[@]}" -f "$top_journal" -c 3IN -c AAPL -c BT.A -o cgtcalc -x)"
assert_contains "cgtcalc: 3IN same-day gain £50" "SOLD 150 of 3IN on 12/08/2024 for GAIN of £50" "$cgtcalc_out"
assert_contains "cgtcalc: BT.A B&B match" "BED & BREAKFAST: 200 bought on 20/10/2024" "$cgtcalc_out"
assert_contains "cgtcalc: BT.A gain £136" "SOLD 600 of BT.A on 10/10/2024 for GAIN of £136" "$cgtcalc_out"
assert_contains "cgtcalc: AAPL gain £206" "SOLD 2.5 of AAPL on 20/11/2024 for GAIN of £206" "$cgtcalc_out"

finish_tests "All Freetrade integration tests passed."
