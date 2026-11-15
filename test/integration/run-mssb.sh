#!/usr/bin/env bash
# End-to-end integration test for the Morgan Stanley StockPlan Connect (MSSB)
# synthetic example dataset and hledger CSV import rules:
#   1. Convert raw MSSB CSVs + .csv.rules into auto_mssb.journal via hledger print
#   2. Verify auto_mssb.journal matches the checked-in file in examples/mssb/
#   3. Verify hledger balance assertions (including 20:1 split `==* 40 GOOG` and
#      `$0.00` reconciled broker cash after wires and US dividend withholding)
#   4. Verify native hledger-ukcgt (-o text), cgtcalc, and cgt-calc across all
#      4 tax years (2021/22 pre-split, 2022/23 post-split, 2024/25 cross-tax-year
#      B&B + S104 fallback, and 2025/26 monthly 30-day B&B drag)
set -euo pipefail

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"

usage() {
  cat << EOF
Usage: $(basename "$0") [MSSB_DIR] [HLEDGER_UKCGT_CMD]

Run end-to-end Morgan Stanley (MSSB) CSV -> hledger -> hledger-ukcgt integration tests.

Arguments:
  MSSB_DIR           Directory containing MSSB example CSVs, .csv.rules, and journals
                     (default: ../../examples/mssb relative to this script)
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

MSSB_DIR="${1:-$SCRIPT_DIR/../../examples/mssb}"

if [[ -n "${2:-}" ]]; then
  HLEDGER_UKCGT=("$2")
elif command -v hledger-ukcgt >/dev/null 2>&1; then
  HLEDGER_UKCGT=("hledger-ukcgt")
elif command -v cabal >/dev/null 2>&1; then
  HLEDGER_UKCGT=("cabal" "run" "-v0" "hledger-ukcgt" "--")
else
  echo "Error: 'hledger-ukcgt' (or 'cabal') not found on PATH." >&2
  echo "Run inside 'nix develop', pass the binary path as the 2nd argument, or run 'nix flake check'." >&2
  echo >&2
  usage >&2
  exit 1
fi

for tool in hledger python3 cgtcalc cgt-calc; do
  if ! command -v "$tool" >/dev/null 2>&1; then
    echo "Error: required tool '$tool' not found on PATH (try running inside 'nix develop')." >&2
    exit 1
  fi
done

failures=0

fail() {
  echo "FAIL: $1" >&2
  failures=$((failures + 1))
}

pass() {
  echo "PASS: $1"
}

assert_contains() {
  local label="$1"
  local expected="$2"
  local actual="$3"
  local normalized
  normalized="$(echo "$actual" | tr -s ' ')"
  if echo "$normalized" | grep -qF "$expected"; then
    pass "$label"
  else
    fail "$label: expected '$expected' in output"
    echo "$actual" >&2
  fi
}

export HOME="${TMPDIR:-/tmp}"
work_dir="$(mktemp -d "${TMPDIR:-/tmp}/mssb-integration.XXXXXX")"
dummy_fx="$work_dir/cgt-calc-fx.csv"
trap 'rm -rf "$work_dir"' EXIT

cat << "EOF" > "$dummy_fx"
month,currency,rate
2018-06-30,CHF,1.31
2018-06-30,EUR,1.13
2018-06-30,MXN,26.4
2018-06-30,USD,1.32
2019-06-30,CHF,1.24
2019-06-30,EUR,1.12
2019-06-30,MXN,24.4
2019-06-30,USD,1.27
2020-06-30,CHF,1.17
2020-06-30,EUR,1.10
2020-06-30,MXN,28.2
2020-06-30,USD,1.24
2021-06-30,CHF,1.27
2021-06-30,EUR,1.16
2021-06-30,MXN,27.5
2021-06-30,USD,1.38
2022-06-30,CHF,1.17
2022-06-30,EUR,1.16
2022-06-30,MXN,24.5
2022-06-30,USD,1.22
2023-06-30,CHF,1.14
2023-06-30,EUR,1.16
2023-06-30,MXN,21.8
2023-06-30,USD,1.27
2024-06-30,CHF,1.14
2024-06-30,EUR,1.18
2024-06-30,MXN,23.3
2024-06-30,USD,1.27
EOF

run_cgt_calc() {
  local journal="$1"
  local year="$2"
  "${HLEDGER_UKCGT[@]}" -f "$journal" -c GOOG -o cgt-calc | cgt-calc --raw-file - --exchange-rates-file "$dummy_fx" --no-report --year "$year" 2>&1
}

# ── 1. fix_presplit_vests.py restoration & idempotency ───────────────

echo "=== MSSB Step 1: fix_presplit_vests.py restoration & idempotency ==="
cp -r "$MSSB_DIR"/. "$work_dir/mssb"
chmod -R u+w "$work_dir/mssb"
rm -f "$work_dir/mssb/auto_mssb.journal"

# Simulate a freshly downloaded post-split Releases Report.csv where pre-2022-07-16
# vests were retroactively scaled by 20x (Quantity * 20, Price / 20).
cat << "EOF" > "$work_dir/mssb/Releases Report.csv"
Vest Date,Order Number,Plan,Type,Status,Price,Quantity,Net Cash Proceeds,Net Share Proceeds,Tax Payment Method
25-Jun-2025,RB0008,GSU Class C,Release,Complete,$180.00,8.000,$0.00,4.000,Fractional Shares
25-May-2025,RB0007,GSU Class C,Release,Complete,$172.00,5.000,$0.00,2.500,Fractional Shares
25-Apr-2025,RB0006,GSU Class C,Release,Complete,$160.00,4.000,$0.00,2.000,Fractional Shares
25-Mar-2025,RB0005,GSU Class C,Release,Complete,$170.00,2.000,$0.00,1.000,Fractional Shares
25-Mar-2025,RB0004,GSU Class C,Release,Complete,$170.00,4.000,$0.00,2.000,Fractional Shares
25-Jun-2022,RB0003,GSU Class C,Release,Complete,$110.00,30.000,$0.00,15.000,Fractional Shares
25-Jun-2022,RB0002,GSU Class C,Release,Complete,$110.00,50.000,$0.00,25.000,Fractional Shares
25-Mar-2022,RB0001,GSU Class C,Release,Complete,$100.00,40.000,$0.00,20.000,Fractional Shares
EOF

python3 "$work_dir/mssb/fix_presplit_vests.py" --in-place "$work_dir/mssb/Releases Report.csv"
if diff -u "$MSSB_DIR/Releases Report.csv" "$work_dir/mssb/Releases Report.csv"; then
  pass "fix_presplit_vests.py restores split-rewritten pre-2022-07-16 vests"
else
  fail "fix_presplit_vests.py output differs from examples/mssb/Releases Report.csv"
fi

python3 "$work_dir/mssb/fix_presplit_vests.py" --in-place "$work_dir/mssb/Releases Report.csv"
if diff -u "$MSSB_DIR/Releases Report.csv" "$work_dir/mssb/Releases Report.csv"; then
  pass "fix_presplit_vests.py is idempotent on already-unadjusted vests"
else
  fail "fix_presplit_vests.py modified already-unadjusted vests on second run"
fi

# ── 2. CSV + .csv.rules -> auto_mssb.journal via hledger print ──────

echo "=== MSSB Step 2: CSV conversion via hledger print ==="
hledger print \
  -f "$work_dir/mssb/Releases Report.csv" \
  -f "$work_dir/mssb/Withdrawals Report.csv" \
  -f "$work_dir/mssb/Withdrawal Wire Report.csv" \
  > "$work_dir/mssb/auto_mssb.journal"

# Normalize trailing blank lines when comparing against the checked-in journal
if diff -u <(sed -e :a -e '/^\n*$/{$d;N;ba' -e '}' "$MSSB_DIR/auto_mssb.journal") \
           <(sed -e :a -e '/^\n*$/{$d;N;ba' -e '}' "$work_dir/mssb/auto_mssb.journal"); then
  pass "Generated auto_mssb.journal matches checked-in examples/mssb/auto_mssb.journal"
else
  fail "Generated auto_mssb.journal differs from examples/mssb/auto_mssb.journal"
fi

# ── 3. hledger strict balance & assertion checks ────────────────────

echo "=== MSSB Step 3: hledger strict (-s) balance & split assertion checks ==="
top_journal="$work_dir/mssb/mssb.journal"

if hledger -s -f "$top_journal" check; then
  pass "hledger -s check passed (strict accounts/commodities + 20:1 split '==* 40 GOOG' assertion)"
else
  fail "hledger -s check failed on $top_journal"
fi

bal_out="$(hledger -s -f "$top_journal" bal assets:broker:MSSB)"
assert_contains "Broker ends with 14.000 GOOG" "14.000 GOOG assets:broker:MSSB" "$bal_out"
if echo "$bal_out" | grep -q '\$'; then
  fail "Broker account should have \$0.00 remaining USD cash, got: $bal_out"
else
  pass "Broker USD cash reconciles to \$0.00 after sale and 5 quarterly dividend wires"
fi

# ── 4. cgtcalc verification across all 4 tax years ──────────────────

echo "=== MSSB Step 4: hledger-ukcgt -> cgtcalc ==="
cgtcalc_out="$("${HLEDGER_UKCGT[@]}" -f "$top_journal" -c GOOG -o cgtcalc | cgtcalc -)"
assert_contains "MSSB cgtcalc: 20:1 split recorded" "18/07/2022 GOOG SPLIT by 20" "$cgtcalc_out"
assert_contains "MSSB cgtcalc 2021/22: pre-split S104 gain £89" "SOLD 1 of GOOG on 29/03/2022 for GAIN of £89" "$cgtcalc_out"
assert_contains "MSSB cgtcalc 2022/23: post-split S104 loss £20" "SOLD 30 of GOOG on 14/10/2022 for LOSS of £20" "$cgtcalc_out"
assert_contains "MSSB cgtcalc 2024/25: cross-tax-year B&B + S104 gain £42" "SOLD 3 of GOOG on 28/03/2025 for GAIN of £42" "$cgtcalc_out"
assert_contains "MSSB cgtcalc 2024/25: B&B match on 25/04/2025" "BED & BREAKFAST: 2 bought on 25/04/2025" "$cgtcalc_out"
assert_contains "MSSB cgtcalc 2025/26: Apr sale B&B loss £13" "SOLD 2 of GOOG on 29/04/2025 for LOSS of £13" "$cgtcalc_out"
assert_contains "MSSB cgtcalc 2025/26: May sale B&B loss £10" "SOLD 2.5 of GOOG on 27/05/2025 for LOSS of £10" "$cgtcalc_out"
assert_contains "MSSB cgtcalc final holdings: 14 GOOG" "GOOG: 14 units" "$cgtcalc_out"

# ── 5. cgt-calc verification across all 4 tax years ─────────────────

echo "=== MSSB Step 5: hledger-ukcgt -> cgt-calc ==="

if out=$(run_cgt_calc "$top_journal" 2021); then
  assert_contains "MSSB cgt-calc 2021/22: gain £89.97" "Total gain: £89.97" "$out"
  assert_contains "MSSB cgt-calc 2021/22: proceeds £1,604.34" "Disposal proceeds: £1,604.34" "$out"
else
  echo "$out" >&2
  fail "MSSB cgt-calc 2021/22: command failed"
fi

if out=$(run_cgt_calc "$top_journal" 2022); then
  assert_contains "MSSB cgt-calc 2022/23: loss £19.64" "Loss: £19.64" "$out"
  assert_contains "MSSB cgt-calc 2022/23: closing pool 10 GOOG (£896.69)" "GOOG: 10.00, £896.69" "$out"
else
  echo "$out" >&2
  fail "MSSB cgt-calc 2022/23: command failed"
fi

if out=$(run_cgt_calc "$top_journal" 2024); then
  assert_contains "MSSB cgt-calc 2024/25: cross-tax-year B&B match" "Bed & breakfast match: GOOG disposed 2025-03-28, re-acquired 2025-04-25" "$out"
  assert_contains "MSSB cgt-calc 2024/25: gain £42.53" "Total gain: £42.53" "$out"
  assert_contains "MSSB cgt-calc 2024/25: costs £339.65" "Allowable costs: £339.65" "$out"
  assert_contains "MSSB cgt-calc 2024/25: closing pool 10 GOOG (£993.31)" "GOOG: 10.00, £993.31" "$out"
else
  echo "$out" >&2
  fail "MSSB cgt-calc 2024/25: command failed"
fi

if out=$(run_cgt_calc "$top_journal" 2025); then
  assert_contains "MSSB cgt-calc 2025/26: Apr->May B&B match" "Bed & breakfast match: GOOG disposed 2025-04-29, re-acquired 2025-05-25" "$out"
  assert_contains "MSSB cgt-calc 2025/26: May->Jun B&B match" "Bed & breakfast match: GOOG disposed 2025-05-27, re-acquired 2025-06-25" "$out"
  assert_contains "MSSB cgt-calc 2025/26: loss £22.41" "Loss: £22.41" "$out"
  assert_contains "MSSB cgt-calc 2025/26: costs £585.34" "Allowable costs: £585.34" "$out"
  assert_contains "MSSB cgt-calc 2025/26: closing pool 14 GOOG (£1,454.07)" "GOOG: 14.00, £1,454.07" "$out"
else
  echo "$out" >&2
  fail "MSSB cgt-calc 2025/26: command failed"
fi

# ── 6. Native -o text verification across all 4 tax years ────────────

echo "=== MSSB Step 6: hledger-ukcgt -o text ==="
text_out="$("${HLEDGER_UKCGT[@]}" -f "$top_journal" -c GOOG -o text)"
assert_contains "MSSB text: multi-year overview table" "Overview Across Tax Years:" "$text_out"
assert_contains "MSSB text 2021/22: pre-split gain £89.97" "Allowable cost: £1,514.36 | Gain: £89.97" "$text_out"
assert_contains "MSSB text 2022/23: 20:1 split corporate action" "2022-07-18: 20:1 split (S104 pool: 2 -> 40 GOOG, cost £3,586.77 unchanged)" "$text_out"
assert_contains "MSSB text 2022/23: post-split loss £19.64" "Allowable cost: £2,690.08 | Loss: £19.64" "$text_out"
assert_contains "MSSB text 2022/23: closing pool 10 GOOG (£896.69)" "Closing S104 pool: 10 GOOG (cost £896.69) [@ £89.67/share]" "$text_out"
assert_contains "MSSB text 2024/25: post-Budget rate period split" "from 30 Oct 2024: £42.53 (post-Budget rate period)" "$text_out"
assert_contains "MSSB text 2024/25: cross-tax-year B&B piece" "30-day B&B (2025-04-25): 2 GOOG (cost £240.32) [@ £120.16/share]" "$text_out"
assert_contains "MSSB text 2024/25: S104 fallback piece" "Section 104 pool: 1 GOOG (cost £99.33) [@ £99.33/share]" "$text_out"
assert_contains "MSSB text 2024/25: cost £339.65 & gain £42.53" "Allowable cost: £339.65 | Gain: £42.53" "$text_out"
assert_contains "MSSB text 2024/25: closing S104 pool 12 GOOG (£1,191.97)" "Closing S104 pool: 12 GOOG (cost £1,191.97) [@ £99.33/share]" "$text_out"
assert_contains "MSSB text 2024/25: physical closing holding note" "(held on 2025-04-05: 10 GOOG; 2 GOOG matched via B&B after 5 April)" "$text_out"
assert_contains "MSSB text 2025/26: Apr->May B&B match" "30-day B&B (2025-05-25): 2 GOOG (cost £254.59) [@ £127.29/share]" "$text_out"
assert_contains "MSSB text 2025/26: May->Jun B&B match" "30-day B&B (2025-06-25): 2.5 GOOG (cost £330.75) [@ £132.30/share]" "$text_out"
assert_contains "MSSB text 2025/26: total allowable costs £585.34" "Allowable costs: £585.34" "$text_out"
assert_contains "MSSB text 2025/26: net loss -£22.41" "Net gain/loss: -£22.41" "$text_out"
assert_contains "MSSB text: final S104 pool 14 GOOG (£1,454.07)" "Final Section 104 pool: 14 GOOG (cost £1,454.07) [@ £103.86/share]" "$text_out"

# ── 7. cgtcalculator.com pre-rebased split output ────────────────────

echo "=== MSSB Step 7: hledger-ukcgt -o cgtcalculator.com ==="
web_out="$("${HLEDGER_UKCGT[@]}" -f "$top_journal" -c GOOG -o cgtcalculator.com)"
if echo "$web_out" | grep -q '^R'; then
  fail "MSSB cgtcalculator.com: unexpected R row in pre-rebased output"
else
  pass "MSSB cgtcalculator.com: omits R rows after pre-rebasing splits"
fi
assert_contains "MSSB cgtcalculator.com: pre-split 1 GOOG buy rebased to 20.0000" $'BUY\t25/03/2022\tGOOG\t20.0000' "$web_out"
assert_contains "MSSB cgtcalculator.com: pre-split 1 GOOG sell rebased to 20.0000" $'SELL\t29/03/2022\tGOOG\t20.0000' "$web_out"

# ── Result ───────────────────────────────────────────────────────────

if [ "$failures" -gt 0 ]; then
  echo "FAILED: $failures assertion(s) failed" >&2
  exit 1
fi

echo "All MSSB integration tests passed."
