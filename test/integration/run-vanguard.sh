#!/usr/bin/env bash
# End-to-end integration test for the Vanguard UK Personal Investor synthetic
# example (LoadDocstore.Xlsx + vanguard_import.py):
#   1. Convert LoadDocstore.Xlsx via vanguard_import.py and verify output
#      matches checked-in examples/vanguard/auto_vanguard.journal
#   2. Verify strict `hledger -s check` and wrapper balances across :ISA, :GIA, :SIPP
#   3. Cross-check identical UK CGT results across all three pipelines:
#        a) GIA worksheet exported as CSV -> `cgt-calc --vanguard-file`
#        b) vanguard_import.py -> hledger -> `hledger-ukcgt -o cgt-calc -x` (RAW)
#        c) vanguard_import.py -> hledger -> native `hledger-ukcgt -o text`
#   4. Verify `hledger-ukcgt -o cgtcalc -x` on non-ERI OEIC ("VGLS80A")
set -euo pipefail

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
# shellcheck source=common.sh
source "$SCRIPT_DIR/common.sh"

usage() {
  cat << EOF
Usage: $(basename "$0") [VANGUARD_DIR] [HLEDGER_UKCGT_CMD]

Run end-to-end Vanguard UK (.xlsx -> vanguard_import.py -> hledger -> hledger-ukcgt) integration tests.

Arguments:
  VANGUARD_DIR       Directory containing Vanguard example .Xlsx, vanguard_import.py, and journals
                     (default: ../../examples/vanguard relative to this script)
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

VANGUARD_DIR="${1:-$SCRIPT_DIR/../../examples/vanguard}"
resolve_hledger_ukcgt "${2:-}"
require_tools hledger python3 cgtcalc cgt-calc
setup_cgt_calc_env
work_dir="$WORK_DIR"

# ── 1. LoadDocstore.Xlsx -> auto_vanguard.journal via vanguard_import.py ──

echo "=== Vanguard Step 1: Workbook conversion via vanguard_import.py ==="
cp -r "$VANGUARD_DIR"/. "$work_dir/vanguard"
chmod -R u+w "$work_dir/vanguard"
rm -f "$work_dir/vanguard/auto_vanguard.journal"

python3 "$work_dir/vanguard/vanguard_import.py" \
  "$work_dir/vanguard/LoadDocstore.Xlsx" \
  -o "$work_dir/vanguard/auto_vanguard.journal"

if diff -u <(sed -e :a -e '/^\n*$/{$d;N;ba' -e '}' "$VANGUARD_DIR/auto_vanguard.journal") \
           <(sed -e :a -e '/^\n*$/{$d;N;ba' -e '}' "$work_dir/vanguard/auto_vanguard.journal"); then
  pass "Generated auto_vanguard.journal matches checked-in examples/vanguard/auto_vanguard.journal"
else
  fail "Generated auto_vanguard.journal differs from examples/vanguard/auto_vanguard.journal"
fi

# ── 2. hledger strict check & multi-wrapper balance verification ──────

echo "=== Vanguard Step 2: hledger strict (-s) check & wrapper balances ==="
top_journal="$work_dir/vanguard/vanguard.journal"

if hledger -s -f "$top_journal" check; then
  pass "hledger -s check passed on vanguard.journal (strict declarations + =* assertions)"
else
  fail "hledger -s check failed on $top_journal"
fi

bal_out="$(hledger -s -f "$top_journal" bal assets:broker:vanguard)"
assert_contains "GIA ends with 19.6863 \"VGLS80A\"" '19.6863 "VGLS80A"' "$bal_out"
assert_contains "GIA ends with 170 VUSA" "170 VUSA" "$bal_out"
assert_contains "GIA ends with £40.85 cash" "£40.85 assets:broker:vanguard:GIA" "$bal_out"
assert_contains "ISA ends with 79.9258 VAFTGAG" "79.9258 VAFTGAG" "$bal_out"
assert_contains "SIPP ends with 1,000 VWRP" "1,000 VWRP" "$bal_out"

# ── 3. Direct GIA CSV -> cgt-calc --vanguard-file ────────────────────

echo "=== Vanguard Step 3: Direct GIA sheet CSV -> cgt-calc --vanguard-file ==="
python3 -B - "$work_dir/vanguard" "$work_dir/gia.csv" << "PY"
import csv
import datetime
import pathlib
import sys

vg_dir = pathlib.Path(sys.argv[1])
out_csv = pathlib.Path(sys.argv[2])
sys.path.insert(0, str(vg_dir))
import vanguard_import as vi  # noqa: E402

rows = vi.xlsx_to_rows((vg_dir / "LoadDocstore.Xlsx").read_bytes())
start = next(i for i, r in enumerate(rows) if r and r[0].strip() == "GIA")
end = next(i for i, r in enumerate(rows) if r and r[0].strip() == "Vanguard Personal Pension")
with out_csv.open("w", newline="", encoding="utf-8") as f:
    writer = csv.writer(f)
    for r in rows[start:end]:
        out = list(r)
        if out and out[0].strip().isdigit():
            serial = int(out[0].strip())
            if 30000 <= serial <= 80000:
                dt = vi.EXCEL_EPOCH + datetime.timedelta(days=serial)
                out[0] = dt.strftime("%d/%m/%Y")
        writer.writerow(out)
PY

if direct_out=$(cgt-calc --vanguard-file "$work_dir/gia.csv" \
    --exchange-rates-file "$DUMMY_FX" --no-report --year 2024 2>&1); then
  assert_contains "Direct cgt-calc: GIA cash balance £40.85" "Vanguard: 40.85 (GBP)" "$direct_out"
  assert_contains "Direct cgt-calc: VUSA B&B match" "Bed & breakfast match: VUSA disposed 2024-11-12, re-acquired 2024-11-25" "$direct_out"
  assert_contains "Direct cgt-calc: 2 disposals" "Disposals: 2" "$direct_out"
  assert_contains "Direct cgt-calc: proceeds £10,300.00" "Disposal proceeds: £10,300.00" "$direct_out"
  assert_contains "Direct cgt-calc: allowable costs £8,945.29" "Allowable costs: £8,945.29" "$direct_out"
  assert_contains "Direct cgt-calc: total gain £1,354.71" "Total gain: £1,354.71" "$direct_out"
  assert_contains "Direct cgt-calc: VUSA ERI £5.12" "VUSA: £5.12" "$direct_out"
  assert_contains "Direct cgt-calc: closing LifeStrategy 80% pool 19.69 (£4,960.48)" "LifeStrategy 80% Equity Fund - Accumulation: 19.69, £4,960.48" "$direct_out"
  assert_contains "Direct cgt-calc: closing VUSA pool 170.00 (£12,159.35)" "VUSA: 170.00, £12,159.35" "$direct_out"
else
  echo "$direct_out" >&2
  fail "Direct cgt-calc --vanguard-file failed"
fi

# ── 4. vanguard_import.py -> hledger -> hledger-ukcgt -o cgt-calc -x ─

echo "=== Vanguard Step 4: hledger -> hledger-ukcgt -o cgt-calc -x ==="
if raw_out=$(run_cgt_calc "$top_journal" "" 2024); then
  assert_contains "RAW cgt-calc: VUSA B&B match" "Bed & breakfast match: VUSA disposed 2024-11-12, re-acquired 2024-11-25" "$raw_out"
  assert_contains "RAW cgt-calc: 2 disposals" "Disposals: 2" "$raw_out"
  assert_contains "RAW cgt-calc: proceeds £10,300.00" "Disposal proceeds: £10,300.00" "$raw_out"
  assert_contains "RAW cgt-calc: allowable costs £8,945.29" "Allowable costs: £8,945.29" "$raw_out"
  assert_contains "RAW cgt-calc: total gain £1,354.71" "Total gain: £1,354.71" "$raw_out"
  assert_contains "RAW cgt-calc: VUSA ERI £5.12" "VUSA: £5.12" "$raw_out"
  assert_contains "RAW cgt-calc: closing VGLS80A pool 19.69 (£4,960.48)" "VGLS80A: 19.69, £4,960.48" "$raw_out"
  assert_contains "RAW cgt-calc: closing VUSA pool 170.00 (£12,159.35)" "VUSA: 170.00, £12,159.35" "$raw_out"
else
  echo "$raw_out" >&2
  fail "hledger-ukcgt -o cgt-calc -x failed on Vanguard"
fi

# ── 5. vanguard_import.py -> hledger -> native hledger-ukcgt -o text ─

echo "=== Vanguard Step 5: hledger -> native hledger-ukcgt -o text ==="
eri_args=()
if [[ "${HLEDGER_UKCGT[0]}" == "cabal" && -n "${CGT_CALC_ERI_DIR:-}" ]]; then
  eri_args=(--eri-file "$CGT_CALC_ERI_DIR")
fi
text_out="$("${HLEDGER_UKCGT[@]}" -f "$top_journal" "${eri_args[@]}" -o text)"
assert_contains "Native text: auto-discovers GIA-only VGLS80A & VUSA (excludes ISA & SIPP)" "Commodities (2): VGLS80A, VUSA" "$text_out"
assert_contains "Native text: 2 disposals" "Disposals: 2" "$text_out"
assert_contains "Native text: proceeds £10,300.00" "Disposal proceeds: £10,300.00" "$text_out"
assert_contains "Native text: allowable costs £8,945.29" "Allowable costs: £8,945.29" "$text_out"
assert_contains "Native text: total gains £1,354.71" "Gains before losses: £1,354.71" "$text_out"
assert_contains "Native text: pre-Budget gain £760.48" "to 29 Oct 2024: £760.48 (pre-Budget rate period)" "$text_out"
assert_contains "Native text: post-Budget gain £594.23" "from 30 Oct 2024: £594.23 (post-Budget rate period)" "$text_out"
assert_contains "Native text: VUSA 30-day B&B match" "30-day B&B (2024-11-25): 20 VUSA (cost £1,760.00)" "$text_out"
assert_contains "Native text: VUSA 2024/25 ERI £5.12" "Total ERI for 2024/25: £5.12" "$text_out"
assert_contains "Native text: closing VGLS80A pool 19.6863 (£4,960.48)" "- 19.6863 VGLS80A (cost £4,960.48)" "$text_out"
assert_contains "Native text: closing VUSA pool 170 (£12,159.35)" "- 170 VUSA (cost £12,159.35)" "$text_out"

inc_out="$("${HLEDGER_UKCGT[@]}" -f "$top_journal" "${eri_args[@]}" --income -o text)"
assert_contains "Native text --income: renders Income Summary table" "Income Summary (Dividends, ERI & Interest):" "$inc_out"
assert_contains "Native text --income: 2023/24 IE VUSA dividend £42.00 + GIA interest £0.85" "2023/24 £0.00 £42.00 £0.00 £42.00 £0.85" "$inc_out"
assert_contains "Native text --income: 2024/25 IE VUSA ERI £5.12" "2024/25 £0.00 £0.00 £5.12 £5.12 £0.00" "$inc_out"
assert_contains "Native text --income: SA106 country breakdown for IE cash & ERI" "2023/24 IRL (IE) £42.00 £0.00 £42.00 £0.00" "$inc_out"
assert_contains "Native text --income: SA106 country breakdown for IE ERI" "2024/25 IRL (IE) £0.00 £5.12 £5.12 £0.00" "$inc_out"

# ── 6. cgtcalc verification on non-ERI OEIC (VGLS80A) ───────────────

echo "=== Vanguard Step 6: hledger-ukcgt -o cgtcalc -x (VGLS80A) ==="
cgtcalc_out="$("${HLEDGER_UKCGT[@]}" -f "$top_journal" -c VGLS80A -o cgtcalc -x)"
assert_contains "cgtcalc: VGLS80A gain £760" "SOLD 20 of VGLS80A on 18/06/2024 for GAIN of £760" "$cgtcalc_out"

finish_tests "All Vanguard integration tests passed."
