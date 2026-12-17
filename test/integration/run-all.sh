#!/usr/bin/env bash
# End-to-end integration tests: verify native hledger-ukcgt (-o text) alongside
# cgtcalc and cgt-calc across HMRC worked examples, checking that all three
# produce the expected HMRC gains and allowable costs.
#
# Test cases:
#   1. HMRC CG51590 Example 1 (Ms Davy): B&B match + S104 pool part-disposal
#   2. HMRC CG51590 Example 2 (Mr Browne): S104 pool with 1-for-5 rights issue
#   3. HMRC CG51590 Example 3 (Mrs Mountain): Multi-acquisition S104 pool part-disposal
#   4. HMRC CG51590 Example 4 (The Peninsula Trust): S104 pool with two rights issues
#   5. HMRC HS284 Example 2 (Mr Schneider / Mesopotamia plc): Partial B&B loss + S104 pool
#   6. HMRC HS284 Example 3 (Ms Pierson / Lobster plc): S104 pool with dealing fees
#   7. HMRC CRYPTO22251 (Victoria): Basic S104 pool disposal
#   8. HMRC CRYPTO22252 (Martyn): Application of the same-day rule
#   9. HMRC CRYPTO22253 (Rachel): Application of the 30-day rule across multiple buys/sells
#  10. HMRC CRYPTO22254 (Daniel): Interaction of same-day rule with S104 pool
#  11. HMRC CRYPTO22255 (Melanie): Interaction of 30-day rule with S104 pool
#  12. HMRC CRYPTO22256 (Gulferaz): Interaction of same-day, 30-day and S104 pool
#  13. HMRC CRYPTO22257 (Elina): Crypto-to-crypto exchange across two S104 pools
#  14. HMRC CRYPTO22280 (Terri): Fees satisfied in tokens
set -euo pipefail

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
# shellcheck source=common.sh
source "$SCRIPT_DIR/common.sh"

usage() {
  cat << EOF
Usage: $(basename "$0") [FIXTURES_DIR] [HLEDGER_UKCGT_CMD]

Run end-to-end HMRC Capital Gains Tax integration tests against native text, cgtcalc, and cgt-calc.

Arguments:
  FIXTURES_DIR       Directory containing HMRC .journal fixtures
                     (default: ../fixtures relative to this script)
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

FIXTURES_DIR="${1:-$SCRIPT_DIR/../fixtures}"
resolve_hledger_ukcgt "${2:-}"
require_tools cgtcalc cgt-calc
setup_cgt_calc_env

# ── 1. HMRC CG51590 Example 1 (Ms Davy) ─────────────────────────────
# Disposal 1 (2021/22, B&B match): gain = £60, allowable costs = £6,790
# Disposal 2 (2022/23, S104 pool): gain = £4,444, allowable costs = £3,256

echo "=== CG51590 Example 1 (Ms Davy) ==="
j1="$FIXTURES_DIR/hmrc-cg51590-example1.journal"

out=$("${HLEDGER_UKCGT[@]}" -f "$j1" -c ACME -o text)
assert_contains "CG51590 Ex1 text: B&B match on 2022-04-07" "30-day B&B (2022-04-07): 2000 ACME (cost £6,790.00)" "$out"
assert_contains "CG51590 Ex1 text 2021/22: costs £6790 & gain £60" "Allowable cost: £6,790.00 | Gain: £60.00" "$out"
assert_contains "CG51590 Ex1 text 2022/23: costs £3256 & gain £4444" "Allowable cost: £3,256.00 | Gain: £4,444.00" "$out"
assert_contains "CG51590 Ex1 text: final S104 pool 300 ACME (£444)" "Final Section 104 pool: 300 ACME (cost £444.00)" "$out"

# Also verify non--exec stdout piping explicitly alongside -x
out_pipe=$("${HLEDGER_UKCGT[@]}" -f "$j1" -c ACME -o cgtcalc | cgtcalc -)
assert_contains "CG51590 Ex1 cgtcalc (stdout pipe): B&B gain £60" "GAIN of £60" "$out_pipe"
if out_pipe=$("${HLEDGER_UKCGT[@]}" -f "$j1" -c ACME -o cgt-calc | cgt-calc --raw-file - --exchange-rates-file "$DUMMY_FX" --no-report --year 2021 2>&1); then
  assert_contains "CG51590 Ex1 cgt-calc (stdout pipe) 2021/22: gain £60" "Total gain: £60.00" "$out_pipe"
else
  echo "$out_pipe" >&2
  fail "CG51590 Ex1 cgt-calc (stdout pipe) 2021/22: command failed"
fi

out=$("${HLEDGER_UKCGT[@]}" -f "$j1" -c ACME -o cgtcalc -x)
assert_contains "CG51590 Ex1 cgtcalc: B&B gain £60" "GAIN of £60" "$out"
assert_contains "CG51590 Ex1 cgtcalc: S104 gain £4444" "GAIN of £4444" "$out"

if out=$(run_cgt_calc "$j1" ACME 2021); then
  assert_contains "CG51590 Ex1 cgt-calc 2021/22: gain £60" "Total gain: £60.00" "$out"
  assert_contains "CG51590 Ex1 cgt-calc 2021/22: costs £6790" "Allowable costs: £6,790.00" "$out"
else
  echo "$out" >&2
  fail "CG51590 Ex1 cgt-calc 2021/22: command failed"
fi

if out=$(run_cgt_calc "$j1" ACME 2022); then
  assert_contains "CG51590 Ex1 cgt-calc 2022/23: gain £4444" "Total gain: £4,444.00" "$out"
  assert_contains "CG51590 Ex1 cgt-calc 2022/23: costs £3256" "Allowable costs: £3,256.00" "$out"
else
  echo "$out" >&2
  fail "CG51590 Ex1 cgt-calc 2022/23: command failed"
fi

# ── 2. HMRC CG51590 Example 2 (Mr Browne) ───────────────────────────
# S104 pool with 1-for-5 rights issue (24,000 shares, cost £6,160)
# Disposal (2022/23): 7,500 shares for £3,000 -> cost = £1,925, gain = £1,075

echo "=== CG51590 Example 2 (Mr Browne) ==="
j2="$FIXTURES_DIR/hmrc-cg51590-example2.journal"

out=$("${HLEDGER_UKCGT[@]}" -f "$j2" -c BROWNE -o text)
assert_contains "CG51590 Ex2 text: costs £1925" "Allowable costs: £1,925.00" "$out"
assert_contains "CG51590 Ex2 text: gain £1075" "Net gain/loss: £1,075.00" "$out"

out=$("${HLEDGER_UKCGT[@]}" -f "$j2" -c BROWNE -o cgtcalc -x)
assert_contains "CG51590 Ex2 cgtcalc: S104 gain £1075" "GAIN of £1075" "$out"

if out=$(run_cgt_calc "$j2" BROWNE 2022); then
  assert_contains "CG51590 Ex2 cgt-calc 2022/23: gain £1075" "Total gain: £1,075.00" "$out"
  assert_contains "CG51590 Ex2 cgt-calc 2022/23: costs £1925" "Allowable costs: £1,925.00" "$out"
else
  echo "$out" >&2
  fail "CG51590 Ex2 cgt-calc 2022/23: command failed"
fi

# ── 3. HMRC CG51590 Example 3 (Mrs Mountain) ────────────────────────
# S104 pool (21,500 shares, cost £83,500)
# Disposal (2022/23): 16,500 shares for £114,675
# Exact cost = £64,081.40 (HMRC rounds to £64,081), gain = £50,593.60 (£50,594)

echo "=== CG51590 Example 3 (Mrs Mountain) ==="
j3="$FIXTURES_DIR/hmrc-cg51590-example3.journal"

out=$("${HLEDGER_UKCGT[@]}" -f "$j3" -c MOUNTAIN -o text)
assert_contains "CG51590 Ex3 text: costs £64081.40" "Allowable costs: £64,081.40" "$out"
assert_contains "CG51590 Ex3 text: gain £50593.60" "Net gain/loss: £50,593.60" "$out"
assert_contains "CG51590 Ex3 text: taxable gain £38293.60" "Taxable gain*: £38,293.60" "$out"

out=$("${HLEDGER_UKCGT[@]}" -f "$j3" -c MOUNTAIN -o cgtcalc -x)
assert_contains "CG51590 Ex3 cgtcalc: S104 gain £50593" "GAIN of £50593" "$out"

if out=$(run_cgt_calc "$j3" MOUNTAIN 2022); then
  assert_contains "CG51590 Ex3 cgt-calc 2022/23: gain £50593.60" "Total gain: £50,593.60" "$out"
  assert_contains "CG51590 Ex3 cgt-calc 2022/23: costs £64081.40" "Allowable costs: £64,081.40" "$out"
else
  echo "$out" >&2
  fail "CG51590 Ex3 cgt-calc 2022/23: command failed"
fi

# ── 4. HMRC CG51590 Example 4 (The Peninsula Trust) ─────────────────
# S104 pool with two rights issues (45,000 shares, cost £33,600)
# Disposal (2021/22): 20,000 shares for £39,000
# Exact cost = £14,933.33 (HMRC rounds up to £14,934), gain = £24,066.67 (£24,066)

echo "=== CG51590 Example 4 (The Peninsula Trust) ==="
j4="$FIXTURES_DIR/hmrc-cg51590-example4.journal"

out=$("${HLEDGER_UKCGT[@]}" -f "$j4" -c PENINSULA -o text)
assert_contains "CG51590 Ex4 text: costs £14933.33" "Allowable costs: £14,933.33" "$out"
assert_contains "CG51590 Ex4 text: gain £24066.67" "Net gain/loss: £24,066.67" "$out"
assert_contains "CG51590 Ex4 text: taxable gain £11766.67" "Taxable gain*: £11,766.67" "$out"

out=$("${HLEDGER_UKCGT[@]}" -f "$j4" -c PENINSULA -o cgtcalc -x)
assert_contains "CG51590 Ex4 cgtcalc: S104 gain £24066" "GAIN of £24066" "$out"

if out=$(run_cgt_calc "$j4" PENINSULA 2021); then
  assert_contains "CG51590 Ex4 cgt-calc 2021/22: gain £24066.67" "Total gain: £24,066.67" "$out"
  assert_contains "CG51590 Ex4 cgt-calc 2021/22: costs £14933.33" "Allowable costs: £14,933.33" "$out"
else
  echo "$out" >&2
  fail "CG51590 Ex4 cgt-calc 2021/22: command failed"
fi

# ── 5. HMRC HS284 Example 2 (Mr Schneider / Mesopotamia plc) ────────
# S104 pool (9,500 shares @ £1.00 = £9,500)
# Disposal (2021-08-30, tax year 2021/22): 4,000 shares for £6,000, followed by
# B&B purchase of 500 shares on 2021-09-11 for £850:
#   - 500 shares B&B match: proceeds £750 - cost £850 = £100 loss
#   - 3,500 shares S104 match: proceeds £5,250 - cost £3,500 = £1,750 gain
#   - Net gain = £1,650, total allowable costs = £4,350

echo "=== HS284 Example 2 (Mr Schneider / Mesopotamia plc) ==="
j_hs284_ex2="$FIXTURES_DIR/hmrc-hs284-example2.journal"

out=$("${HLEDGER_UKCGT[@]}" -f "$j_hs284_ex2" -c MESO -o text)
assert_contains "HS284 Ex2 text: B&B piece" "30-day B&B (2021-09-11): 500 MESO (cost £850.00)" "$out"
assert_contains "HS284 Ex2 text: S104 piece" "Section 104 pool: 3500 MESO (cost £3,500.00)" "$out"
assert_contains "HS284 Ex2 text: costs £4350" "Allowable costs: £4,350.00" "$out"
assert_contains "HS284 Ex2 text: net gain £1650" "Net gain/loss: £1,650.00" "$out"

out=$("${HLEDGER_UKCGT[@]}" -f "$j_hs284_ex2" -c MESO -o cgtcalc -x)
assert_contains "HS284 Ex2 cgtcalc: net gain £1650" "GAIN of £1650" "$out"

if out=$(run_cgt_calc "$j_hs284_ex2" MESO 2021); then
  assert_contains "HS284 Ex2 cgt-calc 2021/22: net gain £1650" "Total gain: £1,650.00" "$out"
  assert_contains "HS284 Ex2 cgt-calc 2021/22: costs £4350" "Allowable costs: £4,350.00" "$out"
else
  echo "$out" >&2
  fail "HS284 Ex2 cgt-calc 2021/22: command failed"
fi

# ── 6. HMRC HS284 Example 3 (Ms Pierson / Lobster plc) ──────────────
# S104 pool with dealing costs (1,500 shares, cost £6,280)
# Disposal 1 (2021-05-20, tax year 2021/22): 700 shares for £3,360 with £100 fee
#   Pool cost = £2,930.67 (£2,931) + £100 fee = £3,030.67, gain = £329.33 (£329)
# Disposal 2 (2023-02-15, tax year 2022/23): 400 shares for £2,080 with £105 fee
#   Pool cost = £1,674.67 (£1,675) + £105 fee = £1,779.67, gain = £300.33 (£300)

echo "=== HS284 Example 3 (Ms Pierson / Lobster plc) ==="
j5="$FIXTURES_DIR/hmrc-hs284-example3.journal"

out=$("${HLEDGER_UKCGT[@]}" -f "$j5" -c LOBSTER -o text)
assert_contains "HS284 Ex3 text: Disposal 1 fee £100" "Sold 700 LOBSTER for £3,360.00 (disposal costs: £100.00)" "$out"
assert_contains "HS284 Ex3 text: Disposal 1 cost £3030.67 & gain £329.33" "Allowable cost: £3,030.67 | Gain: £329.33" "$out"
assert_contains "HS284 Ex3 text: Disposal 2 fee £105" "Sold 400 LOBSTER for £2,080.00 (disposal costs: £105.00)" "$out"
assert_contains "HS284 Ex3 text: Disposal 2 cost £1779.67 & gain £300.33" "Allowable cost: £1,779.67 | Gain: £300.33" "$out"

out=$("${HLEDGER_UKCGT[@]}" -f "$j5" -c LOBSTER -o cgtcalc -x)
assert_contains "HS284 Ex3 cgtcalc: Disposal 1 gain £329" "GAIN of £329" "$out"
assert_contains "HS284 Ex3 cgtcalc: Disposal 2 gain £300" "GAIN of £300" "$out"

if out=$(run_cgt_calc "$j5" LOBSTER 2021); then
  assert_contains "HS284 Ex3 cgt-calc 2021/22: gain £329.33" "Total gain: £329.33" "$out"
  assert_contains "HS284 Ex3 cgt-calc 2021/22: costs £3030.67" "Allowable costs: £3,030.67" "$out"
else
  echo "$out" >&2
  fail "HS284 Ex3 cgt-calc 2021/22: command failed"
fi

if out=$(run_cgt_calc "$j5" LOBSTER 2022); then
  assert_contains "HS284 Ex3 cgt-calc 2022/23: gain £300.33" "Total gain: £300.33" "$out"
  assert_contains "HS284 Ex3 cgt-calc 2022/23: costs £1779.67" "Allowable costs: £1,779.67" "$out"
else
  echo "$out" >&2
  fail "HS284 Ex3 cgt-calc 2022/23: command failed"
fi

# ── 7. HMRC CRYPTO22251 (Victoria) ──────────────────────────────────
# Basic S104 pool disposal: 150 TOKENA (cost £126,000), sell 50 for £300,000
# Allowable cost = £42,000, gain = £258,000

echo "=== CRYPTO22251 (Victoria) ==="
j_c1="$FIXTURES_DIR/hmrc-crypto22251.journal"

out=$("${HLEDGER_UKCGT[@]}" -f "$j_c1" -c TOKENA -o text)
assert_contains "CRYPTO22251 text: costs £42000" "Allowable costs: £42,000.00" "$out"
assert_contains "CRYPTO22251 text: gain £258000" "Net gain/loss: £258,000.00" "$out"
assert_contains "CRYPTO22251 text: taxable gain £245700" "Taxable gain*: £245,700.00" "$out"

out=$("${HLEDGER_UKCGT[@]}" -f "$j_c1" -c TOKENA -o cgtcalc -x)
assert_contains "CRYPTO22251 cgtcalc: S104 gain £258000" "GAIN of £258000" "$out"

if out=$(run_cgt_calc "$j_c1" TOKENA 2021); then
  assert_contains "CRYPTO22251 cgt-calc 2021/22: gain £258000" "Total gain: £258,000.00" "$out"
  assert_contains "CRYPTO22251 cgt-calc 2021/22: costs £42000" "Allowable costs: £42,000.00" "$out"
else
  echo "$out" >&2
  fail "CRYPTO22251 cgt-calc 2021/22: command failed"
fi

# ── 8. HMRC CRYPTO22252 (Martyn) ────────────────────────────────────
# Same-day rule: sell 1,000 (£800) + sell 500 (£600) = 1,500 (£1,400) matched
# against 1,500 of 1,600 bought same day (£1,000) -> cost = £937.50, gain = £462.50

echo "=== CRYPTO22252 (Martyn) ==="
j_c2="$FIXTURES_DIR/hmrc-crypto22252.journal"

out=$("${HLEDGER_UKCGT[@]}" -f "$j_c2" -c TOKENB -o text)
assert_contains "CRYPTO22252 text: same-day piece" "Same-day (s.105): 1500 TOKENB (cost £937.50)" "$out"
assert_contains "CRYPTO22252 text: costs £937.50" "Allowable costs: £937.50" "$out"
assert_contains "CRYPTO22252 text: gain £462.50" "Net gain/loss: £462.50" "$out"

out=$("${HLEDGER_UKCGT[@]}" -f "$j_c2" -c TOKENB -o cgtcalc -x)
assert_contains "CRYPTO22252 cgtcalc: same-day gain £462" "GAIN of £462" "$out"

if out=$(run_cgt_calc "$j_c2" TOKENB 2021); then
  assert_contains "CRYPTO22252 cgt-calc 2021/22: gain £462.50" "Total gain: £462.50" "$out"
  assert_contains "CRYPTO22252 cgt-calc 2021/22: costs £937.50" "Allowable costs: £937.50" "$out"
else
  echo "$out" >&2
  fail "CRYPTO22252 cgt-calc 2021/22: command failed"
fi

# ── 9. HMRC CRYPTO22253 (Rachel) ────────────────────────────────────
# 30-day rule across 2 disposals:
#   - 2021-03-31 (tax year 2020/21): sell 1,000 (£400), matched B&B with
#     700 (£175) on 21 Apr + 300 (£60) on 28 Apr -> cost = £235, gain = £165
#   - 2021-04-20 (tax year 2021/22): sell 500 (£150), matched B&B with
#     200 (£40) on 28 Apr + 300 (£90) on 1 May -> cost = £130, gain = £20

echo "=== CRYPTO22253 (Rachel) ==="
j_c3="$FIXTURES_DIR/hmrc-crypto22253.journal"

out=$("${HLEDGER_UKCGT[@]}" -f "$j_c3" -c TOKENC -o text)
assert_contains "CRYPTO22253 text 2020/21: cost £235 & gain £165" "Allowable cost: £235.00 | Gain: £165.00" "$out"
assert_contains "CRYPTO22253 text 2021/22: cost £130 & gain £20" "Allowable cost: £130.00 | Gain: £20.00" "$out"
assert_contains "CRYPTO22253 text: final pool 2200 TOKENC (£1060)" "Final Section 104 pool: 2200 TOKENC (cost £1,060.00)" "$out"

out=$("${HLEDGER_UKCGT[@]}" -f "$j_c3" -c TOKENC -o cgtcalc -x)
assert_contains "CRYPTO22253 cgtcalc: Disposal 1 B&B gain £165" "GAIN of £165" "$out"
assert_contains "CRYPTO22253 cgtcalc: Disposal 2 B&B gain £20" "GAIN of £20" "$out"

if out=$(run_cgt_calc "$j_c3" TOKENC 2020); then
  assert_contains "CRYPTO22253 cgt-calc 2020/21: gain £165" "Total gain: £165.00" "$out"
  assert_contains "CRYPTO22253 cgt-calc 2020/21: costs £235" "Allowable costs: £235.00" "$out"
else
  echo "$out" >&2
  fail "CRYPTO22253 cgt-calc 2020/21: command failed"
fi

if out=$(run_cgt_calc "$j_c3" TOKENC 2021); then
  assert_contains "CRYPTO22253 cgt-calc 2021/22: gain £20" "Total gain: £20.00" "$out"
  assert_contains "CRYPTO22253 cgt-calc 2021/22: costs £130" "Allowable costs: £130.00" "$out"
else
  echo "$out" >&2
  fail "CRYPTO22253 cgt-calc 2021/22: command failed"
fi

# ── 10. HMRC CRYPTO22254 (Daniel) ───────────────────────────────────
# Same-day rule + S104 pool on 2021-01-31 (tax year 2020/21):
#   Sold 7,000 (£642), bought 6,500 (£500) same day + 500 from S104 (£62.50)
#   Total allowable cost = £562.50, net gain = £79.50 (£79)

echo "=== CRYPTO22254 (Daniel) ==="
j_c4="$FIXTURES_DIR/hmrc-crypto22254.journal"

out=$("${HLEDGER_UKCGT[@]}" -f "$j_c4" -c TOKEND -o text)
assert_contains "CRYPTO22254 text: same-day piece" "Same-day (s.105): 6500 TOKEND (cost £500.00)" "$out"
assert_contains "CRYPTO22254 text: S104 piece" "Section 104 pool: 500 TOKEND (cost £62.50)" "$out"
assert_contains "CRYPTO22254 text: costs £562.50" "Allowable costs: £562.50" "$out"
assert_contains "CRYPTO22254 text: gain £79.50" "Net gain/loss: £79.50" "$out"

out=$("${HLEDGER_UKCGT[@]}" -f "$j_c4" -c TOKEND -o cgtcalc -x)
assert_contains "CRYPTO22254 cgtcalc: net gain £79" "GAIN of £79" "$out"

if out=$(run_cgt_calc "$j_c4" TOKEND 2020); then
  assert_contains "CRYPTO22254 cgt-calc 2020/21: gain £79.50" "Total gain: £79.50" "$out"
  assert_contains "CRYPTO22254 cgt-calc 2020/21: costs £562.50" "Allowable costs: £562.50" "$out"
else
  echo "$out" >&2
  fail "CRYPTO22254 cgt-calc 2020/21: command failed"
fi

# ── 11. HMRC CRYPTO22255 (Melanie) ──────────────────────────────────
# 30-day rule + S104 pool:
#   500 B&B (£20,000 - £17,500 = £2,500) + 3,500 S104 (£140,000 - £50,000 = £90,000)
#   Total gain = £92,500 (cgtcalc truncates £14.28571429 * 3,500 -> £92,499),
#   total allowable cost = £67,500

echo "=== CRYPTO22255 (Melanie) ==="
j_c5="$FIXTURES_DIR/hmrc-crypto22255.journal"

out=$("${HLEDGER_UKCGT[@]}" -f "$j_c5" -c TOKENE -o text)
assert_contains "CRYPTO22255 text: costs £67500" "Allowable costs: £67,500.00" "$out"
assert_contains "CRYPTO22255 text: exact gain £92500" "Net gain/loss: £92,500.00" "$out"
assert_contains "CRYPTO22255 text: taxable gain £80200" "Taxable gain*: £80,200.00" "$out"

out=$("${HLEDGER_UKCGT[@]}" -f "$j_c5" -c TOKENE -o cgtcalc -x)
assert_contains "CRYPTO22255 cgtcalc: total gain £92499" "GAIN of £92499" "$out"
assert_contains "CRYPTO22255 cgtcalc: allowable costs £67500" "allowable costs = 67500" "$out"

if out=$(run_cgt_calc "$j_c5" TOKENE 2021); then
  assert_contains "CRYPTO22255 cgt-calc 2021/22: gain £92500" "Total gain: £92,500.00" "$out"
  assert_contains "CRYPTO22255 cgt-calc 2021/22: costs £67500" "Allowable costs: £67,500.00" "$out"
else
  echo "$out" >&2
  fail "CRYPTO22255 cgt-calc 2021/22: command failed"
fi

# ── 12. HMRC CRYPTO22256 (Gulferaz) ─────────────────────────────────
# Same-day + 30-day + S104 pool:
#   - 31 Jul disposal: gain = £15,000 (£5,000 same-day + £10,000 B&B)
#   - 5 Aug disposal: gain = £10,000 (B&B)
#   - 7 Aug disposal: loss = £163,636.36 (£150,000 - £313,636.36 S104; £163,637 rounded)
#   - Total gains = £25,000, loss = £163,636.36, total costs = £538,636.36

echo "=== CRYPTO22256 (Gulferaz) ==="
j_c6="$FIXTURES_DIR/hmrc-crypto22256.journal"

out=$("${HLEDGER_UKCGT[@]}" -f "$j_c6" -c TOKENF -o text)
assert_contains "CRYPTO22256 text: total gains £25000" "Gains before losses: £25,000.00" "$out"
assert_contains "CRYPTO22256 text: total losses £163636.36" "Losses in the year: £163,636.36" "$out"
assert_contains "CRYPTO22256 text: net loss -£138636.36" "Net gain/loss: -£138,636.36" "$out"
assert_contains "CRYPTO22256 text: costs £538636.36" "Allowable costs: £538,636.36" "$out"

out=$("${HLEDGER_UKCGT[@]}" -f "$j_c6" -c TOKENF -o cgtcalc -x)
assert_contains "CRYPTO22256 cgtcalc: 31 Jul gain £15000" "GAIN of £15000" "$out"
assert_contains "CRYPTO22256 cgtcalc: 5 Aug gain £10000" "GAIN of £10000" "$out"
assert_contains "CRYPTO22256 cgtcalc: 7 Aug loss £163637" "LOSS of £163637" "$out"

if out=$(run_cgt_calc "$j_c6" TOKENF 2021); then
  assert_contains "CRYPTO22256 cgt-calc 2021/22: gain £25000" "Gain: £25,000.00" "$out"
  assert_contains "CRYPTO22256 cgt-calc 2021/22: loss £163636.36" "Loss: £163,636.36" "$out"
  assert_contains "CRYPTO22256 cgt-calc 2021/22: costs £538636.36" "Allowable costs: £538,636.36" "$out"
else
  echo "$out" >&2
  fail "CRYPTO22256 cgt-calc 2021/22: command failed"
fi

# ── 13. HMRC CRYPTO22257 (Elina) ────────────────────────────────────
# Crypto-to-crypto exchange across TOKENG and TOKENH:
#   TOKENG: 31 Aug gain = £280, 16 Sep loss = £120 (costs = £5,770)
#   TOKENH: 31 Aug gain = £266.67 (£266), 4 Sep gain = £18, 27 Oct loss = £1,416.67 (£1,417) (costs = £6,040)

echo "=== CRYPTO22257 (Elina - TOKENG & TOKENH) ==="
j_c7="$FIXTURES_DIR/hmrc-crypto22257.journal"

out=$("${HLEDGER_UKCGT[@]}" -f "$j_c7" -c TOKENG -o text)
assert_contains "CRYPTO22257 TOKENG text: gains £280" "Gains before losses: £280.00" "$out"
assert_contains "CRYPTO22257 TOKENG text: losses £120" "Losses in the year: £120.00" "$out"
assert_contains "CRYPTO22257 TOKENG text: net gain £160" "Net gain/loss: £160.00" "$out"
assert_contains "CRYPTO22257 TOKENG text: costs £5770" "Allowable costs: £5,770.00" "$out"

out=$("${HLEDGER_UKCGT[@]}" -f "$j_c7" -c TOKENG -o cgtcalc -x)
assert_contains "CRYPTO22257 TOKENG cgtcalc: 31 Aug gain £280" "GAIN of £280" "$out"
assert_contains "CRYPTO22257 TOKENG cgtcalc: 16 Sep loss £120" "LOSS of £120" "$out"

if out=$(run_cgt_calc "$j_c7" TOKENG 2021); then
  assert_contains "CRYPTO22257 TOKENG cgt-calc 2021/22: gain £280" "Gain: £280.00" "$out"
  assert_contains "CRYPTO22257 TOKENG cgt-calc 2021/22: loss £120" "Loss: £120.00" "$out"
  assert_contains "CRYPTO22257 TOKENG cgt-calc 2021/22: costs £5770" "Allowable costs: £5,770.00" "$out"
else
  echo "$out" >&2
  fail "CRYPTO22257 TOKENG cgt-calc 2021/22: command failed"
fi

out=$("${HLEDGER_UKCGT[@]}" -f "$j_c7" -c TOKENH -o text)
assert_contains "CRYPTO22257 TOKENH text: gains £284.67" "Gains before losses: £284.67" "$out"
assert_contains "CRYPTO22257 TOKENH text: losses £1416.67" "Losses in the year: £1,416.67" "$out"
assert_contains "CRYPTO22257 TOKENH text: net loss -£1132" "Net gain/loss: -£1,132.00" "$out"
assert_contains "CRYPTO22257 TOKENH text: costs £6040" "Allowable costs: £6,040.00" "$out"

out=$("${HLEDGER_UKCGT[@]}" -f "$j_c7" -c TOKENH -o cgtcalc -x)
assert_contains "CRYPTO22257 TOKENH cgtcalc: 31 Aug gain £266" "GAIN of £266" "$out"
assert_contains "CRYPTO22257 TOKENH cgtcalc: 4 Sep gain £18" "GAIN of £18" "$out"
assert_contains "CRYPTO22257 TOKENH cgtcalc: 27 Oct loss £1417" "LOSS of £1417" "$out"

if out=$(run_cgt_calc "$j_c7" TOKENH 2021); then
  assert_contains "CRYPTO22257 TOKENH cgt-calc 2021/22: gain £284.67" "Gain: £284.67" "$out"
  assert_contains "CRYPTO22257 TOKENH cgt-calc 2021/22: loss £1416.67" "Loss: £1,416.67" "$out"
  assert_contains "CRYPTO22257 TOKENH cgt-calc 2021/22: costs £6040" "Allowable costs: £6,040.00" "$out"
else
  echo "$out" >&2
  fail "CRYPTO22257 TOKENH cgt-calc 2021/22: command failed"
fi

# Combined multi-commodity auto-discovery (no -c) and repeatable -c across text, cgtcalc, and cgt-calc
out=$("${HLEDGER_UKCGT[@]}" -f "$j_c7" -o text)
assert_contains "CRYPTO22257 multi text: header lists TOKENG, TOKENH" "Commodities (2): TOKENG, TOKENH" "$out"
assert_contains "CRYPTO22257 multi text: 5 disposals" "Disposals: 5" "$out"
assert_contains "CRYPTO22257 multi text: proceeds £10838" "Disposal proceeds: £10,838.00" "$out"
assert_contains "CRYPTO22257 multi text: costs £11810" "Allowable costs: £11,810.00" "$out"
assert_contains "CRYPTO22257 multi text: gains £564.67" "Gains before losses: £564.67" "$out"
assert_contains "CRYPTO22257 multi text: losses £1536.67" "Losses in the year: £1,536.67" "$out"
assert_contains "CRYPTO22257 multi text: net loss -£972" "Net gain/loss: -£972.00" "$out"
assert_contains "CRYPTO22257 multi text: final pool TOKENG" "99730 TOKENG (cost £298,890.00" "$out"
assert_contains "CRYPTO22257 multi text: closing pool TOKENH" "0 TOKENH (cost £0.00)" "$out"

out_explicit=$("${HLEDGER_UKCGT[@]}" -f "$j_c7" -c TOKENG -c TOKENH -o text)
if [ "$out" = "$out_explicit" ]; then
  pass "CRYPTO22257 multi text: repeatable -c TOKENG -c TOKENH matches auto-discovery"
else
  fail "CRYPTO22257 multi text: repeatable -c TOKENG -c TOKENH differed from auto-discovery"
fi

out=$("${HLEDGER_UKCGT[@]}" -f "$j_c7" -o cgtcalc -x)
assert_contains "CRYPTO22257 multi cgtcalc: TOKENG 31 Aug gain £280" "GAIN of £280" "$out"
assert_contains "CRYPTO22257 multi cgtcalc: TOKENG 16 Sep loss £120" "LOSS of £120" "$out"
assert_contains "CRYPTO22257 multi cgtcalc: TOKENH 31 Aug gain £266" "GAIN of £266" "$out"
assert_contains "CRYPTO22257 multi cgtcalc: TOKENH 4 Sep gain £18" "GAIN of £18" "$out"
assert_contains "CRYPTO22257 multi cgtcalc: TOKENH 27 Oct loss £1417" "LOSS of £1417" "$out"

if out=$(run_cgt_calc "$j_c7" "" 2021); then
  assert_contains "CRYPTO22257 multi cgt-calc 2021/22: combined gain £564.67" "Gain: £564.67" "$out"
  assert_contains "CRYPTO22257 multi cgt-calc 2021/22: combined loss £1536.67" "Loss: £1,536.67" "$out"
  assert_contains "CRYPTO22257 multi cgt-calc 2021/22: combined costs £11810" "Allowable costs: £11,810.00" "$out"
else
  echo "$out" >&2
  fail "CRYPTO22257 multi cgt-calc 2021/22: command failed"
fi

# ── 14. HMRC CRYPTO22280 (Terri) ────────────────────────────────────
# Fees satisfied in tokens:
#   Disposed 1,001 TOKEN (proceeds £5,005), S104 cost £2,002 + £5 fee = £2,007
#   Chargeable gain = £2,998

echo "=== CRYPTO22280 (Terri - Fees in tokens) ==="
j_c8="$FIXTURES_DIR/hmrc-crypto22280.journal"

out=$("${HLEDGER_UKCGT[@]}" -f "$j_c8" -c TOKEN -o text)
assert_contains "CRYPTO22280 text: costs £2007" "Allowable costs: £2,007.00" "$out"
assert_contains "CRYPTO22280 text: gain £2998" "Net gain/loss: £2,998.00" "$out"

out=$("${HLEDGER_UKCGT[@]}" -f "$j_c8" -c TOKEN -o cgtcalc -x)
assert_contains "CRYPTO22280 cgtcalc: gain £2998" "GAIN of £2998" "$out"

if out=$(run_cgt_calc "$j_c8" TOKEN 2021); then
  assert_contains "CRYPTO22280 cgt-calc 2021/22: gain £2998" "Total gain: £2,998.00" "$out"
  assert_contains "CRYPTO22280 cgt-calc 2021/22: costs £2007" "Allowable costs: £2,007.00" "$out"
else
  echo "$out" >&2
  fail "CRYPTO22280 cgt-calc 2021/22: command failed"
fi

# ── 15. Corporate Spin-offs (GE -> GEHC & GEV) ──────────────────────
# 80 GE (£800) -> 1:8 consolidation -> 10 GE (£800)
# -> 2023-01-04 spin-off 5 GEHC (25% = £200; GE = £600)
# -> 2024-04-02 spin-off 2.5 GEV (20% = £120; GE = £480)
# -> 2024/25 disposals: GEHC gain £50, GEV gain £230, GE gain £328 (total £608, costs £512)

echo "=== Spin-offs (GE -> GEHC & GEV) & Version ==="
ver_out=$("${HLEDGER_UKCGT[@]}" --version)
assert_contains "CLI --version reports hledger-ukcgt 0.8.0.1" "hledger-ukcgt 0.8.0.1" "$ver_out"

j_spin="$FIXTURES_DIR/spinoff-ge.journal"

out=$("${HLEDGER_UKCGT[@]}" -f "$j_spin" -o text)
assert_contains "Spin-off text: header lists GE, GEHC, GEV" "Commodities (3): GE, GEHC, GEV" "$out"
assert_contains "Spin-off text: 3 disposals" "Disposals: 3" "$out"
assert_contains "Spin-off text: proceeds £1120" "Disposal proceeds: £1,120.00" "$out"
assert_contains "Spin-off text: costs £512" "Allowable costs: £512.00" "$out"
assert_contains "Spin-off text: gains £608" "Gains before losses: £608.00" "$out"
assert_contains "Spin-off text: GEHC spin-off action" "2023-01-04: Spin-off 5 GEHC from 10 GE (cost £800.00 -> £600.00 GE + £200.00 GEHC, 75.00% / 25.00%)" "$out"
assert_contains "Spin-off text: GEV spin-off action" "2024-04-02: Spin-off 2.5 GEV from 10 GE (cost £600.00 -> £480.00 GE + £120.00 GEV, 80.00% / 20.00%)" "$out"
assert_contains "Spin-off text: final pool 6 GE (£288 cost, £720 value, +£432 unrealised)" "GE 6 £288.00 £48.00 £720.00 £120.00 (2024-04-02) +£432.00" "$out"

out=$("${HLEDGER_UKCGT[@]}" -f "$j_spin" -o cgtcalc -x)
assert_contains "Spin-off cgtcalc (-x): GEHC gain £50" "GAIN of £50" "$out"
assert_contains "Spin-off cgtcalc (-x): GEV gain £230" "GAIN of £230" "$out"
assert_contains "Spin-off cgtcalc (-x): GE gain £328" "GAIN of £328" "$out"

if out=$(run_cgt_calc "$j_spin" "" 2024); then
  assert_contains "Spin-off cgt-calc (-x) 2024/25: total gain £608" "Total gain: £608.00" "$out"
  assert_contains "Spin-off cgt-calc (-x) 2024/25: allowable costs £512" "Allowable costs: £512.00" "$out"
else
  echo "$out" >&2
  fail "Spin-off cgt-calc (-x) 2024/25: command failed"
fi

# ── 16. Offshore Reporting Fund ERI (ISIN & Market commodity tags) ──
# VANGMSI (IE00B3X1LS57): not in cgt-calc's bundled ISIN table; linked via
#   --isin-translation-file -> 2023-12-31 ERI (£0.05217 * 100 = £5.22 in 2024/25),
#   raising allowable cost £20,000 -> £20,005.22 and lowering gain £2,000 -> £1,994.78.
# WLDS (IE00BF4RFH31, market: LSE): disambiguated from US ticker WLDS via Market=LSE
#   + --isin-translation-file -> 2023-06-30 ERI ($0.11290 * 100 / 1.2530 = £9.01 in
#   2023/24) with no US-symbol warning, raising cost £500 -> £509.01 and gain £90.99.

echo "=== Offshore Reporting Fund ERI (ISIN & Market tags -> native & cgt-calc) ==="
j_eri="$FIXTURES_DIR/eri-offshore-funds.journal"

# Locate cgt-calc's bundled ERI CSV directory to verify native --eri-file against cgt-calc
if [[ -z "${CGT_CALC_ERI_DIR:-}" ]]; then
  cgt_calc_prefix="$(dirname "$(dirname "$(command -v cgt-calc)")")"
  CGT_CALC_ERI_DIR="$(echo "$cgt_calc_prefix"/lib/python*/site-packages/cgt_calc/resources/eri)"
fi

out_eri_native=$("${HLEDGER_UKCGT[@]}" -f "$j_eri" --no-eri --eri-file "$CGT_CALC_ERI_DIR" -o text)
assert_contains "ERI native text 2023/24: WLDS ERI £9.01" "Total ERI for 2023/24: £9.01" "$out_eri_native"
assert_contains "ERI native text 2023/24: WLDS cost uplifted to £509.01" "Allowable cost: £509.01 | Gain: £90.99" "$out_eri_native"
assert_contains "ERI native text 2024/25: VANGMSI ERI £5.22" "Total ERI for 2024/25: £5.22" "$out_eri_native"
assert_contains "ERI native text 2024/25: VANGMSI cost uplifted to £20,005.22" "Allowable cost: £20,005.22 | Gain: £1,994.78" "$out_eri_native"

# When built via flake.nix, DEFAULT_ERI_DIR is baked in at compile time (no --eri-file needed)
help_out="$("${HLEDGER_UKCGT[@]}" --help)"
if [[ "$help_out" == *"cgt-calc-eri-data"* ]]; then
  out_eri_baked=$("${HLEDGER_UKCGT[@]}" -f "$j_eri" -o text)
  assert_contains "ERI baked-in default 2023/24: WLDS ERI £9.01" "Total ERI for 2023/24: £9.01" "$out_eri_baked"
  assert_contains "ERI baked-in default 2024/25: VANGMSI ERI £5.22" "Total ERI for 2024/25: £5.22" "$out_eri_baked"

  out_no_eri=$("${HLEDGER_UKCGT[@]}" -f "$j_eri" --no-eri -o text)
  assert_contains "ERI --no-eri 2023/24: unadjusted WLDS cost £500" "Allowable cost: £500.00 | Gain: £100.00" "$out_no_eri"
  assert_contains "ERI --no-eri 2024/25: unadjusted VANGMSI cost £20,000" "Allowable cost: £20,000.00 | Gain: £2,000.00" "$out_no_eri"
  if [[ "$out_no_eri" == *"Excess Reported Income"* ]]; then
    fail "ERI --no-eri: unexpectedly emitted Excess Reported Income section"
    echo "$out_no_eri" >&2
  else
    pass "ERI --no-eri: omits Excess Reported Income section"
  fi
fi

raw_eri=$("${HLEDGER_UKCGT[@]}" -f "$j_eri" -o cgt-calc)
assert_contains "ERI RAW header includes Market column" "Date,Action,Symbol,Quantity,Price,Fees,Currency,Market" "$raw_eri"
assert_contains "ERI RAW row tags WLDS with LSE market" "2023-06-01,BUY,WLDS,100,5.00000000,0.0000,GBP,LSE" "$raw_eri"
assert_contains "ERI RAW row leaves VANGMSI market blank" "2023-06-01,BUY,VANGMSI,100,200.00000000,0.0000,GBP," "$raw_eri"

if out=$(run_cgt_calc "$j_eri" "" 2023); then
  assert_contains "ERI cgt-calc (-x) 2023/24: WLDS ERI £9.01" "WLDS: £9.01 (included as dividend)" "$out"
  assert_contains "ERI cgt-calc (-x) 2023/24: WLDS cost uplifted to £509.01" "Allowable costs: £509.01" "$out"
  assert_contains "ERI cgt-calc (-x) 2023/24: WLDS gain reduced to £90.99" "Total gain: £90.99" "$out"
  if [[ "$out" == *"WARNING: Excess reported income"* ]]; then
    fail "ERI cgt-calc (-x) 2023/24: unexpected US-symbol ERI warning for WLDS"
    echo "$out" >&2
  else
    pass "ERI cgt-calc (-x) 2023/24: no US-symbol warning for WLDS"
  fi
else
  echo "$out" >&2
  fail "ERI cgt-calc (-x) 2023/24: command failed"
fi

if out=$(run_cgt_calc "$j_eri" "" 2024); then
  assert_contains "ERI cgt-calc (-x) 2024/25: VANGMSI ERI £5.22" "VANGMSI: £5.22 (included as dividend)" "$out"
  assert_contains "ERI cgt-calc (-x) 2024/25: VANGMSI cost uplifted to £20,005.22" "Allowable costs: £20,005.22" "$out"
  assert_contains "ERI cgt-calc (-x) 2024/25: VANGMSI gain reduced to £1,994.78" "Total gain: £1,994.78" "$out"
else
  echo "$out" >&2
  fail "ERI cgt-calc (-x) 2024/25: command failed"
fi

# ISIN-only (no Market column when exporting only VANGMSI)
raw_isin_only=$("${HLEDGER_UKCGT[@]}" -f "$j_eri" -c VANGMSI -o cgt-calc)
if [[ "${raw_isin_only%%$'\n'*}" == "Date,Action,Symbol,Quantity,Price,Fees,Currency" ]]; then
  pass "ISIN-only RAW header omits Market column"
else
  fail "ISIN-only RAW header unexpectedly included Market column"
  echo "$raw_isin_only" >&2
fi
if out=$(run_cgt_calc "$j_eri" VANGMSI 2024); then
  assert_contains "ISIN-only cgt-calc (-x) 2024/25: VANGMSI ERI £5.22" "VANGMSI: £5.22 (included as dividend)" "$out"
  assert_contains "ISIN-only cgt-calc (-x) 2024/25: VANGMSI cost uplifted to £20,005.22" "Allowable costs: £20,005.22" "$out"
else
  echo "$out" >&2
  fail "ISIN-only cgt-calc (-x) 2024/25: command failed"
fi

# Market-only LSE (no isin: tag; Market=LSE alone confirms bundled ERI without warning)
j_market_lse="$WORK_DIR/market-only-lse.journal"
cat << "EOF" > "$j_market_lse"
commodity £1,000.00
commodity 1,000. WLDS  ; market: LSE

2023-06-01 Buy LSE WLDS
  assets:broker      100 WLDS @ £5
  assets:cash       -£500

2024-02-01 Sell LSE WLDS
  assets:broker     -100 WLDS @ £6
  assets:cash        £600
EOF

raw_market_lse=$("${HLEDGER_UKCGT[@]}" -f "$j_market_lse" -o cgt-calc)
assert_contains "Market-only LSE RAW header includes Market column" "Date,Action,Symbol,Quantity,Price,Fees,Currency,Market" "$raw_market_lse"
assert_contains "Market-only LSE RAW row emits LSE" "2023-06-01,BUY,WLDS,100,5.00000000,0.0000,GBP,LSE" "$raw_market_lse"
if out=$(run_cgt_calc "$j_market_lse" "" 2023); then
  assert_contains "Market-only LSE cgt-calc (-x) 2023/24: WLDS ERI £9.01" "WLDS: £9.01 (included as dividend)" "$out"
  assert_contains "Market-only LSE cgt-calc (-x) 2023/24: cost uplifted to £509.01" "Allowable costs: £509.01" "$out"
  if [[ "$out" == *"WARNING: Excess reported income"* ]]; then
    fail "Market-only LSE cgt-calc (-x) 2023/24: unexpected US-symbol ERI warning"
    echo "$out" >&2
  else
    pass "Market-only LSE cgt-calc (-x) 2023/24: no US-symbol warning"
  fi
else
  echo "$out" >&2
  fail "Market-only LSE cgt-calc (-x) 2023/24: command failed"
fi

# Market-only US (no isin: tag; Market=US prevents LSE IE00BF4RFH31 ERI from applying)
j_market_us="$WORK_DIR/market-only-us.journal"
cat << "EOF" > "$j_market_us"
commodity £1,000.00
commodity 1,000. WLDS  ; market: US

2023-06-01 Buy US WLDS
  assets:broker      100 WLDS @ £5
  assets:cash       -£500

2024-02-01 Sell US WLDS
  assets:broker     -100 WLDS @ £6
  assets:cash        £600
EOF

raw_market_us=$("${HLEDGER_UKCGT[@]}" -f "$j_market_us" -o cgt-calc)
assert_contains "Market-only US RAW row emits US" "2023-06-01,BUY,WLDS,100,5.00000000,0.0000,GBP,US" "$raw_market_us"
if out=$(run_cgt_calc "$j_market_us" "" 2023); then
  assert_contains "Market-only US cgt-calc (-x) 2023/24: unadjusted cost £500" "Allowable costs: £500.00" "$out"
  assert_contains "Market-only US cgt-calc (-x) 2023/24: unadjusted gain £100" "Total gain: £100.00" "$out"
  if [[ "$out" == *"Excess Reported Income"* ]]; then
    fail "Market-only US cgt-calc (-x) 2023/24: LSE ERI erroneously applied to US ticker"
    echo "$out" >&2
  else
    pass "Market-only US cgt-calc (-x) 2023/24: no LSE ERI applied to US ticker"
  fi
  if [[ "$out" == *"WARNING: Excess reported income"* ]]; then
    fail "Market-only US cgt-calc (-x) 2023/24: unexpected ERI warning"
    echo "$out" >&2
  else
    pass "Market-only US cgt-calc (-x) 2023/24: no ERI warning"
  fi
else
  echo "$out" >&2
  fail "Market-only US cgt-calc (-x) 2023/24: command failed"
fi

# ── Result ───────────────────────────────────────────────────────────

finish_tests "All integration tests passed."
