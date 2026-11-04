#!/usr/bin/env bash
# End-to-end integration tests: pipe hledger-ukcgt output through cgtcalc and
# cgt-calc across HMRC worked examples, verifying both calculators produce the
# expected HMRC gains and allowable costs.
#
# Test cases:
#   1. HMRC CG51590 Example 1 (Ms Davy): B&B match + S104 pool part-disposal
#   2. HMRC CG51590 Example 2 (Mr Browne): S104 pool with 1-for-5 rights issue
#   3. HMRC CG51590 Example 3 (Mrs Mountain): Multi-acquisition S104 pool part-disposal
#   4. HMRC CG51590 Example 4 (The Peninsula Trust): S104 pool with two rights issues
#   5. HMRC HS284 Example 3 (Ms Pierson / Lobster plc): S104 pool with dealing fees
set -euo pipefail

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
DEFAULT_FIXTURES_DIR="$(cd "$SCRIPT_DIR/../fixtures" && pwd)"

usage() {
  cat << EOF
Usage: $(basename "$0") [FIXTURES_DIR] [HLEDGER_UKCGT_CMD]

Run end-to-end HMRC Capital Gains Tax integration tests against cgtcalc and cgt-calc.

Arguments:
  FIXTURES_DIR       Directory containing HMRC .journal fixtures
                     (default: $DEFAULT_FIXTURES_DIR)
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

FIXTURES_DIR="${1:-$DEFAULT_FIXTURES_DIR}"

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

for tool in cgtcalc cgt-calc; do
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
  if echo "$actual" | grep -qF "$expected"; then
    pass "$label"
  else
    fail "$label: expected '$expected' in output"
    echo "$actual" >&2
  fi
}

# cgt-calc needs a file path (no stdin support), a writable HOME,
# and an exchange rates file to prevent network calls in the nix sandbox.
# cgt-calc ships with pre-packaged ERI (Excess Reported Income) data that
# references June dates from 2018-2024 in non-GBP currencies, so we provide
# dummy rates for those dates to prevent it from attempting to download them.
export HOME="${TMPDIR:-/tmp}"
tmpfile="$HOME/hledger-ukcgt-cgt-calc-test.csv"
dummy_fx="$HOME/hledger-ukcgt-cgt-calc-fx.csv"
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
trap 'rm -f "$tmpfile" "$dummy_fx"' EXIT

run_cgt_calc() {
  local journal="$1"
  local commodity="$2"
  local year="$3"
  echo "Date,Action,Symbol,Quantity,Price,Fees,Currency" > "$tmpfile"
  "${HLEDGER_UKCGT[@]}" -f "$journal" -c "$commodity" -o cgt-calc >> "$tmpfile"
  cgt-calc --raw-file "$tmpfile" --exchange-rates-file "$dummy_fx" --no-report --year "$year" 2>&1
}

# ── 1. HMRC CG51590 Example 1 (Ms Davy) ─────────────────────────────
# Disposal 1 (2021/22, B&B match): gain = £60, allowable costs = £6,790
# Disposal 2 (2022/23, S104 pool): gain = £4,444, allowable costs = £3,256

echo "=== CG51590 Example 1 (Ms Davy) ==="
j1="$FIXTURES_DIR/hmrc-cg51590-example1.journal"

out=$("${HLEDGER_UKCGT[@]}" -f "$j1" -c ACME -o cgtcalc | cgtcalc -)
assert_contains "CG51590 Ex1 cgtcalc: B&B gain £60" "GAIN of £60" "$out"
assert_contains "CG51590 Ex1 cgtcalc: S104 gain £4444" "GAIN of £4444" "$out"

if out=$(run_cgt_calc "$j1" ACME 2021); then
  assert_contains "CG51590 Ex1 cgt-calc 2021/22: gain £60" "Capital gain: £60.00" "$out"
  assert_contains "CG51590 Ex1 cgt-calc 2021/22: costs £6790" "Allowable costs: £6790.00" "$out"
else
  echo "$out" >&2
  fail "CG51590 Ex1 cgt-calc 2021/22: command failed"
fi

if out=$(run_cgt_calc "$j1" ACME 2022); then
  assert_contains "CG51590 Ex1 cgt-calc 2022/23: gain £4444" "Capital gain: £4444.00" "$out"
  assert_contains "CG51590 Ex1 cgt-calc 2022/23: costs £3256" "Allowable costs: £3256.00" "$out"
else
  echo "$out" >&2
  fail "CG51590 Ex1 cgt-calc 2022/23: command failed"
fi

# ── 2. HMRC CG51590 Example 2 (Mr Browne) ───────────────────────────
# S104 pool with 1-for-5 rights issue (24,000 shares, cost £6,160)
# Disposal (2022/23): 7,500 shares for £3,000 -> cost = £1,925, gain = £1,075

echo "=== CG51590 Example 2 (Mr Browne) ==="
j2="$FIXTURES_DIR/hmrc-cg51590-example2.journal"

out=$("${HLEDGER_UKCGT[@]}" -f "$j2" -c BROWNE -o cgtcalc | cgtcalc -)
assert_contains "CG51590 Ex2 cgtcalc: S104 gain £1075" "GAIN of £1075" "$out"

if out=$(run_cgt_calc "$j2" BROWNE 2022); then
  assert_contains "CG51590 Ex2 cgt-calc 2022/23: gain £1075" "Capital gain: £1075.00" "$out"
  assert_contains "CG51590 Ex2 cgt-calc 2022/23: costs £1925" "Allowable costs: £1925.00" "$out"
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

out=$("${HLEDGER_UKCGT[@]}" -f "$j3" -c MOUNTAIN -o cgtcalc | cgtcalc -)
assert_contains "CG51590 Ex3 cgtcalc: S104 gain £50593" "GAIN of £50593" "$out"

if out=$(run_cgt_calc "$j3" MOUNTAIN 2022); then
  assert_contains "CG51590 Ex3 cgt-calc 2022/23: gain £50593.60" "Capital gain: £50593.60" "$out"
  assert_contains "CG51590 Ex3 cgt-calc 2022/23: costs £64081.40" "Allowable costs: £64081.40" "$out"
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

out=$("${HLEDGER_UKCGT[@]}" -f "$j4" -c PENINSULA -o cgtcalc | cgtcalc -)
assert_contains "CG51590 Ex4 cgtcalc: S104 gain £24066" "GAIN of £24066" "$out"

if out=$(run_cgt_calc "$j4" PENINSULA 2021); then
  assert_contains "CG51590 Ex4 cgt-calc 2021/22: gain £24066.67" "Capital gain: £24066.67" "$out"
  assert_contains "CG51590 Ex4 cgt-calc 2021/22: costs £14933.33" "Allowable costs: £14933.33" "$out"
else
  echo "$out" >&2
  fail "CG51590 Ex4 cgt-calc 2021/22: command failed"
fi

# ── 5. HMRC HS284 Example 3 (Ms Pierson / Lobster plc) ──────────────
# S104 pool with dealing costs (1,500 shares, cost £6,280)
# Disposal 1 (2021-05-20, tax year 2021/22): 700 shares for £3,360 with £100 fee
#   Pool cost = £2,930.67 (£2,931) + £100 fee = £3,030.67, gain = £329.33 (£329)
# Disposal 2 (2023-02-15, tax year 2022/23): 400 shares for £2,080 with £105 fee
#   Pool cost = £1,674.67 (£1,675) + £105 fee = £1,779.67, gain = £300.33 (£300)

echo "=== HS284 Example 3 (Ms Pierson / Lobster plc) ==="
j5="$FIXTURES_DIR/hmrc-hs284-example3.journal"

out=$("${HLEDGER_UKCGT[@]}" -f "$j5" -c LOBSTER -o cgtcalc | cgtcalc -)
assert_contains "HS284 Ex3 cgtcalc: Disposal 1 gain £329" "GAIN of £329" "$out"
assert_contains "HS284 Ex3 cgtcalc: Disposal 2 gain £300" "GAIN of £300" "$out"

if out=$(run_cgt_calc "$j5" LOBSTER 2021); then
  assert_contains "HS284 Ex3 cgt-calc 2021/22: gain £329.33" "Capital gain: £329.33" "$out"
  assert_contains "HS284 Ex3 cgt-calc 2021/22: costs £3030.67" "Allowable costs: £3030.67" "$out"
else
  echo "$out" >&2
  fail "HS284 Ex3 cgt-calc 2021/22: command failed"
fi

if out=$(run_cgt_calc "$j5" LOBSTER 2022); then
  assert_contains "HS284 Ex3 cgt-calc 2022/23: gain £300.33" "Capital gain: £300.33" "$out"
  assert_contains "HS284 Ex3 cgt-calc 2022/23: costs £1779.67" "Allowable costs: £1779.67" "$out"
else
  echo "$out" >&2
  fail "HS284 Ex3 cgt-calc 2022/23: command failed"
fi

# ── Result ───────────────────────────────────────────────────────────

if [ "$failures" -gt 0 ]; then
  echo "FAILED: $failures assertion(s) failed" >&2
  exit 1
fi

echo "All integration tests passed."
