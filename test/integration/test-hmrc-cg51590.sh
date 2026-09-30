#!/usr/bin/env bash
# Integration test: pipe hledger-ukcgt output through cgtcalc and cgt-calc,
# then verify they produce the expected HMRC gains.
#
# HMRC CG51590 Example 1 expected results:
#   Disposal 1 (B&B match):  gain = £60
#   Disposal 2 (S104 pool):  gain = £4,444
set -euo pipefail

JOURNAL="$1"
HLEDGER_UKCGT="$2"

failures=0

fail() {
  echo "FAIL: $1" >&2
  failures=$((failures + 1))
}

pass() {
  echo "PASS: $1"
}

# ── cgtcalc ──────────────────────────────────────────────────────────

echo "=== cgtcalc ==="
cgtcalc_output=$("$HLEDGER_UKCGT" -f "$JOURNAL" -c ACME -o cgtcalc | cgtcalc -)

# B&B match: gain of £60
if echo "$cgtcalc_output" | grep -qF "GAIN of £60"; then
  pass "cgtcalc: B&B gain £60"
else
  fail "cgtcalc: expected 'GAIN of £60' in output"
  echo "$cgtcalc_output" >&2
fi

# S104 pool: gain of £4444
if echo "$cgtcalc_output" | grep -qF "GAIN of £4444"; then
  pass "cgtcalc: S104 gain £4444"
else
  fail "cgtcalc: expected 'GAIN of £4444' in output"
  echo "$cgtcalc_output" >&2
fi

# ── cgt-calc ─────────────────────────────────────────────────────────

echo "=== cgt-calc ==="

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

echo "Date,Action,Symbol,Quantity,Price,Fees,Currency" > "$tmpfile"
"$HLEDGER_UKCGT" -f "$JOURNAL" -c ACME -o cgt-calc >> "$tmpfile"

# Tax year 2021/22: B&B match, gain = £60
if ! cgtcalc_py_2021=$(cgt-calc --raw-file "$tmpfile" --exchange-rates-file "$dummy_fx" --no-report --year 2021 2>&1); then
  echo "cgt-calc --year 2021 failed:" >&2
  echo "$cgtcalc_py_2021" >&2
  fail "cgt-calc 2021/22: command failed"
else
  if echo "$cgtcalc_py_2021" | grep -qF "Capital gain: £60.00"; then
    pass "cgt-calc 2021/22: B&B gain £60"
  else
    fail "cgt-calc 2021/22: expected 'Capital gain: £60.00' in output"
    echo "$cgtcalc_py_2021" >&2
  fi

  if echo "$cgtcalc_py_2021" | grep -qF "Allowable costs: £6790.00"; then
    pass "cgt-calc 2021/22: allowable costs £6790"
  else
    fail "cgt-calc 2021/22: expected 'Allowable costs: £6790.00' in output"
    echo "$cgtcalc_py_2021" >&2
  fi
fi

# Tax year 2022/23: S104 pool, gain = £4444
if ! cgtcalc_py_2022=$(cgt-calc --raw-file "$tmpfile" --exchange-rates-file "$dummy_fx" --no-report --year 2022 2>&1); then
  echo "cgt-calc --year 2022 failed:" >&2
  echo "$cgtcalc_py_2022" >&2
  fail "cgt-calc 2022/23: command failed"
else
  if echo "$cgtcalc_py_2022" | grep -qF "Capital gain: £4444.00"; then
    pass "cgt-calc 2022/23: S104 gain £4444"
  else
    fail "cgt-calc 2022/23: expected 'Capital gain: £4444.00' in output"
    echo "$cgtcalc_py_2022" >&2
  fi

  if echo "$cgtcalc_py_2022" | grep -qF "Allowable costs: £3256.00"; then
    pass "cgt-calc 2022/23: allowable costs £3256"
  else
    fail "cgt-calc 2022/23: expected 'Allowable costs: £3256.00' in output"
    echo "$cgtcalc_py_2022" >&2
  fi
fi

# ── Result ───────────────────────────────────────────────────────────

if [ "$failures" -gt 0 ]; then
  echo "FAILED: $failures assertion(s) failed" >&2
  exit 1
fi

echo "All integration tests passed."
