#!/usr/bin/env bash
# Shared test harness helpers for end-to-end integration scripts.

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
  if echo "$normalized" | grep -qF -- "$expected"; then
    pass "$label"
  else
    fail "$label: expected '$expected' in output"
    echo "$actual" >&2
  fi
}

resolve_hledger_ukcgt() {
  local explicit_cmd="${1:-}"
  if [[ -n "$explicit_cmd" ]]; then
    HLEDGER_UKCGT=("$explicit_cmd")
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
}

require_tools() {
  local tool
  for tool in "$@"; do
    if ! command -v "$tool" >/dev/null 2>&1; then
      echo "Error: required tool '$tool' not found on PATH (try running inside 'nix develop')." >&2
      exit 1
    fi
  done
}

# Set up an isolated temporary directory + HOME and write the offline ERI FX
# stub required by cgt-calc in sandboxed environments without network access.
setup_cgt_calc_env() {
  WORK_DIR="$(mktemp -d "${TMPDIR:-/tmp}/hledger-ukcgt-integration.XXXXXX")"
  trap 'rm -rf "$WORK_DIR"' EXIT
  export HOME="$WORK_DIR"
  DUMMY_FX="$WORK_DIR/cgt-calc-fx.csv"
  cat << "EOF" > "$DUMMY_FX"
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
2023-12-30,USD,1.2530
2024-06-30,CHF,1.14
2024-06-30,EUR,1.18
2024-06-30,MXN,23.3
2024-06-30,USD,1.27
2024-12-30,USD,1.27
EOF
}

run_cgt_calc() {
  local journal="$1"
  local commodity="$2"
  local year="$3"
  local cmd_args=(-f "$journal")
  if [[ -n "$commodity" ]]; then
    cmd_args+=(-c "$commodity")
  fi
  "${HLEDGER_UKCGT[@]}" "${cmd_args[@]}" -o cgt-calc -x \
    -- --exchange-rates-file "$DUMMY_FX" --no-report --year "$year" 2>&1
}

finish_tests() {
  local suite_label="$1"
  if [ "$failures" -gt 0 ]; then
    echo "FAILED: $failures assertion(s) failed" >&2
    exit 1
  fi
  echo "$suite_label"
}
