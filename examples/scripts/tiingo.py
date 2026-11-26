#!/usr/bin/env python3
"""Dump daily USD stock open prices from Tiingo in hledger price format."""

import argparse
import json
import os
import sys
import urllib.request
from decimal import Decimal


def remove_exponent(d: Decimal) -> Decimal:
    return d.quantize(Decimal(1)) if d == d.to_integral() else d.normalize()


def dump_tiingo_prices(symbol: str, since_year: int, token: str) -> None:
    url = f"https://api.tiingo.com/tiingo/daily/{symbol}/prices?startDate={since_year}-01-01"
    req = urllib.request.Request(
        url,
        headers={
            "Content-Type": "application/json",
            "Authorization": f"Token {token}",
        },
    )
    with urllib.request.urlopen(req, timeout=30) as resp:
        entries = json.load(resp)

    for entry in entries:
        day = entry["date"][:10]
        # float -> str -> Decimal avoids binary float precision artefacts
        price = remove_exponent(Decimal(str(entry["open"])))
        comm = f'"{symbol}"' if any(c.isdigit() or c == "." for c in symbol) else symbol
        print(f"P {day} {comm} ${price}")


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument(
        "since_year",
        type=int,
        nargs="?",
        default=2015,
        help="First calendar year to include (default: 2015).",
    )
    parser.add_argument(
        "--symbol",
        default="GOOG",
        help="Ticker symbol to fetch (default: GOOG).",
    )
    args = parser.parse_args()
    token = os.environ.get("TIINGO_API_KEY", "").strip()
    if not token:
        sys.exit(
            "Error: TIINGO_API_KEY environment variable is not set "
            "(obtain a free API token at https://www.tiingo.com/)."
        )
    dump_tiingo_prices(args.symbol, args.since_year, token)


if __name__ == "__main__":
    main()
