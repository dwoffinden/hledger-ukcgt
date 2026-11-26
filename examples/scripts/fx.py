#!/usr/bin/env python3
"""Dump daily ECB EUR/GBP/USD reference rates in chronological hledger price format."""

import argparse
import csv
import urllib.request
from datetime import date
from decimal import Decimal
from io import BytesIO, TextIOWrapper
from zipfile import ZipFile

ECB_URL = "https://www.ecb.europa.eu/stats/eurofxref/eurofxref-hist.zip"
CSV_NAME = "eurofxref-hist.csv"


def dump_fx_prices(since_year: int) -> None:
    start = date(since_year, 1, 1)

    with urllib.request.urlopen(ECB_URL, timeout=30) as resp:
        payload = resp.read()

    rows_by_date: list[tuple[date, Decimal, Decimal]] = []
    with ZipFile(BytesIO(payload)) as zf, zf.open(CSV_NAME) as raw_csv:
        for row in csv.DictReader(TextIOWrapper(raw_csv, "utf-8")):
            d = date.fromisoformat(row["Date"])
            if d < start:
                continue
            gbp, usd = row.get("GBP", ""), row.get("USD", "")
            if gbp in ("", "N/A") or usd in ("", "N/A"):
                continue
            rows_by_date.append((d, Decimal(usd), Decimal(gbp)))

    for d, usd_rate, gbp_rate in sorted(rows_by_date):
        print(f"P {d.isoformat()} € ${usd_rate}")
        print(f"P {d.isoformat()} € £{gbp_rate}")


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument(
        "since_year",
        type=int,
        nargs="?",
        default=2015,
        help="First calendar year to include (default: 2015).",
    )
    args = parser.parse_args()
    dump_fx_prices(args.since_year)


if __name__ == "__main__":
    main()
