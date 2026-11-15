#!/usr/bin/env python3
"""Idempotently restore pre-split GOOG quantities and prices in MSSB's Releases Report.csv.

In Activity Report exports downloaded after Alphabet's 20-for-1 stock split (effective after
market close on 2022-07-15), Morgan Stanley retroactively rewrites `Releases Report.csv` rows
in post-split units (Quantity * 20, Net Share Proceeds * 20, Price / 20), while leaving pre-split
sales in `Withdrawals Report.csv` in unadjusted pre-split units.

Because GOOG Class C never traded below ~$490 pre-split (2014-2022) and never exceeded ~$151
after dividing by 20, checking `vest_date <= 2022-07-15` and `Price < $300` distinguishes
split-rewritten rows from genuine pre-split rows unambiguously, making this script idempotent.
"""

import argparse
import csv
import sys
from datetime import date, datetime
from decimal import Decimal
from io import StringIO
from pathlib import Path

SPLIT_CUTOFF = date(2022, 7, 15)
SPLIT_FACTOR = Decimal(20)
DEFAULT_PRICE_FLOOR = Decimal("300")


def parse_usd(raw: str) -> Decimal:
    return Decimal(raw.strip().replace("$", "").replace(",", ""))


def unsplit_quantity(raw: str, field_name: str, order_num: str) -> str:
    qty = Decimal(raw.strip().replace(",", ""))
    restored = qty / SPLIT_FACTOR
    quantized = restored.quantize(Decimal("0.001"))
    if restored != quantized:
        raise ValueError(
            f"{order_num}: {field_name}={raw!r} divided by 20 ({restored}) "
            "exceeds 3 decimal places"
        )
    return f"{quantized:.3f}"


def transform_releases_csv(content: str, price_floor: Decimal) -> tuple[str, int]:
    out = StringIO()
    reader = csv.reader(StringIO(content))
    writer = csv.writer(out, lineterminator="\n")
    adjusted_count = 0

    for idx, row in enumerate(reader):
        if idx == 0 or len(row) < 9 or row[0].startswith("Please note"):
            writer.writerow(row)
            continue

        vest_date = datetime.strptime(row[0].strip(), "%d-%b-%Y").date()
        price = parse_usd(row[5])

        if vest_date <= SPLIT_CUTOFF and price < price_floor:
            order_num = row[1].strip()
            restored_price = price * SPLIT_FACTOR
            quantized_price = restored_price.quantize(Decimal("0.01"))
            if restored_price != quantized_price:
                raise ValueError(
                    f"{order_num}: Price={row[5]!r} * 20 ({restored_price}) "
                    "exceeds 2 decimal places"
                )
            row = list(row)
            row[5] = f"${quantized_price:,.2f}"
            row[6] = unsplit_quantity(row[6], "Quantity", order_num)
            row[8] = unsplit_quantity(row[8], "Net Share Proceeds", order_num)
            adjusted_count += 1

        writer.writerow(row)

    return out.getvalue(), adjusted_count


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument(
        "csv_path",
        type=Path,
        help="Path to MSSB 'Releases Report.csv'.",
    )
    parser.add_argument(
        "-i",
        "--in-place",
        action="store_true",
        help="Rewrite csv_path in place instead of printing to stdout.",
    )
    parser.add_argument(
        "--price-floor",
        type=Decimal,
        default=DEFAULT_PRICE_FLOOR,
        help="Pre-2022-07-16 vests priced below this USD floor are scaled by 20x (default: 300).",
    )
    args = parser.parse_args()

    raw = args.csv_path.read_text(encoding="utf-8-sig")
    updated, count = transform_releases_csv(raw, args.price_floor)

    if args.in_place:
        args.csv_path.write_text(updated, encoding="utf-8")
        print(f"Adjusted {count} pre-split vest row(s) in {args.csv_path}", file=sys.stderr)
    else:
        sys.stdout.write(updated)


if __name__ == "__main__":
    main()
