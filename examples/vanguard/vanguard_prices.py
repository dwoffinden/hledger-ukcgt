#!/usr/bin/env python3
"""Dump daily Vanguard UK GBP fund/ETF prices from Vanguard's GraphQL API.

Queries a single date range across all configured Vanguard portfolio IDs (`portId`s):
  - Exchange-traded UCITS ETFs expose multiple currency listings under `marketPrices`
    (while their `navPrices` are in USD), so we select their GBP LSE `marketPrices`.
  - Non-exchange OEICs and unit trusts have an empty `marketPrices` list and report
    their daily GBP prices under `navPrices`.

To find a fund's 4-character `portId`, check the 4-char code in its Vanguard URL, e.g.:
  https://www.vanguard.co.uk/professional/product/etf/equity/9679/... -> "9679"

Pure Python 3 standard library; no third-party packages required.
"""

from __future__ import annotations

import argparse
import json
import sys
import urllib.request
from datetime import UTC, date, datetime
from decimal import Decimal
from typing import Any

GRAPHQL_URL = "https://www.vanguardinvestor.co.uk/gpx/graphql"

# Default (hledger symbol, Vanguard portId) pairs. Override via `-f SYMBOL=PORT_ID`.
DEFAULT_FUNDS: tuple[tuple[str, str], ...] = (
    ("VAFTGAG", "8617"),  # FTSE Global All Cap Index Fund - Accumulation
    ("VGL100A", "9232"),  # LifeStrategy 100% Equity Fund - Accumulation
    ("VGLS80A", "9244"),  # LifeStrategy 80% Equity Fund - Accumulation
    ("VUSA", "9503"),  # S&P 500 UCITS ETF (USD) Distributing
    ("VWRL", "9505"),  # FTSE All-World UCITS ETF (USD) Distributing
    ("VWRP", "9679"),  # FTSE All-World UCITS ETF (USD) Accumulating
    ("VUAG", "9694"),  # S&P 500 UCITS ETF (USD) Accumulating
)

PRICE_QUERY = """\
query PriceDetailsQuery(
  $portIds: [String!]!
  $startDate: String!
  $endDate: String!
  $limit: Float
) {
  funds(portIds: $portIds) {
    portId
    pricingDetails {
      navPrices(startDate: $startDate, endDate: $endDate, limit: $limit) {
        items { price asOfDate currencyCode }
      }
      marketPrices(startDate: $startDate, endDate: $endDate, limit: $limit) {
        items { portId items { price asOfDate currencyCode } }
      }
    }
  }
}
"""


def remove_exponent(d: Decimal) -> Decimal:
    return d.quantize(Decimal(1)) if d == d.to_integral() else d.normalize()


def format_commodity(symbol: str) -> str:
    return f'"{symbol}"' if any(ch.isdigit() or ch == "." for ch in symbol) else symbol


def fetch_vanguard_prices(
    funds: list[tuple[str, str]],
    start_date: date,
    end_date: date,
) -> list[tuple[date, str, Decimal]]:
    port_to_symbol: dict[str, str] = {}
    for symbol, port_id in funds:
        if port_id in port_to_symbol:
            raise ValueError(
                f"Duplicate portId {port_id!r} ({port_to_symbol[port_id]} vs {symbol})"
            )
        port_to_symbol[port_id] = symbol

    payload = json.dumps(
        {
            "operationName": "PriceDetailsQuery",
            "variables": {
                "portIds": list(port_to_symbol),
                "startDate": start_date.isoformat(),
                "endDate": end_date.isoformat(),
                "limit": 0,
            },
            "query": PRICE_QUERY,
        }
    ).encode("utf-8")

    req = urllib.request.Request(
        GRAPHQL_URL,
        data=payload,
        headers={
            "Content-Type": "application/json",
            "Accept": "application/json",
            "User-Agent": "hledger-vanguard-prices/1.0",
        },
        method="POST",
    )
    with urllib.request.urlopen(req, timeout=30) as resp:
        body: dict[str, Any] = json.load(resp)

    if "errors" in body:
        raise RuntimeError(f"Vanguard GraphQL returned errors: {body['errors']}")

    entries_by_key: dict[tuple[date, str], Decimal] = {}
    for fund_data in body["data"]["funds"]:
        port_id = str(fund_data["portId"])
        symbol = port_to_symbol[port_id]
        pricing = fund_data["pricingDetails"]
        market_series: list[dict[str, Any]] = pricing["marketPrices"]["items"] or []

        if market_series:
            # Exchange-traded ETF: pick the single GBP LSE listing (never USD NAV).
            gbp_markets = [
                series["items"]
                for series in market_series
                if series.get("items") and series["items"][0].get("currencyCode") == "GBP"
            ]
            if len(gbp_markets) > 1:
                raise RuntimeError(f"{symbol} ({port_id}): multiple GBP market series")
            chosen_items: list[dict[str, Any]] = gbp_markets[0] if gbp_markets else []
        else:
            # Non-exchange OEIC / unit trust: daily GBP prices live in navPrices.
            chosen_items = pricing["navPrices"]["items"] or []

        for item in chosen_items:
            currency = str(item["currencyCode"])
            if currency != "GBP":
                raise RuntimeError(f"{symbol} ({port_id}): expected GBP price, got {currency}")
            day = date.fromisoformat(str(item["asOfDate"])[:10])
            if start_date <= day <= end_date:
                entries_by_key[(day, symbol)] = remove_exponent(Decimal(str(item["price"])))

    return [(day, symbol, price) for (day, symbol), price in sorted(entries_by_key.items())]


def _parse_fund_arg(spec: str) -> tuple[str, str]:
    if "=" not in spec:
        raise argparse.ArgumentTypeError(f"Expected SYMBOL=PORT_ID, got {spec!r}")
    symbol, port_id = spec.split("=", 1)
    if not symbol or not port_id:
        raise argparse.ArgumentTypeError(f"Expected non-empty SYMBOL=PORT_ID, got {spec!r}")
    return symbol.strip(), port_id.strip()


def main() -> None:
    today = datetime.now(UTC).date()
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument(
        "since_year",
        type=int,
        nargs="?",
        default=2017,
        help="First calendar year to include when --start is not given (default: 2017).",
    )
    parser.add_argument(
        "--start",
        type=date.fromisoformat,
        help="Explicit start date YYYY-MM-DD (overrides positional since_year).",
    )
    parser.add_argument(
        "--end",
        type=date.fromisoformat,
        default=today,
        help=f"End date YYYY-MM-DD (default: today, {today.isoformat()}).",
    )
    parser.add_argument(
        "-f",
        "--fund",
        dest="funds",
        action="append",
        type=_parse_fund_arg,
        help="Fund to fetch as SYMBOL=PORT_ID (repeatable; defaults to DEFAULT_FUNDS).",
    )
    args = parser.parse_args()

    start_date: date = args.start if args.start is not None else date(args.since_year, 1, 1)
    end_date: date = args.end
    if start_date > end_date:
        sys.exit(f"Error: start date {start_date} is after end date {end_date}")

    funds: list[tuple[str, str]] = args.funds if args.funds else list(DEFAULT_FUNDS)
    rows = fetch_vanguard_prices(funds, start_date, end_date)
    for day, symbol, price in rows:
        print(f"P {day.isoformat()} {format_commodity(symbol)} £{price}")


if __name__ == "__main__":
    main()
