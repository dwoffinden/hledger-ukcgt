#!/usr/bin/env python3
"""Convert a Vanguard UK Investor report (.xlsx or .csv) into an hledger journal.

Vanguard UK Investor exports an all-time multi-sheet Excel workbook (`LoadDocstore.Xlsx`)
from the Documents / Reports page containing:
  - `Summary` (account number and closing cash / investment cost totals)
  - One worksheet per wrapper (`S&S ISA`, `GIA`, `Vanguard Personal Pension`), each with
    `Cash Transactions` (oldest-first) and `Investment Transactions` (newest-first).

Why a script instead of declarative hledger `.csv.rules`?
  1. Both tables are required per trade: `Cash Transactions` has the exact GBP cash
     debited/credited (whereas `Investment Transactions` `Cost` is floating-point
     `Quantity * Price` on truncated 2dp/4dp fund units and diverges from cash paid),
     while `Investment Transactions` has the unit `Quantity` and canonical
     `InvestmentName` (`Cash Transactions` `Details` uses unstable historical names).
  2. Trade date vs settlement date flips by instrument type: forward-priced OEICs/unit
     trusts record the trade date in `Investment Transactions` and settlement in
     `Cash Transactions`, whereas LSE-traded UCITS ETFs record the trade date in
     `Cash Transactions` and T+2 settlement in `Investment Transactions`.
  3. Fees paid externally by Direct Debit appear as same-day `Account fee charged` (-X)
     and `Account fee cleared` (+X) pairs with zero cash impact and should be skipped.

Pure Python 3 standard library; no third-party packages required.
"""

from __future__ import annotations

import argparse
import csv
import io
import re
import sys
import xml.etree.ElementTree as ET
import zipfile
from dataclasses import dataclass
from datetime import date, datetime, timedelta
from decimal import Decimal
from enum import Enum, auto, unique
from pathlib import Path, PurePosixPath


@dataclass(frozen=True)
class FundSpec:
    symbol: str
    unit_dp: int
    isin: str | None = None
    market: str | None = None


# Maps Vanguard's canonical `InvestmentName` (trimmed) to hledger symbol, unit decimal
# places (4 for UK OEICs, 2 for Irish-domiciled mutual funds, 0 for LSE UCITS ETFs),
# ISIN, and market. Unlisted UCITS ETFs ending with `(TICKER)` also work automatically.
FUNDS: dict[str, FundSpec] = {
    "FTSE Global All Cap Index Fund Accumulation": FundSpec("VAFTGAG", 4, "GB00BD3RZ582"),
    "FTSE Global All Cap Index Fund Income": FundSpec("VFGAIGI", 4, "GB00BD3RZ475"),
    "FTSE U.K. All Share Index Unit Trust - Accumulation": FundSpec("VUKASSA", 4, "GB00B3X7QG63"),
    "Global Bond Index Fund - Hedged Accumulation": FundSpec("VGBIHGA", 2, "IE00B50W2R13"),
    "LifeStrategy 20% Equity Fund - Accumulation": FundSpec("VGLS20A", 4, "GB00B4NXY349"),
    "LifeStrategy 20% Equity Fund - Income": FundSpec("VGLS20I", 4, "GB00B4620290"),
    "LifeStrategy 40% Equity Fund - Accumulation": FundSpec("VGLS40A", 4, "GB00B3ZHN960"),
    "LifeStrategy 40% Equity Fund - Income": FundSpec("VGLS40I", 4, "GB00B41F6L43"),
    "LifeStrategy 60% Equity Fund - Accumulation": FundSpec("VGLS60A", 4, "GB00B3TYHH97"),
    "LifeStrategy 60% Equity Fund - Income": FundSpec("VGLS60I", 4, "GB00B4R2F348"),
    "LifeStrategy 80% Equity Fund - Accumulation": FundSpec("VGLS80A", 4, "GB00B4PQW151"),
    "LifeStrategy 80% Equity Fund - Income": FundSpec("VGLS80I", 4, "GB00B4KWNF91"),
    "LifeStrategy 100% Equity Fund - Accumulation": FundSpec("VGL100A", 4, "GB00B41XG308"),
    "LifeStrategy 100% Equity Fund - Income": FundSpec("VGL100I", 4, "GB00B545NX97"),
    "U.S. Equity Index Fund - Accumulation": FundSpec("VUSEIDA", 4, "GB00B5B71Q71"),
    "Vanguard FTSE All-World UCITS ETF (USD) Accumulating (VWRP)": FundSpec(
        "VWRP", 0, "IE00BK5BQT80", "LSE"
    ),
    "Vanguard FTSE All-World UCITS ETF (USD) Distributing (VWRL)": FundSpec(
        "VWRL", 0, "IE00B3RBWM25", "LSE"
    ),
    "Vanguard S&P 500 UCITS ETF (USD) Accumulating (VUAG)": FundSpec(
        "VUAG", 0, "IE00BFMXXD54", "LSE"
    ),
    "Vanguard S&P 500 UCITS ETF (USD) Distributing (VUSA)": FundSpec(
        "VUSA", 0, "IE00B3XXRP09", "LSE"
    ),
}

# Map Vanguard UK worksheet/section account headings (default names and common
# user-chosen nicknames) to hledger wrapper subaccounts. Add your own nickname
# here if you renamed an account in the Vanguard UK portal.
ACCOUNT_HEADERS: dict[str, str] = {
    "General Account": "GIA",
    "GIA": "GIA",
    "Stocks and Shares ISA": "ISA",
    "Stocks & Shares ISA": "ISA",
    "S&S ISA": "ISA",
    "Junior ISA": "JISA",
    "Vanguard Personal Pension": "SIPP",
}
ACCOUNT_ORDER: dict[str, int] = {"ISA": 0, "GIA": 1, "SIPP": 2, "JISA": 3}

TWO_DP = Decimal("0.01")
EXCEL_EPOCH = date(1899, 12, 30)
CELL_REF_RE = re.compile(r"^([A-Z]+)\d+$")
ETF_TICKER_RE = re.compile(r"\(([A-Z0-9]{3,6})\)$")
DIV_TICKER_RE = re.compile(r"^DIV:\s+(?P<ticker>[A-Z0-9]+)\b")
TRADE_DETAILS_RE = re.compile(r"^(?:Bought|Sold)\s+(?P<qty>[\d,.]+)\s+(?P<name>.+)$")
UNSETTLED_WINDOW_DAYS = 10


def _local_tag(tag: str) -> str:
    return tag.rsplit("}", 1)[-1]


def _col_index(cell_ref: str, fallback: int) -> int:
    m = CELL_REF_RE.match(cell_ref)
    if not m:
        return fallback
    col = 0
    for ch in m.group(1):
        col = col * 26 + (ord(ch) - ord("A") + 1)
    return col - 1


def _si_text(si: ET.Element) -> str:
    parts: list[str] = []
    for child in si:
        tag = _local_tag(child.tag)
        if tag == "t":
            parts.append(child.text or "")
        elif tag == "r":
            for sub in child:
                if _local_tag(sub.tag) == "t":
                    parts.append(sub.text or "")
    return "".join(parts)


def xlsx_to_rows(data: bytes) -> list[list[str]]:
    """Read all worksheets of an OpenXML .xlsx workbook in sheet order into string rows."""
    with zipfile.ZipFile(io.BytesIO(data)) as zf:
        names = set(zf.namelist())
        shared_strings: list[str] = []
        if "xl/sharedStrings.xml" in names:
            sst_root = ET.fromstring(zf.read("xl/sharedStrings.xml"))
            shared_strings = [_si_text(si) for si in sst_root if _local_tag(si.tag) == "si"]

        rels_root = ET.fromstring(zf.read("xl/_rels/workbook.xml.rels"))
        rels: dict[str, str] = {}
        for rel in rels_root:
            if _local_tag(rel.tag) == "Relationship":
                target = rel.attrib["Target"]
                norm = (
                    target.lstrip("/")
                    if target.startswith("/")
                    else str(PurePosixPath("xl") / target)
                )
                rels[rel.attrib["Id"]] = norm

        wb_root = ET.fromstring(zf.read("xl/workbook.xml"))
        sheet_paths: list[str] = []
        for elem in wb_root.iter():
            if _local_tag(elem.tag) == "sheet":
                rid = next(v for k, v in elem.attrib.items() if k == "r:id" or k.endswith("}id"))
                sheet_paths.append(rels[rid])
        if not sheet_paths:
            raise ValueError("No worksheets found in .xlsx")

        rows: list[list[str]] = []
        for sheet_path in sheet_paths:
            ws_root = ET.fromstring(zf.read(sheet_path))
            for sheet_child in ws_root:
                if _local_tag(sheet_child.tag) != "sheetData":
                    continue
                for row_el in sheet_child:
                    if _local_tag(row_el.tag) != "row":
                        continue
                    row_cells: list[str] = []
                    next_col = 0
                    for cell in row_el:
                        if _local_tag(cell.tag) != "c":
                            continue
                        col = _col_index(cell.attrib.get("r", ""), next_col)
                        next_col = col + 1
                        if len(row_cells) <= col:
                            row_cells.extend([""] * (col + 1 - len(row_cells)))

                        cell_type = cell.attrib.get("t", "n")
                        val = ""
                        if cell_type == "inlineStr":
                            for sub in cell:
                                if _local_tag(sub.tag) == "is":
                                    val = _si_text(sub)
                                    break
                        else:
                            v_el = next(
                                (sub for sub in cell if _local_tag(sub.tag) == "v"),
                                None,
                            )
                            raw_v = (v_el.text or "") if v_el is not None else ""
                            if cell_type == "s" and raw_v:
                                val = shared_strings[int(raw_v)]
                            elif cell_type == "b":
                                val = "TRUE" if raw_v == "1" else "FALSE"
                            else:
                                val = raw_v
                        row_cells[col] = val
                    rows.append(row_cells)
        return rows


def parse_vanguard_date(raw: str) -> date:
    s = raw.strip()
    for fmt in ("%Y-%m-%d", "%Y/%m/%d", "%d/%m/%Y"):
        try:
            return datetime.strptime(s, fmt).date()
        except ValueError:
            pass
    d = Decimal(s)
    serial = int(d)
    if d != serial or not (30000 <= serial <= 80000):
        raise ValueError(f"Unrecognised Vanguard date: {raw!r}")
    return EXCEL_EPOCH + timedelta(days=serial)


def _quantize_exact(val: Decimal, quantum: Decimal, context: str) -> Decimal:
    rounded = val.quantize(quantum)
    if abs(val - rounded) >= Decimal("1e-7"):
        raise ValueError(f"{context}: unexpected precision in {val}")
    return rounded


def _clean_decimal(raw: str, max_dp: int, context: str) -> Decimal:
    val = Decimal(raw.strip())
    quantum = Decimal(10) ** -max_dp
    rounded = val.quantize(quantum)
    if abs(val - rounded) >= Decimal("1e-7"):
        raise ValueError(f"{context}: unexpected precision in {raw!r}")
    return rounded.normalize() if rounded != 0 else Decimal(0)


def format_commodity(symbol: str) -> str:
    return f'"{symbol}"' if any(ch.isdigit() or ch == "." for ch in symbol) else symbol


def lookup_fund(investment_name: str) -> FundSpec:
    key = investment_name.strip()
    if key in FUNDS:
        return FUNDS[key]
    if "UCITS ETF" in key and (m := ETF_TICKER_RE.search(key)):
        return FundSpec(m.group(1), 0, market="LSE")
    raise KeyError(
        f"Unmapped Vanguard InvestmentName {key!r}; add an entry to FUNDS in {Path(__file__).name}"
    )


@dataclass(frozen=True)
class CashRow:
    account: str
    date: date
    details: str
    amount: Decimal
    balance: Decimal


@dataclass(frozen=True)
class InvestmentRow:
    account: str
    date: date
    investment_name: str
    transaction_details: str
    quantity: Decimal
    price: Decimal
    cost: Decimal


@unique
class _ParseState(Enum):
    SUMMARY = auto()
    BETWEEN_TABLES = auto()
    WAIT_CASH_HEADER = auto()
    CASH_ROWS = auto()
    WAIT_INV_HEADER = auto()
    INV_ROWS = auto()


def parse_report_rows(
    name: str, rows: list[list[str]]
) -> tuple[list[CashRow], list[InvestmentRow]]:
    saw_title = False
    saw_account_num = False
    expected_cash_total: Decimal | None = None
    expected_cost_total: Decimal | None = None

    current_account: str | None = None
    state = _ParseState.SUMMARY

    cash_rows: list[CashRow] = []
    inv_rows_raw: list[InvestmentRow] = []
    running_cash = Decimal(0)
    running_cost = Decimal(0)
    account_cash_totals: dict[str, Decimal] = {}
    account_cost_totals: dict[str, Decimal] = {}

    def cell(r: list[str], idx: int) -> str:
        return r[idx] if idx < len(r) else ""

    for r in rows:
        non_empty = [c.strip() for c in r if c.strip()]
        if not non_empty:
            continue
        c0 = cell(r, 0).strip()

        match state:
            case _ParseState.SUMMARY:
                if c0 == "Client transaction listings":
                    saw_title = True
                elif c0.startswith("Account number:"):
                    saw_account_num = True
                elif c0 == "Cash transactions closing balance":
                    expected_cash_total = _quantize_exact(Decimal(non_empty[-1]), TWO_DP, c0)
                elif c0 == "Investment transactions closing balance":
                    expected_cost_total = Decimal(non_empty[-1])
                elif c0 in ACCOUNT_HEADERS:
                    current_account = ACCOUNT_HEADERS[c0]
                    state = _ParseState.BETWEEN_TABLES

            case _ParseState.BETWEEN_TABLES:
                if c0 in ACCOUNT_HEADERS:
                    current_account = ACCOUNT_HEADERS[c0]
                    if current_account in account_cash_totals:
                        raise ValueError(f"{name}: duplicate section for {current_account}")
                elif c0 == "Cash Transactions":
                    if current_account is None:
                        raise ValueError(f"{name}: Cash Transactions before account header")
                    running_cash = Decimal(0)
                    state = _ParseState.WAIT_CASH_HEADER
                elif c0 == "Investment Transactions":
                    if current_account is None:
                        raise ValueError(f"{name}: Investment Transactions before account header")
                    running_cost = Decimal(0)
                    state = _ParseState.WAIT_INV_HEADER

            case _ParseState.WAIT_CASH_HEADER:
                header = [cell(r, j).strip() for j in range(4)]
                if header != ["Date", "Details", "Amount", "Balance"]:
                    raise ValueError(f"{name}: unexpected cash header {r!r}")
                state = _ParseState.CASH_ROWS

            case _ParseState.WAIT_INV_HEADER:
                header = [cell(r, j).strip() for j in range(6)]
                if header != [
                    "Date",
                    "InvestmentName",
                    "TransactionDetails",
                    "Quantity",
                    "Price",
                    "Cost",
                ]:
                    raise ValueError(f"{name}: unexpected investment header {r!r}")
                state = _ParseState.INV_ROWS

            case _ParseState.CASH_ROWS:
                assert current_account is not None
                if c0 == "Balance":
                    reported_bal = _quantize_exact(
                        Decimal(cell(r, 1).strip()), TWO_DP, "Cash Balance"
                    )
                    if reported_bal != running_cash:
                        raise ValueError(
                            f"{name} ({current_account}): closing cash"
                            f" {reported_bal} != {running_cash}"
                        )
                    account_cash_totals[current_account] = reported_bal
                    state = _ParseState.BETWEEN_TABLES
                else:
                    dt = parse_vanguard_date(c0)
                    details = cell(r, 1).replace("\r", "").replace("\n", " ")
                    amt = _quantize_exact(
                        Decimal(cell(r, 2).strip()), TWO_DP, f"{current_account} {dt}"
                    )
                    bal = _quantize_exact(
                        Decimal(cell(r, 3).strip()), TWO_DP, f"{current_account} {dt}"
                    )
                    if running_cash + amt != bal:
                        raise ValueError(
                            f"{name} ({current_account} {dt}): {running_cash} + {amt} != {bal}"
                        )
                    running_cash = bal
                    cash_rows.append(
                        CashRow(
                            account=current_account,
                            date=dt,
                            details=details,
                            amount=amt,
                            balance=bal,
                        )
                    )

            case _ParseState.INV_ROWS:
                assert current_account is not None
                if c0 == "Cost":
                    reported_cost = Decimal(cell(r, 1).strip())
                    if abs(reported_cost - running_cost) >= Decimal("1e-5"):
                        raise ValueError(
                            f"{name} ({current_account}): cost {reported_cost} != {running_cost}"
                        )
                    account_cost_totals[current_account] = reported_cost
                    state = _ParseState.BETWEEN_TABLES
                else:
                    dt = parse_vanguard_date(c0)
                    inv_name = cell(r, 1).strip()
                    tx_details = cell(r, 2).replace("\r", "").replace("\n", " ")
                    qty = _clean_decimal(cell(r, 3), 4, f"{current_account} {dt} qty")
                    price = _clean_decimal(cell(r, 4), 10, f"{current_account} {dt} price")
                    cost = Decimal(cell(r, 5).strip())
                    running_cost += cost
                    inv_rows_raw.append(
                        InvestmentRow(
                            account=current_account,
                            date=dt,
                            investment_name=inv_name,
                            transaction_details=tx_details,
                            quantity=qty,
                            price=price,
                            cost=cost,
                        )
                    )

    if not (saw_title and saw_account_num):
        raise ValueError(f"{name}: missing Vanguard report header")
    if expected_cash_total is None or expected_cost_total is None:
        raise ValueError(f"{name}: missing closing summary balances")
    if state != _ParseState.BETWEEN_TABLES:
        raise ValueError(f"{name}: truncated table in state {state}")
    if sum(account_cash_totals.values(), Decimal(0)) != expected_cash_total:
        raise ValueError(
            f"{name}: sum of account cash balances {account_cash_totals} != {expected_cash_total}"
        )
    total_cost = sum(account_cost_totals.values(), Decimal(0))
    if abs(total_cost - expected_cost_total) >= Decimal("1e-4"):
        raise ValueError(f"{name}: sum of account costs {total_cost} != {expected_cost_total}")

    # Reverse each account's newest-first Investment Transactions into chronological order.
    inv_rows: list[InvestmentRow] = []
    by_acct: dict[str, list[InvestmentRow]] = {}
    for row in inv_rows_raw:
        by_acct.setdefault(row.account, []).append(row)
    for acct in sorted(by_acct, key=lambda a: ACCOUNT_ORDER[a]):
        inv_rows.extend(reversed(by_acct[acct]))

    return cash_rows, inv_rows


@dataclass(frozen=True)
class AccountConfig:
    account_prefix: str = "assets:broker:vanguard"
    transfers_account: str = "assets:transfers"
    cheque_account: str = "equity:opening-balances"
    pension_transfer_account: str = "equity:transfers:pension"
    fees_account: str = "expenses:fees:vanguard"
    taxable_interest_account: str = "income:interest:taxable"
    exempt_interest_account: str = "income:interest:tax-exempt"
    taxable_dividends_account: str = "income:dividends:taxable"
    exempt_dividends_account: str = "income:dividends:tax-exempt"


@dataclass(frozen=True)
class _JournalEvent:
    primary_date: date
    secondary_date: date | None
    account: str
    cash_index: int
    description: str
    cash_delta: Decimal
    counterparty: str | None = None
    fund: FundSpec | None = None
    unit_delta: Decimal = Decimal(0)
    comment: str | None = None


def _dividend_comment(details: str) -> str | None:
    m = DIV_TICKER_RE.match(details)
    if not m:
        return None
    ticker = m.group("ticker")
    isin = next((spec.isin for spec in FUNDS.values() if spec.symbol == ticker), None)
    if isin:
        return f"isin:{isin}, ticker:{ticker}"
    return f"ticker:{ticker}"


def _parse_unsettled_trade(details: str, is_buy: bool) -> tuple[FundSpec, Decimal] | None:
    m = TRADE_DETAILS_RE.match(details)
    if not m:
        return None
    qty = Decimal(m.group("qty").replace(",", ""))
    name = m.group("name").strip()
    try:
        fund = lookup_fund(name)
    except KeyError:
        return None
    return fund, (qty if is_buy else -qty)


def _pair_skipped_fee_indices(cash_rows: list[CashRow]) -> set[int]:
    skipped: set[int] = set()
    by_day: dict[tuple[str, date], list[int]] = {}
    for idx, row in enumerate(cash_rows):
        by_day.setdefault((row.account, row.date), []).append(idx)

    for indices in by_day.values():
        charged = [i for i in indices if cash_rows[i].details == "Account fee charged"]
        cleared = [i for i in indices if cash_rows[i].details == "Account fee cleared"]
        used_cleared: set[int] = set()
        for ci in charged:
            match_i = next(
                (
                    ki
                    for ki in cleared
                    if ki not in used_cleared and cash_rows[ki].amount == -cash_rows[ci].amount
                ),
                None,
            )
            if match_i is not None:
                skipped.add(ci)
                skipped.add(match_i)
                used_cleared.add(match_i)
        unmatched_cleared = set(cleared) - used_cleared
        if unmatched_cleared:
            raise ValueError(
                f"Unmatched 'Account fee cleared' rows: {[cash_rows[i] for i in unmatched_cleared]}"
            )
    return skipped


def _build_events(
    cash_rows: list[CashRow], inv_rows: list[InvestmentRow], cfg: AccountConfig
) -> list[_JournalEvent]:
    skipped_fees = _pair_skipped_fee_indices(cash_rows)

    inv_by_acct: dict[str, list[InvestmentRow]] = {}
    for inv in inv_rows:
        inv_by_acct.setdefault(inv.account, []).append(inv)
    used_inv: dict[str, set[int]] = {acct: set() for acct in inv_by_acct}

    max_date = max(
        [r.date for r in cash_rows] + [r.date for r in inv_rows],
        default=date.min,
    )

    events: list[_JournalEvent] = []
    for idx, c in enumerate(cash_rows):
        if idx in skipped_fees:
            continue

        acct = c.account
        details_stripped = c.details.strip()

        if details_stripped.startswith(("Bought ", "Sold ")):
            is_buy = details_stripped.startswith("Bought ")
            if (c.amount < 0) != is_buy:
                raise ValueError(f"Unexpected sign on trade cash row: {c}")
            candidates = inv_by_acct.get(acct, [])
            used = used_inv.setdefault(acct, set())

            best_j: int | None = None
            for j, inv in enumerate(candidates):
                if j in used:
                    continue
                if inv.transaction_details.strip() != details_stripped:
                    continue
                if (inv.quantity > 0) != is_buy:
                    continue
                if abs((inv.date - c.date).days) > UNSETTLED_WINDOW_DAYS:
                    continue
                best_j = j
                break

            if best_j is None:
                # UCITS ETFs appear in Cash Transactions on trade date, before settling
                # (T+2) into Investment Transactions. Emit a best-effort entry for recent
                # tail rows instead of crashing on a valid Vanguard export.
                if (max_date - c.date).days > UNSETTLED_WINDOW_DAYS:
                    raise ValueError(f"No matching Investment Transaction for Cash row: {c}")
                parsed = _parse_unsettled_trade(details_stripped, is_buy)
                if parsed is not None:
                    fund, unit_delta = parsed
                    events.append(
                        _JournalEvent(
                            primary_date=c.date,
                            secondary_date=None,
                            account=acct,
                            cash_index=idx,
                            description=details_stripped,
                            cash_delta=c.amount,
                            fund=fund,
                            unit_delta=unit_delta,
                            comment="unsettled",
                        )
                    )
                else:
                    events.append(
                        _JournalEvent(
                            primary_date=c.date,
                            secondary_date=None,
                            account=acct,
                            cash_index=idx,
                            description=details_stripped,
                            cash_delta=c.amount,
                            counterparty=cfg.transfers_account,
                            comment="unsettled",
                        )
                    )
                continue
            used.add(best_j)
            inv = candidates[best_j]
            if abs(abs(c.amount) - abs(inv.cost)) >= Decimal(10):
                raise ValueError(
                    f"Cash amount {c.amount} diverges too far from Investment cost {inv.cost}: {c}"
                )
            fund = lookup_fund(inv.investment_name)
            d1 = min(inv.date, c.date)
            d2 = max(inv.date, c.date) if inv.date != c.date else None
            events.append(
                _JournalEvent(
                    primary_date=d1,
                    secondary_date=d2,
                    account=acct,
                    cash_index=idx,
                    description=details_stripped,
                    cash_delta=c.amount,
                    fund=fund,
                    unit_delta=inv.quantity,
                )
            )
            continue

        comment: str | None = None
        if details_stripped == "Deposit via cheque":
            counterparty = cfg.cheque_account
        elif details_stripped.lower() == "deposit for investment purchases":
            counterparty = cfg.transfers_account
        elif details_stripped.startswith("Pension Transfer In"):
            counterparty = cfg.pension_transfer_account
        elif details_stripped == "Cash Account Interest":
            counterparty = (
                cfg.taxable_interest_account if acct == "GIA" else cfg.exempt_interest_account
            )
        elif details_stripped.startswith("DIV: "):
            counterparty = (
                cfg.taxable_dividends_account if acct == "GIA" else cfg.exempt_dividends_account
            )
            comment = _dividend_comment(details_stripped)
        elif details_stripped.startswith(("Payment by Faster - ", "Returned Payment -")):
            counterparty = cfg.transfers_account
        elif (
            details_stripped.startswith("Account Fee") or details_stripped == "Account fee charged"
        ):
            counterparty = cfg.fees_account
        else:
            raise ValueError(f"Unrecognised Vanguard cash transaction in {acct}: {c}")

        events.append(
            _JournalEvent(
                primary_date=c.date,
                secondary_date=None,
                account=acct,
                cash_index=idx,
                description=details_stripped,
                cash_delta=c.amount,
                counterparty=counterparty,
                comment=comment,
            )
        )

    for acct, candidates in inv_by_acct.items():
        leftover = [
            inv
            for j, inv in enumerate(candidates)
            if j not in used_inv[acct] and (max_date - inv.date).days > UNSETTLED_WINDOW_DAYS
        ]
        if leftover:
            raise ValueError(f"Unmatched Investment Transactions in {acct}: {leftover}")

    events.sort(key=lambda e: (e.primary_date, ACCOUNT_ORDER[e.account], e.cash_index))
    return events


def _fmt_gbp(amount: Decimal) -> str:
    q = amount.quantize(TWO_DP)
    return f"-£{-q:,.2f}" if q < 0 else f"£{q:,.2f}"


def _fmt_units(qty: Decimal, dp: int, *, zero_short: bool = False) -> str:
    if zero_short and qty == 0:
        return "0"
    if dp == 0:
        if qty != int(qty):
            raise ValueError(f"Non-integer ETF share quantity: {qty}")
        return f"{int(qty):,}"
    q = qty.quantize(Decimal(10) ** -dp)
    return f"{q:,.{dp}f}"


def _render_declarations(events: list[_JournalEvent], cfg: AccountConfig) -> str:
    out = io.StringIO()
    out.write("commodity £1,000.00\n")

    seen_funds: dict[str, FundSpec] = {}
    accounts: set[str] = set()
    for ev in events:
        accounts.add(f"{cfg.account_prefix}:{ev.account}")
        if ev.counterparty is not None:
            accounts.add(ev.counterparty)
        if ev.fund is not None:
            seen_funds[ev.fund.symbol] = ev.fund

    for sym in sorted(seen_funds):
        spec = seen_funds[sym]
        fmt = "1,000." if spec.unit_dp == 0 else f"1,000.{'0' * spec.unit_dp}"
        out.write(f"\ncommodity {fmt} {format_commodity(sym)}\n")
        if spec.isin:
            out.write(f"  ; isin: {spec.isin}\n")
        if spec.market:
            out.write(f"  ; market: {spec.market}\n")

    out.write("\n")
    for acct in sorted(accounts):
        out.write(f"account {acct}\n")
    out.write("\n")
    return out.getvalue()


def render_journal(
    cash_rows: list[CashRow],
    inv_rows: list[InvestmentRow],
    cfg: AccountConfig,
    *,
    include_declarations: bool = False,
) -> str:
    events = _build_events(cash_rows, inv_rows, cfg)
    out = io.StringIO()
    if include_declarations:
        out.write(_render_declarations(events, cfg))

    running_cash: dict[str, Decimal] = {}
    running_units: dict[tuple[str, str], Decimal] = {}

    for i, ev in enumerate(events):
        if i > 0:
            out.write("\n")

        date_str = (
            f"{ev.primary_date.isoformat()}={ev.secondary_date.isoformat()}"
            if ev.secondary_date is not None
            else ev.primary_date.isoformat()
        )
        header = f"{date_str} {ev.description}"
        if ev.comment:
            header = f"{header}  ; {ev.comment}"
        out.write(f"{header}\n")

        vg_acct = f"{cfg.account_prefix}:{ev.account}"
        new_cash = running_cash.get(ev.account, Decimal(0)) + ev.cash_delta
        running_cash[ev.account] = new_cash
        cash_bal_str = _fmt_gbp(new_cash)

        if ev.fund is not None:
            comm_str = format_commodity(ev.fund.symbol)
            unit_key = (ev.account, ev.fund.symbol)
            new_units = running_units.get(unit_key, Decimal(0)) + ev.unit_delta
            if new_units < 0:
                raise ValueError(f"Negative unit balance {new_units} for {unit_key} at {ev}")
            running_units[unit_key] = new_units

            qty_str = _fmt_units(ev.unit_delta, ev.fund.unit_dp)
            unit_bal_str = _fmt_units(new_units, ev.fund.unit_dp, zero_short=True)
            total_gbp = _fmt_gbp(abs(ev.cash_delta))

            if ev.unit_delta > 0:
                out.write(
                    f"  {vg_acct}  {qty_str} {comm_str} @@ {total_gbp}"
                    f" =* {unit_bal_str} {comm_str}\n"
                )
                out.write(f"  {vg_acct}  {_fmt_gbp(ev.cash_delta)} =* {cash_bal_str}\n")
            else:
                out.write(f"  {vg_acct}  {_fmt_gbp(ev.cash_delta)} =* {cash_bal_str}\n")
                out.write(
                    f"  {vg_acct}  {qty_str} {comm_str} @@ {total_gbp}"
                    f" =* {unit_bal_str} {comm_str}\n"
                )
        else:
            assert ev.counterparty is not None
            if ev.cash_delta > 0:
                out.write(f"  {vg_acct}  {_fmt_gbp(ev.cash_delta)} =* {cash_bal_str}\n")
                out.write(f"  {ev.counterparty}  {_fmt_gbp(-ev.cash_delta)}\n")
            else:
                out.write(f"  {ev.counterparty}  {_fmt_gbp(-ev.cash_delta)}\n")
                out.write(f"  {vg_acct}  {_fmt_gbp(ev.cash_delta)} =* {cash_bal_str}\n")

    expected_final_cash: dict[str, Decimal] = {}
    for c in cash_rows:
        expected_final_cash[c.account] = c.balance
    for acct, exp_bal in expected_final_cash.items():
        if running_cash.get(acct, Decimal(0)) != exp_bal:
            raise ValueError(
                f"Final cash mismatch in {acct}: {running_cash.get(acct)} != {exp_bal}"
            )

    return out.getvalue()


def convert_file(path: Path, cfg: AccountConfig, *, include_declarations: bool = False) -> str:
    data = path.read_bytes()
    if zipfile.is_zipfile(io.BytesIO(data)):
        rows = xlsx_to_rows(data)
    else:
        rows = list(csv.reader(io.StringIO(data.decode("utf-8-sig"))))
    cash_rows, inv_rows = parse_report_rows(path.name, rows)
    return render_journal(cash_rows, inv_rows, cfg, include_declarations=include_declarations)


def main() -> None:
    parser = argparse.ArgumentParser(
        description="Convert a Vanguard UK transaction report (.xlsx/.csv) to hledger."
    )
    parser.add_argument(
        "input_path",
        type=Path,
        help="Path to Vanguard 'LoadDocstore.Xlsx' (or converted .csv) export.",
    )
    parser.add_argument(
        "-o",
        "--output",
        type=Path,
        help="Write journal output to FILE instead of stdout.",
    )
    parser.add_argument(
        "--account-prefix",
        default=AccountConfig.account_prefix,
        help=(f"Account prefix for :ISA, :GIA, :SIPP (default: {AccountConfig.account_prefix})."),
    )
    parser.add_argument(
        "--transfers-account",
        default=AccountConfig.transfers_account,
        help=(
            "Clearing account for deposits and withdrawals"
            f" (default: {AccountConfig.transfers_account})."
        ),
    )
    parser.add_argument(
        "--cheque-account",
        default=AccountConfig.cheque_account,
        help=(
            f"Counter-account for 'Deposit via cheque' (default: {AccountConfig.cheque_account})."
        ),
    )
    parser.add_argument(
        "--pension-transfer-account",
        default=AccountConfig.pension_transfer_account,
        help=(
            "Counter-account for 'Pension Transfer In...'"
            f" (default: {AccountConfig.pension_transfer_account})."
        ),
    )
    parser.add_argument(
        "--fees-account",
        default=AccountConfig.fees_account,
        help=(f"Expense account for fees paid from cash (default: {AccountConfig.fees_account})."),
    )
    parser.add_argument(
        "--declarations",
        action="store_true",
        help="Prepend strict commodity (with ISIN/market) and account declarations.",
    )
    args = parser.parse_args()

    cfg = AccountConfig(
        account_prefix=args.account_prefix,
        transfers_account=args.transfers_account,
        cheque_account=args.cheque_account,
        pension_transfer_account=args.pension_transfer_account,
        fees_account=args.fees_account,
    )
    journal = convert_file(args.input_path, cfg, include_declarations=args.declarations)
    if args.output is not None:
        args.output.write_text(journal, encoding="utf-8")
    else:
        sys.stdout.write(journal)


if __name__ == "__main__":
    main()
