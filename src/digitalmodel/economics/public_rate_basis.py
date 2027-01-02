# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Steel rate per kg for the pipeline cost model from one public unit-rate row (#3962).

Rows follow the worldenergydata ``unit_rates.csv`` schema (one dict of text
fields per row). Rows are passed in memory; nothing is read from or written to
this repository. ``load_public_rates`` imports worldenergydata lazily, so
without it the cost models behave as before.

Accepted rows: PROVENANCE ``reported`` or ``derived``, CATEGORY ``line_pipe``
or ``steel_plate``, SCOPE ``supply_only``, VALUE_KIND ``point``, UNIT
``per_tonne`` (1000 kg) or ``per_short_ton`` (2000 lb = 907.18474 kg, from the
1959 international pound of 0.45359237 kg). A range or bound is refused: the
model takes one rate, and choosing a point inside a range is the caller's call.

Restating to another money year uses ``escalator.factor(row_year,
money_year, public_only=True)``, the worldenergydata ``CostEscalator`` call.
The public path uses a machinery and drilling PPI blend or falls back to
CPI. Neither measures steel pipe prices specifically.

Synthetic example (values chosen for arithmetic only, not a market price):
800 USD per tonne in money year 2020 is 0.8 USD/kg; restated to 2024 with a
factor of 1.25 it is 1.0 USD/kg.

>>> row = {"RATE_ID": "pipe-example", "CATEGORY": "line_pipe",
...        "UNIT": "per_tonne", "CURRENCY": "USD", "MONEY_YEAR": "2020",
...        "VALUE_KIND": "point", "RATE_VALUE": "800", "SCOPE": "supply_only",
...        "PROVENANCE": "reported", "SOURCE_URL": "https://example.org/rate",
...        "ACCESSED_DATE": "2026-12-01"}
>>> steel_rate_per_kg(row, money_year=2020).value
0.8
"""

from __future__ import annotations

import re
from dataclasses import dataclass
from datetime import date

import validators

from digitalmodel.common.validate import in_range, positive

KG_PER_UNIT = {"per_tonne": 1000.0, "per_short_ton": 2000 * 0.45359237}
STEEL_CATEGORIES = ("line_pipe", "steel_plate")
FIRST_YEAR, LAST_YEAR = 1950, 2100
# RFC 3986 sections 3.4 and 3.5 allow pchar, "/" and "?" in both components.
# Check percent escapes separately across the entire URL.
_QUERY_OR_FRAGMENT = re.compile(r"[A-Za-z0-9._~!$&'()*+,;=:@%/?-]*")
# Supported monetary currencies only. Exclude fund, metal, test and no-currency
# codes. ISO 4217 overview https://www.iso.org/iso-4217-currency-codes.html
# Code snapshot https://www.iban.com/currency-codes (November 2026).
SUPPORTED_CURRENCIES = frozenset("""
AED AFN ALL AMD AOA ARS AUD AWG AZN BAM BBD BDT BHD BIF BMD BND BOB BRL
BSD BTN BWP BYN BZD CAD CDF CHF CLP CNY COP CRC CUP CVE CZK DJF DKK DOP
DZD EGP ERN ETB EUR FJD FKP GBP GEL GHS GIP GMD GNF GTQ GYD HKD HNL HTG
HUF IDR ILS INR IQD IRR ISK JMD JOD JPY KES KGS KHR KMF KPW KRW KWD KYD
KZT LAK LBP LKR LRD LSL LYD MAD MDL MGA MKD MMK MNT MOP MRU MUR MVR MWK
MXN MYR MZN NAD NGN NIO NOK NPR NZD OMR PAB PEN PGK PHP PKR PLN PYG QAR
RON RSD RUB RWF SAR SBD SCR SDG SEK SGD SHP SLE SOS SRD SSP STN SVC SYP
SZL THB TJS TMT TND TOP TRY TTD TWD TZS UAH UGX USD UYU UZS VED VES VND
VUV WST XAF XCD XCG XOF XPF YER ZAR ZMW ZWG
""".split())


@dataclass(frozen=True)
class SourcedRate:
    """Rate in currency per kg for ``money_year``, traced to its source row."""

    value: float
    currency: str
    money_year: int
    rate_id: str
    source_url: str
    accessed_date: str
    factor: float
    index_basis: str

    @property
    def provenance(self) -> str:
        """Text for the cost model's ``input_provenance`` field."""
        return (
            f"steel {self.value!r} {self.currency}/kg ({self.money_year} money) from "
            f"{self.rate_id}, {self.source_url}, accessed {self.accessed_date}; "
            f"factor {self.factor!r}, {self.index_basis}"
        )


def _year(name: str, value: object) -> int:
    """Accept a whole real scalar or four ASCII digits in the supported years."""
    if isinstance(value, str):
        text = value.strip()
        if not re.fullmatch(r"[0-9]{4}", text):
            raise ValueError(f"{name} must be a four-digit year, got {value!r}")
        value = int(text)
    number = in_range(name, value, FIRST_YEAR, LAST_YEAR)
    if not number.is_integer():
        raise ValueError(f"{name} must be a whole year, got {value!r}")
    return int(number)


def _text(row: dict, key: str) -> str:
    value = row.get(key) if isinstance(row, dict) else None
    if not isinstance(value, str) or not value.strip():
        raise ValueError(f"row field {key} must be nonempty text")
    return value.strip()


def steel_rate_per_kg(row: dict, *, money_year: object, escalator=None) -> SourcedRate:
    """Return the row's steel rate in currency per kg, restated to ``money_year``.

    Pass a dict of nonempty text fields as in the module example. RATE_VALUE
    is a positive finite ASCII decimal (optional exponent), CURRENCY a supported
    ISO 4217 code and ACCESSED_DATE a YYYY-MM-DD calendar date no later than
    today (local date). SOURCE_URL must be an HTTPS URL with any query and
    fragment in RFC 3986 syntax. Only the URL syntax is checked.

    Both years are in [1950, 2100]. MONEY_YEAR has four ASCII digits.
    ``money_year`` also accepts whole real scalars including NumPy integers.
    Different years require USD and an escalator with a callable factor method
    returning a positive finite scalar factor and a public index path.

    Raises:
        ValueError: the row is not a valued supply-only steel point rate, a
            field is missing or malformed, or the escalation is unavailable.
    """
    year = _year("money_year", money_year)
    for key, allowed in (
        ("PROVENANCE", ("reported", "derived")),
        ("CATEGORY", STEEL_CATEGORIES),
        ("SCOPE", ("supply_only",)),
        ("VALUE_KIND", ("point",)),
        ("UNIT", tuple(KG_PER_UNIT)),
    ):
        if _text(row, key) not in allowed:
            raise ValueError(f"row {key} must be one of {allowed}")
    text = _text(row, "RATE_VALUE")
    if not re.fullmatch(r"[+-]?(?:\d+(?:\.\d*)?|\.\d+)(?:[eE][+-]?\d+)?", text, re.ASCII):
        raise ValueError(f"RATE_VALUE must be a decimal number, got {text!r}")
    rate = positive("RATE_VALUE", float(text)) / KG_PER_UNIT[_text(row, "UNIT")]
    row_year = _year("MONEY_YEAR", _text(row, "MONEY_YEAR"))
    currency = _text(row, "CURRENCY")
    if currency not in SUPPORTED_CURRENCIES:
        raise ValueError(f"CURRENCY must be a supported ISO 4217 code, got {currency!r}")
    source_url = _text(row, "SOURCE_URL")
    # validators 0.22 checks only a query prefix and rejects "/" and "?" in fragments.
    before_fragment, _, fragment = source_url.partition("#")
    base, _, query = before_fragment.partition("?")
    if (
        not base.startswith("https://")
        or not validators.url(base)
        or re.search(r"%(?![0-9a-fA-F]{2})", source_url)
        or not _QUERY_OR_FRAGMENT.fullmatch(query)
        or not _QUERY_OR_FRAGMENT.fullmatch(fragment)
    ):
        raise ValueError("SOURCE_URL must be a valid HTTPS URL")
    accessed = _text(row, "ACCESSED_DATE")
    try:
        parsed = date.fromisoformat(accessed)
    except ValueError:
        raise ValueError("ACCESSED_DATE must be a calendar date in YYYY-MM-DD form") from None
    if parsed.isoformat() != accessed:
        raise ValueError("ACCESSED_DATE must use YYYY-MM-DD form")
    if parsed > date.today():
        raise ValueError("ACCESSED_DATE must not be in the future")
    if escalator is not None and not callable(getattr(escalator, "factor", None)):
        raise ValueError("escalator must provide a factor method")
    factor, basis = 1.0, "same money year, no index"
    if row_year != year:
        if escalator is None or currency != "USD":
            raise ValueError("changing the money year needs a USD row and an escalator")
        result = escalator.factor(row_year, year, public_only=True)
        factor = positive("escalation factor", getattr(result, "factor", None))
        index = getattr(result, "index_used", None)
        years = f"[{row_year}:{year}]"
        blend = f"(0.5*index_ppi_machinery{years}+0.5*index_ppi_drilling{years})"
        if not isinstance(index, str) or index not in (f"index_cpi{years}", blend, "ppi_blend"):
            raise ValueError("index_used must identify the public CPI or PPI blend path")
        description = "CPI" if index == f"index_cpi{years}" else "PPI blended-index"
        basis = f"{index}; {description}, not a steel pipe index"
    return SourcedRate(
        value=positive("restated rate", rate * factor),
        currency=currency,
        money_year=year,
        rate_id=_text(row, "RATE_ID"),
        source_url=source_url,
        accessed_date=accessed,
        factor=factor,
        index_basis=basis,
    )


def load_public_rates() -> list[dict]:
    """Validated worldenergydata unit-rate rows; ImportError names the package."""
    try:
        from worldenergydata.cost.unit_rates import load_rates
    except ImportError as exc:
        raise ImportError(
            "load_public_rates needs the worldenergydata cost package"
        ) from exc
    return load_rates()
