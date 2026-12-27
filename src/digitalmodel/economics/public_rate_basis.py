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
That index is a blended cost index, not a steel pipe index, so the result is
marked ``blended-index``.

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

from dataclasses import dataclass
from digitalmodel.common.validate import in_range, positive

KG_PER_UNIT = {"per_tonne": 1000.0, "per_short_ton": 2000 * 0.45359237}
STEEL_CATEGORIES = ("line_pipe", "steel_plate")
FIRST_YEAR, LAST_YEAR = 1950, 2100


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
    if isinstance(value, str):
        text = value.strip()
        if not (len(text) == 4 and text.isdigit()):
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

    ``money_year`` is a whole year in [1950, 2100] (int, NumPy integer or a
    four-digit string). ``escalator`` is required when the row's money year
    differs; its factor must be finite and positive.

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
    try:
        number = float(text)
    except ValueError:
        raise ValueError(f"RATE_VALUE must be a number, got {text!r}") from None
    rate = positive("RATE_VALUE", number) / KG_PER_UNIT[_text(row, "UNIT")]
    row_year = _year("MONEY_YEAR", _text(row, "MONEY_YEAR"))
    currency = _text(row, "CURRENCY")
    if len(currency) != 3 or not (currency.isascii() and currency.isupper()):
        raise ValueError(f"CURRENCY must be an ISO 4217 code, got {currency!r}")
    factor, basis = 1.0, "same money year, no index"
    if row_year != year:
        if escalator is None or currency != "USD":
            raise ValueError("changing the money year needs a USD row and an escalator")
        result = escalator.factor(row_year, year, public_only=True)
        factor = positive("escalation factor", getattr(result, "factor", None))
        basis = f"{result.index_used}; blended-index, not a steel pipe index"
    return SourcedRate(
        value=positive("restated rate", rate * factor),
        currency=currency,
        money_year=year,
        rate_id=_text(row, "RATE_ID"),
        source_url=_text(row, "SOURCE_URL"),
        accessed_date=_text(row, "ACCESSED_DATE"),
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
