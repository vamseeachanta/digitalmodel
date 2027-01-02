"""Screening NPV and IRR of an AI data center campus, unlevered.

The method follows the field valuation used elsewhere in the megaprojects
series (worldenergydata ``field_valuation``): annual cash flows in flat money,
discounted from mid-year to the investment decision, after US federal income
tax, with 85 % of capital deducted at once and the rest over five years, and
with losses used as they arise against the owner's other income. No debt, no
inflation, no state income tax and no residual value.

What the model does, with time in years from the investment decision (year 1 is
index 0):

* The facility is spent over a phasing profile that sums to one.
* The campus opens in blocks. Each block has a share of the IT load and the
  year its power arrives. Its IT equipment is paid for in the year before.
* Revenue is a compute rate in USD million per MW of IT load per year, on the
  contracted IT load of every open block (take or pay, so it does not depend on
  utilisation).
* Power cost is IT load x PUE x 8,760 h x utilisation x price.
* IT equipment lasts ``it_life_years`` and is replaced at the same cost until
  ``it_generations`` have run. The campus then closes.
* A delay moves the power date and everything that follows from it. Facility
  spending keeps its dates, as in the delay case of the field valuation. By
  default the first IT equipment waits for the power; with
  ``delay_it_already_bought`` it is paid for on the original date and loses
  that much of its earning life.

There are no default inputs. The cited set is the worldenergydata table
``ai_campus_economics_inputs.csv``::

    python -m digitalmodel.power.datacenter.campus_economics \\
        ../worldenergydata/data/modules/cost/curated/ai_campus_economics_inputs.csv

This is a screening method for public articles, not a valuation of a project.
"""

from __future__ import annotations

import argparse
import csv
import json
import math
from dataclasses import dataclass, fields, replace
from decimal import Decimal
from pathlib import Path

HOURS_PER_YEAR = 8760.0

__all__ = [
    "CampusEconomics",
    "CashFlows",
    "cash_flows",
    "breakeven_revenue",
    "irr",
    "load_inputs",
    "npv",
    "payback_year",
    "run",
    "sensitivity",
]


@dataclass(frozen=True)
class CampusEconomics:
    """Inputs for one case. Money in USD million, rates per MW of IT load."""

    it_mw: float
    facility_rate_mm_per_mw: float
    it_rate_mm_per_mw: float
    revenue_mm_per_mw_year: float
    pue: float
    utilisation: float
    power_usd_per_mwh: float
    other_opex_mm_per_mw_year: float
    facility_phasing: tuple[float, ...]
    block_shares: tuple[float, ...]
    block_start_years: tuple[int, ...]
    it_life_years: int
    it_generations: int
    tax_rate: float
    expensed_fraction: float
    amortisation_years: int
    later_revenue_factor: float = 1.0
    delay_years: int = 0
    delay_it_already_bought: bool = False

    def __post_init__(self) -> None:
        for f in fields(self):
            value = getattr(self, f.name)
            for v in value if isinstance(value, tuple) else (value,):
                if not math.isfinite(v) or v < 0:
                    raise ValueError(f"{f.name} must be finite and not negative")
        if self.it_mw <= 0 or self.pue < 1 or self.utilisation > 1:
            raise ValueError("it_mw > 0, pue >= 1 and utilisation <= 1 required")
        if self.tax_rate >= 1 or self.expensed_fraction > 1 or self.amortisation_years < 1:
            raise ValueError("tax_rate < 1, expensed_fraction <= 1, amortisation_years >= 1 required")
        for name in ("facility_phasing", "block_shares"):
            if not math.isclose(sum(getattr(self, name)), 1.0, abs_tol=1e-9):
                raise ValueError(f"{name} must sum to 1")
        if len(self.block_shares) != len(self.block_start_years) or min(self.block_start_years) < 1:
            raise ValueError("each block needs a start year of at least 1")
        if self.it_life_years < 1 or self.it_generations < 1:
            raise ValueError("it_life_years and it_generations must be at least 1")
        if self.delay_it_already_bought and self.delay_years >= self.it_life_years:
            raise ValueError("the delay must be shorter than the IT life")


@dataclass(frozen=True)
class CashFlows:
    """Yearly flows in USD million; index 0 is year 1 after the decision."""

    facility_capex: list[float]
    it_capex: list[float]
    revenue: list[float]
    power: list[float]
    other_opex: list[float]
    tax: list[float]

    @property
    def pre_tax(self) -> list[float]:
        return [
            r - p - o - f - i
            for r, p, o, f, i in zip(
                self.revenue, self.power, self.other_opex, self.facility_capex, self.it_capex
            )
        ]

    @property
    def net(self) -> list[float]:
        return [c - t for c, t in zip(self.pre_tax, self.tax)]


def cash_flows(c: CampusEconomics) -> CashFlows:
    """Yearly cash flows from the decision until the last IT equipment retires."""
    life, gens, delay = c.it_life_years, c.it_generations, c.delay_years
    bought = delay if c.delay_it_already_bought else 0
    n = max(max(c.block_start_years) + delay + life * gens - bought, len(c.facility_phasing))
    facility, it, revenue, power, other = ([0.0] * n for _ in range(5))
    for year, share in enumerate(c.facility_phasing):
        facility[year] = share * c.facility_rate_mm_per_mw * c.it_mw
    power_mm = c.it_mw * c.pue * HOURS_PER_YEAR * c.utilisation * c.power_usd_per_mwh / 1e6
    for share, planned in zip(c.block_shares, c.block_start_years):
        for gen in range(gens):
            # A first generation bought on the original date is already ageing when the power arrives.
            start = planned + delay + gen * life - (bought if gen else 0)
            end = planned + delay + (gen + 1) * life - bought
            paid = start - 1 - (bought if gen == 0 else 0)
            it[paid] += share * c.it_rate_mm_per_mw * c.it_mw
            for year in range(start, end):
                rate = c.revenue_mm_per_mw_year * (c.later_revenue_factor if gen else 1.0)
                revenue[year] += share * rate * c.it_mw
                power[year] += share * power_mm
                other[year] += share * c.other_opex_mm_per_mw_year * c.it_mw
    capex = [f + i for f, i in zip(facility, it)]
    deductions = [c.expensed_fraction * x for x in capex]
    for year, x in enumerate(capex):
        for k in range(c.amortisation_years):
            # What is still open at the end is deducted in the last year.
            deductions[min(year + k, n - 1)] += x * (1 - c.expensed_fraction) / c.amortisation_years
    tax = [
        c.tax_rate * (r - p - o - d) for r, p, o, d in zip(revenue, power, other, deductions)
    ]
    return CashFlows(facility, it, revenue, power, other, tax)


def npv(flows: list[float], rate: float) -> float:
    """Present value at the decision date, each flow at mid-year."""
    if not math.isfinite(rate) or rate <= -1:
        raise ValueError("rate must be finite and greater than -1")
    return sum(x / (1 + rate) ** (i + 0.5) for i, x in enumerate(flows))


def _bisect(fn, low: float, high: float) -> float | None:
    """Root of ``fn`` on [low, high], or None when the sign does not change."""
    def evaluate(x):
        value = fn(x)
        if not math.isfinite(value):
            raise ValueError("root search requires finite function values")
        return value

    f_low, f_high = evaluate(low), evaluate(high)
    if f_low == 0:
        return low
    if f_high == 0:
        return high
    if f_low * f_high > 0:
        return None
    for _ in range(200):
        mid = 0.5 * (low + high)
        if f_low * evaluate(mid) > 0:
            low = mid
        else:
            high = mid
    return 0.5 * (low + high)


def irr(flows: list[float], low: float = -0.5, high: float = 5.0) -> float | None:
    """Discount rate at which the NPV is zero.

    Replacement IT equipment can turn a later year negative, so the root is
    only reported when the NPV changes sign once on a one-point grid.
    """
    if not math.isfinite(low) or not math.isfinite(high) or low >= high:
        raise ValueError("IRR requires finite bounds with low < high")
    steps = [low + .01 * k for k in range(math.ceil((high - low) / .01))]
    if steps[-1] >= high:
        steps.pop()
    steps.append(high)
    values = [npv(flows, rate) for rate in steps]
    roots = [rate for rate, value in zip(steps, values) if value == 0]
    for k in range(1, len(steps)):
        if values[k - 1] * values[k] < 0:
            roots.append(_bisect(lambda r: npv(flows, r), steps[k - 1], steps[k]))
    if len(roots) > 1:
        raise ValueError("more than one internal rate of return")
    return roots[0] if roots else None


def breakeven_revenue(c: CampusEconomics, rate: float) -> float:
    """Revenue, USD million per MW a year, that gives a zero after-tax NPV."""

    def value(revenue: float) -> float:
        return npv(cash_flows(replace(c, revenue_mm_per_mw_year=revenue)).net, rate)

    high = 10.0
    while value(high) < 0:
        high *= 2
    return _bisect(value, 0.0, high)


def payback_year(flows: list[float]) -> float | None:
    """Years from the decision until cumulative cash turns positive for good."""
    total, at = 0.0, None
    for year, x in enumerate(flows):
        before, total = total, total + x
        if before < 0 <= total:
            at = year + -before / x
        elif total < 0:
            at = None
    return at


def sensitivity(c: CampusEconomics) -> dict[str, tuple[CampusEconomics, ...]]:
    """One change at a time: the unfavourable case first, then the favourable."""
    up, down = 1.2, 0.8
    return {
        "Revenue rate, 20 % lower or higher": (
            replace(c, revenue_mm_per_mw_year=c.revenue_mm_per_mw_year * down),
            replace(c, revenue_mm_per_mw_year=c.revenue_mm_per_mw_year * up),
        ),
        "All capital, 20 % higher or lower": tuple(
            replace(
                c,
                facility_rate_mm_per_mw=c.facility_rate_mm_per_mw * f,
                it_rate_mm_per_mw=c.it_rate_mm_per_mw * f,
            )
            for f in (up, down)
        ),
        "Later contracts, 20 % lower": (replace(c, later_revenue_factor=c.later_revenue_factor * down),),
        "Power price, 50 % higher or lower": tuple(
            replace(c, power_usd_per_mwh=c.power_usd_per_mwh * f) for f in (1.5, 0.5)
        ),
        "Power one year late": (replace(c, delay_years=1),),
        "Power one year late, IT already bought": (
            replace(c, delay_years=1, delay_it_already_bought=True),
        ),
    }


#: Inputs that are lists, also when the table gives one value.
_LIST_INPUTS = {"facility_phasing", "block_shares", "block_start_years", "discount_rates"}


def load_inputs(path: Path | str) -> dict[str, float | tuple[float, ...]]:
    """``{KEY: value}`` from the cited input table; a list is split on ``;``."""
    out: dict[str, float | tuple[float, ...]] = {}
    with Path(path).open(newline="", encoding="utf-8") as handle:
        for row in csv.DictReader(handle):
            if row["KEY"] in out:
                raise ValueError(f"duplicate input {row['KEY']}")
            try:
                values = tuple(float(v) for v in row["VALUE"].split(";"))
            except ValueError:
                raise ValueError(f"input {row['KEY']}: {row['VALUE']!r} is not a number") from None
            is_list = row["KEY"] in _LIST_INPUTS or len(values) > 1
            out[row["KEY"]] = values if is_list else values[0]
    return out


def _scalar(x: dict, name: str) -> float:
    """One value of the table; a list given for it is refused by name."""
    value = x[name]
    if isinstance(value, tuple):
        raise ValueError(f"{name} takes one value, not {len(value)}")
    return value


def _whole(name: str, value: float) -> int:
    if isinstance(value, bool) or not math.isfinite(value) or not float(value).is_integer():
        raise ValueError(f"{name} must be a whole number")
    return int(value)


def _rate_key(rate: float) -> str:
    # Scale the round-trip decimal so adjacent input rates stay distinct.
    return format((Decimal(str(rate)) * 100).normalize(), "f") + "%"


def base_case(x: dict) -> CampusEconomics:
    """The central case of the cited input table."""
    whole = {"it_life_years", "it_generations", "amortisation_years"}
    names = [f.name for f in fields(CampusEconomics)][:16]
    values = {
        n: x[n] if n in _LIST_INPUTS else _whole(n, _scalar(x, n)) if n in whole else _scalar(x, n)
        for n in names
    }
    values["block_start_years"] = tuple(_whole("block_start_years", v) for v in x["block_start_years"])
    return CampusEconomics(**values)


def _result(c: CampusEconomics, rates: tuple[float, ...]) -> dict:
    flows = cash_flows(c)
    return {
        "npv_usd_bn": {_rate_key(r): npv(flows.net, r) / 1e3 for r in rates},
        "irr": irr(flows.net),
        "npv_pre_tax_usd_bn": {_rate_key(r): npv(flows.pre_tax, r) / 1e3 for r in rates},
        "irr_pre_tax": irr(flows.pre_tax),
        "payback_years_from_decision": payback_year(flows.net),
    }


def run(x: dict) -> dict:
    """Base case, sensitivities, revenue scan and the comparison cases."""
    base, rates = base_case(x), tuple(x["discount_rates"])
    flows = cash_flows(base)
    columns = ("facility_capex", "it_capex", "revenue", "power", "other_opex", "tax", "pre_tax", "net")
    # Late 2026 case: one operator's newer contracts and the newer, dearer equipment they need.
    newer = replace(
        base,
        facility_rate_mm_per_mw=_scalar(x, "facility_rate_2026_mm_per_mw"),
        it_rate_mm_per_mw=_scalar(x, "it_rate_2026_mm_per_mw"),
        revenue_mm_per_mw_year=_scalar(x, "revenue_2026_mm_per_mw_year"),
    )
    # Landlord: owns the facility only; the tenant brings the IT equipment and pays for power.
    landlord = replace(
        base, it_rate_mm_per_mw=0.0, power_usd_per_mwh=0.0,
        revenue_mm_per_mw_year=_scalar(x, "rent_usd_per_kw_month") * 12 / 1e3,
    )
    # LNG terminal of the same series, put through the same timing, tax and discounting.
    lng = CampusEconomics(
        it_mw=1.0,
        facility_rate_mm_per_mw=_scalar(x, "lng_capex_mm"),
        it_rate_mm_per_mw=0.0,
        revenue_mm_per_mw_year=_scalar(x, "lng_fee_revenue_mm_per_year"),
        pue=1.0,
        utilisation=0.0,
        power_usd_per_mwh=0.0,
        other_opex_mm_per_mw_year=_scalar(x, "lng_om_mm_per_year"),
        facility_phasing=base.facility_phasing,
        block_shares=(1.0,),
        block_start_years=(len(base.facility_phasing),),
        it_life_years=_whole("lng_contract_years", _scalar(x, "lng_contract_years")),
        it_generations=1,
        tax_rate=base.tax_rate,
        expensed_fraction=base.expensed_fraction,
        amortisation_years=base.amortisation_years,
    )
    scan = [6 + 0.5 * k for k in range(37)]
    return {
        "base": _result(base, rates),
        "cash_flow_usd_bn": {k: [v / 1e3 for v in getattr(flows, k)] for k in columns},
        "breakeven_revenue_mm_per_mw_year": {_rate_key(r): breakeven_revenue(base, r) for r in rates},
        "sensitivity": {
            name: [_result(case, rates) for case in cases]
            for name, cases in sensitivity(base).items()
        },
        "irr_by_revenue": {f"{r:g}": irr(cash_flows(replace(base, revenue_mm_per_mw_year=r)).net) for r in scan},
        "late_2026_prices": {
            **_result(newer, rates),
            "breakeven_revenue_mm_per_mw_year": {_rate_key(r): breakeven_revenue(newer, r) for r in rates},
        },
        "landlord": _result(landlord, rates),
        "lng_terminal": _result(lng, rates),
    }


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("inputs", type=Path, help="worldenergydata ai_campus_economics_inputs.csv")
    print(json.dumps(run(load_inputs(parser.parse_args(argv).inputs)), indent=2))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
