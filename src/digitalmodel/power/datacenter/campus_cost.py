"""Screening capital cost of an AI data center campus, two ways.

1. Bottom up: facility rate and IT equipment rate per MW of IT load, plus an
   optional on-site gas plant and a schedule slip that escalates the facility
   cost. Power draw and yearly energy follow from PUE and utilisation.
2. Reference class: the announced investment per MW of the public campus list
   (worldenergydata ``megaprojects_data_center_campuses.csv``), filtered to one
   currency and to rows whose stated scope does not include the IT equipment.

All money is in millions of the stated currency, nominal, in the money year of
the inputs. There is no currency conversion and no inflation adjustment.
This is a screening method for public articles, not a cost estimate for a
specific project. The default scenario inputs and their public sources are
listed in ``SCENARIO_SOURCES``.

Run against the public table::

    python -m digitalmodel.power.datacenter.campus_cost \\
        --campuses ../worldenergydata/data/modules/cost/curated/megaprojects_data_center_campuses.csv \\
        --it-mw 1000

>>> base = bottom_up(SCENARIOS["central"], it_mw=1000)
>>> round(base.total_mm / 1000, 1)
45.0
>>> high = bottom_up(SCENARIOS["high"], it_mw=1000)
>>> round(high.total_mm / 1000, 2)
70.62
"""

from __future__ import annotations

import argparse
import csv
import json
import math
import statistics
from dataclasses import asdict, dataclass, field, replace
from pathlib import Path

HOURS_PER_YEAR = 8760.0

__all__ = [
    "CampusInputs",
    "CampusEstimate",
    "ReferenceClass",
    "SCENARIOS",
    "SCENARIO_SOURCES",
    "annual_energy_twh",
    "bottom_up",
    "gas_plant_mw",
    "load_campus_rows",
    "reference_class",
    "reference_class_estimate",
    "tornado",
]


@dataclass(frozen=True)
class CampusInputs:
    """Inputs for one bottom-up case. Rates are million currency units per MW."""

    facility_rate_mm_per_mw: float
    it_rate_mm_per_mw: float
    pue: float
    gas_plant_mw: float = 0.0
    gas_rate_mm_per_mw: float = 0.0
    slip_years: float = 0.0
    facility_escalation_per_year: float = 0.0
    currency: str = "USD"

    def __post_init__(self) -> None:
        for name in (
            "facility_rate_mm_per_mw",
            "it_rate_mm_per_mw",
            "gas_plant_mw",
            "gas_rate_mm_per_mw",
            "slip_years",
            "facility_escalation_per_year",
        ):
            value = getattr(self, name)
            if not math.isfinite(value) or value < 0:
                raise ValueError(f"{name} must be finite and not negative")
        if not math.isfinite(self.pue) or self.pue < 1.0:
            raise ValueError("pue must be finite and at least 1.0")


@dataclass(frozen=True)
class CampusEstimate:
    it_mw: float
    facility_mm: float
    it_mm: float
    gas_plant_mm: float
    delay_mm: float
    peak_draw_mw: float
    currency: str

    @property
    def base_mm(self) -> float:
        """Facility plus IT equipment."""
        return self.facility_mm + self.it_mm

    @property
    def total_mm(self) -> float:
        return self.base_mm + self.gas_plant_mm + self.delay_mm


# Table 5 of the article "AI data centers as megaprojects" (Part 1), nominal
# 2025 to 2026 USD. The high case carries a 1.3 GW gas plant and a one-year slip.
SCENARIOS: dict[str, CampusInputs] = {
    "low": CampusInputs(10.0, 20.0, 1.15),
    "central": CampusInputs(15.0, 30.0, 1.2),
    "high": CampusInputs(
        23.3,
        40.0,
        1.5,
        gas_plant_mw=1300.0,
        gas_rate_mm_per_mw=3.3,
        slip_years=1.0,
        facility_escalation_per_year=0.13,
    ),
}

SCENARIO_SOURCES = {
    "facility_rate_mm_per_mw": (
        "Cushman & Wakefield 2026 Data Center Development Cost Guide range "
        "USD 8.9 to 23.3 million per MW (high case uses the upper limit); "
        "Turner & Townsend Data Centre Cost Index 2026 to 2027, AI facilities "
        "USD 14 to 16 per watt (central case uses 15)"
    ),
    "it_rate_mm_per_mw": (
        "Bernstein shares as reported (low), Epoch AI and Nvidia (central), "
        "Nvidia share of a gigawatt plus other IT (high)"
    ),
    "gas_rate_mm_per_mw": (
        "USD 33 billion stated by the US Commerce Secretary for the 10 GW "
        "Ohio power project, divided by 10 GW"
    ),
    "facility_escalation_per_year": (
        "Turner & Townsend 2026 to 2027 cost change: 6 % global, 13 % North America"
    ),
    "pue": "Google fleet 1.09 (2025), LBNL AI facilities 1.145 (2024), Uptime 1.52 (2026)",
}


def bottom_up(inputs: CampusInputs, it_mw: float) -> CampusEstimate:
    """Facility, IT, gas plant and delay cost for ``it_mw`` of IT load."""
    if not math.isfinite(it_mw) or it_mw <= 0:
        raise ValueError("it_mw must be finite and positive")
    facility = inputs.facility_rate_mm_per_mw * it_mw
    delay = facility * (
        (1.0 + inputs.facility_escalation_per_year) ** inputs.slip_years - 1.0
    )
    return CampusEstimate(
        it_mw=it_mw,
        facility_mm=facility,
        it_mm=inputs.it_rate_mm_per_mw * it_mw,
        gas_plant_mm=inputs.gas_plant_mw * inputs.gas_rate_mm_per_mw,
        delay_mm=delay,
        peak_draw_mw=it_mw * inputs.pue,
        currency=inputs.currency,
    )


def gas_plant_mw(it_mw: float, pue: float, margin: float, step_mw: float = 100.0) -> float:
    """Plant size that covers the peak draw ``it_mw * pue`` with ``margin``,
    rounded up to ``step_mw``."""
    if it_mw <= 0 or pue < 1.0 or margin < 0 or step_mw <= 0:
        raise ValueError("it_mw > 0, pue >= 1, margin >= 0 and step_mw > 0 required")
    need = it_mw * pue * (1.0 + margin)
    return math.ceil(round(need / step_mw, 9)) * step_mw


def annual_energy_twh(it_mw: float, pue: float, utilisation: float) -> float:
    """Yearly energy = IT MW x PUE x 8,760 h x average IT utilisation, in TWh."""
    if not 0 < utilisation <= 1:
        raise ValueError("utilisation must be in (0, 1]")
    if not math.isfinite(it_mw) or it_mw < 0:
        raise ValueError(f"it_mw must be finite and >= 0, got {it_mw}")
    if not math.isfinite(pue) or pue < 1.0:
        raise ValueError(f"pue must be finite and at least 1.0, got {pue}")
    return it_mw * pue * HOURS_PER_YEAR * utilisation / 1e6


def tornado(
    central: CampusInputs,
    it_mw: float,
    ranges: dict[str, tuple[CampusInputs, CampusInputs]] | None = None,
) -> list[dict[str, float | str]]:
    """One-at-a-time sensitivity of the total. Each entry holds the low and high
    totals, in the input currency, with every other input at ``central``."""
    if ranges is None:
        ranges = {
            "IT equipment": (
                replace(central, it_rate_mm_per_mw=20.0),
                replace(central, it_rate_mm_per_mw=40.0),
            ),
            "Facility": (
                replace(central, facility_rate_mm_per_mw=10.0),
                replace(central, facility_rate_mm_per_mw=23.3),
            ),
            "Own gas plant": (
                central,
                replace(central, gas_plant_mw=1300.0, gas_rate_mm_per_mw=3.3),
            ),
            "One-year slip on the facility": (
                replace(central, slip_years=1.0, facility_escalation_per_year=0.06),
                replace(central, slip_years=1.0, facility_escalation_per_year=0.13),
            ),
        }
    base = bottom_up(central, it_mw).total_mm
    out = []
    for name, (low, high) in ranges.items():
        lo = bottom_up(low, it_mw).total_mm
        hi = bottom_up(high, it_mw).total_mm
        out.append({"input": name, "low_mm": lo, "high_mm": hi, "swing_mm": abs(hi - lo)})
    out.sort(key=lambda r: -float(r["swing_mm"]))
    for row in out:
        row["central_mm"] = base
    return out


# ---------------------------------------------------------------------------
# Reference class from the public campus list
# ---------------------------------------------------------------------------


def load_campus_rows(path: Path | str) -> list[dict[str, str]]:
    """Rows of the worldenergydata campus table as string dicts."""
    with Path(path).open(newline="", encoding="utf-8") as handle:
        return list(csv.DictReader(handle))


@dataclass
class ReferenceClass:
    currency: str
    ids: list[str]
    cost_per_mw_mm: list[float]
    excluded: dict[str, str] = field(default_factory=dict)

    @property
    def n(self) -> int:
        return len(self.cost_per_mw_mm)

    def quantile(self, q: float) -> float:
        """Linear interpolation between order statistics (inclusive method)."""
        values = sorted(self.cost_per_mw_mm)
        if not values:
            raise ValueError("empty reference class")
        if not 0 <= q <= 1:
            raise ValueError("q must be in [0, 1]")
        pos = q * (len(values) - 1)
        lo = math.floor(pos)
        hi = min(lo + 1, len(values) - 1)
        return values[lo] + (values[hi] - values[lo]) * (pos - lo)

    def summary(self) -> dict[str, float | int | str]:
        return {
            "currency": self.currency,
            "n": self.n,
            "min": min(self.cost_per_mw_mm),
            "p25": self.quantile(0.25),
            "median": statistics.median(self.cost_per_mw_mm),
            "p75": self.quantile(0.75),
            "max": max(self.cost_per_mw_mm),
        }


def _num(value: str | None) -> float | None:
    if value is None or not value.strip():
        return None
    return float(value)


def reference_class(
    rows: list[dict[str, str]],
    currency: str = "USD",
    bases: tuple[str, ...] = ("IT", "facility", "unspecified"),
    exclude: dict[str, str] | None = None,
) -> ReferenceClass:
    """Announced investment per MW of the campus rows that can be compared.

    A row is kept when it is a single campus, has both an investment and a
    capacity, is in ``currency``, has a capacity basis in ``bases``, and its
    ``CAPEX_INCLUDES_IT`` flag is not ``true`` (a total that includes the
    accelerators is a different scope). ``exclude`` maps further campus IDs to
    the reason they are left out (for example a power-plant-only budget).
    Every dropped row is listed with the reason in ``excluded``.
    """
    exclude = exclude or {}
    ids: list[str] = []
    values: list[float] = []
    excluded: dict[str, str] = {}
    for row in rows:
        rid = row["CAMPUS_ID"]
        capex = _num(row.get("ANNOUNCED_CAPEX_MM"))
        mw = _num(row.get("PLANNED_CAPACITY_MW"))
        if rid in exclude:
            excluded[rid] = exclude[rid]
        elif row.get("RECORD_TYPE", "campus") != "campus":
            excluded[rid] = "programme, not one campus"
        elif capex is None:
            excluded[rid] = "no stated investment"
        elif not math.isfinite(capex) or capex <= 0:
            excluded[rid] = "investment must be positive and finite"
        elif mw is None or not math.isfinite(mw) or mw <= 0:
            excluded[rid] = "no stated capacity"
        elif row.get("CAPEX_CURRENCY") != currency:
            excluded[rid] = f"investment in {row.get('CAPEX_CURRENCY')}"
        elif row.get("CAPACITY_BASIS") not in bases:
            excluded[rid] = f"capacity basis {row.get('CAPACITY_BASIS')}"
        elif row.get("CAPEX_INCLUDES_IT", "").strip().lower() == "true":
            excluded[rid] = "stated investment includes IT equipment"
        else:
            ids.append(rid)
            values.append(capex / mw)
    return ReferenceClass(currency, ids, values, excluded)


def reference_class_estimate(
    rc: ReferenceClass,
    it_mw: float,
    it_rate_mm_per_mw: tuple[float, float, float] = (20.0, 30.0, 40.0),
) -> dict[str, dict[str, float]]:
    """Facility at the 25th, 50th and 75th percentile of the reference class,
    plus IT equipment at the low, central and high rate, for ``it_mw``.

    The announced capacities are mostly not IT load, so the facility figure is
    a screening value per MW of whatever capacity was announced.
    """
    if rc.n < 3:
        raise ValueError("need at least three comparable campuses")
    if it_mw <= 0:
        raise ValueError("it_mw must be positive")
    out = {}
    for label, q, it_rate in zip(
        ("low", "central", "high"), (0.25, 0.5, 0.75), it_rate_mm_per_mw
    ):
        facility_rate = rc.quantile(q)
        out[label] = {
            "facility_rate_mm_per_mw": facility_rate,
            "facility_mm": facility_rate * it_mw,
            "it_mm": it_rate * it_mw,
            "total_mm": (facility_rate + it_rate) * it_mw,
        }
    return out


# ---------------------------------------------------------------------------
# CLI
# ---------------------------------------------------------------------------


# Rows of the public table whose budget and capacity do not describe the same
# data center scope, with the reason each is left out of the reference class.
NOT_COMPARABLE = {
    "homer_city_energy_campus": "budget covers the power plant and site only",
    "project_star_encinal_tx": "budget covers the power campus only",
    "microsoft_fairwater_mount_pleasant_wi": (
        "budget covers two facilities; capacity is a third-party full-build projection"
    ),
    "aws_new_carlisle_in": (
        "budget is the 2024 plan; capacity is a third-party full-build projection"
    ),
}


def run(campuses: Path | None, it_mw: float) -> dict:
    result: dict = {"it_mw": it_mw, "bottom_up": {}, "energy_twh": {}}
    for name, inputs in SCENARIOS.items():
        est = bottom_up(inputs, it_mw)
        result["bottom_up"][name] = {**asdict(est), "base_mm": est.base_mm, "total_mm": est.total_mm}
    for pue in (1.15, 1.2, 1.5):
        result["energy_twh"][str(pue)] = {
            "50%": annual_energy_twh(it_mw, pue, 0.5),
            "80%": annual_energy_twh(it_mw, pue, 0.8),
        }
    result["gas_plant_mw_central_8pct"] = gas_plant_mw(it_mw, SCENARIOS["central"].pue, 0.08)
    result["tornado"] = tornado(SCENARIOS["central"], it_mw)
    if campuses is not None:
        rc = reference_class(load_campus_rows(campuses), exclude=NOT_COMPARABLE)
        result["reference_class"] = {
            **rc.summary(),
            "ids": dict(zip(rc.ids, (round(v, 2) for v in rc.cost_per_mw_mm))),
            "excluded": rc.excluded,
        }
        result["reference_class_estimate"] = reference_class_estimate(rc, it_mw)
    return result


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("--campuses", type=Path, help="worldenergydata campus CSV")
    parser.add_argument("--it-mw", type=float, default=1000.0)
    args = parser.parse_args(argv)
    print(json.dumps(run(args.campuses, args.it_mw), indent=2, default=float))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
