# Copyright (c) 2026 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Levelised cost of energy for a generation technology, from caller-supplied costs.

The screen answers one question: what does a megawatt-hour cost over the life of
the plant, given its capital cost, its fixed and variable operating costs, its
fuel cost, its capacity factor and the weighted average cost of capital.

Method (annualised, real, before tax)::

    CRF  = i (1 + i)^n / ((1 + i)^n - 1)          (1/n when i = 0)
    E    = 8760 * CF / 1000                        MWh per kW of capacity a year
    LCOE = (CRF * capex + fixed_om) / E + variable_om + fuel     USD/MWh

with ``capex`` in USD/kW, ``fixed_om`` in USD/kW-yr and the last two terms in
USD/MWh. This is the fixed-charge-rate form of the levelised cost, the same
arithmetic as :func:`digitalmodel.wind_energy.costing.lcoe_fcr`, with the charge
rate written out as the capital recovery factor of the caller's cost of capital
and plant life. Use ``lcoe_fcr`` where a published fixed charge rate is given
instead; use :func:`digitalmodel.floating_wind.economics.compute_lcoe` where the
cash flows vary year by year. Degradation, tax, depreciation, inflation, grid
charges and end-of-life cost are outside this screen.

**No cost data is built in.** Capital and operating costs, heat rate, fuel price,
capacity factor, cost of capital and life are all caller inputs. ``cost_basis``
is returned stripped of surrounding blanks and reads ``not established`` when
the caller names no source or gives only blanks. Public ranges such as the NREL Annual Technology Baseline or an EIA
series are the caller's to cite, with the retrieval date, in that field.

Technology readiness is echoed, not scored: no public mapping from a readiness
level to a cost or contingency multiplier is established here, so the risk note
says so and names the missing evidence.

Hand-check (the test pins it): 1000 USD/kW, 20 USD/kW-yr fixed, 2.00 USD/MWh
variable, no fuel, capacity factor 0.40, 7 % over 30 years. CRF 0.0805864,
3.504 MWh/kW a year, so 22.998 + 5.708 + 2.000 = 30.706 USD/MWh.
"""

from __future__ import annotations

import math
from typing import Any

from digitalmodel.common import validate as _v

HOURS_PER_YEAR = 8760
"""Hours in a non-leap year, the convention of published capacity factors."""

NOT_ESTABLISHED = "not established"

SCREENING_NOTICE = (
    "Screening estimate: an annualised levelised cost from the caller's own cost "
    "inputs. It is not a project cost estimate, a bid price or financial advice, "
    "and it carries no degradation, tax, inflation or grid charges."
)

_TRL_RISK_NOTE = (
    "not established: a cost or contingency adjustment for technology readiness "
    "level {trl} is not established here. Missing evidence: a published mapping "
    "from readiness level to capital-cost contingency for this technology. The "
    "level is echoed as given and is assumed to be on the DOE technology "
    "readiness scale (DOE G 413.3-4A, TRL 1 to 9); the source of the level is "
    "not established."
)

_SERIES_SWITCH = 1e-8
"""Below ``x = n log1p(i)`` of this, the CRF uses its first-order series in ``x``."""


def capital_recovery_factor(wacc: float, life_years: float) -> float:
    """Capital recovery factor for a real cost of capital over a plant life.

    ``i (1 + i)^n / ((1 + i)^n - 1)``, and ``1 / n`` at ``i = 0``.

    Accepts a finite ``wacc >= 0`` and a finite ``life_years > 0``. The closed
    form is evaluated as ``i / -expm1(-n log1p(i))`` so that no digits are lost
    as ``i`` tends to zero. Where ``x = n log1p(i)`` is below 1e-8 (``x`` may be
    subnormal) it uses ``(i / log1p(i)) (1 + x / 2) / n``; the series term
    dropped is below 1e-17 relative.
    """
    rate = _v.non_negative("wacc", wacc)
    life = _v.positive("life_years", life_years)
    if rate == 0.0:
        return 1.0 / life
    log_growth = math.log1p(rate)
    x = life * log_growth
    if x < _SERIES_SWITCH:
        return (rate / log_growth) * (1.0 + x / 2.0) / life
    return rate / -math.expm1(-x)


def annual_energy_mwh_per_kw(capacity_factor: float) -> float:
    """Net energy a year per kW of capacity, MWh/kW."""
    factor = _v.in_range("capacity_factor", capacity_factor, 0.0, 1.0, low_inclusive=False)
    return HOURS_PER_YEAR * factor / 1000.0


def fuel_cost_usd_per_mwh(
    heat_rate_mmbtu_per_mwh: float, fuel_price_usd_per_mmbtu: float
) -> float:
    """Fuel cost per MWh sent out, the product of heat rate and fuel price."""
    heat_rate = _v.non_negative("heat_rate_mmbtu_per_mwh", heat_rate_mmbtu_per_mwh)
    price = _v.non_negative("fuel_price_usd_per_mmbtu", fuel_price_usd_per_mmbtu)
    return heat_rate * price


def _lcoe(
    capacity_factor: float, capex_usd_per_kw: float, fixed_om_usd_per_kw_yr: float,
    variable_om_usd_per_mwh: float, fuel_usd_per_mwh: float, wacc: float, life_years: float,
) -> dict[str, Any]:
    crf = capital_recovery_factor(wacc, life_years)
    energy = annual_energy_mwh_per_kw(capacity_factor)
    components = {
        "capital": crf * capex_usd_per_kw / energy,
        "fixed_om": fixed_om_usd_per_kw_yr / energy,
        "variable_om": variable_om_usd_per_mwh,
        "fuel": fuel_usd_per_mwh,
    }
    return {
        "capital_recovery_factor": crf,
        "annual_energy_mwh_per_kw": energy,
        "components_usd_per_mwh": components,
        "lcoe_usd_per_mwh": sum(components.values()),
    }


def energy_tech_screen(
    technology: str,
    capacity_factor: float,
    capex_usd_per_kw: float,
    fixed_om_usd_per_kw_yr: float,
    variable_om_usd_per_mwh: float,
    fuel_usd_per_mwh: float,
    wacc: float,
    life_years: float,
    *,
    trl: int | None = None,
    cost_basis: str | None = None,
    capacity_factor_range: tuple[float, float] | None = None,
    wacc_range: tuple[float, float] | None = None,
) -> dict[str, Any]:
    """Levelised cost of energy for one technology, with a sensitivity band.

    Costs are the caller's: ``capex_usd_per_kw`` overnight capital cost,
    ``fixed_om_usd_per_kw_yr`` fixed operating cost, ``variable_om_usd_per_mwh``
    variable operating cost and ``fuel_usd_per_mwh`` fuel cost (see
    :func:`fuel_cost_usd_per_mwh` to build it from a heat rate and fuel price).

    ``capacity_factor_range`` and ``wacc_range`` each add a low, reference and
    high row to ``sensitivity``; ``lcoe_band_usd_per_mwh`` spans every row.

    Accepted inputs: ``technology`` non-blank text; ``capacity_factor`` in
    (0, 1]; the four costs finite and non-negative; ``wacc`` finite and
    non-negative; ``life_years`` finite and positive; ``trl`` None or a whole
    number from 1 to 9; ``cost_basis`` None or text; each range two finite
    reals in the same domain as its reference value. Booleans, NaN, complex
    values and other non-real entries are refused.
    """
    if not isinstance(technology, str):
        raise TypeError(f"technology must be text, got {technology!r}")
    name = technology.strip()
    if not name:
        raise ValueError("technology must name the technology being screened")
    capex_usd_per_kw = _v.non_negative("capex_usd_per_kw", capex_usd_per_kw)
    fixed_om_usd_per_kw_yr = _v.non_negative("fixed_om_usd_per_kw_yr", fixed_om_usd_per_kw_yr)
    variable_om_usd_per_mwh = _v.non_negative("variable_om_usd_per_mwh", variable_om_usd_per_mwh)
    fuel_usd_per_mwh = _v.non_negative("fuel_usd_per_mwh", fuel_usd_per_mwh)
    if cost_basis is not None and not isinstance(cost_basis, str):
        raise TypeError(f"cost_basis must be text or None, got {cost_basis!r}")
    source = cost_basis.strip() if cost_basis is not None else ""
    level: int | None = None
    if trl is not None:
        number = _v.in_range("trl", trl, 1, 9)
        if not number.is_integer():
            raise ValueError(f"trl must be a whole number from 1 to 9, got {trl!r}")
        level = int(number)

    def screen(cf: float, rate: float) -> dict[str, Any]:
        return _lcoe(
            cf, capex_usd_per_kw, fixed_om_usd_per_kw_yr, variable_om_usd_per_mwh,
            fuel_usd_per_mwh, rate, life_years,
        )

    reference = screen(capacity_factor, wacc)
    sensitivity: dict[str, list[dict[str, float]]] = {}
    if capacity_factor_range is not None:
        low, high = (_v.finite("capacity_factor_range", x) for x in capacity_factor_range)
        rows = []
        for cf in (low, float(capacity_factor), high):
            rows.append({"capacity_factor": cf, "lcoe_usd_per_mwh": screen(cf, wacc)["lcoe_usd_per_mwh"]})
        sensitivity["capacity_factor"] = rows
    if wacc_range is not None:
        low, high = (_v.finite("wacc_range", x) for x in wacc_range)
        rows = []
        for rate in (low, float(wacc), high):
            rows.append({"wacc": rate, "lcoe_usd_per_mwh": screen(capacity_factor, rate)["lcoe_usd_per_mwh"]})
        sensitivity["wacc"] = rows

    every = [reference["lcoe_usd_per_mwh"]]
    every += [row["lcoe_usd_per_mwh"] for rows in sensitivity.values() for row in rows]
    result: dict[str, Any] = {
        "technology": name,
        "capacity_factor": float(capacity_factor),
        "wacc": float(wacc),
        "life_years": float(life_years),
        **reference,
        "sensitivity": sensitivity,
        "lcoe_band_usd_per_mwh": {"low": min(every), "high": max(every)},
        "cost_basis": source or NOT_ESTABLISHED,
        "trl": level,
        "trl_risk_note": (
            _TRL_RISK_NOTE.format(trl=level) if level is not None
            else "not established: no technology readiness level was given."
        ),
        "method": (
            "Annualised levelised cost: LCOE = (CRF x capex + fixed O&M) / "
            "(8760 x CF / 1000) + variable O&M + fuel, CRF = i(1+i)^n/((1+i)^n-1). "
            "Real, before tax, no degradation."
        ),
        "screening_notice": SCREENING_NOTICE,
        "review": [],
    }
    return result
