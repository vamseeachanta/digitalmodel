# Copyright (c) 2026 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Power purchase agreement against grid supply, from caller-supplied prices and shapes.

Levelised price of an escalating contract, with equal energy in every contract
year (``t = 1 .. N``, end-of-year discounting at the caller's real rate ``r``)::

    P_t = P_1 (1 + g)^(t - 1)
    L   = sum(P_t / (1 + r)^t) / sum(1 / (1 + r)^t)

Hourly carbon-free match, over the caller's load and carbon-free supply shapes
(one value per hour, MWh)::

    match % = 100 * sum(min(load_h, cfe_h)) / sum(load_h)

Avoided emissions are the matched energy times the caller's grid emission
factor (t CO2e/MWh, for example an EPA eGRID subregion output rate converted
from lb/MWh by the caller).

**No price or emission data is built in.** Contract and grid prices, shapes and
emission factor are caller inputs; ``price_basis`` and ``emission_basis`` are
returned as given and read ``not established`` when no source is named.

Basis-risk band, from the caller's hourly node and hub price series (USD/MWh,
one value per hour, negatives allowed) and the settled volume ``v_h`` (the
contracted generation)::

    b_h  = node_h - hub_h
    mean = sum(v_h b_h) / sum(v_h),   settlement = sum(v_h b_h)

P10, P50 and P90 are linear-interpolation percentiles (``numpy.percentile``
default) of ``b_h`` over the hours with ``v_h > 0``. ``basis_risk_band()`` is a
separate call: the screen keeps the parameters of its ported tool, and its
``basis_risk_band`` entry stays a ``not established`` note.

Hand-check (the test pins it): 50 USD/MWh escalating 2 % a year over 3 years at
7 %: prices 50, 51, 52.02; discount factors 0.934579, 0.873439, 0.816298;
133.7382 / 2.624316 = 50.961 USD/MWh.

Long or steep terms: where the direct sums overflow, the same ratio is taken
in log space (2000 years at 50 % and a 60 % rate give 240 USD/MWh, the
geometric series); a levelised price above the largest float raises
ValueError (#8241, F9).
"""

from __future__ import annotations

import math
import sys
from typing import Any

import numpy as np

from digitalmodel.common import validate as _v

NOT_ESTABLISHED = "not established"

SCREENING_NOTICE = (
    "Screening estimate from the caller's own prices and shapes. It is not a "
    "contract valuation, a bid price or financial advice."
)

_BASIS_RISK_NOTE = (
    "not established: a basis-risk band needs hourly node and hub price series "
    "for the contract's settlement points, which this screen does not read."
)


def _text(name: str, value: object, *, optional: bool = False) -> str | None:
    if value is None and optional:
        return None
    if not isinstance(value, str) or not value.strip():
        raise TypeError(f"{name} must be non-empty text, got {value!r}")
    return value.strip()


def _whole_years(term_years: object) -> int:
    term = _v.positive("term_years", term_years)
    if not term.is_integer():
        raise ValueError(f"term_years must be a whole number of years, got {term_years!r}")
    return int(term)


def _shape(name: str, values: object) -> np.ndarray:
    if isinstance(values, (bytes, bytearray)) or (
        isinstance(values, memoryview) and values.itemsize == 1
    ):
        raise TypeError(f"{name} must be a numeric series, not a byte buffer")
    shape = _v.non_negative_values(name, values)
    if shape.ndim != 1 or shape.size == 0:
        raise ValueError(f"{name} must be a non-empty 1-D hourly series")
    return shape


def _prices(name: str, values: object) -> np.ndarray:
    if isinstance(values, (bytes, bytearray, str)) or (
        isinstance(values, memoryview) and values.itemsize == 1
    ):
        raise TypeError(f"{name} must be a numeric series, not text or a byte buffer")
    series = _v.finite_values(name, values)
    if series.ndim != 1 or series.size == 0:
        raise ValueError(f"{name} must be a non-empty 1-D hourly series")
    return series


def basis_risk_band(
    node_price_per_mwh: object, hub_price_per_mwh: object, volume_mwh: object = None
) -> dict[str, float | int | None]:
    """Hourly basis (node minus hub) band, weighted by the settled volume.

    Domain: node and hub prices are non-empty 1-D series of equal length, every
    entry real and finite (negatives allowed); ``volume_mwh``, when given, is a
    series of the same length, every entry finite and >= 0, with a total above
    zero. Without a volume every hour has weight 1 and the settlement is None.
    """
    node = _prices("node_price_per_mwh", node_price_per_mwh)
    hub = _prices("hub_price_per_mwh", hub_price_per_mwh)
    if node.shape != hub.shape:
        raise ValueError(
            "node_price_per_mwh and hub_price_per_mwh must have the same length, "
            f"got {node.size} and {hub.size}"
        )
    basis = node - hub
    if volume_mwh is None:
        weights = np.ones_like(basis)
    else:
        weights = _shape("volume_mwh", volume_mwh)
        if weights.shape != basis.shape:
            raise ValueError(
                f"volume_mwh must have the same length as the prices, "
                f"got {weights.size} and {basis.size}"
            )
    total = float(weights.sum())
    if total <= 0.0:
        raise ValueError("volume_mwh must have a total above zero")
    settled = basis[weights > 0.0]
    settlement = float(np.sum(weights * basis))
    p10, p50, p90 = (float(x) for x in np.percentile(settled, [10.0, 50.0, 90.0]))
    return {
        "hours": int(settled.size),
        "mean_basis_usd_per_mwh": settlement / total,
        "p10_basis_usd_per_mwh": p10,
        "p50_basis_usd_per_mwh": p50,
        "p90_basis_usd_per_mwh": p90,
        "min_basis_usd_per_mwh": float(settled.min()),
        "max_basis_usd_per_mwh": float(settled.max()),
        "basis_settlement_usd": None if volume_mwh is None else settlement,
    }


def levelised_escalating_price(
    price_per_mwh: float, term_years: int, escalation_pct: float, discount_rate: float
) -> float:
    """Levelised price of a contract escalating each year, equal energy each year.

    Domain: ``price_per_mwh`` finite and >= 0; ``term_years`` a whole number >= 1;
    ``escalation_pct`` in (-100, 100]; ``discount_rate`` a finite fraction >= 0.
    Where the direct sums overflow, the same ratio is taken in log space; a
    levelised price above the largest float raises ValueError.
    """
    price = _v.non_negative("price_per_mwh", price_per_mwh)
    term = _whole_years(term_years)
    growth = _v.in_range("escalation_pct", escalation_pct, -100.0, 100.0, low_inclusive=False) / 100.0
    rate = _v.non_negative("discount_rate", discount_rate)
    years = np.arange(1, term + 1, dtype=float)
    with np.errstate(over="ignore", under="ignore", invalid="ignore"):
        discount = (1.0 + rate) ** -years
        prices = price * (1.0 + growth) ** (years - 1.0)
        direct = float(np.sum(prices * discount) / np.sum(discount))
    if math.isfinite(direct):
        return direct
    if price == 0.0:
        return 0.0
    # The direct sums overflowed (a long or steeply escalating term): take the
    # same ratio of sums in log space, each shifted by its largest term (#8241, F9).
    log_discount = -years * math.log1p(rate)
    log_terms = (years - 1.0) * math.log1p(growth) + log_discount
    log_ratio = (log_terms.max() - log_discount.max()
                 + math.log(np.sum(np.exp(log_terms - log_terms.max())))
                 - math.log(np.sum(np.exp(log_discount - log_discount.max()))))
    log_price = math.log(price) + log_ratio
    if log_price >= math.log(sys.float_info.max):
        raise ValueError(
            "levelised price is not representable as a float: the escalated price "
            f"over {term} years at {growth * 100.0:g} % exceeds {sys.float_info.max:g}"
        )
    return math.exp(log_price)


def hourly_cfe_match(load_mwh: object, carbon_free_mwh: object) -> dict[str, float]:
    """Hourly carbon-free match of a load by a carbon-free supply shape.

    Domain: two non-empty 1-D series of equal length, every entry finite and >= 0,
    with a load total above zero.
    """
    load = _shape("load_shape_mwh", load_mwh)
    supply = _shape("carbon_free_shape_mwh", carbon_free_mwh)
    if load.shape != supply.shape:
        raise ValueError(
            f"load_shape_mwh and carbon_free_shape_mwh must have the same length, "
            f"got {load.size} and {supply.size}"
        )
    total = float(load.sum())
    if total <= 0.0:
        raise ValueError("load_shape_mwh must have a total above zero")
    matched = float(np.minimum(load, supply).sum())
    return {"load_mwh": total, "matched_mwh": matched, "match_pct": 100.0 * matched / total}


def ppa_vs_grid_cost_screen(
    contract_price_per_mwh: float,
    term_years: int,
    escalation_pct: float,
    load_shape_mwh: object,
    region: str,
    *,
    carbon_free_shape_mwh: object,
    discount_rate: float,
    grid_price_per_mwh: float | None = None,
    grid_escalation_pct: float = 0.0,
    emission_factor_t_per_mwh: float | None = None,
    price_basis: str | None = None,
    emission_basis: str | None = None,
) -> dict[str, Any]:
    """Levelised contract cost against grid supply, hourly match and avoided CO2e.

    ``grid_price_per_mwh`` (with ``grid_escalation_pct``) adds the levelised grid
    price and the contract premium over it; ``emission_factor_t_per_mwh`` adds
    avoided t CO2e over the period the shapes cover. Either left out is ``None``.
    The screen's ``basis_risk_band`` entry stays a ``not established`` note;
    ``basis_risk_band()`` computes the band from node and hub price series.
    """
    place = _text("region", region)
    prices_from = _text("price_basis", price_basis, optional=True) or NOT_ESTABLISHED
    emissions_from = _text("emission_basis", emission_basis, optional=True) or NOT_ESTABLISHED
    contract = levelised_escalating_price(
        contract_price_per_mwh, term_years, escalation_pct, discount_rate
    )
    grid = None
    if grid_price_per_mwh is not None:
        grid = levelised_escalating_price(
            grid_price_per_mwh, term_years, grid_escalation_pct, discount_rate
        )
    else:
        _v.in_range("grid_escalation_pct", grid_escalation_pct, -100.0, 100.0, low_inclusive=False)
    match = hourly_cfe_match(load_shape_mwh, carbon_free_shape_mwh)
    avoided = None
    if emission_factor_t_per_mwh is not None:
        factor = _v.non_negative("emission_factor_t_per_mwh", emission_factor_t_per_mwh)
        avoided = match["matched_mwh"] * factor
    return {
        "region": place,
        "levelised_contract_usd_per_mwh": contract,
        "levelised_grid_usd_per_mwh": grid,
        "premium_over_grid_usd_per_mwh": None if grid is None else contract - grid,
        **match,
        "avoided_tco2e": avoided,
        "basis_risk_band": _BASIS_RISK_NOTE,
        "price_basis": prices_from,
        "emission_basis": emissions_from,
        "notice": SCREENING_NOTICE,
    }
