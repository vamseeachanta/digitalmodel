"""Prediction interval of lng_terminal_cost checked by hand on known residuals (#8241).

Cell-means design: each of the six factors is carried by one row at 10 mtpa,
so that row is fitted exactly (leverage 1, residual 0). The intercept and scale
term then come only from four North American greenfield rows at
ln(capacity / 10) = -1, -1, +1, +1, with unit cost 1000 x exp(-0.25 x + e)
and residuals e = +0.1, -0.1, +0.1, -0.1 (orthogonal to 1 and x).

By hand: n - p = 10 - 8 = 2; s^2 = 4 x 0.01 / 2 = 0.02; at the 10 mtpa base
case x0' (X'X)^-1 x0 = 1/4, so the prediction variance is 0.02 x 1.25 = 0.025.
Student's t with 2 degrees of freedom has the closed form
t_p = (2p - 1) / sqrt(2 p (1 - p)); at p = 0.9 (80 % two-sided) t = 1.885618.
Half-width 1.885618 x sqrt(0.025) = 0.298142 in ln(USD/tpa).
"""

import math

import pytest

from digitalmodel.economics.lng_terminal_cost import (
    ProjectSpec, ReferenceProject, estimate, fit_unit_cost_model,
)

RESIDUALS = {"b1": 0.1, "b2": -0.1, "b3": 0.1, "b4": -0.1}
BASE_X = {"b1": -1.0, "b2": -1.0, "b3": 1.0, "b4": 1.0}
FACTOR_ROWS = {  # id: (region, development type, concept, scope)
    "f_brownfield": ("north_america", "brownfield", "onshore", "liquefaction_plant"),
    "f_floating": ("north_america", "greenfield", "floating", "liquefaction_plant"),
    "f_integrated": ("north_america", "greenfield", "onshore", "integrated_upstream"),
    "f_unknown": ("north_america", "greenfield", "onshore", "unknown"),
    "f_australia": ("australia", "greenfield", "onshore", "liquefaction_plant"),
    "f_other": ("other", "greenfield", "onshore", "liquefaction_plant"),
}


def _row(pid, region, dev, concept, scope, capacity, unit_usd_per_tpa):
    return ReferenceProject(
        project_id=pid, name=f"Synthetic {pid}", country="none", region=region,
        status="operating", fid_year=2020, capacity_mtpa=capacity, development_type=dev,
        concept=concept, scope=scope, fid_cost_usd_mm=unit_usd_per_tpa * capacity,
        latest_cost_usd_mm=None, escalation_to_2026=1.0, cost_growth_pct=None,
        cost_growth_basis="", schedule_slip_months=None)


def _projects():
    rows = [_row(pid, *spec, 10.0, 1500.0) for pid, spec in FACTOR_ROWS.items()]
    for pid, x in BASE_X.items():
        rows.append(_row(pid, "north_america", "greenfield", "onshore", "liquefaction_plant",
                         10.0 * math.exp(x), 1000.0 * math.exp(-0.25 * x + RESIDUALS[pid])))
    return rows


def _t_two_dof(p):
    return (2 * p - 1) / math.sqrt(2 * p * (1 - p))


def test_fit_recovers_the_known_residuals():
    model = fit_unit_cost_model(_projects())
    assert (model.n, model.p) == (10, 8)
    assert model.base_usd_per_tpa == pytest.approx(1000.0, rel=1e-12)
    assert model.scale_exponent() == pytest.approx(0.75, abs=1e-12)
    for pid, e in RESIDUALS.items():
        assert model.residuals[pid] == pytest.approx(e, abs=1e-12)
    for pid in FACTOR_ROWS:
        assert model.residuals[pid] == pytest.approx(0.0, abs=1e-12)
    assert model.residual_sd == pytest.approx(math.sqrt(0.02), rel=1e-12)


@pytest.mark.parametrize("confidence", [0.8, 0.9])
def test_prediction_interval_matches_the_hand_calculation(confidence):
    half = _t_two_dof(0.5 + confidence / 2) * math.sqrt(0.02 * (1 + 1 / 4))
    if confidence == 0.8:
        assert half == pytest.approx(0.298142, abs=1e-6)
    e = estimate(fit_unit_cost_model(_projects()),
                 ProjectSpec("base", 10.0), confidence=confidence)
    assert e.usd_per_tpa == pytest.approx(1000.0, rel=1e-12)
    assert e.low_usd_per_tpa == pytest.approx(1000.0 * math.exp(-half), rel=1e-9)
    assert e.high_usd_per_tpa == pytest.approx(1000.0 * math.exp(half), rel=1e-9)
    assert e.total_usd_bn == pytest.approx(10.0, rel=1e-12)
    assert e.high_usd_bn == pytest.approx(10.0 * math.exp(half), rel=1e-9)
