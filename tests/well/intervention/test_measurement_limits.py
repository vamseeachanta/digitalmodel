"""Synthetic horizontal Coulomb balance and constant-rate screens."""

from datetime import date

import numpy as np
import pytest

from digitalmodel.well.intervention.conveyance import wireline_conveyance
from digitalmodel.well.intervention.screening import (
    Band, CandidateResult, DeclineFit, RatePoint, candidate_screen, uplift_from_shortfall,
)


@pytest.mark.parametrize("bad", [np.bool_(False), "0"])
def test_missing_weight(bad):
    args = dict(casing_id=.1, tool_od=.09, drift_id=.095, min_radial_clearance=.002,
                rate=.005, density=1000, buoyed_cable_weight=1, lateral_length=100,
                inclination_deg=90, mu=.3, eccentricity=0, k=2)
    with pytest.raises((TypeError, ValueError), match="BHA"):
        wireline_conveyance(**args, buoyed_bha_weight=bad)
    result = wireline_conveyance(**args, buoyed_bha_weight=1000)
    assert result.resistance_n == pytest.approx(330)
    assert result.status == "stalled"


@pytest.mark.parametrize("bad", [np.bool_(True), "1"])
def test_missing_rate_or_cost(bad):
    with pytest.raises((TypeError, ValueError)):
        RatePoint(date(2026, 1, 1), bad, "meter")
    with pytest.raises((TypeError, ValueError)):
        Band(bad, bad)


@pytest.mark.parametrize("rate,flag", [(55, False), (54.999, True)])
def test_strict_shortfall(rate, flag):
    days = [date(2026, 1, day) for day in (1, 2)]
    fit = DeclineFit(100, 0, 0, days[0], "constant")
    result = candidate_screen(
        fit, [RatePoint(d, rate, "meter") for d in days], shortfall_fraction=.45,
        consecutive_points=2, as_of=days[-1], max_age_days=1, max_gap_days=1,
    )
    assert (result.reason == "persistent_shortfall") is flag


@pytest.mark.parametrize("bad", [-50, True, np.bool_(False)])
def test_invalid_uplift_rate(bad):
    candidate = CandidateResult(True, "persistent_shortfall", 100, bad, .5, ("meter",), "fit")
    with pytest.raises((TypeError, ValueError)):
        uplift_from_shortfall(candidate, Band(1, 1))
