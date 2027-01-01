"""Synthetic horizontal Coulomb balance and constant-rate screens."""

import math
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


# Pint conversion on the changed rate paths (closing round, PR 9137).
# One US oil barrel is 42 US gallons of 3.785411784 L: 0.158987294928 m^3.
_BBL_M3 = 42 * 3.785411784e-3


def _rate_candidate(measured):
    from digitalmodel.units import Q_

    return CandidateResult(
        True, "persistent_shortfall", Q_(100, "bbl/day"), measured, .5, ("meter",), "fit",
    )


def test_uplift_converts_shared_registry_quantities():
    from digitalmodel.units import Q_

    # 50 bbl/day in m^3/day: gap 100 - 50 = 50 bbl/day; 50 x 0.2 = 10, 50 x 0.4 = 20.
    measured = Q_(50 * _BBL_M3, "m**3/day")
    band = uplift_from_shortfall(_rate_candidate(measured), Band(.2, .4))
    assert (band.low, band.high) == pytest.approx((10.0, 20.0), rel=1e-12)


def test_uplift_converts_foreign_registry_quantities():
    import pint

    ureg = pint.UnitRegistry()
    # 2,100 gal/day / 42 gal/bbl = 50 bbl/day; the foreign barrel is not used.
    candidate = CandidateResult(
        True, "persistent_shortfall", ureg.Quantity(100, "oil_barrel/day"),
        ureg.Quantity(2100, "gallon/day"), .5, ("meter",), "fit",
    )
    band = uplift_from_shortfall(candidate, Band(.2, .4))
    assert (band.low, band.high) == pytest.approx((10.0, 20.0), rel=1e-12)


@pytest.mark.parametrize("magnitude,unit", [
    (1, "m"), (math.nan, "bbl/day"), (math.inf, "bbl/day"), (-1, "bbl/day"),
    (1j, "bbl/day"), (np.True_, "bbl/day"), (np.timedelta64(5, "s"), "bbl/day"),
    ("50", "bbl/day"),
])
def test_uplift_refuses_bad_quantities(magnitude, unit):
    from pint import DimensionalityError

    from digitalmodel.units import Q_

    with pytest.raises((TypeError, ValueError, DimensionalityError)):
        uplift_from_shortfall(_rate_candidate(Q_(magnitude, unit)), Band(.2, .4))


@pytest.mark.parametrize("rate,unit,flag", [
    (55 * _BBL_M3, "m**3/day", False),  # 55 bbl/day: shortfall 0.45, at the limit
    (55 * 42, "gallon/day", False),
    (54.999 * _BBL_M3, "m**3/day", True),  # 54.999 bbl/day: shortfall 0.45001
])
def test_strict_shortfall_with_quantities(rate, unit, flag):
    from digitalmodel.units import Q_

    days = [date(2026, 1, day) for day in (1, 2)]
    fit = DeclineFit(100, 0, 0, days[0], "constant")
    points = [RatePoint(d, Q_(rate, unit), "meter") for d in days]
    result = candidate_screen(
        fit, points, shortfall_fraction=.45, consecutive_points=2,
        as_of=days[-1], max_age_days=1, max_gap_days=1,
    )
    assert (result.reason == "persistent_shortfall") is flag
