"""Code-review fixes in alt_fuel_ship_sizing found by the module report (#7115).

F1: ``alt_fuel_ship_sizing.tonnage`` took NaN, infinite, fractional and bool
passenger counts: NaN gave NT NaN and infinity gave NT infinity. ITC 1969
Annex I Reg 4 counts passengers (N1, N2), so a count is a nonnegative integer,
as the ``naval_architecture.tonnage`` facade already requires.
F2: ``apparent_wind`` and ``sail_forces_apparent`` took NaN or infinite speeds,
angles and centre-of-effort heights and returned NaN or infinite forces.
"""

import math

import pytest

from digitalmodel.alt_fuel_ship_sizing import (
    SailCoefficients,
    apparent_wind,
    sail_forces_apparent,
    tonnage,
)

COEFF = SailCoefficients.from_lists(
    "synthetic rig", [0.0, 90.0, 180.0], [0.0, 1.5, 0.0], [0.1, 0.3, 1.0], "synthetic test polar")


@pytest.mark.parametrize("position", [4, 5])
@pytest.mark.parametrize("value", [math.nan, math.inf, 1.5, True, -1])
def test_tonnage_refuses_bad_passenger_counts(position, value):
    inputs = [50000.0, 30000.0, 10.0, 15.0, 0, 0]
    inputs[position] = value
    with pytest.raises(ValueError, match="passengers_"):
        tonnage(*inputs)


def test_tonnage_passenger_term_by_hand():
    # V 50 000 m3: K1 = 0.2 + 0.02 x log10(50 000), GT = K1 V;
    # K3 = 1.25 (GT + 10 000) / 10 000; N1 100, N2 200: K3 (100 + 200 / 10).
    gt = (0.2 + 0.02 * math.log10(50000.0)) * 50000.0
    result = tonnage(50000.0, 30000.0, 10.0, 15.0, 100, 200)
    assert result.passenger_term == pytest.approx(1.25 * (gt + 10000.0) / 10000.0 * 120.0, rel=1e-12)


@pytest.mark.parametrize(
    "args", [(math.nan, 10.0, 90.0), (6.0, math.inf, 90.0), (6.0, 10.0, math.nan), (math.inf, 10.0, 90.0)])
def test_apparent_wind_refuses_non_finite(args):
    with pytest.raises(ValueError):
        apparent_wind(*args)


def test_apparent_wind_by_hand():
    # V 6 m/s, TWS 10 m/s at 90 deg: u = 6, v = 10, AWS = sqrt(136), AWA = atan2(10, 6).
    aw = apparent_wind(6.0, 10.0, 90.0)
    assert aw.aws_mps == pytest.approx(math.sqrt(136.0), rel=1e-12)
    assert aw.awa_deg == pytest.approx(math.degrees(math.atan2(10.0, 6.0)), rel=1e-12)


@pytest.mark.parametrize(
    "kwargs", [{"aws_mps": math.nan}, {"aws_mps": math.inf}, {"awa_deg": math.nan},
               {"centre_of_effort_height_m": math.nan}, {"centre_of_effort_height_m": math.inf}])
def test_sail_forces_refuse_non_finite(kwargs):
    args = {"coefficients": COEFF, "sail_area_m2": 100.0, "aws_mps": 10.0, "awa_deg": 60.0,
            "air_density_kg_m3": 1.225, "centre_of_effort_height_m": 20.0, **kwargs}
    with pytest.raises(ValueError):
        sail_forces_apparent(**args)
