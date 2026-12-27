"""Fix F5 of the wind_propulsion module report (#7994): performance refuses non-finite inputs.

On the reviewed revision the sign checks of ``performance`` let NaN through:
``WindBin`` held a NaN wind speed or angle, ``HullResistance`` a NaN speed or
resistance, ``available_effective_power`` returned a NaN value for a NaN
reference speed or eta_D (and a ZeroDivisionError for eta_D = 0), and
``route_saving`` returned a NaN fuel mass for NaN hours or SFOC.
"""
import math

import pytest

from digitalmodel.wind_propulsion.aero import AngleCoefficients, Rig
from digitalmodel.wind_propulsion.performance import (
    ForceCell, HullResistance, WindBin, available_effective_power, route_saving,
)
from digitalmodel.wind_propulsion.sources import Source

NAN, INF = math.nan, math.inf
SRC = Source("synthetic curve", "test table", "to verify")
POLAR = AngleCoefficients((0.0, 180.0), (1.5, 1.5), (0.3, 0.3), SRC)
RIG = Rig("wing_sail", 500.0, POLAR, 30.0, 25.0, count=2)
HULL = HullResistance((2.0, 4.0, 6.0, 8.0), (40.0, 160.0, 360.0, 640.0), SRC)
CELLS = [ForceCell(10.5, 90.0, 0.6, 10.0, 0.0)]


@pytest.mark.parametrize("tws, twa, p", [(NAN, 90.0, 0.5), (INF, 90.0, 0.5), (10.0, NAN, 0.5),
                                         (10.0, INF, 0.5), (10.0, 90.0, NAN)])
def test_wind_bin_refuses_non_finite(tws, twa, p):
    with pytest.raises(ValueError):
        WindBin(tws, twa, p)


@pytest.mark.parametrize("speeds, res", [((2.0, NAN), (1.0, 2.0)), ((2.0, INF), (1.0, 2.0)),
                                         ((2.0, 4.0), (NAN, 2.0)), ((2.0, 4.0), (1.0, INF)),
                                         ((-1.0, 4.0), (1.0, 2.0)), ((2.0, 4.0), (-1.0, 2.0))])
def test_hull_resistance_refuses_non_finite_or_negative(speeds, res):
    with pytest.raises(ValueError):
        HullResistance(speeds, res, SRC)


@pytest.mark.parametrize("v_ref, eta", [(NAN, 0.7), (INF, 0.7), (0.0, 0.7), (12.0, NAN),
                                        (12.0, 0.0), (12.0, 1.5)])
def test_available_effective_power_refuses_bad_reference(v_ref, eta):
    with pytest.raises(ValueError):
        available_effective_power(CELLS, v_ref, eta)


@pytest.mark.parametrize("hours, sfoc", [(NAN, 180.0), (INF, 180.0), (-1.0, 180.0),
                                         (100.0, NAN), (100.0, -1.0)])
def test_route_saving_refuses_bad_hours_or_sfoc(hours, sfoc):
    with pytest.raises(ValueError):
        route_saving(RIG, [WindBin(10.0, 90.0, 0.5)], 6.0, HULL, 0.7, hours=hours,
                     sfoc_g_per_kwh=sfoc)


def test_valid_inputs_still_accepted():
    assert WindBin(0.0, 0.0, 0.0).probability == 0.0
    assert HULL.at(6.0) == 360.0
    out = available_effective_power(CELLS, 12.0, 0.7)
    assert out.feff_peff_kw == pytest.approx(0.5144 * 12.0 / 0.7 * 10.0, rel=1e-12)
