"""Synthetic berth cases with closed-form reactions."""

import datetime
import math

import numpy as np
import pytest

from digitalmodel.subsea.mooring_analysis.berth_geometry import Body, Condition
from digitalmodel.subsea.mooring_analysis.berth_limits import (
    MEG4_EXAMPLE_LIMITS, Limit, Limits, check_lines, line_working_limit_kn,
)
from digitalmodel.subsea.mooring_analysis.berth_pretension import BerthLine, equal_pretension_shift
from digitalmodel.subsea.mooring_analysis.berth_static import ExternalLoad, LoadStrain, SolverLine, solve_berth
from digitalmodel.subsea.mooring_analysis.berth_stiffness import StiffLine, berth_stiffness

ORIGIN = (0, 0, 0)
SHIP = Limit(1000, "synthetic ship")
LINE = BerthLine("A", ORIGIN, (20, 0, 0), 1050)


def test_meg4_design_strength():
    # OCIMF STS Mooring Load Guide (2022), p. 5. 510 / (0.5 * 1000).
    fraction = MEG4_EXAMPLE_LIMITS["line_fraction_synthetic"]
    (row,) = check_lines([LINE], {"A": 510}, Limits(fraction, ship_design_mbl_kn=SHIP))
    assert row.line_utilisation == pytest.approx(1.02) and not row.passes
    with pytest.raises(ValueError, match="ship_design_mbl"):
        check_lines([LINE], {"A": 510}, Limits(fraction))



def test_meg4_weak_fitted_line():
    # The fitted line breaks at 450 kN, below the 1000 kN ship design MBL: 480 / (0.5 * 450) = 2.1333.
    fraction = MEG4_EXAMPLE_LIMITS["line_fraction_synthetic"]
    weak = BerthLine("A", ORIGIN, (20, 0, 0), 450)
    (row,) = check_lines([weak], {"A": 480}, Limits(fraction, ship_design_mbl_kn=SHIP))
    assert row.line_utilisation == pytest.approx(480 / 225) and not row.passes
    assert line_working_limit_kn(450, fraction, ship_design_mbl_kn=1000) == pytest.approx(225)
    # A line inside MEG4's 100 to 105 % keeps the ship design basis: 0.5 * 1000.
    assert line_working_limit_kn(1050, fraction, ship_design_mbl_kn=1000) == pytest.approx(500)
    assert line_working_limit_kn(np.int32(450), fraction, ship_design_mbl_kn=np.int32(1000)) == pytest.approx(225)


@pytest.mark.parametrize("bad", [math.nan, math.inf, True, np.bool_(True), None, 1 + 0j, "450", 0, -1,
                                 np.timedelta64(450, "s"), datetime.datetime(2026, 1, 1),
                                 datetime.timedelta(seconds=450), np.ma.masked])
def test_meg4_limit_domain(bad):
    fraction = MEG4_EXAMPLE_LIMITS["line_fraction_synthetic"]
    with pytest.raises((TypeError, ValueError)):
        line_working_limit_kn(bad, fraction, ship_design_mbl_kn=1000)
    with pytest.raises((TypeError, ValueError)):
        line_working_limit_kn(450, fraction, ship_design_mbl_kn=bad)

def test_trim_pivot():
    ship = Body("ship", 0, 0, 0, {"chock": (0, 10, 16)})
    chock = ship.place("chock", 0, Condition(10, 1.5))
    # atan((16 cos trim - 12) / hypot(8.2 - 16 sin trim, 3))
    line = BerthLine("A", tuple(chock), (-8.2, 13, 2), 1000)
    assert line.vertical_angle_deg == pytest.approx(25.594, abs=0.001)


def test_zero_pretension_tangent():
    # At either sign of surge just one line carries the increment.
    lines = [StiffLine(str(x), ORIGIN, (x, 0, 0), 100, 0) for x in (-20, 20)]
    with pytest.raises(ValueError, match="pretension"):
        berth_stiffness(lines)


def test_invalid_equilibrium_tolerance():
    line = SolverLine("A", ORIGIN, (20, 0, 0), LoadStrain.linear(2000), 0)
    with pytest.raises(ValueError, match="tolerance_kn"):
        solve_berth([line], [], ExternalLoad(fx_kn=100), ship_side_y_m=0, tolerance_kn=math.nan)


def test_fraction_domain():
    with pytest.raises(ValueError, match="fraction"):
        check_lines([LINE], {"A": 1100}, Limits(Limit(50, "synthetic")))


def test_brake_equality():
    line = BerthLine("A", ORIGIN, (20, 0, 0), 600)
    limits = Limits(brake_fraction_of_ship_mbl=Limit(0.6, "synthetic"), ship_design_mbl_kn=SHIP)
    (row,) = check_lines([line], {"A": 200}, limits)
    assert row.brake_to_line_ratio == 1 and not row.passes


def test_slack_start():
    lines = [SolverLine(name, ORIGIN, (0, 20, 0), LoadStrain.linear(2000), 0) for name in "AB"]
    result = solve_berth(lines, [], ExternalLoad(fy_kn=-20), ship_side_y_m=0)
    assert result.sway_m == pytest.approx(-0.1)  # -20 / (2 * 2000 / 20)


def test_initial_balance():
    lines = [BerthLine(str(x), ORIGIN, (x, 0, 0), 1000) for x in (-30, 30)]
    assert equal_pretension_shift(lines) == 0
