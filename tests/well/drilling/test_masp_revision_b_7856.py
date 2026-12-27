"""Report revision B of the drilling module report: masp F1 and F2 (#7856).

F1: ``masp_shoe`` returned g D_shoe (FG + dFG - MW) signed with no flag when
the mud weight exceeds the fracture gradient (the shoe already broken down);
``MaspScreen.shoe_broken_down`` now says so, as ``mud_column_holds_well`` does
for a negative shut-in pressure. F2: ``bottom_hole_pressure`` checked MW and
dMW_ob separately, so an overbalance of MW or more gave a zero or negative pore
pressure; it now raises ValueError. Synthetic inputs only.
"""

import pytest

from digitalmodel.well.drilling.masp import (
    bottom_hole_pressure,
    masp_full_evacuation,
    masp_partial_evacuation,
    masp_screen,
    masp_shoe,
    mudline_differential,
    shut_in_surface_pressure,
)

WELL = dict(WD=5000.0, TD=20000.0, D_shoe=15000.0, MW=14.0, FG=16.0, h_i=500.0,
            D_h=8.5, D_p=5.0, rho_i=2.0, rho_sw=8.6, dMW_ob=0.5)


def test_shoe_value_stays_signed():
    # 0.052 * 15000 * (13 - 14) = -780 psi, by hand
    assert masp_shoe(15000.0, 13.0, 14.0) == pytest.approx(-780.0, abs=1e-9)


def test_screen_flags_shoe_broken_down_below_mud_weight():
    s = masp_screen(**{**WELL, "FG": 13.0})
    assert s.masp_shoe_psi == pytest.approx(-780.0, abs=1e-9)
    assert s.shoe_broken_down is True


@pytest.mark.parametrize("fg, offset, adjusted, broken", [
    (13.5, 1.0, 390.0, True),
    (14.5, -1.0, -390.0, False),
])
def test_shoe_breakdown_uses_unadjusted_fracture_gradient(fg, offset, adjusted, broken):
    # #7826: 0.052 * 15000 * 0.5 = 390 psi. The offset reverses the sign.
    s = masp_screen(**{**WELL, "FG": fg, "dFG": offset})
    assert s.masp_shoe_psi == pytest.approx(adjusted)
    assert s.shoe_broken_down is broken


def test_screen_does_not_flag_shoe_at_or_above_mud_weight():
    assert masp_screen(**WELL).shoe_broken_down is False
    at = masp_screen(**{**WELL, "FG": 14.0})
    assert at.masp_shoe_psi == 0.0
    assert at.shoe_broken_down is False


def test_pore_pressure_unchanged_below_mud_weight():
    # 0.052 * (14 - 0.5) * 20000 = 14040 psi, by hand
    assert bottom_hole_pressure(14.0, 20000.0, 0.5) == pytest.approx(14040.0, abs=1e-9)


@pytest.mark.parametrize("dmw_ob", [10.0, 12.0])
def test_pore_pressure_refuses_overbalance_of_mud_weight_or_more(dmw_ob):
    with pytest.raises(ValueError, match="dMW_ob"):
        bottom_hole_pressure(10.0, 10000.0, dMW_ob=dmw_ob)


@pytest.mark.parametrize("call", [
    lambda: shut_in_surface_pressure(10000.0, 10.0, 100.0, dMW_ob=10.0),
    lambda: mudline_differential(2000.0, 10000.0, 10.0, 100.0, dMW_ob=11.0),
    lambda: masp_partial_evacuation(10000.0, 10.0, dMW_ob=10.0),
    lambda: masp_full_evacuation(10000.0, 10.0, dMW_ob=12.0),
    lambda: masp_screen(**{**WELL, "dMW_ob": 14.0}),
])
def test_every_case_refuses_overbalance_of_mud_weight_or_more(call):
    with pytest.raises(ValueError, match="dMW_ob"):
        call()
