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
    annular_volume_bbl,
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


def test_shoe_allowance_is_separate_from_anticipated_load():
    # IADC well control definitions, p. 12. The shoe limit exceeds all loads.
    screen = masp_screen(**(WELL | dict(MW=10, rho_i=6, h_i=100)))
    assert screen.masp_shoe_psi == pytest.approx(4680)
    assert screen.masp_psi == pytest.approx(0.052 * 20000 * (9.5 - 6))
    assert screen.governing_case == "full_evacuation"


def test_rig_floor_air_gap_adds_no_seawater_head():
    # BSEE 008bb Fig. 4 datum. The well interval is 14,900 ft, water 5,000 ft.
    screen = masp_screen(**WELL, air_gap_ft=100)
    assert screen.mudline_differential_psi == pytest.approx(1268.8)
    assert screen.annulus_below_mudline_bbl == pytest.approx(annular_volume_bbl(8.5, 5, 14900))
    assert mudline_differential(5000, 20000, 14, 500, 2, 8.6, 0.5,
                                air_gap_ft=100) == pytest.approx(1268.8)


def test_influx_must_fit_below_mudline():
    args = dict(WD=5000, TD=5500, MW=10, h_i=600)
    with pytest.raises(ValueError, match="h_i"):
        mudline_differential(**args)
    with pytest.raises(ValueError, match="h_i"):
        masp_screen(**args, FG=11, D_shoe=5200, D_h=8.5, D_p=5)


@pytest.mark.parametrize("depth", [4000, 5000, 21000])
def test_shoe_below_mudline_through_td(depth):
    with pytest.raises(ValueError, match="D_shoe"):
        masp_screen(**(WELL | dict(D_shoe=depth)))


def test_applied_pressure_does_not_change_mud_balance():
    # Report H1 gives -208 psi before applied pressure.
    screen = masp_screen(**WELL, P_app=300)
    assert screen.shut_in_surface_psi == pytest.approx(92)
    assert screen.mud_column_holds_well is True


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
