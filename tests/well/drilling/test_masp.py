"""Golden cases for the static MASP screens (issue #7826).

The golden values come from the issue: the legacy workbook's own formulas
evaluated with synthetic inputs. No field data.
"""

import math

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

CASES = [
    dict(WD=4000, TD=25000, D_shoe=22000, MW=13.0, FG=15.0, rho_evac=3.0,
         D_p=5.0, D_h=8.5, D_hb=12.25, h_i=3000, P_app=0,
         P_bh0=16900.0, shoe=3432.0, partial=4290.0, full=13000.0,
         V_ann=963.826219, P_bh_ob=16250.0, V_i=364.439959,
         P_s=910.0, P_ml=1846.0),
    dict(WD=6000, TD=30000, D_shoe=27000, MW=15.0, FG=16.5, rho_evac=2.5,
         D_p=5.5, D_h=10.0, D_hb=12.0, h_i=8000, P_app=500,
         P_bh0=23400.0, shoe=3510.0, partial=6435.0, full=19500.0,
         V_ann=1626.046954, P_bh_ob=22620.0, V_i=883.932335,
         P_s=4712.0, P_ml=6740.0),
    dict(WD=2000, TD=18000, D_shoe=15000, MW=11.0, FG=13.0, rho_evac=4.0,
         D_p=4.5, D_h=6.0, D_hb=9.0, h_i=1000, P_app=0,
         P_bh0=10296.0, shoe=2340.0, partial=2162.16, full=6552.0,
         V_ann=244.781262, P_bh_ob=9828.0, V_i=59.009769,
         P_s=-52.0, P_ml=208.0),
]
ABS = 1e-6


@pytest.mark.parametrize("c", CASES, ids=["case1", "case2", "case3"])
def test_evacuation_and_shoe_rows(c):
    assert bottom_hole_pressure(c["MW"], c["TD"]) == pytest.approx(c["P_bh0"], abs=ABS)
    assert masp_shoe(c["D_shoe"], c["FG"], c["MW"], dFG=1.0) == pytest.approx(c["shoe"], abs=ABS)
    assert masp_partial_evacuation(c["TD"], c["MW"], rho_i=c["rho_evac"]) == pytest.approx(
        c["partial"], abs=ABS)
    assert masp_full_evacuation(c["TD"], c["MW"], rho_i=c["rho_evac"]) == pytest.approx(
        c["full"], abs=ABS)
    assert annular_volume_bbl(c["D_h"], c["D_p"], c["TD"] - c["WD"]) == pytest.approx(
        round(c["V_ann"], 6), abs=ABS)


@pytest.mark.parametrize("c", CASES, ids=["case1", "case2", "case3"])
def test_influx_rows(c):
    assert bottom_hole_pressure(c["MW"], c["TD"], dMW_ob=0.5) == pytest.approx(
        c["P_bh_ob"], abs=ABS)
    assert round(annular_volume_bbl(c["D_hb"], c["D_p"], c["h_i"]), 6) == pytest.approx(
        c["V_i"], abs=ABS)
    p_s = shut_in_surface_pressure(c["TD"], c["MW"], c["h_i"], dMW_ob=0.5, P_app=c["P_app"])
    assert p_s == pytest.approx(c["P_s"], abs=ABS)
    p_ml = mudline_differential(c["WD"], c["TD"], c["MW"], c["h_i"], dMW_ob=0.5,
                                P_app=c["P_app"])
    assert p_ml == pytest.approx(c["P_ml"], abs=ABS)


def test_screen_case3_flags_negative_shut_in_pressure():
    c = CASES[2]
    s = masp_screen(WD=c["WD"], TD=c["TD"], D_shoe=c["D_shoe"], MW=c["MW"], FG=c["FG"],
                    h_i=c["h_i"], D_h=c["D_hb"], D_p=c["D_p"], dMW_ob=0.5, dFG=1.0)
    assert s.shut_in_surface_psi == pytest.approx(-52.0, abs=ABS)
    assert s.mud_column_holds_well is True
    assert s.influx_volume_bbl == pytest.approx(59.009769, abs=1e-6)


def test_screen_reports_governing_case():
    c = CASES[0]
    s = masp_screen(WD=c["WD"], TD=c["TD"], D_shoe=c["D_shoe"], MW=c["MW"], FG=c["FG"],
                    h_i=c["h_i"], D_h=c["D_h"], D_p=c["D_p"], rho_i=3.0, dFG=1.0)
    cases = {
        "influx_shut_in": s.shut_in_surface_psi,
        "partial_evacuation": s.masp_partial_psi,
        "full_evacuation": s.masp_full_psi,
        "shoe_limited": s.masp_shoe_psi,
    }
    assert s.governing_case == max(cases, key=cases.get) == "full_evacuation"
    assert s.masp_psi == pytest.approx(13000.0, abs=ABS)
    assert s.mud_column_holds_well is False
    assert "screening" in s.basis.lower()


@pytest.mark.parametrize(
    "kwargs",
    [
        dict(h_i=26000),          # h_i > TD
        dict(WD=25000),           # WD >= TD
        dict(D_p=12.25),          # D_p >= D_h
        dict(f_hc=1.2),           # f_hc outside [0, 1]
        dict(MW=math.nan),        # non-finite
        dict(TD=math.inf),
    ],
)
def test_screen_rejects_invalid_inputs(kwargs):
    base = dict(WD=4000, TD=25000, D_shoe=22000, MW=13.0, FG=15.0, h_i=3000,
                D_h=12.25, D_p=5.0)
    base.update(kwargs)
    with pytest.raises(ValueError):
        masp_screen(**base)


def test_influx_cannot_enter_displaced_riser():
    assert mudline_differential(5000, 10000, 12, 5000) == pytest.approx(3250)
    for height in (5500, 10000):
        with pytest.raises(ValueError, match="h_i"):
            mudline_differential(5000, 10000, 12, height)
        with pytest.raises(ValueError, match="h_i"):
            masp_screen(WD=5000, TD=10000, D_shoe=7500, MW=12, FG=15,
                        h_i=height, D_h=8.5, D_p=5)


@pytest.mark.parametrize("height, pressure", [(99, -0.468), (100, 0), (101, 0.468)])
def test_holding_requires_negative_pressure(height, pressure):
    # 0.052 * (9 * h_i - 0.1 * 9000)
    out = masp_screen(WD=4500, TD=9000, D_shoe=6750, MW=12, FG=15,
                      h_i=height, D_h=8.5, D_p=5, dMW_ob=0.1)
    assert out.mud_column_holds_well is (pressure < 0)
    assert out.shut_in_surface_psi == pytest.approx(pressure, abs=1e-14)


@pytest.mark.parametrize("shoe", [4500, 11000])
def test_shoe_outside_well_rejected(shoe):
    with pytest.raises(ValueError, match="D_shoe"):
        masp_screen(WD=5000, TD=10000, D_shoe=shoe, MW=10, FG=17, h_i=500,
                    D_h=8.5, D_p=5, rho_i=5)
