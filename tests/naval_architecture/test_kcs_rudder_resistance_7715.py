"""KCS rudder resistance in the Holtrop-Mennen tank prediction (#7715).

Sources (public, retrieved 25 Dec 2026):

- Tokyo 2015 KCS page (https://t2015.nmri.go.jp/kcs_gc.html), main
  particulars table, Model 1 (cases 2.1, 2.5, 2.7): wetted surface area of
  the rudder S_R = 0.1152 m^2 and of the hull without rudder 9.4379 m^2.
- Holtrop and Mennen (1982), International Shipbuilding Progress 29, p. 167,
  table of tentative 1 + k2 values: rudder behind stern 1.3 to 1.5.

Comparators, written without importing the code under test:

- S_R equals the Case 2.1 normalising area with rudder (9.5531 m^2) minus
  the stated hull-only area (9.4379 m^2);
- RAPP = 1/2 rho V^2 S_R (1 + k2) CF (H82 p. 167), with CF from the
  ITTC-57 line at the model Reynolds number on Lwl, so the CT increase on S0
  is S_R (1 + k2) CF / S0.
"""

import math

import pytest

from digitalmodel.naval_architecture import kcs_tank_comparison as kt

S0 = 9.5531
S_R = 0.1152


def _cf(re):
    return 0.075 / (math.log10(re) - 2.0) ** 2


def test_rudder_area_is_the_workshop_area_difference():
    assert kt.KCS_MODEL_1_RUDDER_WETTED_AREA_M2 == S_R
    assert S0 - 9.4379 == pytest.approx(S_R, abs=1e-12)


def test_h82_rudder_behind_stern_range():
    assert kt.H82_RUDDER_BEHIND_STERN_1_PLUS_K2 == (1.3, 1.5)


@pytest.mark.parametrize("k2", [1.3, 1.5])
def test_rudder_adds_rapp_to_every_point(k2):
    bare = kt.kcs_tank_comparison(cstern_values=(0,))
    with_rudder = kt.kcs_tank_comparison(cstern_values=(0,), rudder_form_factor=k2)
    for p0, p1 in zip(bare["cases"][0]["points"], with_rudder["cases"][0]["points"]):
        q = 0.5 * 999.5 * p1["speed_m_s"] ** 2
        rapp = q * S_R * k2 * _cf(p1["reynolds_lwl"])
        assert p1["rapp_n"] == pytest.approx(rapp, rel=1e-12)
        assert p1["rt_n"] - p0["rt_n"] == pytest.approx(rapp, rel=1e-9)
        assert p1["ct_holtrop"] - p0["ct_holtrop"] == pytest.approx(
            S_R * k2 * _cf(p1["reynolds_lwl"]) / S0, rel=1e-9)
        assert p0["rapp_n"] == 0.0


def test_rudder_raises_the_difference_at_service_froude_number():
    # Without the rudder the Cstern 0 prediction is +5.968367 % at Fr 0.260.
    out = kt.kcs_tank_comparison(cstern_values=(0,), rudder_form_factor=1.3)
    p = out["cases"][0]["points"][4]
    assert p["froude_lpp"] == 0.260
    expected = 100.0 * (p["ct_holtrop"] - 3.711e-3) / 3.711e-3
    assert p["percent_difference"] == pytest.approx(expected, rel=1e-12)
    assert p["percent_difference"] > 5.968367
    assert out["rudder"] == {"wetted_area_m2": S_R, "form_factor_1_plus_k2": 1.3}


def test_gaps_name_the_assumed_rudder_class_when_included():
    text = " ".join(kt.kcs_tank_comparison(cstern_values=(0,),
                                           rudder_form_factor=1.5)["not_established"])
    assert "rudder area and 1+k2 are not in the repository" not in text
    assert "rudder behind stern" in text
    bare = " ".join(kt.kcs_tank_comparison(cstern_values=(0,))["not_established"])
    assert "RAPP is omitted" in bare


@pytest.mark.parametrize("bad", [0.0, -1.3, float("nan"), float("inf"), True])
def test_rejects_bad_rudder_form_factor(bad):
    with pytest.raises(ValueError, match="rudder_form_factor"):
        kt.kcs_tank_comparison(cstern_values=(0,), rudder_form_factor=bad)
