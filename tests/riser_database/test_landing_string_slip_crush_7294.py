"""Slip crush of the landing-string tube body in the rotary slips (#7294).

Comparators are written here with ``math`` only and do not import the code
under test. The slip length, taper angle and friction coefficient are assumed
example inputs, not sheet or code values.
"""

import math

import pytest

from digitalmodel.riser_database import landing_string_joints as lsj

IN = 0.0254
SRC = "assumed example inputs for the test"
INPUTS = {"payload_n": 1.0e6, "overpull_n": 0.0, "inside_fluid_density_kg_m3": 1025.0,
          "outside_fluid_density_kg_m3": 1025.0, "surface_pressure_pa": 0.0,
          "gravity_m_s2": 9.80665, "youngs_modulus_pa": 2.07e11, "allowable_ratio": 0.9,
          "source": SRC}
SLIPS = {"slip_length_m": 16 * IN, "taper_angle_deg": 9.5, "friction_coefficient": 0.08}


def hand_ratio(d, ls, alpha_deg, mu):
    """Reinhold and Spiri form: Sh/St = sqrt(1 + D K / (2 Ls) + (D K / (2 Ls))^2)."""
    t = math.tan(math.radians(alpha_deg))
    k = (1 - mu * t) / (mu + t)
    x = d * k / (2 * ls)
    return math.sqrt(1 + x + x * x)


def test_ratio_equals_the_closed_form():
    d = 6.625 * IN
    got = lsj.slip_crush_ratio(d, **SLIPS)
    assert got == pytest.approx(hand_ratio(d, 16 * IN, 9.5, 0.08), rel=1e-12)
    assert got > 1.0


def test_ratio_tends_to_one_for_very_long_slips_and_rises_as_friction_falls():
    d = 6.625 * IN
    assert lsj.slip_crush_ratio(d, 1.0e6, 9.5, 0.08) == pytest.approx(1.0, abs=1e-6)
    low = lsj.slip_crush_ratio(d, 16 * IN, 9.5, 0.06)
    high = lsj.slip_crush_ratio(d, 16 * IN, 9.5, 0.10)
    assert low > high


@pytest.mark.parametrize("bad", [
    {"slip_length_m": 0.0}, {"taper_angle_deg": 0.0}, {"taper_angle_deg": 90.0},
    {"friction_coefficient": -0.1}, {"friction_coefficient": float("nan")},
    {"slip_length_m": True},
])
def test_slip_inputs_are_checked(bad):
    with pytest.raises(ValueError):
        lsj.slip_crush_ratio(6.625 * IN, **(SLIPS | bad))


def test_screen_slip_utilisation_by_hand():
    rid = [r for r in lsj.load_joints() if r["spec_no"] == "DP-6.625-04"][0]["id"]
    inputs = INPUTS | {"overpull_n": 2.0e5}
    result = lsj.tension_screen([(rid, 300)], slips=SLIPS, **inputs)
    top = result["sections"][0]
    slips = result["slips"]
    ratio = hand_ratio(6.625 * IN, 16 * IN, 9.5, 0.08)
    load = top["tube_wall_tension_top_n"] - 2.0e5  # the string hangs in the slips, no overpull
    assert slips["slip_load_n"] == pytest.approx(load, rel=1e-12)
    assert slips["hoop_to_tension_ratio"] == pytest.approx(ratio, rel=1e-12)
    assert slips["utilisation"] == pytest.approx(
        load * ratio / (0.9 * top["tube_tensile_yield_n"]), rel=1e-12)
    assert slips["allowable_slip_load_n"] == pytest.approx(
        0.9 * top["tube_tensile_yield_n"] / ratio, rel=1e-12)
    assert "Reinhold" in slips["method"]


def test_screen_without_slips_reports_none_and_keeps_slip_crush_open():
    rid = lsj.load_joints()[0]["id"]
    result = lsj.tension_screen([(rid, 10)], **INPUTS)
    assert result["slips"] is None
    assert any("slip crush" in s for s in result["not_established"])


@pytest.mark.parametrize("mu", [1.0, 0.1])
@pytest.mark.parametrize("screen", [False, True])
def test_zero_radial_grip(mu, screen):
    alpha = 90 - math.degrees(math.atan(mu))
    slips = dict(SLIPS, friction_coefficient=mu, taper_angle_deg=alpha)
    rid = next(r["id"] for r in lsj.load_joints() if r["spec_no"] == "DP-6.625-04")
    with pytest.raises(ValueError, match="radial grip"):
        if screen:
            lsj.tension_screen([(rid, 300)], slips=slips, **INPUTS)
        else:
            lsj.slip_crush_ratio(6.625 * IN, **slips)
