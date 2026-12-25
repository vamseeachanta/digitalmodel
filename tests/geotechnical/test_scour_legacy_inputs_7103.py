"""Legacy monopile scour and rock armour screens: hand values and F29 (#7103 revision N).

Monopile hand case (synthetic): D 5 m, h 30 m, d50 0.2 mm, theta_cr 0.047.
Ucrit = 31.08 sqrt(theta_cr) h**(1/6) d50**(1/3) (FHWA-RD-03-052, ch. 5, eq. 3, SI).
Rock armour hand case (synthetic): U 1.5 m/s, rho_r 2650, rho_w 1025 kg/m^3,
d50 0.3 m, g 9.81 m/s^2: Ns = U / sqrt(g d50 (rho_r/rho_w - 1)); thickness 2 d50.
"""

import math

import pytest

from digitalmodel.geotechnical import scour

PILE = dict(pile_diameter_m=5.0, water_depth_m=30.0, sediment_d50_mm=0.2,
            critical_shields_parameter=0.047)
ROCK = dict(rock_density_kg_m3=2650.0, water_density_kg_m3=1025.0, rock_d50_m=0.3)


def ucrit():
    return 31.08 * math.sqrt(0.047) * 30.0 ** (1.0 / 6.0) * 0.0002 ** (1.0 / 3.0)


def test_monopile_threshold_by_hand_and_depth_not_evaluated():
    above = scour.monopile_scour_depth(current_velocity_ms=1.0, **PILE)
    below = scour.monopile_scour_depth(current_velocity_ms=0.5, **PILE)
    assert above.critical_velocity_ms == pytest.approx(ucrit(), rel=1e-12)
    assert above.critical_velocity_ms == pytest.approx(0.694587, abs=5e-7)
    assert above.sediment_motion_status == "AT_OR_ABOVE_THRESHOLD"
    assert below.sediment_motion_status == "BELOW_THRESHOLD"
    for r in (above, below):
        assert r.scour_depth_m is None and r.scour_to_diameter_ratio is None
        assert r.status == "NOT_EVALUATED"


def test_monopile_no_flow_is_zero_depth():
    r = scour.monopile_scour_depth(5.0, 0.0, 30.0)
    assert r.status == "NO_FLOW" and r.scour_depth_m == 0.0
    assert r.critical_velocity_ms is None and r.sources == []


def test_missing_motion_inputs_reason_ends_its_sentence():
    # F29: "Missing motion inputs: ..., critical_shields_parameter No qualified ..."
    r = scour.monopile_scour_depth(5.0, 0.0, 30.0)
    assert r.reason == (
        "Missing motion inputs: sediment_d50_mm, critical_shields_parameter. "
        "No qualified monopile depth model."
    )
    p = scour.pipeline_scour_depth(0.5, 0.5, 0.0, 0.2)
    assert p.reason == (
        "Missing motion inputs: water_depth_m, critical_shields_parameter. "
        "No qualified pipeline depth model or wave/burial model."
    )


def test_rock_armour_stability_number_by_hand():
    ns = 1.5 / math.sqrt(9.81 * 0.3 * (2650.0 / 1025.0 - 1.0))
    passed = scour.rock_armour_thickness(1.5, **ROCK, gravity_ms2=9.81, stability_limit=1.0,
                                         layer_count=2)
    failed = scour.rock_armour_thickness(1.5, **ROCK, gravity_ms2=9.81, stability_limit=0.5,
                                         layer_count=2)
    assert passed.stability_number == pytest.approx(ns, rel=1e-12)
    assert passed.stability_number == pytest.approx(0.694435, abs=5e-7)
    assert passed.thickness_m == pytest.approx(0.6, rel=1e-12)
    assert passed.stability_status == "PASS" and failed.stability_status == "FAIL"
    assert passed.status == failed.status == "NOT_EVALUATED"


def test_rock_armour_without_optional_inputs_names_them():
    r = scour.rock_armour_thickness(1.5, **ROCK)
    assert r.stability_number is None and r.thickness_m is None
    assert r.reason.endswith("Missing inputs: gravity_ms2, stability_limit, layer_count")


@pytest.mark.parametrize("layer_count", [2.5, True, 10**400, 0])
def test_rock_armour_refuses_bad_layer_count(layer_count):
    with pytest.raises(ValueError):
        scour.rock_armour_thickness(1.5, **ROCK, layer_count=layer_count)


def test_monopile_pile_diameter_does_not_enter_threshold():
    # The report states the diameter is checked but not used by the eq. 3 threshold.
    small = scour.monopile_scour_depth(current_velocity_ms=1.0, **{**PILE, "pile_diameter_m": 1.0})
    large = scour.monopile_scour_depth(current_velocity_ms=1.0, **{**PILE, "pile_diameter_m": 10.0})
    assert small.critical_velocity_ms == large.critical_velocity_ms
    with pytest.raises(ValueError):
        scour.monopile_scour_depth(current_velocity_ms=1.0, **{**PILE, "pile_diameter_m": -5.0})
