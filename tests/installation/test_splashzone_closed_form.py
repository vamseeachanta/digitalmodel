"""Hand checks and refusals for the closed-form splash-zone limit (#7992)."""

import math

import pytest

from digitalmodel.installation.installation_pamphlet import calculations as calc

RHO = 1025.0


def structure(cs=3.0, cd=2.0, ca=1.0, area=10.0, volume=2.0, w_sub_kn=500.0):
    """Synthetic structure record, not a catalogue item."""
    return {
        "id": "SYN-1", "name": "synthetic box",
        "hydrodynamic_coefficients": {
            "slamming_coefficient_Cs": cs, "drag_coefficient_Cd": cd,
            "added_mass_coefficient_Ca": ca,
        },
        "projected_areas": {"bottom_m2": area},
        "mass_properties": {"displaced_volume_m3": volume, "submerged_weight_kn": w_sub_kn},
    }


def hand_hs(tp, cs=3.0, cd=2.0, ca=1.0, area=10.0, volume=2.0, w_sub_kn=500.0,
            v_low=0.5, daf=1.3):
    """Root of k_qs (pi Hs/Tp + v)^2 + k_in 2 pi^2 Hs/Tp^2 = W/daf."""
    k_qs = 0.5 * RHO * (cs + cd) * area
    k_in = RHO * (1 + ca) * volume
    target = w_sub_kn * 1000 / daf
    c1, c2 = math.pi / tp, 2 * math.pi**2 / tp**2
    if k_qs == 0:
        return target / (k_in * c2)
    a, b, c = k_qs * c1**2, 2 * k_qs * c1 * v_low + k_in * c2, k_qs * v_low**2 - target
    return (-b + math.sqrt(b * b - 4 * a * c)) / (2 * a)


def test_quadratic_root_matches_hand_value():
    env = calc.compute_splashzone_envelope(structure(), [8.0])
    hs = hand_hs(8.0)
    assert env["hs_by_tp"]["8.0"] == round(hs, 2)
    # Substitution: the forces at the limit equal W_sub / DAF.
    k_qs, k_in = 0.5 * RHO * 5.0 * 10.0, RHO * 2.0 * 2.0
    force = k_qs * (math.pi * hs / 8 + 0.5) ** 2 + k_in * 2 * math.pi**2 * hs / 64
    assert force == pytest.approx(500e3 / 1.3, rel=1e-12)


def test_linear_combined_limit_stays_below_snap_load():
    lift = {"catalog_record": structure(area=0.0, volume=10.0, w_sub_kn=1.2)}
    vessel = {"hs_by_tp": {"8.0": 0.41}}
    env, = calc.compute_splashzone_set([lift], [8.0], vessel)
    hs = env["combined_hs_by_tp"]["8.0"]
    assert hs == env["hs_by_tp"]["8.0"] == 0.14
    # Inertia alone, F = rho (1 + Ca) V (2 pi^2 / Tp^2) Hs.
    force_per_m = RHO * 2 * 10 * 2 * math.pi**2 / 8**2
    assert force_per_m * hs <= 1200 / 1.3 < force_per_m * (hs + 0.01)


def test_zero_bottom_area_uses_the_linear_root():
    """With no slam or drag term the equation is linear, not unsolvable."""
    env = calc.compute_splashzone_envelope(structure(area=0.0), [8.0])
    expected = (500e3 / 1.3) / (RHO * 2.0 * 2.0 * 2 * math.pi**2 / 64)
    assert env["hs_by_tp"]["8.0"] == round(expected, 2)
    assert env["gov_by_tp"]["8.0"] == "inertia"


@pytest.mark.parametrize("tp", [0.0, -8.0, float("nan"), float("inf")])
def test_non_physical_period_is_refused(tp):
    with pytest.raises(ValueError):
        calc.compute_splashzone_envelope(structure(), [tp])


@pytest.mark.parametrize("daf", [0.0, -1.3, float("nan")])
def test_non_physical_snap_daf_is_refused(daf):
    with pytest.raises(ValueError):
        calc.compute_splashzone_envelope(structure(), [8.0], snap_daf=daf)


@pytest.mark.parametrize("field,value", [
    ("cs", -1.0), ("cd", float("nan")), ("ca", -2.0), ("area", -1.0),
    ("volume", -1.0), ("w_sub_kn", float("inf")),
])
def test_non_physical_structure_is_refused(field, value):
    with pytest.raises(ValueError):
        calc.compute_splashzone_envelope(structure(**{field: value}), [8.0])


def test_boolean_period_is_refused():
    with pytest.raises(TypeError):
        calc.compute_splashzone_envelope(structure(), [True])


def test_structure_without_any_load_term_is_refused():
    with pytest.raises(ValueError):
        calc.compute_splashzone_envelope(structure(area=0.0, volume=0.0), [8.0])


def test_off_grid_period_279():
    assert hand_hs(3, w_sub_kn=40) == pytest.approx(0.490960, abs=1e-6)
    with pytest.raises(ValueError, match="tp_grid_s"):
        calc.compute_splashzone_envelope(structure(w_sub_kn=40), [3.04])


@pytest.mark.parametrize("block, field", [
    ("mass_properties", "submerged_weight_kn"),
    ("projected_areas", "bottom_m2"),
    ("hydrodynamic_coefficients", "added_mass_coefficient_Ca"),
])
def test_incomplete_lift_279(block, field):
    partial = structure()
    del partial[block][field]
    lifts = [{"item": "valid", "catalog_record": structure()},
             {"item": "partial", "catalog_record": partial}]
    good, missing = calc.compute_splashzone_set(lifts, [8], {"hs_by_tp": {"8.0": 2.5}})
    assert good["combined_hs_by_tp"]["8.0"] == 2.5
    assert missing["item"] == "partial" and missing["status"] == "NOT_EVALUATED"
    assert field in missing["reason"]
    assert missing["combined_hs_by_tp"] == {"8.0": None}
