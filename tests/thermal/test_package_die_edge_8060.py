"""Synthetic two-layer strips. See thermal/README.md, die-edge screen v1 §§1–2."""

import math

import numpy as np
import pytest

from digitalmodel.thermal.package_thermal import (
    package_die_edge_screen,
    package_warpage_screen,
    stack_curvature,
)

CASE = dict(
    die_dims_mm=(6, 8),
    substrate_dims_mm=(12, 16),
    layer_cte_ppm_per_k=(3, 17),
    layer_moduli_gpa=(100, 100),
    layer_thicknesses_mm=(0.5, 0.5),
    reflow_delta_t_c=-200,
    interface_shear_stiffness_mpa_per_mm=250,
    edge_shear_limit_mpa=3,
    warpage_limit_um=100,
)


def screen(**changes):
    return package_die_edge_screen(**(CASE | changes))


def test_one_transfer_length_by_hand():
    # C = 0.000160 mm/N, beta = sqrt(250 C) = 0.2/mm, beta*a = 1.
    # N_inf = 0.0028/C = 17.5 N/mm. Strip shear = 3.5 tanh(1) MPa.
    # Timoshenko (1925), equal layers: |k_inf| = 1.5 * 0.0028 / 0.001 = 4.2/m.
    r = screen()
    assert r["transfer_length_mm"] == pytest.approx(5)
    assert r["cte_mismatch_strain"] == pytest.approx(0.0028)
    assert r["centre_curvature_1_m"] == pytest.approx(-1.47817205)
    assert r["edge_shear_mpa"] == pytest.approx(2.66557955)
    assert r["edge_shear_margin_mpa"] == pytest.approx(0.33442045)
    assert r["die_warpage_um"] == pytest.approx(15.545699)
    assert r["substrate_warpage_um"] == pytest.approx(40.578312)
    assert r["perfect_bond_substrate_warpage_um"] == pytest.approx(157.528950)
    assert r["governing_warpage_um"] == r["perfect_bond_substrate_warpage_um"]
    assert r["warpage_margin_um"] == pytest.approx(-57.528950)
    assert r["status"] == "exceeds limit"  # compliant bow alone would clear 100 um
    assert r["edge_shear_status"] == "not established"
    assert r["review"] == {}
    assert "assumed" in r["references"][0]
    assert "JESD22-B112" in r["not_established"][0]


def test_only_shear_governs_and_cooling_reverses_curvature():
    r = screen(reflow_delta_t_c=200, warpage_limit_um=200, edge_shear_limit_mpa=2)
    assert r["edge_shear_margin_mpa"] == pytest.approx(-0.66557955)
    assert r["warpage_margin_um"] > 0
    assert r["centre_curvature_1_m"] == pytest.approx(1.47817205)
    assert r["status"] == "exceeds limit"
    assert r["edge_shear_status"] == "exceeds limit"


def test_positive_strip_margin_cannot_clear_die_shear():
    # README §2. The strip gives 3.5 tanh(1) MPa. The independent plate
    # calculation in review #8640 reported 3.07 MPa at the corner for nu=0.3.
    r = screen(warpage_limit_um=200)
    assert r["edge_shear_margin_mpa"] == pytest.approx(3 - 3.5 * math.tanh(1))
    assert r["warpage_margin_um"] == pytest.approx(42.471050)
    assert r["edge_shear_status"] == r["status"] == "not established"
    assert "strip" in r["basis"]
    assert any("biaxial" in gap and "corner" in gap for gap in r["not_established"])


def test_stiff_bond_cannot_clear_die_shear():
    # Keep the README layers. Section 1 gives beta = sqrt(K C) and a = sqrt(61) mm.
    r = screen(die_dims_mm=(10, 12), interface_shear_stiffness_mpa_per_mm=3000,
               edge_shear_limit_mpa=13, warpage_limit_um=300)
    beta = math.sqrt(3000 * 0.000160)
    assert r["edge_shear_mpa"] == pytest.approx(17.5 * beta * math.tanh(beta * math.sqrt(61)))
    assert r["edge_shear_margin_mpa"] > 0 and r["warpage_margin_um"] > 0
    assert r["edge_shear_status"] == r["status"] == "not established"


def test_stiffer_bond_at_fixed_limits_by_hand():
    # Four times K doubles beta. 7 tanh(2) = 6.748193 MPa at the edge.
    r = screen(interface_shear_stiffness_mpa_per_mm=1000, warpage_limit_um=200)
    assert r["transfer_length_mm"] == pytest.approx(2.5)
    assert r["edge_shear_mpa"] == pytest.approx(6.748193)
    assert r["edge_shear_margin_mpa"] == pytest.approx(-3.748193)
    assert r["status"] == "exceeds limit"


def test_no_rounding_across_either_limit():
    r = screen()
    shear = r["edge_shear_mpa"]
    bow = r["governing_warpage_um"]
    assert screen(edge_shear_limit_mpa=shear, warpage_limit_um=bow)["status"] == "not established"
    for tau, w in [(math.nextafter(shear, 0), bow), (shear, math.nextafter(bow, 0))]:
        assert screen(edge_shear_limit_mpa=tau, warpage_limit_um=w)["status"] == "exceeds limit"


def test_stiff_limit_matches_published_footprint_and_bimetal_curvature():
    # Public worked example #8401, commit 93cb6acdc. z > 700 also exercises
    # the long-bond limit without evaluating an overflowing cosh(z).
    r = screen(die_dims_mm=(10, 10), substrate_dims_mm=(40, 30),
               interface_shear_stiffness_mpa_per_mm=1e9)
    assert r["centre_curvature_1_m"] == pytest.approx(-4.2, rel=1e-12)
    assert r["perfect_bond_substrate_warpage_um"] == pytest.approx(637.72, abs=0.01)
    assert r["status"] == "exceeds limit"


def test_unequal_layers_against_independent_strip_integration():
    # Use the full bonded-section force/moment solve to find the die force
    # from its centroid strain. Solve for slip by finite differences on the
    # half strip with zero centre slip and free mismatch slope at the edge.
    cte, moduli, thickness, dt = (15, 3), (30, 120), (0.8, 0.3), -150
    layers = cte, moduli, thickness, dt
    r = package_die_edge_screen((6, 8), (12, 16), *layers,
                                interface_shear_stiffness_mpa_per_mm=250,
                                edge_shear_limit_mpa=1, warpage_limit_um=100)
    full = stack_curvature(*layers)
    k = full["curvature_1_m"] / 1000
    die_strain = full["bottom_strain"] + k * 0.95
    force = abs(die_strain - 3e-6 * dt) * 120000 * 0.3
    mismatch = 12e-6 * abs(dt)
    # Integrate slip'' = 250 * mismatch / force * slip by shooting.
    n = 5000
    dx = 5 / n
    slip = np.zeros(n + 2)
    slip[1] = dx
    for i in range(1, n + 1):
        slip[i + 1] = (2 + dx**2 * 250 * mismatch / force) * slip[i] - slip[i - 1]
    slip *= mismatch / ((slip[-1] - slip[-3]) / (2 * dx))
    assert r["edge_shear_mpa"] == pytest.approx(250 * slip[n], rel=1e-6)
    slope = k * (np.arange(n + 1) * dx - slip[:-1] / mismatch)
    rise = dx * (sum(slope[1:-1]) + slope[-1] / 2)
    assert r["substrate_warpage_um"] == pytest.approx(abs(rise + 5 * slope[-1]) * 1000, rel=1e-6)
    bonded = package_warpage_screen((6, 8), (12, 16), *layers, die_layers=1)
    assert r["perfect_bond_substrate_warpage_um"] == pytest.approx(
        bonded["warpage"]["substrate"]["warpage_um"], rel=1e-12)


def test_soft_bond_retains_small_nonzero_response():
    # z = 1e-8. As z -> 0, shear -> K*a*|mismatch| and rise factor -> 5 z²/24.
    r = screen(interface_shear_stiffness_mpa_per_mm=2.5e-14)
    assert r["edge_shear_mpa"] == pytest.approx(3.5e-16, rel=1e-12, abs=0)
    assert r["die_warpage_um"] == pytest.approx(105 * 5e-16 / 24, rel=1e-12, abs=0)


@pytest.mark.parametrize("change", [dict(layer_cte_ppm_per_k=(3, 3)), dict(reflow_delta_t_c=0)])
def test_zero_mismatch(change):
    r = screen(**change)
    assert r["edge_shear_mpa"] == r["governing_warpage_um"] == r["centre_curvature_1_m"] == 0


@pytest.mark.parametrize("field", CASE)
@pytest.mark.parametrize("bad", [None, True, np.bool_(False), "1", math.nan, math.inf, -math.inf])
def test_invalid_scalar_in_each_field(field, bad):
    value = CASE[field]
    with pytest.raises((TypeError, ValueError), match=field):
        screen(**{field: (value[0], bad) if isinstance(value, tuple) else bad})


@pytest.mark.parametrize("change", [
    dict(layer_moduli_gpa=(100, 0)), dict(layer_thicknesses_mm=(-1, 1)),
    dict(layer_cte_ppm_per_k=(1, 2, 3)), dict(layer_moduli_gpa=None),
    dict(die_dims_mm=(13, 14)), dict(substrate_dims_mm=(0, 10)),
    dict(interface_shear_stiffness_mpa_per_mm=0), dict(edge_shear_limit_mpa=-1),
    dict(warpage_limit_um=0), dict(reflow_delta_t_c=10000),
    dict(die_dims_mm=(60, 80), substrate_dims_mm=(60, 80)),
    dict(layer_thicknesses_mm=(1e200, 1e200)), dict(interface_shear_stiffness_mpa_per_mm=1e308),
    dict(die_dims_mm=(1e-200, 1e-200)), dict(reflow_delta_t_c=5e-324),
])
def test_out_of_domain_cannot_report_within_limits(change):
    with pytest.raises(ValueError):
        screen(**change)


ON_BOUND = dict(layer_cte_ppm_per_k=(3, 21), layer_thicknesses_mm=(0.135, 0.135))


@pytest.mark.parametrize("modulus", [100, 110, np.int64(110)])
def test_rotation_exactly_at_inclusive_bound_is_accepted(modulus):
    # Equal layers: |k_inf| = 1.5 * 18e-6 * 200 / 0.000270 m = 20/m, times a = 0.005 m is 0.1.
    # At 110 GPa the float solve gives 0.10000000000000002 (#8640 after-merge read).
    # Perfect-bond bow, slope 0.1 at the die edge, flat beyond, 10 mm and 20 mm diagonals:
    # 5 mm * 0.1 / (1 + sqrt(0.99)) + 5 mm * 0.1 / sqrt(0.99) = 753.147052 um.
    r = screen(**ON_BOUND, layer_moduli_gpa=(modulus, modulus))
    assert abs(r["centre_curvature_1_m"]) <= 20
    assert r["perfect_bond_substrate_warpage_um"] == pytest.approx(753.147052)
    assert r["governing_warpage_um"] == pytest.approx(753.147052)
    assert r["status"] == "exceeds limit"


@pytest.mark.parametrize("scale", [1 + 1e-9, 1.0000005])
def test_rotation_above_bound_is_still_rejected(scale):
    # Curvature does not depend on the die size, so rotation scales with the die diagonal.
    with pytest.raises(ValueError, match="small-slope bound of 0.1"):
        screen(**ON_BOUND, layer_moduli_gpa=(110, 110), die_dims_mm=(6 * scale, 8 * scale))


def test_rotation_just_below_bound_is_accepted():
    r = screen(**ON_BOUND, layer_moduli_gpa=(110, 110), die_dims_mm=(6 * 0.9999995, 8 * 0.9999995))
    assert r["status"] == "exceeds limit"


@pytest.mark.parametrize("field", CASE)
@pytest.mark.parametrize("bad", [
    np.timedelta64(1, "D"), np.datetime64("2020-01-01"), 1 + 0j, np.complex128(1),
    np.ma.masked, np.ma.array(1.0, mask=True), "1e", None,
])
def test_unusual_types_refused_in_each_field_and_position(field, bad):
    value = CASE[field]
    cases = [(bad, value[1]), (value[0], bad)] if isinstance(value, tuple) else [bad]
    for case in cases:
        with pytest.raises((TypeError, ValueError)):
            screen(**{field: case})


@pytest.mark.parametrize("field", [f for f in CASE if isinstance(CASE[f], tuple)])
def test_fully_missing_pair_refused(field):
    with pytest.raises((TypeError, ValueError)):
        screen(**{field: (None, None)})
    with pytest.raises((TypeError, ValueError)):
        screen(**{field: (math.nan, math.nan)})
