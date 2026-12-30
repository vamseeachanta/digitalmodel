"""Tests for subsea jumper connector mechanics (API 17R / ISO 13628-1).

Hand-verified worked example (10-inch tree-to-manifold rigid jumper
connector, X65, 5000 psi):

    D_o = 0.273 m, t = 0.020 m  ->  D_i = 0.233 m
    p   = 34.5e6 Pa (5000 psi), seal diameter = bore D_i
    F_endcap = p * pi/4 * D_i^2
             = 34.5e6 * (pi/4) * 0.233^2 = 1.471e6 N      [Eq. 1]
    U_body   = sigma_vm / (0.67 * 448e6) = 0.78634 at the bore -> PASS
"""

import math

import numpy as np
import pytest

from digitalmodel.subsea.connectors import (
    PipeSection,
    ConnectorMaterial,
    ConnectorType,
    end_cap_force,
    verify_connector,
    thermal_expansion_load,
    bending_from_radius,
    JumperType,
    get_jumper_spec,
)


@pytest.fixture
def section():
    return PipeSection(outer_diameter=0.273, wall_thickness=0.020)


@pytest.fixture
def material():
    return ConnectorMaterial(name="X65", smys=448e6)


# ---------------------------------------------------------------- section ---
def test_section_properties(section):
    assert section.inner_diameter == pytest.approx(0.233)
    assert section.area == pytest.approx(math.pi / 4 * (0.273**2 - 0.233**2))
    assert section.section_modulus == pytest.approx(
        2 * section.moment_of_inertia / 0.273
    )


def test_invalid_section():
    with pytest.raises(ValueError):
        PipeSection(outer_diameter=0.2, wall_thickness=0.2)  # t >= D_o/2


# ----------------------------------------------------------- end-cap (Eq1) --
def test_end_cap_force_matches_formula():
    p = 34.5e6
    d_i = 0.233
    expected = p * math.pi / 4 * d_i**2
    assert end_cap_force(p, d_i) == pytest.approx(expected)
    assert end_cap_force(p, d_i) == pytest.approx(1.471e6, rel=1e-3)


# --------------------------------------------------- within-capacity (PASS) -
def test_within_capacity_passes(section, material):
    r = verify_connector(
        section,
        material,
        internal_pressure=34.5e6,
        applied_axial=200e3,
        applied_moment=80e3,
        preload=8e6,
        seal_seating_force=1.5e6,
        usage_factor=0.67,
        seal_mean_diameter=0.233,
        connector_type=ConnectorType.CLAMPED,
    )
    assert r.passed is True
    # Bore: axial offset F/A + (M/Z)(233/273), hoop-radial half difference
    # p * 273²/(273²-233²). Outer surface gives 0.62572.
    assert r.utilisation_body == pytest.approx(0.786343688)
    assert r.utilisation < 1.0
    assert r.governing_load == "connector_body"
    assert r.f_residual > 0
    # hand-verified end-cap thrust
    assert r.f_endcap == pytest.approx(1.471e6, rel=1e-3)


# ----------------------------------------------------- over-capacity (FAIL) -
def test_over_capacity_fails_with_governing_load(section, material):
    r = verify_connector(
        section,
        material,
        internal_pressure=60e6,
        applied_axial=500e3,
        applied_moment=300e3,
        preload=2e6,
        seal_seating_force=1e6,
        usage_factor=0.67,
        seal_mean_diameter=0.233,
        connector_type=ConnectorType.CLAMPED,
    )
    assert r.passed is False
    assert r.utilisation > 1.0
    # preload exhausted -> seal de-energised, infinite utilisation governs
    assert math.isinf(r.utilisation_seal)
    assert r.f_residual < 0
    assert r.governing_load == "seal_preload"
    assert r.utilisation_body > 1.0  # body also over allowable here


# --------------------------------------------------------- boundary (U=1) ---
def test_boundary_utilisation_unity(section, material):
    """Tune usage_factor so the body utilisation sits exactly at 1.0."""
    base = verify_connector(
        section,
        material,
        internal_pressure=34.5e6,
        applied_axial=200e3,
        applied_moment=80e3,
        preload=8e6,
        seal_mean_diameter=0.233,
        connector_type=ConnectorType.CLAMPED,
    )
    # sigma_vm is fixed; pick eta so eta*SMYS == sigma_vm -> U_body == 1
    eta = base.sigma_vm / material.smys
    r = verify_connector(
        section,
        material,
        internal_pressure=34.5e6,
        applied_axial=200e3,
        applied_moment=80e3,
        preload=8e6,
        usage_factor=eta,
        seal_mean_diameter=0.233,
        connector_type=ConnectorType.CLAMPED,
    )
    assert r.utilisation_body == pytest.approx(1.0, abs=1e-9)
    assert r.passed is True  # <= 1.0 passes at the boundary


def test_welded_skips_seal_check(section, material):
    r = verify_connector(
        section,
        material,
        internal_pressure=34.5e6,
        applied_axial=200e3,
        applied_moment=80e3,
        connector_type=ConnectorType.WELDED,
    )
    assert r.utilisation_seal == 0.0
    assert math.isnan(r.f_residual)
    assert any("Welded" in n for n in r.notes)


# ------------------------------------------------------------ thermal -------
def test_thermal_expansion_load(section):
    t = thermal_expansion_load(
        section, length=10.0, delta_temperature=80.0,
        thermal_expansion_coeff=1.17e-5, youngs_modulus=207e9,
    )
    assert t.thermal_strain == pytest.approx(1.17e-5 * 80.0)
    assert t.free_growth == pytest.approx(1.17e-5 * 80.0 * 10.0)
    assert t.restrained_stress == pytest.approx(207e9 * 1.17e-5 * 80.0)
    # restraint_factor scales the reacted force linearly
    half = thermal_expansion_load(
        section, length=10.0, delta_temperature=80.0, restraint_factor=0.5
    )
    assert half.axial_force == pytest.approx(t.axial_force * 0.5)


def test_thermal_invalid_restraint(section):
    with pytest.raises(ValueError):
        thermal_expansion_load(section, length=1.0, delta_temperature=1.0,
                               restraint_factor=1.5)


# ------------------------------------------------------------ bending -------
def test_bending_from_radius_boundary(section):
    """At R = E (D_o/2)/allow the bending utilisation is exactly 1.0."""
    E = 207e9
    allow = 300e6
    R = E * (section.outer_diameter / 2.0) / allow
    b = bending_from_radius(section, radius=R, youngs_modulus=E,
                            allowable_stress=allow)
    assert b.curvature == pytest.approx(1.0 / R)
    assert b.bending_stress == pytest.approx(allow, rel=1e-9)
    assert b.utilisation == pytest.approx(1.0, abs=1e-9)
    assert b.passed is True


def test_bending_invalid_radius(section):
    with pytest.raises(ValueError):
        bending_from_radius(section, radius=0.0)


# ------------------------------------------------------------ catalog -------
def test_jumper_catalog():
    spec = get_jumper_spec(JumperType.FLEXIBLE)
    assert spec.dynamic is True
    assert "fatigue" in spec.governing_checks
    assert get_jumper_spec(JumperType.RIGID).dynamic is False


def _check_steel(pressure=0, wall=0.008, **inputs):
    return verify_connector(PipeSection(0.2, wall), ConnectorMaterial("steel", 355e6),
                            pressure, **inputs)


@pytest.mark.parametrize("moment", [-40000, 40000])
def test_both_bending_fibres(moment):
    result = _check_steel(applied_axial=600000, applied_moment=moment, preload=2e6)
    # Annulus, maximum axial fibre stress F/A + |M|/Z.
    assert result.sigma_vm / 1e6 == pytest.approx(303.92, abs=0.01)
    assert not result.passed


def test_lame_bore_pressure():
    result = _check_steel(60e6, 0.020, connector_type=ConnectorType.WELDED)
    # Closed ends, zero external pressure. Lamé bore VM = sqrt(3) p b²/(b²-a²).
    assert result.sigma_vm == pytest.approx(math.sqrt(3) * 60e6 * 100**2 / (100**2 - 80**2))
    assert not result.passed


def test_seal_size_required_for_pressure_acceptance():
    loads = dict(pressure=10e6, preload=320000, seal_seating_force=30000)
    assert not _check_steel(**loads).passed
    result = _check_steel(**loads, seal_mean_diameter=0.198)
    assert result.f_residual == pytest.approx(320000 - 10e6 * math.pi * 0.198**2 / 4)
    assert not result.passed


@pytest.mark.parametrize("factor", [-0.67, 0, 67, math.inf])
def test_allowable_fraction(factor):
    with pytest.raises(ValueError, match="usage_factor"):
        _check_steel(applied_axial=1.3e6, preload=2e6, usage_factor=factor)


def test_invalid_smys():
    with pytest.raises(ValueError, match="smys"):
        verify_connector(PipeSection(0.2, 0.008), ConnectorMaterial("steel", math.inf), 0)


@pytest.mark.parametrize("preload,seating", [(math.nan, 0), (300000, -50000)])
def test_invalid_contact_inputs(preload, seating):
    with pytest.raises(ValueError):
        _check_steel(10e6, preload=preload, seal_seating_force=seating, seal_mean_diameter=0.184)


def test_minimum_bend_radius_independent_of_stress():
    result = bending_from_radius(PipeSection(0.2, 0.008), 4, 1e9, 40e6, minimum_bend_radius=5)
    assert result.bending_stress == pytest.approx(25e6)
    assert result.utilisation == 1.25  # 5/4 governs over 25/40
    assert not result.passed


def test_boolean_bending_modulus(section):
    with pytest.raises(ValueError, match="youngs_modulus"):
        bending_from_radius(section, 80, True, 237.85e6)


@pytest.mark.parametrize("od,wall", [(True, 0.008), (3, True)])
def test_boolean_dimensions(od, wall):
    with pytest.raises(ValueError):
        PipeSection(od, wall)


def test_welded_bore_sets_end_cap_thrust():
    loads = dict(pressure=45e6, wall=0.02, applied_axial=-1250000,
                 connector_type=ConnectorType.WELDED)
    result = _check_steel(**loads)
    # Closed-end Lamé at the 160 mm bore: end-cap stress equals C = 80 MPa, so
    # sigma_a - C = -1.25e6/(0.0036 pi) and hoop - radial term sqrt(3)*125 MPa.
    expected = math.hypot(1.25e6 / (0.0036 * math.pi), math.sqrt(3) * 125e6)
    assert result.sigma_vm == pytest.approx(expected)
    assert result.sigma_vm / 1e6 == pytest.approx(243.086, abs=1e-3)
    assert not result.passed
    # A 198 mm "seal" would add 480.805 kN of thrust and report 226.937 MPa PASS.
    with pytest.raises(ValueError, match="welded"):
        _check_steel(**loads, seal_mean_diameter=0.198)


@pytest.mark.parametrize("key,value", [
    ("applied_axial", math.nan), ("applied_axial", True), ("applied_moment", math.inf),
    ("applied_moment", None), ("pressure", np.bool_(True)), ("pressure", 1e6 + 0j),
    ("pressure", np.timedelta64(5)), ("preload", np.datetime64("2026")),
    ("preload", "2e6"), ("seal_seating_force", np.ma.masked),
    ("seal_mean_diameter", math.nan), ("seal_mean_diameter", True),
    ("seal_mean_diameter", 0.0), ("connector_type", "welded"),
])
def test_connector_input_domain(key, value):
    inputs = dict(pressure=10e6, preload=2e6, seal_mean_diameter=0.184)
    inputs[key] = value
    with pytest.raises((TypeError, ValueError)):
        _check_steel(**inputs)


def test_numpy_integer_inputs_match_python():
    inputs = dict(applied_axial=600000, applied_moment=40000, preload=2000000)
    numpy_inputs = {k: np.int32(v) if v < 2**31 else np.int64(v) for k, v in inputs.items()}
    assert _check_steel(np.int32(10), **numpy_inputs).sigma_vm == (
        _check_steel(10, **inputs).sigma_vm)
