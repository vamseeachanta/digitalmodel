"""riser_properties worked by hand for the module report, revision D (#7102).

Synthetic joint: 10 joints of 25.000 m, OD 0.500 m, wall 0.025 m (ID 0.450 m,
the revision C tube), E 207e9 Pa, nu 0.3, 5,000 kg dry and 4,000 kg apparent
submerged mass per joint. Exact unit factors: NIST SP 811 (2008) Appendix B.8
(1 ft = 0.3048 m, 1 in = 0.0254 m) and footnote 22 (1 lb = 0.45359237 kg).
"""
import math

import pytest

from digitalmodel.drilling_riser import riser_properties as rp


def joint(**change):
    values = dict(joint_count_dimensionless=10, joint_length_m=25.0, outer_diameter_m=0.5,
                  wall_thickness_m=0.025, dry_mass_per_joint_kg=5000.0,
                  submerged_mass_per_joint_kg=4000.0, youngs_modulus_pa=207.0e9,
                  poisson_ratio_dimensionless=0.3)
    values.update(change)
    return rp.RiserJointInput(**values)


def test_joint_properties_by_hand():
    p = rp.compute_joint_properties(joint())
    assert p.inner_diameter_m == pytest.approx(0.45)
    assert p.area_m2 == pytest.approx(math.pi / 4 * 0.0475)
    assert p.second_moment_m4 == pytest.approx(math.pi / 64 * 0.02149375)
    assert p.axial_stiffness_n == pytest.approx(207.0e9 * math.pi / 4 * 0.0475)
    assert p.torsional_stiffness_n_m2 == pytest.approx(207.0e9 / 2.6 * math.pi / 32 * 0.02149375)
    assert (p.total_length_m, p.total_dry_mass_kg, p.total_submerged_mass_kg) == (250.0, 50000.0, 40000.0)
    assert (p.dry_mass_kg_per_m, p.submerged_mass_kg_per_m) == (200.0, 160.0)


def test_buoyancy_tension_soil_and_mass_helpers_by_hand():
    # Db = sqrt(4 x 40 / (pi x 1025) + 0.45^2) = sqrt(0.0496874 + 0.2025) = 0.502183 m.
    db = rp.compute_buoyancy_diameter_m(rp.BuoyancyInput(200.0, 160.0, 0.45, 1025.0))
    assert db == pytest.approx(math.sqrt(160.0 / (math.pi * 1025.0) + 0.2025))
    assert round(db, 6) == 0.502183
    # W = 40,000 x 9.80665 = 392,266 N; Tbottom = 2,000,000 - 392,266 = 1,607,734 N.
    b = rp.compute_tension_balance(rp.TensionInput(2.0e6, 40000.0, 9.80665))
    assert b.inservice_weight_n == pytest.approx(392266.0)
    assert b.bottom_tension_n == pytest.approx(1607734.0)
    # Net uplift is signed: -20,000 kg gives W = -196,133 N and Tbottom above Ttop.
    up = rp.compute_tension_balance(rp.TensionInput(1.0e6, -20000.0, 9.80665))
    assert up.bottom_tension_n == pytest.approx(1196133.0)
    assert rp.compute_soil_pressure_pa(rp.SoilResistanceInput(0.0254, 50000.0, 0.5)) == pytest.approx(1.0e5)
    assert rp.apparent_mass_from_ratio(5000.0, 0.8) == pytest.approx(4000.0)
    assert rp.mass_from_linear_density(200.0, 25.0) == pytest.approx(5000.0)


def test_imperial_joint_uses_exact_lengths_and_the_supplied_mass_factor():
    j = rp.RiserJointInput.from_imperial(
        joint_count_dimensionless=1, joint_length_ft=75.0, outer_diameter_in=21.0,
        wall_thickness_in=0.875, dry_mass_per_joint_lb=10000.0,
        submerged_mass_per_joint_lb=8000.0, youngs_modulus_kpa=2.07e8,
        poisson_ratio_dimensionless=0.3, mass_conversion_kg_per_lb=0.45359237)
    assert j.joint_length_m == pytest.approx(22.86)
    assert j.outer_diameter_m == pytest.approx(0.5334)
    assert j.wall_thickness_m == pytest.approx(0.022225)
    assert j.dry_mass_per_joint_kg == pytest.approx(4535.9237)
    assert j.youngs_modulus_pa == pytest.approx(207.0e9)
    assert [c.section for c in j.citations] == ["Appendix B.8 (international foot and inch)",
                                                "Section 4.3, Table 5 (kilo)"]


@pytest.mark.parametrize("call", [
    lambda: rp.compute_joint_properties(joint(joint_count_dimensionless=1, joint_length_m=1e-300,
                                              dry_mass_per_joint_kg=1e300, submerged_mass_per_joint_kg=0.0)),
    lambda: rp.compute_buoyancy_diameter_m(rp.BuoyancyInput(1e308, -1e308, 0.45, 1025.0)),
    lambda: rp.compute_soil_pressure_pa(rp.SoilResistanceInput(0.0, 1e308, 1e-10)),
    lambda: rp.mass_from_linear_density(1e300, 1e300),
], ids=["mass_per_metre", "buoyancy_diameter", "soil_pressure", "linear_mass"])
def test_float_overflow_is_refused_not_returned_as_inf(call):
    """F9: finite inputs whose products or quotients overflow returned inf."""
    with pytest.raises(ValueError, match="float range"):
        call()
