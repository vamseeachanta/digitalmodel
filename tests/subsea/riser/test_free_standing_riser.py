# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Synthetic free-standing riser inputs; expected values are hand arithmetic.

All inputs are generic and assumed (not project data). SI units: N, m, kg, s.
Seawater density 1025 kg/m^3 and gravity 9.81 m/s^2 are assumed values.
"""

import math

import pytest

from digitalmodel.subsea.riser.free_standing_riser import (
    TowerSection,
    buoyancy_can_net_uplift,
    vertical_tension_chain,
)

RHO = 1025.0  # kg/m^3, assumed
G = 9.81  # m/s^2, assumed
CAN = dict(
    external_volume_m3=500.0,
    dry_mass_kg=150_000.0,
    seawater_density_kg_m3=RHO,
    gravity_m_s2=G,
)
SECTIONS = (
    TowerSection(length_m=1200.0, submerged_weight_n_per_m=1000.0),
    TowerSection(length_m=300.0, submerged_weight_n_per_m=1500.0),
)
JUMPER_FZ = -200_000.0  # N, jumper pulls the can down


def test_intact_can_uplift_is_archimedes_minus_dry_weight():
    # 1025 * 9.81 * 500 = 5 027 625 N; 150 000 * 9.81 = 1 471 500 N.
    result = buoyancy_can_net_uplift(**CAN)
    assert result.displaced_weight_n == pytest.approx(5_027_625.0)
    assert result.dry_weight_n == pytest.approx(1_471_500.0)
    assert result.flooded_ballast_weight_n == 0.0
    assert result.net_uplift_n == pytest.approx(3_556_125.0)


def test_flooded_ballast_is_counted_once_and_displacement_is_unchanged():
    # One 40 m^3 compartment floods: 1025 * 9.81 * 40 = 402 210 N of ballast.
    intact = buoyancy_can_net_uplift(**CAN)
    flooded = buoyancy_can_net_uplift(**CAN, flooded_compartment_volumes_m3=[40.0])
    assert flooded.displaced_weight_n == intact.displaced_weight_n
    assert flooded.flooded_ballast_weight_n == pytest.approx(402_210.0)
    assert flooded.net_uplift_n == pytest.approx(3_153_915.0)
    assert intact.net_uplift_n - flooded.net_uplift_n == pytest.approx(RHO * G * 40.0)


def test_unequal_compartments_sum_their_explicit_volumes():
    # 25 + 60 = 85 m^3; 1025 * 9.81 * 85 = 854 696.25 N.
    result = buoyancy_can_net_uplift(**CAN, flooded_compartment_volumes_m3=(25.0, 60.0))
    assert result.flooded_ballast_weight_n == pytest.approx(854_696.25)
    assert result.net_uplift_n == pytest.approx(5_027_625.0 - 1_471_500.0 - 854_696.25)


def test_a_net_heavy_can_reports_negative_uplift():
    # All 500 m^3 flooded: displacement and ballast cancel, leaving -dry weight.
    result = buoyancy_can_net_uplift(**CAN, flooded_compartment_volumes_m3=[500.0])
    assert result.net_uplift_n == pytest.approx(-1_471_500.0)


@pytest.mark.parametrize(
    "override, message",
    [
        ({"external_volume_m3": 0.0}, "external_volume_m3 must be positive"),
        ({"dry_mass_kg": -1.0}, "dry_mass_kg must not be negative"),
        ({"seawater_density_kg_m3": math.nan}, "finite real"),
        ({"gravity_m_s2": True}, "finite real"),
        ({"flooded_compartment_volumes_m3": [-1.0]}, "must not be negative"),
        ({"flooded_compartment_volumes_m3": [300.0, 201.0]}, "exceed the external"),
    ],
)
def test_can_inputs_are_validated(override, message):
    with pytest.raises(ValueError, match=message):
        buoyancy_can_net_uplift(**{**CAN, **override})


def test_intact_chain_hand_values_and_criterion():
    # T_top = 3 556 125 - 200 000 = 3 356 125 N.
    # Section weights 1200 * 1000 = 1 200 000 N and 300 * 1500 = 450 000 N.
    # T_base = 3 356 125 - 1 650 000 = 1 706 125 N; TF = 1 706 125 / 1 650 000.
    chain = vertical_tension_chain(
        can_net_uplift_n=3_556_125.0,
        jumper_vertical_force_n=JUMPER_FZ,
        sections=SECTIONS,
        minimum_base_tension_factor=1.0,
    )
    assert chain.top_tension_n == pytest.approx(3_356_125.0)
    flat = [t for pair in chain.section_tensions_n for t in pair]
    assert flat == pytest.approx([3_356_125.0, 2_156_125.0, 2_156_125.0, 1_706_125.0])
    assert chain.base_tension_n == pytest.approx(1_706_125.0)
    assert chain.total_submerged_weight_n == pytest.approx(1_650_000.0)
    assert chain.base_tension_factor == pytest.approx(1_706_125.0 / 1_650_000.0)
    assert chain.base_tension_positive
    assert chain.tension_factor_criterion_met  # 1.034 >= 1.0


def test_one_flooded_compartment_fails_a_unit_tension_factor():
    # T_base = 3 153 915 - 200 000 - 1 650 000 = 1 303 915 N; TF = 0.790 < 1.0.
    uplift = buoyancy_can_net_uplift(**CAN, flooded_compartment_volumes_m3=[40.0])
    chain = vertical_tension_chain(
        can_net_uplift_n=uplift.net_uplift_n,
        jumper_vertical_force_n=JUMPER_FZ,
        sections=SECTIONS,
        minimum_base_tension_factor=1.0,
    )
    assert chain.base_tension_n == pytest.approx(1_303_915.0)
    assert chain.base_tension_factor == pytest.approx(1_303_915.0 / 1_650_000.0)
    assert chain.base_tension_positive
    assert not chain.tension_factor_criterion_met


def test_top_minus_base_equals_total_submerged_weight():
    chain = vertical_tension_chain(
        can_net_uplift_n=2.0e6,
        jumper_vertical_force_n=-1.0e5,
        sections=SECTIONS,
        minimum_base_tension_factor=0.0,
    )
    weight = math.fsum(s.length_m * s.submerged_weight_n_per_m for s in SECTIONS)
    assert chain.top_tension_n - chain.base_tension_n == pytest.approx(weight)
    # Continuity: each section's lower tension is the next section's upper.
    assert chain.section_tensions_n[0][1] == chain.section_tensions_n[1][0]


def test_nonpositive_base_tension_is_reported_and_fails_the_criterion():
    # T_base = 1 600 000 - 1 650 000 = -50 000 N (tower not tensioned at base).
    chain = vertical_tension_chain(
        can_net_uplift_n=1_600_000.0,
        jumper_vertical_force_n=0.0,
        sections=SECTIONS,
        minimum_base_tension_factor=0.0,
    )
    assert chain.base_tension_n == pytest.approx(-50_000.0)
    assert not chain.base_tension_positive
    assert not chain.tension_factor_criterion_met


@pytest.mark.parametrize(
    "kwargs, message",
    [
        ({"sections": ()}, "at least one"),
        ({"sections": [(100.0, 10.0)]}, "TowerSection items"),
        ({"sections": [TowerSection(0.0, 10.0)]}, "length_m must be positive"),
        ({"sections": [TowerSection(100.0, -10.0)]}, "weight must be positive"),
        ({"minimum_base_tension_factor": -0.1}, "must not be negative"),
        ({"jumper_vertical_force_n": math.inf}, "finite real"),
    ],
)
def test_chain_inputs_are_validated(kwargs, message):
    base = dict(
        can_net_uplift_n=1.0e6,
        jumper_vertical_force_n=0.0,
        sections=SECTIONS,
        minimum_base_tension_factor=1.0,
    )
    with pytest.raises(ValueError, match=message):
        vertical_tension_chain(**{**base, **kwargs})
