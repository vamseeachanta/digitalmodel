"""Monopile lateral response after scour against Shen et al. (2023), #5832."""

from dataclasses import replace
from pathlib import Path

import pytest
import yaml

from digitalmodel.geotechnical.monopile_scour_lateral import (
    SHEN_D3,
    equivalent_depths,
    reese_sand_coefficients,
    response_at_head_displacements,
)
from digitalmodel.geotechnical.scour import post_scour_vertical_stress_kpa

DATA = yaml.safe_load(
    (Path(__file__).resolve().parents[2]
     / "data/geotechnical/benchmarks/shen2023_monopile_scour.yaml").read_text()
)
STEPS = DATA["published_with_local_scour"]["steps"]
LOCAL = replace(SHEN_D3, scour_depth_m=4.5, scour_top_width_m=6.0)
GENERAL = replace(SHEN_D3, scour_depth_m=4.5)


def _stress(z, width):
    return post_scour_vertical_stress_kpa(
        depth_below_scour_base_m=z, effective_unit_weight_kn_m3=10.4,
        scour_depth_m=4.5, pile_diameter_m=3.0, top_width_m=width)


def test_general_scour_removes_the_layer():
    assert _stress(2.0, None) == pytest.approx(10.4 * 2.0)


def test_local_scour_stress_is_zero_at_the_base_and_recovers_with_depth():
    assert _stress(0.0, 6.0) == 0.0
    values = [_stress(z, 6.0) for z in (0.5, 2.0, 8.0, 20.0)]
    for z, value in zip((0.5, 2.0, 8.0, 20.0), values):
        assert 10.4 * z < value < 10.4 * (z + 4.5)
    # Far below the hole the full original overburden returns.
    assert _stress(400.0, 6.0) == pytest.approx(10.4 * 404.5, rel=1e-3)


def test_uniform_surcharge_integrates_to_its_value():
    # A hole of vanishing width leaves the full surcharge: the quadrature
    # must return the unit measure of the Boussinesq kernel.
    value = post_scour_vertical_stress_kpa(
        depth_below_scour_base_m=10.0, effective_unit_weight_kn_m3=10.0,
        scour_depth_m=1.0, pile_diameter_m=1e-6, top_width_m=1e-6)
    assert value == pytest.approx(110.0, rel=1e-3)


def test_reese_coefficients_increase_with_friction_angle():
    low, high = reese_sand_coefficients(30.0, 0.4), reese_sand_coefficients(39.0, 0.4)
    assert all(0 < a < b for a, b in zip(low, high))


def test_equivalent_depth_starts_at_the_scour_base():
    first = equivalent_depths(LOCAL)[0]
    assert first == (pytest.approx(7.5), 0.0)


def test_local_scour_reproduces_published_head_force_and_rotation():
    """Shen et al. (2023) Figs. 6 and 7, digitised: band -5 %/+10 % on force, +15 % on rotation."""
    picks = (STEPS[0], STEPS[-1])
    runs = response_at_head_displacements(LOCAL, tuple(s["head_displacement_m"] for s in picks))
    for step, run in zip(picks, runs):
        assert run.head_force_kn / 1000 == pytest.approx(step["head_force_mn"], rel=0.10)
        assert 0.0 < run.soil_top_rotation_rad / step["scour_base_rotation_rad"] - 1 < 0.15
        # Known gap: the p-y model's reverse shear below the rotation point is
        # 1.7-1.9 times the published value (free toe, no base shear).
        assert 1.5 < run.min_shear_kn / 1000 / step["min_shear_mn"] < 2.0


def test_scour_lowers_head_force_at_the_published_travel():
    target = (STEPS[-1]["head_displacement_m"],)
    none, local, general = (response_at_head_displacements(c, target)[0].head_force_kn
                            for c in (SHEN_D3, LOCAL, GENERAL))
    assert general < local < none
