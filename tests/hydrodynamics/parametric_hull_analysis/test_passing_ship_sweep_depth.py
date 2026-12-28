"""The passing-ship sweep does not evaluate a finite depth by default (#4979 PS-04)."""

import math
from types import SimpleNamespace

import numpy as np
import pytest

from digitalmodel.hydrodynamics.hull_library.catalog import HullCatalog
from digitalmodel.hydrodynamics.hull_library.parametric_hull import HullParametricSpace
from digitalmodel.hydrodynamics.hull_library.profile_schema import HullProfile
from digitalmodel.hydrodynamics.parametric_hull_analysis.models import (
    PassingShipSweepConfig,
)
from digitalmodel.hydrodynamics.parametric_hull_analysis.passing_ship_sweep import (
    hull_profile_to_vessel_config,
    run_passing_ship_sweep,
)
from digitalmodel.hydrodynamics.passing_ship import (
    EnvironmentalConfig, PassingShipCalculator, VesselConfig,
)

HULL = {"length": 200.0, "beam": 30.0, "draft": 12.0, "block_coefficient": 0.6}


def test_sweep_reports_finite_depth_as_not_evaluated():
    profile = SimpleNamespace(
        name="box", length_bp=200.0, beam=30.0, draft=12.0, block_coefficient=0.6
    )
    config = {"separations_m": [60.0], "speeds_ms": [3.0], "water_depths_m": [30.0, math.inf]}
    finite, deep = run_passing_ship_sweep(
        [("box", profile)], VesselConfig(**HULL), PassingShipSweepConfig(**config)
    )
    assert math.isnan(finite.peak_sway_N)
    assert deep.peak_sway_N > 0
    accepted, _ = run_passing_ship_sweep(
        [("box", profile)],
        VesselConfig(**HULL),
        PassingShipSweepConfig(**config, accept_placeholder_depth_factor=True),
    )
    assert accepted.peak_sway_N > 0


def _profile(**kwargs):
    return HullProfile(
        name="synthetic", hull_type="ship", source="synthetic offsets",
        length_bp=160, beam=20, draft=8, depth=10,
        stations=[
            {"x_position": x, "waterline_offsets": [(0, y), (8, y)]}
            for x, y in zip((0, 40, 80, 120, 160), (0, 7.1, 9.8, 7.1, 0))
        ],
        **kwargs,
    )


@pytest.mark.parametrize("cb", [0.6, 0.8])
def test_catalog_midship_area_and_scaled_sway(tmp_path, cb):
    profile = _profile(block_coefficient=cb, midship_coefficient=0.98)
    vessel = hull_profile_to_vessel_config(profile)
    # Constant half-breadth through the draft at the central station.
    area = 2 * 9.8 * 8
    with pytest.warns(UserWarning, match="block volume"):
        assert vessel.midship_area == pytest.approx(area)
    passing = VesselConfig(length=120, beam=15, draft=6, block_coefficient=8 / 15)
    with pytest.warns(UserWarning, match="block volume"):
        force = PassingShipCalculator(vessel, passing, EnvironmentalConfig()).calculate_forces(48, 0, 4)
    # Passing-ship report, abeam integral 1/1875 m^-2 and second area 72 m².
    assert force["sway"] == pytest.approx(1025 * 4**2 * area * 72 / (1875 * math.pi))

    profile.save_yaml(tmp_path / "hull.yaml")
    catalog = HullCatalog(tmp_path)
    assert catalog.get_hull(profile.name).profile.midship_coefficient == 0.98
    space = HullParametricSpace(base_hull_id=profile.name, fixed_params={"beam_scale": np.int32(2)})
    _, variant = next(space.generate_profiles(catalog))
    assert variant.midship_coefficient == 0.98
    with pytest.warns(UserWarning, match="block volume"):
        assert hull_profile_to_vessel_config(variant).midship_area == pytest.approx(2 * area)


@pytest.mark.parametrize("bad", [
    0, -1, 1.01, math.nan, math.inf, None, True, np.bool_(True), np.ma.masked,
    np.ma.array(0.9, mask=True), np.timedelta64(1, "D"), np.datetime64("2026-01-01"),
    0.5j, "unknown",
])
def test_catalog_refuses_invalid_midship_coefficient(bad):
    with pytest.raises(ValueError, match="midship_coefficient"):
        _profile(block_coefficient=0.6, midship_coefficient=bad)


def test_catalog_midship_upper_limit_and_omitted_coefficient():
    explicit = _profile(block_coefficient=2 / 3, midship_coefficient=np.int32(1))
    assert explicit.midship_coefficient == 1
    inferred = _profile(block_coefficient=0.6)
    assert "midship_coefficient" not in inferred.to_yaml_dict()
    assert hull_profile_to_vessel_config(inferred).midship_area == pytest.approx(144)


def test_profile_round_trip_distinguishes_omitted_and_null_midship():
    profile = _profile(block_coefficient=0.6)
    data = profile.model_dump()
    assert "midship_coefficient" not in data
    assert HullProfile.model_validate(data) == profile
    assert HullProfile.model_validate_json(profile.model_dump_json()) == profile
    explicit = _profile(block_coefficient=0.6, midship_coefficient=0.98)
    assert HullProfile.model_validate(explicit.model_dump()) == explicit
    with pytest.raises(ValueError, match="midship_coefficient"):
        HullProfile.from_yaml_dict({**profile.to_yaml_dict(), "midship_coefficient": None})


def test_scale_step_count_refuses_booleans():
    with pytest.raises((ValueError, TypeError)):
        HullParametricSpace(base_hull_id="box", ranges={
            "beam_scale": {"min": 1, "max": 2, "steps": True},
        })


def test_scale_factors_reject_boolean_coercion():
    with pytest.raises((ValueError, TypeError)):
        HullParametricSpace(base_hull_id="box", fixed_params={"beam_scale": True})
    with pytest.raises((ValueError, TypeError)):
        HullParametricSpace(base_hull_id="box", ranges={
            "draft_scale": {"min": np.bool_(True), "max": 2, "steps": 2},
        })
