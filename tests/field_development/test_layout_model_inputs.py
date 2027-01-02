"""Input checks of ``layout_model`` asset and connection values (#7104).

On main before this change, each case below was accepted without a message:
a non-finite ``z_m`` put the asset at NaN, a negative well rate and a negative
or boolean pipe bore reached the model, a NaN roughness was stored, and an
infinite waypoint raised ``OverflowError`` from the sampler instead of a
``ValueError`` naming the input.
"""

from __future__ import annotations

import math

import pytest

from digitalmodel.field_development.layout_model import build_layout_model


def _config(asset_overrides=None, connection_overrides=None) -> dict:
    surface = {
        "kind": "synthetic",
        "x_min_m": 0.0,
        "x_max_m": 1000.0,
        "y_min_m": 0.0,
        "y_max_m": 1000.0,
        "nx": 11,
        "ny": 11,
        "base_elevation_m": -100.0,
        "amplitude_m": 0.0,
        "x_wavelength_m": 500.0,
        "y_wavelength_m": 500.0,
    }
    host = {"id": "H", "kind": "host", "x_m": 800.0, "y_m": 500.0, "z_m": 0.0}
    well = {"id": "W", "kind": "well", "x_m": 200.0, "y_m": 500.0,
            "rate_m3_per_day": 500.0}
    host.update((asset_overrides or {}).get("H", {}))
    well.update((asset_overrides or {}).get("W", {}))
    line = {"id": "FL", "kind": "flowline", "from": "W", "to": "H",
            "inner_diameter_m": 0.1524, "roughness_m": 4.5e-5}
    line.update(connection_overrides or {})
    return {
        "field": {"name": "T"},
        "surface": surface,
        "assets": [host, well],
        "connections": [line],
        "routing": {"sample_spacing_m": 10.0},
    }


def test_valid_case_is_unchanged():
    model = build_layout_model(_config())
    line = model.connections[0]
    assert model.asset("H").z_m == 0.0
    assert model.asset("W").rate_m3_per_day == 500.0
    assert line.inner_diameter_m == 0.1524
    assert line.roughness_m == 4.5e-5
    # Flat seabed at -100 m: 600 m along the seabed, then a 100 m rise.
    assert line.plan_length_m == pytest.approx(600.0, abs=1e-9)
    assert math.isfinite(line.route_length_m)


def test_zero_rate_and_zero_roughness_are_accepted():
    model = build_layout_model(
        _config({"W": {"rate_m3_per_day": 0.0}}, {"roughness_m": 0.0})
    )
    assert model.asset("W").rate_m3_per_day == 0.0
    assert model.connections[0].roughness_m == 0.0


@pytest.mark.parametrize("z", [math.nan, math.inf, -math.inf])
def test_non_finite_z_is_refused(z):
    with pytest.raises(ValueError, match="z_m"):
        build_layout_model(_config({"H": {"z_m": z}}))


@pytest.mark.parametrize("rate", [-50.0, math.nan, True])
def test_bad_rate_is_refused(rate):
    with pytest.raises(ValueError, match="rate_m3_per_day"):
        build_layout_model(_config({"W": {"rate_m3_per_day": rate}}))


@pytest.mark.parametrize("diameter", [-0.1, 0.0, math.nan, True])
def test_bad_inner_diameter_is_refused(diameter):
    with pytest.raises(ValueError, match="inner_diameter_m"):
        build_layout_model(_config(connection_overrides={"inner_diameter_m": diameter}))


@pytest.mark.parametrize("roughness", [-1e-5, math.nan, math.inf])
def test_bad_roughness_is_refused(roughness):
    with pytest.raises(ValueError, match="roughness_m"):
        build_layout_model(_config(connection_overrides={"roughness_m": roughness}))


@pytest.mark.parametrize("x", [math.inf, math.nan])
def test_non_finite_waypoint_is_refused(x):
    waypoints = [{"x_m": x, "y_m": 500.0}]
    with pytest.raises(ValueError, match="waypoint"):
        build_layout_model(_config(connection_overrides={"waypoints": waypoints}))
