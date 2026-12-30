"""MEDIUM findings PS-07, PS-08, PS-10 to PS-12 and PS-21 of the audit #4979."""

from __future__ import annotations

import math

import pytest
import yaml
from pydantic import ValidationError

from digitalmodel.hydrodynamics.passing_ship import cli, formulations
from digitalmodel.hydrodynamics.passing_ship.calculator import PassingShipCalculator
from digitalmodel.hydrodynamics.passing_ship.configuration import (
    CalculationConfig,
    EnvironmentalConfig,
    UnitConverter,
    VesselConfig,
)
from digitalmodel.hydrodynamics.passing_ship.force_time_history import (
    generate_time_history,
)
from digitalmodel.hydrodynamics.passing_ship.input_schemas import (
    HullSpec,
    PassingShipDimensions,
    PassingShipSpec,
)

NAN = math.nan
HULL = {"length": 200.0, "beam": 30.0, "draft": 10.0, "block_coefficient": 0.60}


def _calculator(environment=None, **calculation):
    return PassingShipCalculator(
        VesselConfig(**HULL), VesselConfig(**HULL),
        EnvironmentalConfig(**(environment or {})), CalculationConfig(**calculation),
    )


# -- PS-07: exit code ---------------------------------------------------------------


def _write(path, length):
    path.write_text(yaml.safe_dump({
        "moored_vessel": {**HULL, "length": length},
        "passing_vessel": HULL,
        "environment": {},
        "calculation": {
            "stagger_distance": 50.0, "lateral_separation": 60.0, "passing_velocity": 3.0,
        },
    }))


def _main(monkeypatch, *arguments):
    monkeypatch.setattr("sys.argv", ["cli", *map(str, arguments)])
    return cli.main()


def test_ps07_single_failure_is_not_success(monkeypatch, tmp_path):
    _write(tmp_path / "good.yaml", 200.0)
    _write(tmp_path / "bad.yaml", -1.0)
    assert _main(monkeypatch, "--config", tmp_path / "good.yaml") == 0
    assert _main(monkeypatch, "--config", tmp_path / "bad.yaml") == 1
    assert _main(monkeypatch, "--config", tmp_path / "bad.yaml", "--dry-run") == 0


@pytest.mark.parametrize("workers", [1, 2])
def test_ps07_one_failed_batch_file_is_not_success(monkeypatch, tmp_path, capsys, workers):
    _write(tmp_path / "good.yaml", 200.0)
    arguments = ("--batch", "-d", tmp_path, "--parallel", workers)
    assert _main(monkeypatch, *arguments) == 0
    _write(tmp_path / "bad.yaml", -1.0)
    assert _main(monkeypatch, *arguments) == 1
    assert f"No result for: {tmp_path / 'bad.yaml'}" in capsys.readouterr().err
    assert _main(monkeypatch, *arguments, "--pattern", "none*") == 1


# -- PS-08: current -----------------------------------------------------------------


def test_ps08_current_must_stay_below_the_passing_speed():
    with_current = _calculator({"current_velocity": 1.0}).calculate_forces(60, -50, 3.0)
    assert with_current == _calculator().calculate_forces(60, -50, 2.0)
    for current in (3.0, 5.0):
        with pytest.raises(ValueError, match="no current direction"):
            _calculator({"current_velocity": current}).calculate_forces(60, -50, 3.0)


# -- PS-10: time history ------------------------------------------------------------


@pytest.mark.parametrize(
    "changes, name",
    [
        ({"separation_m": NAN}, "separation_m"), ({"speed_ms": NAN}, "speed_ms"),
        ({"dt": math.inf}, "dt"), ({"separation_m": 20.0}, "half-beams"),
        ({"x_start_factor": 2, "x_end_factor": -2}, "x_end_factor"),
        ({"x_start_factor": 1, "x_end_factor": 1}, "x_end_factor"),
        ({"x_end_factor": NAN}, "x_end_factor"), ({"dt": 1000.0}, "does not sample"),
    ],
)
def test_ps10_window_is_checked(changes, name):
    arguments = {"speed_ms": 3.0, "separation_m": 60.0, "dt": 50.0, **changes}
    with pytest.raises(ValueError, match=name):
        generate_time_history(_calculator(), **arguments)


# -- PS-11: units -------------------------------------------------------------------


@pytest.mark.parametrize("units", [("psi", "kPa"), ("m", "furlong"), ("m", "kN")])
def test_ps11_unknown_or_mixed_units_are_refused(units):
    with pytest.raises(ValueError, match="cannot convert"):
        UnitConverter().convert(10.0, *units)


def test_ps11_unknown_unit_system_is_refused():
    with pytest.raises(ValueError, match="unit system"):
        UnitConverter().convert_config({"moment": 1000.0}, "SI", "Impreial")


# -- PS-12: block coefficient and density -------------------------------------------


@pytest.mark.parametrize("model", [HullSpec, PassingShipDimensions])
def test_ps12_block_coefficient_is_required(model):
    with pytest.raises(ValidationError, match="block_coefficient"):
        model(loa=100.0, beam=20.0, draft=10.0)


def _spec(density, **hull):
    size = {"loa": 100.0, "beam": 20.0, "draft": 10.0, "block_coefficient": 0.5}
    return PassingShipSpec.from_dict({
        "name": "s",
        "moored_vessel": {"hull": {**size, **hull}},
        "passing_ship": {
            "dimensions": size, "track": {"speed_knots": 5.0, "separation_m": 50.0},
        },
        "environment": {"water_density": density},
    })


def test_ps12_derived_displacement_uses_the_site_density():
    """100 x 20 x 10 x 0.5 = 10 000 m3: 10 000 t in fresh water, not 10 250 t."""
    fresh = _spec(1000.0)
    for spec in (fresh, PassingShipSpec.from_dict(fresh.to_dict())):
        assert spec.moored_vessel.hull.displacement_tonnes == pytest.approx(10_000.0)
        assert spec.passing_ship.dimensions.displacement_tonnes == pytest.approx(10_000.0)
    assert _spec(1025.0).moored_vessel.hull.displacement_tonnes == pytest.approx(10_250.0)
    supplied = _spec(1000.0, displacement_tonnes=9999.0).moored_vessel.hull
    assert (supplied.displacement_tonnes, supplied.displacement_derived) == (9999.0, False)


def test_ps12_assigned_displacement_survives_revalidation():
    """2 t assigned stays 2 t; it is not replaced by 10 000 m3 x density."""
    spec = _spec(1000.0)
    spec.moored_vessel.hull.displacement_tonnes = 2.0
    assert spec.moored_vessel.hull.displacement_derived is False
    again = PassingShipSpec.from_dict(spec.to_dict())
    assert again.moored_vessel.hull.displacement_tonnes == 2.0


def test_ps12_a_shared_hull_keeps_its_own_density():
    seawater = _spec(1025.0)
    PassingShipSpec(
        name="fresh", moored_vessel=seawater.moored_vessel,
        passing_ship=seawater.passing_ship, environment={"water_density": 1000.0},
    )
    assert seawater.moored_vessel.hull.displacement_tonnes == pytest.approx(10_250.0)
    assert seawater.passing_ship.dimensions.displacement_tonnes == pytest.approx(10_250.0)


# -- PS-21: calculation settings ----------------------------------------------------


def test_ps21_tolerance_reaches_the_quadrature(monkeypatch):
    seen = []
    original = formulations.integrate.dblquad

    def spy(*args, **kwargs):
        seen.append((kwargs["epsabs"], kwargs["epsrel"]))
        return original(*args, **kwargs)

    monkeypatch.setattr(formulations.integrate, "dblquad", spy)
    calculator = _calculator(integration_tolerance=1e-5)
    calculator.calculate_forces(60, -50, 3.0)
    calculator.calculation_config.integration_tolerance = 1e-7  # not served from cache
    calculator.calculate_forces(60, -50, 3.0)
    assert seen == [(1e-5, 1e-5)] * 3 + [(1e-7, 1e-7)] * 3


def test_ps21_depth_modes_reach_the_depth_factor():
    def sway(modes):
        return _calculator(
            {"water_depth": 30.0}, accept_placeholder_depth_factor=True, depth_modes=modes
        ).calculate_forces(60, -50, 3.0)["sway"]

    factor = [
        formulations.finite_depth_correction(
            30.0, 10.0, 200.0, 60.0, "sway", accept_placeholder=True, n_terms=n
        )
        for n in (2, 10)
    ]
    assert factor[0] != factor[1]
    assert sway(2) / sway(10) == pytest.approx(factor[0] / factor[1], rel=1e-12)


@pytest.mark.parametrize("name, value", [("num_points", 100), ("max_iterations", 500)])
def test_ps21_settings_without_effect_are_reported(name, value):
    with pytest.warns(UserWarning, match=f"{name} has no effect"):
        CalculationConfig(**{name: value})


def test_ps21_direct_accuracy_arguments_are_checked():
    force = dict(U=3.0, y=60.0, x=50.0, rho=1025.0, L1=200.0, A1=240.0, L2=200.0, A2=240.0)
    for tolerance in (NAN, 0.0):
        with pytest.raises(ValueError, match="tolerance"):
            formulations.calculate_sway_force_infinite(**force, tolerance=tolerance)
    with pytest.raises(ValueError, match="n_terms"):
        formulations.finite_depth_correction(
            30.0, 10.0, 200.0, 60.0, accept_placeholder=True, n_terms=0
        )


def test_ps21_shallow_water_needs_the_draft():
    environment = EnvironmentalConfig(water_depth=19.0)
    assert environment.is_shallow_for(14.0) is True
    assert environment.is_shallow_for(5.0) is False
    assert EnvironmentalConfig().is_shallow_for(14.0) is False
    with pytest.raises(ValueError, match="draft"):
        environment.is_shallow_for(NAN)
