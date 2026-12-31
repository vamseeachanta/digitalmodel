"""Fail-closed regressions for passing-ship findings PS-01..PS-06 (PRO-05, #4979)."""

import json
import math

import pytest

from digitalmodel.hydrodynamics.passing_ship import formulations
from digitalmodel.hydrodynamics.passing_ship.calculator import PassingShipCalculator
from digitalmodel.hydrodynamics.passing_ship.cli import process_single
from digitalmodel.hydrodynamics.passing_ship.configuration import (
    CalculationConfig,
    EnvironmentalConfig,
    VesselConfig,
)
from digitalmodel.hydrodynamics.passing_ship.exporters import ResultExporter
from digitalmodel.hydrodynamics.passing_ship.workflow import router


def _moored(**kw):
    return VesselConfig(length=200, beam=32, draft=12, block_coefficient=0.60, **kw)


def _passing(draft=10):
    return VesselConfig(length=180, beam=30, draft=draft, block_coefficient=0.60)


def _router_cfg(tmp_path, *, environment=None, **calculation):
    return {
        "_config_dir_path": str(tmp_path),
        "basename": "ps",
        "passing_ship": {
            "moored_vessel": {
                "length": 200,
                "beam": 32,
                "draft": 12,
                "block_coefficient": 0.60,
            },
            "passing_vessel": {
                "length": 180,
                "beam": 30,
                "draft": 10,
                "block_coefficient": 0.60,
            },
            "environment": environment or {},
            "calculation": calculation,
        },
    }


# PS-01 -------------------------------------------------------------------


def test_ps01_missing_velocity_uses_configured_speed_not_5_m_s():
    configured = PassingShipCalculator(
        _moored(),
        _passing(),
        calculation_config=CalculationConfig(passing_velocity=2.0),
    ).calculate_forces(separation=60, stagger=-50, use_cache=False)
    explicit = PassingShipCalculator(_moored(), _passing()).calculate_forces(
        separation=60, stagger=-50, velocity=2.0, use_cache=False
    )
    assert configured["sway"] == pytest.approx(explicit["sway"], rel=1e-12)


def test_ps01_missing_velocity_without_configured_speed_raises():
    calc = PassingShipCalculator(_moored(), _passing())
    with pytest.raises(ValueError, match="velocity"):
        calc.calculate_forces(
            separation=60, stagger=-50, velocity=None, use_cache=False
        )


# PS-02 -------------------------------------------------------------------


@pytest.mark.parametrize(
    "func, kwargs, error",
    [
        (
            formulations.calculate_surge_force_infinite,
            dict(U=3, y=60, x=-50, L1=float("inf"), A1=300, L2=180, A2=200),
            ValueError,
        ),
        (
            formulations.calculate_sway_force_infinite,
            dict(U=3, y=60, x="a", L1=200, A1=300),
            TypeError,
        ),
        (
            formulations.calculate_yaw_moment_infinite,
            dict(U=3, y=60, x=-50, L1=200, A1=float("nan")),
            ValueError,
        ),
    ],
)
def test_ps02_invalid_geometry_is_not_a_zero_force(func, kwargs, error):
    with pytest.raises(error):
        func(**kwargs)


def test_ps02_integration_failure_propagates_instead_of_zero(monkeypatch):
    def broken(*args, **kwargs):
        raise RuntimeError("quadrature failure")

    monkeypatch.setattr(formulations.integrate, "dblquad", broken)
    with pytest.raises(RuntimeError, match="quadrature failure"):
        formulations.calculate_sway_force_infinite(U=3, y=60, x=-50, L1=200, A1=300)


def test_ps02_error_estimate_above_tolerance_raises(monkeypatch):
    monkeypatch.setattr(
        formulations.integrate, "dblquad", lambda *args, **kwargs: (1e-3, 1.0)
    )
    with pytest.raises(ArithmeticError, match="tolerance"):
        formulations.calculate_surge_force_infinite(U=3, y=60, x=-50, L1=200, A1=300)


# PS-03 -------------------------------------------------------------------


@pytest.mark.parametrize(
    "separation, stagger, velocity",
    [
        (0.0, -50, 3.0),  # contact: sway/yaw reported as zero
        (1.0, -50, 3.0),  # overlapping hulls (half-beams 31 m)
        (-60.0, -50, 3.0),  # negative separation
        (float("nan"), -50, 3.0),
        (60.0, float("nan"), 3.0),
        (60.0, -50, -3.0),  # negative speed
        (60.0, -50, float("nan")),
    ],
)
def test_ps03_out_of_domain_scenario_raises(separation, stagger, velocity):
    calc = PassingShipCalculator(_moored(), _passing())
    with pytest.raises(ValueError):
        calc.calculate_forces(
            separation=separation, stagger=stagger, velocity=velocity, use_cache=False
        )


def test_ps03_nan_lateral_separation_config_rejected():
    with pytest.raises(ValueError):
        CalculationConfig(lateral_separation=float("nan"))


def test_ps03_workflow_rejects_nan_stagger(tmp_path):
    cfg = _router_cfg(
        tmp_path,
        lateral_separation=60.0,
        stagger_distance=float("nan"),
        passing_velocity=3.0,
    )
    with pytest.raises(ValueError, match="stagger_distance"):
        router(cfg)


# PS-04 -------------------------------------------------------------------


def test_ps04_depth_below_moored_draft_raises():
    calc = PassingShipCalculator(
        _moored(), _passing(), EnvironmentalConfig(water_depth=5.0)
    )
    with pytest.raises(ValueError, match="draft"):
        calc.calculate_forces(separation=60, stagger=-50, velocity=3.0, use_cache=False)


def test_ps04_depth_below_passing_draft_raises():
    calc = PassingShipCalculator(
        _moored(), _passing(draft=14.0), EnvironmentalConfig(water_depth=13.0)
    )
    with pytest.raises(ValueError, match="draft"):
        calc.calculate_forces(separation=60, stagger=-50, velocity=3.0, use_cache=False)


def test_ps04_correction_function_rejects_grounded_depth():
    with pytest.raises(ValueError, match="draft"):
        formulations.finite_depth_correction(5.0, 12.0, 200.0, 60.0, "sway")


def test_ps04_finite_depth_result_is_flagged_as_placeholder(tmp_path):
    calc = PassingShipCalculator(
        _moored(), _passing(), EnvironmentalConfig(water_depth=30.0),
        CalculationConfig(accept_placeholder_depth_factor=True),
    )
    calc.calculate_forces(separation=60, stagger=-50, velocity=3.0, use_cache=False)
    assert calc.last_result.finite_depth_correction == "placeholder_unqualified"

    cfg = router(
        _router_cfg(
            tmp_path,
            environment={"water_depth": 30.0},
            lateral_separation=60.0,
            stagger_distance=-50.0,
            passing_velocity=3.0,
            accept_placeholder_depth_factor=True,
        )
    )
    summary = cfg["passing_ship"]
    assert summary["formulation"] != "wang_finite_depth"
    assert summary["finite_depth_correction"] == "placeholder_unqualified"


# PS-05 -------------------------------------------------------------------


def test_ps05_exports_carry_calculator_forces_not_zeros(tmp_path):
    result = PassingShipCalculator(_moored(), _passing()).calculate_forces(
        separation=60, stagger=-50, velocity=3.0, use_cache=False
    )
    exporter = ResultExporter(result)

    aqwa = tmp_path / "forces.aqwa"
    exporter.to_aqwa_format(aqwa)
    forc = next(
        line for line in aqwa.read_text().splitlines() if line.startswith("FORC")
    )
    surge, sway = (float(v) for v in forc.split()[1:3])
    assert surge == pytest.approx(result["surge"], rel=1e-6)
    # AQWA and OrcaFlex vessel axes have +y port (#6245).
    assert sway == pytest.approx(-result["sway"], rel=1e-6)

    orca = tmp_path / "forces.json"
    exporter.to_orcaflex_format(orca)
    histories = json.loads(orca.read_text())["TimeHistories"]
    assert histories["SwayForce"][0] == pytest.approx(-result["sway"])
    assert histories["YawMoment"][0] == pytest.approx(-result["yaw"])


def test_ps05_missing_force_component_raises(tmp_path):
    with pytest.raises(KeyError):
        ResultExporter({"surge": 1.0}).to_aqwa_format(tmp_path / "x.aqwa")


# PS-06 -------------------------------------------------------------------


@pytest.mark.parametrize(
    "calculation",
    [
        "{}",
        "{stagger_distance: -50, passing_velocity: 3.0}",
        "{lateral_separation: 60, passing_velocity: 3.0}",
        "{lateral_separation: 60, stagger_distance: -50}",
    ],
)
def test_ps06_cli_does_not_substitute_scenario_defaults(tmp_path, calculation):
    header = (
        "moored_vessel: {length: 200, beam: 32, draft: 12, block_coefficient: 0.60}\n"
        "passing_vessel: {length: 180, beam: 30, draft: 10, block_coefficient: 0.60}\n"
        "environment: {}\n"
    )
    complete = tmp_path / "complete.yaml"
    complete.write_text(
        header + "calculation: {lateral_separation: 60, "
        "stagger_distance: -50, passing_velocity: 3.0}\n"
    )
    result = process_single(str(complete))
    assert math.isfinite(result["sway"]) and result["sway"] != 0.0

    path = tmp_path / "cfg.yaml"
    path.write_text(header + f"calculation: {calculation}\n")
    assert process_single(str(path)) is None
