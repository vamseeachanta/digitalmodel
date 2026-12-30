"""Parallel passage regressions. All dimensions and loads are SI."""

import csv
import sys

import numpy as np
import pytest

from digitalmodel.hydrodynamics.passing_ship import (
    CalculationConfig,
    EnvironmentalConfig,
    PassingShipCalculator,
    VesselConfig,
    benchmark_report,
    cli,
    formulations,
    generate_time_history,
    preparation,
)
from digitalmodel.hydrodynamics.passing_ship.configuration import YAMLConfigParser
from digitalmodel.hydrodynamics.passing_ship.exporters import ResultExporter
from digitalmodel.hydrodynamics.passing_ship.analysis import (
    run_analysis_cases,
    wind_force,
)
from digitalmodel.hydrodynamics.passing_ship.mooring_response import solve_response
from tests.hydrodynamics.passing_ship import test_mooring_response, test_response_analysis

history = test_mooring_response.history
vessel = test_mooring_response.vessel
settings = test_mooring_response.settings
spec = test_response_analysis.spec

CONFIG = """
moored_vessel: &ship {length: 200, beam: 30, draft: 10, block_coefficient: 0.6}
passing_vessel: *ship
environment: {}
calculation: {lateral_separation: 60, passing_velocity: !var speed, stagger_distance: 0}
"""


@pytest.fixture
def calc():
    ship = VesselConfig(length=200, beam=30, draft=10, block_coefficient=2 * 0.8 / 3, midship_coefficient=0.8)
    return PassingShipCalculator(ship, ship, EnvironmentalConfig(), CalculationConfig())


def test_wang_loads(calc):
    # Varyani et al. (2003) 2.4–2.6, independent product quadrature.
    f = calc.calculate_forces(60, 50, 5)
    assert [f[k] for k in ("surge", "sway", "yaw")] == pytest.approx(
        [45792, 91138, 6668742], abs=1
    )


def test_unequal_hulls():
    kw = dict(L1=160, A1=128, L2=120, A2=72, U=4, rho=1025, y=48)
    assert formulations.calculate_yaw_moment_infinite(x=80, **kw) == pytest.approx(
        372646.44
    )
    assert formulations.calculate_surge_force_infinite(x=40, **kw) == pytest.approx(
        7375.85
    )
    assert formulations.calculate_sway_force_infinite(x=40, **kw) == pytest.approx(
        12622.44
    )


@pytest.mark.parametrize("y", [0, -48])
def test_nonpositive_separation(y):
    with pytest.raises(ValueError):
        formulations.calculate_sway_force_infinite(L1=160, A1=128, U=4, y=y)


def test_cache_obeys_depth_refusal(calc):
    calc.environment.water_depth = 12
    calc.calculation_config.accept_placeholder_depth_factor = True
    calc.calculate_forces(60, 50, 5)
    calc.calculation_config.accept_placeholder_depth_factor = False
    with pytest.raises(NotImplementedError):
        calc.calculate_forces(60, 50, 5)


def test_effective_draft(spec):
    spec.moored_vessel.draft = 0.5
    spec.environment.water_density = 1000
    spec.outputs.vessel_motions = True
    spec = type(spec).model_validate(spec.model_dump())
    assert spec.moored_vessel.hull.displacement_tonnes == 7.5
    for mass in (7500, 12000):
        if mass == 12000:
            spec.moored_vessel.hull.displacement_tonnes = 12
        result = run_analysis_cases(spec, time_s=[0], start_stagger_m=0)[0]
        assert result.applicability_basis["mass_kg"] == mass
        assert result.surge_natural_period_s == pytest.approx(
            2 * np.pi * np.sqrt(mass / 2000)
        )


def test_report():
    html = benchmark_report.generate_benchmark_report()
    assert "All formulation defects" not in html and "0.04% error" not in html
    assert "image sum" in html and "1/&pi;" in html
    assert "52.27% error" in html and "31474.52" in html
    assert "-4A/L" in html and "-4.096512" in html


@pytest.mark.parametrize("density", [True, 1.025, np.bool_(True)])
def test_density(density):
    with pytest.raises(ValueError):
        EnvironmentalConfig(water_density=density)


@pytest.mark.parametrize("field", ["passing_velocity", "stagger_distance"])
def test_scenario(field):
    with pytest.raises(ValueError):
        CalculationConfig(**{field: True})


def test_speed(calc):
    with pytest.raises((TypeError, ValueError)):
        calc.calculate_forces(60, 50, False)


def test_history_speed(calc):
    with pytest.raises((TypeError, ValueError)):
        generate_time_history(calc, True, 60, dt=2)


@pytest.mark.parametrize("times,x", [([False, True], 0), ([0, 1], True)])
def test_grid(spec, times, x):
    with pytest.raises((TypeError, ValueError)):
        run_analysis_cases(spec, time_s=times, start_stagger_m=x)


def test_negative_wind(spec):
    spec.environment.wind_speed = -10
    with pytest.raises(ValueError):
        wind_force(spec)


def test_variables():
    a, b = YAMLConfigParser(), YAMLConfigParser()
    b.parse_string("variables: {speed: 2}" + CONFIG)
    assert (
        a.parse_string("variables: {speed: 4}" + CONFIG).calculation.passing_velocity
        == 4
    )
    with pytest.raises(ValueError):
        a.parse_string(CONFIG)


def test_expression():
    doc = "variables: {speed: 4, offset: -30}" + CONFIG.replace(
        "distance: 0", "distance: !eval 'var:offset**2 / 100'"
    )
    assert YAMLConfigParser().parse_string(doc).calculation.stagger_distance == 9


def test_history_clock():
    rows = [dict(time=t, surge=1, sway=2, yaw=3) for t in (0, 2, 4)]
    assert ResultExporter(rows)._create_time_histories()["Time"] == [0, 2, 4]
    with pytest.raises(ValueError):
        ResultExporter(rows[::-1])._create_time_histories()


def test_cli(tmp_path):
    path = tmp_path / "case.yaml"
    path.write_text("variables: {speed: 3}" + CONFIG)
    rows = cli.process_single(path, stagger_range="0.5,3.5,1.5")["results"]
    assert [r["stagger_distance"] for r in rows] == [0.5, 2, 3.5]
    assert cli.process_single(path, stagger_range="10,0,1") is None


def test_batch(tmp_path, monkeypatch):
    (tmp_path / "case.yaml").write_text("variables: {speed: 3}" + CONFIG)
    monkeypatch.setattr(
        sys,
        "argv",
        [
            "ship",
            "--batch",
            "--input-directory",
            str(tmp_path),
            "--stagger-range=-10,10,10",
        ],
    )
    assert cli.main() != 0


def test_output_units():
    with pytest.raises(ValueError):
        YAMLConfigParser().parse_string(
            "variables: {speed: 3}" + CONFIG + "output_units: Imperial"
        )


def test_csv(tmp_path):
    path = tmp_path / "results.csv"
    path.write_text("prior")
    ResultExporter(
        [
            dict(surge=1, sway=2, yaw=3),
            dict(surge=4, sway=5, yaw=6, metadata=dict(separation=60)),
        ]
    ).to_csv(path)
    with path.open() as f:
        rows = list(csv.DictReader(f))
    assert len(rows) == 2 and "60" in rows[1].values()


def test_horizontal_pretension(spec, settings):
    spec.environment.water_depth = 20
    lines = spec.moored_vessel.mooring_lines = spec.moored_vessel.mooring_lines[:4]
    for line, (x, y) in zip(lines, [(40, 10), (40, -10), (-40, 10), (-40, -10)]):
        line.fairlead_x, line.fairlead_y = x, y
        line.horizontal_stiffness_n_m = 100000
    preparation.size_mooring(spec, dict(submerged_weight_n_m=200, anchor_abs_y_m=20))
    # Touchdown catenary H = T - w h. All lines start at 6 kN.
    result = solve_response(spec.moored_vessel, history([[0, 0, 0]]), settings)
    assert result.line_tensions_n["x+"][0] == pytest.approx(6000)
    with pytest.raises(ValueError, match="slack"):
        solve_response(spec.moored_vessel, history([[30000, 0, 0]]), settings)


def test_just_slack(vessel, settings):
    for line in vessel.mooring_lines:
        line.horizontal_stiffness_n_m = 100000
    with pytest.raises(ValueError, match="slack"):
        solve_response(vessel, history([[20000, 0, 0]]), settings)


@pytest.mark.parametrize("component", [False, np.float32(np.nan)])
def test_invalid_component(spec, component):
    spec.passing_ship.track.separation_m = 60
    with pytest.raises((TypeError, ValueError)):
        preparation.execute_cases(
            spec, staggers_m=[0], wind_loads={"wind": [component, 1, 2]}
        )


def test_matrix_keeps_wind(spec):
    spec.passing_ship.track.separation_m = 60
    spec.analysis_cases = spec.analysis_cases[1:]
    matrix = dict(speed_knots=[5], separation_m=[60], depth_to_draft=[3])
    (case,) = preparation.prepare_campaign(spec, matrix)
    (row,) = preparation.execute_cases(
        case, staggers_m=[0], wind_loads={"wind": [1e4, 2e4, 3e4]}
    )
    assert [row[k][0] for k in ("surge_n", "sway_n", "yaw_nm")] == [1e4, 2e4, 3e4]


def test_csv_failure_preserves_file(tmp_path, monkeypatch):
    path = tmp_path / "previous.csv"
    path.write_text("prior")

    def fail(*args):
        raise OSError("write failed")

    monkeypatch.setattr(csv.DictWriter, "writerows", fail)
    with pytest.raises(OSError):
        ResultExporter([dict(surge=1, sway=2, yaw=3)]).to_csv(path)
    assert path.read_text() == "prior"


def test_parabolic_midship_area():
    # Integral of 1 - (2x/L)² is 2L/3. The volume is Cb L B T.
    a = VesselConfig(length=160, beam=20, draft=8, block_coefficient=0.6)
    b = VesselConfig(length=120, beam=15, draft=6, block_coefficient=0.6)
    assert a.midship_area == pytest.approx(144)
    assert b.midship_area == pytest.approx(81)
    result = PassingShipCalculator(a, b, EnvironmentalConfig()).calculate_forces(48, 0, 4)
    # Report closed form at abeam, I0 = 1/1875 m^-2.
    assert result["sway"] == pytest.approx(1025 * 4**2 * 144 * 81 / (1875 * np.pi))
    a.block_coefficient = 0.8
    with pytest.raises(ValueError, match="midship"):
        _ = a.midship_area


@pytest.mark.parametrize("force", [
    formulations.calculate_surge_force_infinite,
    formulations.calculate_sway_force_infinite,
    formulations.calculate_yaw_moment_infinite,
])
def test_distinct_hull_needs_area(force):
    with pytest.raises(ValueError, match="A2"):
        force(L1=120, A1=72, L2=160, U=4, y=48)


@pytest.mark.parametrize("y", [15, 20])
def test_legacy_hulls_need_clearance(y):
    with pytest.raises(ValueError, match="beam"):
        formulations.calculate_forces_with_depth(
            dict(L=160, B=20, T=8, Cb=0.6), dict(U=4, y=y, x=0)
        )


def test_missing_speed_is_not_stationary():
    hull = dict(L=160, B=20, T=8, Cb=0.6)
    with pytest.raises(ValueError, match="U"):
        formulations.calculate_forces_with_depth(hull, dict(y=48, x=0))
    assert formulations.calculate_forces_with_depth(hull, dict(U=0, y=48, x=0)) == (0, 0, 0)
