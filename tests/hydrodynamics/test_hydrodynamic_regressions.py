"""Synthetic cases for planing motion, RAOs, waves and current loads."""

import copy
import json
import math
from functools import partial
from pathlib import Path

import numpy as np
import pytest
from plotly.graph_objects import Figure

from digitalmodel.hydrodynamics.models import VesselProperties
from digitalmodel.hydrodynamics.planing_hull.solver import (
    PlaningHullGeometry,
    PlaningMotionSolver,
    _harmonics,
    compute_rao,
)
from digitalmodel.hydrodynamics.rao_analysis import RAOAnalysis
from digitalmodel.hydrodynamics.rao_tabulation import reliability, workflow
from digitalmodel.hydrodynamics.river_currents import examples, extremes
from digitalmodel.hydrodynamics.river_currents.profiles import power_law_profile
from digitalmodel.hydrodynamics.river_currents.vessel_forces import current_load
from digitalmodel.hydrodynamics.wave_spectrum.workflow import router
from digitalmodel.hydrodynamics.well_datasets import shear_flow_loader as shear
from tests.hydrodynamics.rao_analysis.test_rao_checks_36 import (
    HEADER,
    _following_row,
    _vessel,
    rc,
)
from tests.hydrodynamics.rao_analysis.test_rao_value_checks_2672 import SEASTATE_KEY

HULL = PlaningHullGeometry(10, 3, 20, 0.545955, 5)


def test_triangular_mass():
    solver = PlaningMotionSolver(HULL)
    mass = 1025 * 0.6 * 10 * 3 * 0.545955 / 2
    assert solver._mass == pytest.approx(mass)
    assert solver._iyy == pytest.approx(mass * 2.5**2)


def test_wagner():
    # Hulin et al. (2022) Eq. 5.2 and derivative of added momentum.
    strip = PlaningMotionSolver(HULL).strip_model
    for duration in [0.05, 0.1]:
        rate = math.pi / (2 * math.tan(math.radians(20)))
        assert strip.half_wetted_beam(1, duration) == pytest.approx(duration * rate)
        assert strip.water_entry_force_per_length(1, duration) == pytest.approx(
            math.pi * 1025 * duration * rate**2
        )


def test_orbital_velocity():
    solver = PlaningMotionSolver(HULL)
    assert solver._wave_vertical_velocity(
        0, math.pi / 4, 1, 0.5, 1 / 9.81, 9.81
    ) == pytest.approx(-0.5)


def test_heave_steady_state():
    # First harmonic of the excitation over one encounter, divided by
    # the magnitude of the damped oscillator dynamic stiffness.
    solver = PlaningMotionSolver(HULL)
    k = 2.75**2 / 9.81
    omega = 2.75 + 10 * k
    amp = 0.05 / k
    phase = np.arange(2048) * 2 * np.pi / 2048
    force = [solver._excitation_forces(p / omega, 10, 2.75, amp, k)[0] for p in phase]
    fundamental = 2 * abs(np.mean(force * np.exp(-1j * phase)))
    m = solver._mass + solver._total_added_mass()[0]
    c, _, b, _ = solver._restoring_coefficients()
    expected = fundamental / math.hypot(c - m * omega**2, b * omega) / amp
    assert compute_rao(HULL, 10, 2.75, 0.05).heave_rao == pytest.approx(
        expected, rel=0.003
    )


def test_aliasing():
    with pytest.raises(ValueError):
        compute_rao(HULL, 16.80938995732242, 4, 0.05, dt=0.1)


def test_degenerate_fit():
    with pytest.raises(ValueError):
        _harmonics(np.zeros(10), np.ones(10), 1)


@pytest.mark.parametrize("omega,duration,dt", [(0, 10, 0.01), (1, -1, 0.01), (1, 1, 0)])
def test_integration_domain(omega, duration, dt):
    with pytest.raises(ValueError):
        PlaningMotionSolver(HULL, dt=dt).integrate(5, omega, 0.05, duration)


def test_boolean_dimension():
    with pytest.raises((TypeError, ValueError)):
        PlaningHullGeometry(10, 3, True, 0.545955, 5)


def test_phase_cutoff():
    vessel = _vessel()
    row = _following_row(30, 30)
    row[4] = 270
    entries = vessel["Draughts"][0]["DisplacementRAOs"]
    entries["RAOs"] = [{"RAODirection": 30, HEADER: [row]}]
    result = rc.check_phases(vessel, body_length_m=100, phase_tolerance_deg=10)
    assert (result["compared"], result["verdict"]) == (5, "implausible")


def test_empty_heading():
    vessel = _vessel()
    vessel["Draughts"][0]["DisplacementRAOs"]["RAOs"][1][HEADER] = []
    with pytest.raises(ValueError):
        rc.check_definitions(vessel)


def test_plot_conventions_and_distinct_paths(monkeypatch, tmp_path):
    vessel = _vessel(
        WavesReferredToBy="frequency (Hz)",
        RAOResponseUnits="radians",
        RAOPhaseUnitsConvention="radians",
    )
    draft = vessel["Draughts"][0]
    row = [0.1] + [0.01, math.pi / 2] * 6
    draft["DisplacementRAOs"]["RAOs"] = [{"RAODirection": 30, HEADER: [row]}]
    vessel["Draughts"].append(dict(copy.deepcopy(draft), Name="E"))
    plots = {}
    monkeypatch.setattr(
        Figure, "write_html", lambda fig, path: plots.update({path: fig})
    )
    analysis = RAOAnalysis()
    analysis.cfg = {
        "Analysis": {
            "result_folder": str(tmp_path) + "/",
            "file_name_for_overwrite": "sample",
        },
        "rao_plot": {"displacement": {"xaxis_range": [9, 11], "RAODirections": []}},
    }
    analysis.plot_single_vessel_data(
        [vessel], {"vessel_name": vessel["Name"], "draughts": []}
    )
    assert len(plots) == 4
    for path, figure in plots.items():
        trace = figure.data[4]
        assert list(trace.x) == [10]
        assert trace.y[0] == pytest.approx(
            math.degrees(0.01) if "amp" in Path(path).stem.split("_") else 90
        )


@pytest.mark.parametrize("mode", ["direct", "filter", "assess"])
def test_seastate(monkeypatch, tmp_path, mode):
    rows = [[0, 8, x] + [0] * 10 for x in (0, 9)]
    data = [{"Draughts": [{"SeaStateRAOs": {SEASTATE_KEY: rows}}]}]
    settings = dict(cog=dict(x=0, y=0), l=10, w=10, beyond_boundary=0)
    path = tmp_path / "input.yml"
    path.touch()
    analysis = RAOAnalysis()
    analysis.cfg = dict(
        Files=[dict(Name=str(path))],
        operation=mode + "_orcaflex_seastate_raos",
        rao_plot=dict(seastate=dict(flag=True, filter=settings)),
    )
    monkeypatch.setattr(analysis, "read_vessel_data_from_file", lambda path: data)
    captured = []
    monkeypatch.setattr(
        analysis,
        "write_filtered_orcaflex_seastate_rao_file",
        lambda path, kept, filtered: captured.extend(kept),
    )
    if mode == "direct":
        captured, _ = analysis.filter_orcaflex_seastate_raos(data)
    elif mode == "filter":
        captured, _ = analysis.router(analysis.cfg)
    else:
        analysis.router(analysis.cfg)
    assert captured == rows[:1]
    assert data[0]["Draughts"][0]["SeaStateRAOs"][SEASTATE_KEY] == rows


@pytest.mark.parametrize(
    "field,value", [("amplitudes", -0.8), ("amplitudes", False), ("phases_deg", True)]
)
def test_invalid_rao_cells(field, value):
    db = dict(
        periods_s=[10],
        headings_deg=[30],
        amplitudes=[[[1] * 6]],
        phases_deg=[[[0] * 6]],
    )
    db[field][0][0][2] = value
    with pytest.raises(ValueError):
        workflow._rao_data({"rao_database": db})


def test_boolean_frequency():
    with pytest.raises(ValueError):
        reliability._positive_frequency(np.bool_(True))


@pytest.mark.parametrize("depth,density", [(20, 1000), (10, True)])
def test_tow_screen(depth, density):
    barge = VesselProperties("generic", 60, 10, 2, 500)
    profile = partial(power_law_profile, total_depth=depth, surface_velocity=2)
    with pytest.raises(ValueError):
        current_load(barge, profile, 10, profile_depth=10, water_density=density)


@pytest.mark.parametrize("discharge", [1000, 0])
def test_tow_advice(discharge):
    data = json.loads(
        (
            Path(__file__).resolve().parents[2]
            / "examples/hydrodynamics/river_currents/basis.json"
        ).read_text()
    )
    data["towing"].update(
        discharge_m3_s=discharge,
        depth_m=10,
        bank_retardation=0.4,
        length_m=60,
        available_pull_N=30000,
    )
    result = examples.compute(data)
    tow = result["towing"]
    assert tow["assessment"]["required_bollard_pull_N"] == pytest.approx(
        25387.87 if discharge else 0, abs=0.01
    )
    html = examples.render(data, result)
    assert "More nominal pull" not in html
    if not discharge:
        assert tow["surge_reduction_percent"] is None and "undefined" in html


@pytest.mark.parametrize("values", ["123", b"123", [1, 2, True, 4]])
def test_maxima(values):
    with pytest.raises((TypeError, ValueError)):
        extremes.fit_gumbel(values)


@pytest.mark.parametrize("height", [True, 4])
def test_coverage(tmp_path, height):
    grid = dict(start=0.02, stop=0.5, num=25, units="hz")
    cfg = dict(
        wave_spectrum=dict(
            spectrum="jonswap",
            Hs=height,
            Tp=10,
            gamma=3.3,
            output_dir=str(tmp_path),
            frequency_grid=grid,
        )
    )
    if height is True:
        with pytest.raises(ValueError):
            router(cfg)
    else:
        # Unscaled JONSWAP, integrated on 100001 points to 50 peak frequencies.
        assert router(cfg)["wave_spectrum"]["band_energy_fraction"] == pytest.approx(
            0.99869, abs=1e-5
        )


def test_well_api(monkeypatch):
    # The Well API: one time, two spatial axes, scalar channels then vector.
    x, y = np.mgrid[0:1:0.25, 0:2:0.4]

    def dataset(*, well_base_path, well_dataset_name, well_split_name):
        assert (well_base_path, well_dataset_name, well_split_name) == (
            "data",
            "shear_flow",
            "train",
        )
        return [
            dict(
                input_fields=np.stack([0 * x, 0 * x, 2 * y, 5 * x], axis=-1)[None],
                space_grid=np.stack([x, y], axis=-1),
            )
        ]

    monkeypatch.setattr(shear, "WELL_AVAILABLE", True)
    monkeypatch.setattr(shear, "WellDataset", dataset)
    (sample,) = shear.ShearFlowLoader("train", "data").stream_sample(1)
    np.testing.assert_allclose(sample["velocity"], [2 * y, 5 * x])
    np.testing.assert_allclose(sample["vorticity"], 3)
