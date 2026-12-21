"""Fail-closed regressions for the last open findings of issue #4979.

D1-14, D2-16 and the LOW findings D1-18 to D1-21 and D2-24. Each test uses a
small synthetic input. No licensed solver is used.
"""

from __future__ import annotations

import json
from copy import deepcopy

import numpy as np
import pytest
import yaml

from digitalmodel.hydrodynamics.diffraction import benchmark_correlation
from digitalmodel.hydrodynamics.diffraction import wamit_l00_validation as l00
from digitalmodel.hydrodynamics.diffraction.benchmark_helpers import (
    generate_dof_observations,
)
from digitalmodel.hydrodynamics.diffraction.benchmark_plotter import BenchmarkPlotter
from digitalmodel.hydrodynamics.diffraction.benchmark_runner import (
    BenchmarkConfig,
    BenchmarkRunner,
)
from digitalmodel.hydrodynamics.diffraction.comparison_framework import (
    DiffractionComparator,
)
from digitalmodel.hydrodynamics.diffraction.cross_solver_acceptance import (
    Category,
    ConvergenceEvidence,
    Criterion,
    Verdict,
    evaluate,
)
from digitalmodel.hydrodynamics.diffraction.input_schemas import DiffractionSpec
from digitalmodel.hydrodynamics.diffraction.mesh_packaging import package_spec_meshes
from digitalmodel.hydrodynamics.diffraction.multi_solver_comparator import (
    MultiSolverComparator,
)
from digitalmodel.hydrodynamics.diffraction.quality_gates import run_mesh_quality_gate
from digitalmodel.hydrodynamics.diffraction.report_builders_hydrostatics import (
    _build_stability_html,
)
from digitalmodel.hydrodynamics.diffraction.report_computations import (
    compute_radii_of_gyration,
)
from digitalmodel.hydrodynamics.diffraction.report_data_models import (
    DiffractionReportData,
)

from .test_benchmark_correlation import _make_benchmark_report
from .test_fail_open_pro05_d2 import _results
from .test_mesh_packaging import _spec_data
from .test_report_computations import _make_hydrostatic

NAN = float("nan")
INF = float("inf")


# ---- D1-14: phase commentary without amplitudes ----


@pytest.mark.parametrize(
    "observe", [generate_dof_observations, BenchmarkPlotter._generate_dof_observations]
)
@pytest.mark.parametrize(
    "amplitudes",
    [
        {},
        {"magnitude_at_max_phase_diff": 0.001},
        {"peak_magnitude": 5.0},
        {"magnitude_at_max_phase_diff": NAN, "peak_magnitude": 5.0},
    ],
)
def test_d1_14_phase_difference_is_not_dismissed_without_amplitudes(observe, amplitudes):
    text = observe("Roll", "FULL", 0.9995, 0.99, 0.01, 150.0, "deg/m", **amplitudes)
    assert "ignored" not in text and "insignificant" not in text
    assert "150.0" in text and "not evaluated" in text


@pytest.mark.parametrize("position", range(4))
def test_d1_14_non_finite_input_gives_no_agreement_text(position):
    values = [0.9995, 0.99, 0.01, 5.0]
    values[position] = NAN
    text = generate_dof_observations("Roll", "FULL", *values, "deg/m")
    assert "not evaluated" in text
    assert "agreement" not in text and "identical" not in text


# ---- D2-16: radii of gyration ----


@pytest.mark.parametrize("inertia", [-5.0, 0.0, NAN, INF])
def test_d2_16_invalid_inertia_has_no_radius(inertia):
    hydrostatics = _make_hydrostatic(r_yy=20.0)
    hydrostatics.inertia_matrix[3][3] = inertia
    radii = compute_radii_of_gyration(hydrostatics)
    assert radii["r_xx"] is None
    assert radii["r_yy"] == pytest.approx(20.0)
    page = _build_stability_html(
        DiffractionReportData(
            vessel_name="v", hydrostatics=hydrostatics, radii_of_gyration=radii
        )
    )
    assert "<td>r_xx (roll)</td><td>Not evaluated" in page
    assert "<td>r_yy (pitch)</td><td>20.0000 m</td>" in page


@pytest.mark.parametrize("mass", [0.0, -1.0, NAN, INF])
def test_d2_16_invalid_mass_has_no_radius(mass):
    hydrostatics = _make_hydrostatic()
    hydrostatics.mass = mass
    radii = compute_radii_of_gyration(hydrostatics)
    assert radii == {"r_xx": None, "r_yy": None, "r_zz": None}


# ---- D1-18: acceptance inputs ----


@pytest.mark.parametrize("flag", ["no", 1, None, np.bool_(True)])
def test_d1_18_comparable_must_be_a_bool(flag):
    with pytest.raises(ValueError, match="comparable"):
        ConvergenceEvidence(comparable=flag, basis="")


@pytest.mark.parametrize("threshold", [INF, NAN, 0.0, -0.1, 1.0, 5.0, True, "0.05"])
def test_d1_18_threshold_must_be_a_fraction(threshold):
    with pytest.raises(ValueError, match="threshold"):
        Criterion(threshold, "n", "r")


def test_d1_18_valid_custom_criterion_still_judges():
    criteria = {Category.HYDROSTATICS: Criterion(0.02, "n", "r")}
    evidence = ConvergenceEvidence(True, "study")
    assert evaluate(Category.HYDROSTATICS, 0.02, evidence, criteria).verdict is Verdict.PASS
    assert evaluate(Category.HYDROSTATICS, 0.03, evidence, criteria).verdict is Verdict.FAIL


# ---- D1-19: maximum deviation when nothing was compared ----


def _dense(fill=None):
    """80 frequencies, enough for the sampling rule of the comparator."""
    return _results(mat_fill=fill, nf=80)


def _legacy_export(first, second, tmp_path):
    comparator = DiffractionComparator(first, second)
    target = tmp_path / "comparison.json"
    comparator.export_report(target)
    return comparator.generate_report(), json.loads(target.read_text())


@pytest.mark.parametrize("fill", [NAN, 0.0])
def test_d1_19_no_compared_cell_has_no_maximum_deviation(tmp_path, fill):
    first = _dense(fill)
    report, data = _legacy_export(first, deepcopy(first), tmp_path)
    for name, label in (("added_mass", "added mass"), ("damping", "damping")):
        exported = data[f"{name}_comparison"]
        assert exported["max_deviation"] is None
        assert exported["max_deviation_frequency"] is None
        assert exported["max_deviation_element"] is None
        assert exported["evaluated_cells"] == 0
        assert any(f"Maximum {label} deviation: not evaluated" in n for n in report.notes)


def test_d1_19_identical_matrices_keep_a_measured_zero(tmp_path):
    first = _dense()
    report, data = _legacy_export(first, deepcopy(first), tmp_path)
    assert data["added_mass_comparison"]["max_deviation"] == 0.0
    # Only the six diagonal cells of the synthetic matrix are not zero.
    assert data["added_mass_comparison"]["evaluated_cells"] == 6
    assert any("from 6 of 36 cells" in n for n in report.notes)


def test_d1_19_constant_cell_with_a_difference_is_still_reported(tmp_path):
    """No correlation exists for a constant, but the 4.0 difference is real."""
    _, data = _legacy_export(_dense(1.0), _dense(5.0), tmp_path)
    assert data["added_mass_comparison"]["max_deviation"] == pytest.approx(4.0)


# ---- D1-20: heatmap coverage ----


def _heatmap_cell(report, tmp_path, monkeypatch):
    figures = []
    monkeypatch.setattr(
        benchmark_correlation, "save_figure", lambda figure, *a, **k: figures.append(figure)
    )
    benchmark_correlation.plot_pairwise_correlation_heatmap(report, tmp_path)
    trace = figures[0].data[0]
    return trace.z[0][1], trace.text[0][1]


def _drop(report, quality, count):
    pair = next(iter(report.pairwise_results.values()))
    for comparison in list(pair.rao_comparisons.values())[:count]:
        comparison.magnitude_stats.correlation = None
        comparison.magnitude_stats.quality = quality
    return report


def test_d1_20_refused_dofs_leave_the_cell_without_colour(tmp_path, monkeypatch):
    report = _drop(_make_benchmark_report(correlation=0.999), "INSUFFICIENT_DATA", 5)
    value, label = _heatmap_cell(report, tmp_path, monkeypatch)
    assert value is None
    assert "Partial (1/6 DOF)" in label and "0.999" in label


def test_d1_20_missing_dof_is_partial(tmp_path, monkeypatch):
    report = _make_benchmark_report()
    next(iter(report.pairwise_results.values())).rao_comparisons.pop("yaw")
    value, label = _heatmap_cell(report, tmp_path, monkeypatch)
    assert value is None and "Partial (5/6 DOF)" in label


def test_d1_20_null_response_is_counted_but_not_a_refusal(tmp_path, monkeypatch):
    report = _drop(_make_benchmark_report(), "NULL_RESPONSE", 2)
    value, label = _heatmap_cell(report, tmp_path, monkeypatch)
    assert value == pytest.approx(0.99) and label == "0.990 (4/6 DOF)"


# ---- D1-21: hydro_data.yml ----


def _hydro_data(results, tmp_path):
    report = MultiSolverComparator(results).generate_report()
    runner = BenchmarkRunner(BenchmarkConfig(output_dir=tmp_path))
    return yaml.safe_load(runner._generate_hydro_data_yaml(results, report).read_text())


def test_d1_21_infinite_depth_is_written_as_text(tmp_path):
    first, second = _results(), _results()
    first.water_depth = INF
    data = _hydro_data({"first": first, "second": second}, tmp_path)
    assert data["solvers"]["first"]["water_depth"] == "infinite"
    assert data["solvers"]["second"]["water_depth"] == 100.0


def test_d1_21_different_grids_are_written_for_each_solver(tmp_path):
    data = _hydro_data({"first": _results(nf=25), "second": _results(nf=30)}, tmp_path)
    assert data["grid"] is None
    for name, count in (("first", 25), ("second", 30)):
        entry = data["solvers"][name]
        assert len(entry["grid"]["frequencies_rad_s"]) == count
        assert len(entry["raos"]["heave"]["magnitude"]) == count


def test_d1_21_shared_grid_stays_at_the_top(tmp_path):
    data = _hydro_data({"first": _results(), "second": _results()}, tmp_path)
    assert len(data["grid"]["frequencies_rad_s"]) == 25
    assert "grid" not in data["solvers"]["first"]


# ---- D2-24: glue paths ----


@pytest.mark.parametrize("name", ["hull.pnl", "hull.msh", "hull"])
def test_d2_24_unknown_panel_format_fails_the_gate(tmp_path, name):
    path = tmp_path / name
    path.write_text("panels")
    result = run_mesh_quality_gate(path)
    assert result.status == "FAIL"
    assert name in result.blocking[0]


def test_d2_24_control_surface_is_skipped(tmp_path):
    path = tmp_path / "cs.csf"
    path.write_text("csf")
    assert run_mesh_quality_gate(path).status == "SKIPPED"


@pytest.mark.parametrize("quality_gates", [True, False])
def test_d2_24_missing_mesh_is_not_packaged(tmp_path, quality_gates):
    spec = DiffractionSpec.model_validate(_spec_data(mesh_file="absent.gdf"))
    out = tmp_path / "out"
    with pytest.raises(FileNotFoundError, match="TestVessel.*absent.gdf"):
        package_spec_meshes(spec, out, spec_dir=tmp_path, quality_gates=quality_gates)
    assert not out.exists()


@pytest.mark.parametrize("content", ["a: [1, 2", "status: populated\n"])
def test_d2_24_unreadable_reference_is_named(tmp_path, content):
    case = tmp_path / "2.1"
    case.mkdir()
    (case / "spec.yml").write_text("x: 1\n")
    (case / "reference_data.yaml").write_text(content)
    with pytest.raises(ValueError, match="reference_data.yaml could not be read"):
        l00.load_reference(case)

    def run(answer):
        return l00.run_l00_validation(
            tmp_path, tmp_path / "out", ["2.1"],
            solve=lambda specs, out: {str(p): answer for p in specs},
        )[0]

    result = run(_results())
    assert result.status == l00.NOT_ESTABLISHED
    assert "could not be read" in result.note and "not available" not in result.note
    assert run(None).status == l00.NOT_RUN


def test_d2_24_absent_or_template_reference_is_still_none(tmp_path):
    assert l00.load_reference(tmp_path) is None
    (tmp_path / "reference_data.yaml").write_text("status: template\n")
    assert l00.load_reference(tmp_path) is None
