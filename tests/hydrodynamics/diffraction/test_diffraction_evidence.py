"""Regression cases for incomplete, incompatible and nonphysical evidence."""
from copy import deepcopy
import json
from types import SimpleNamespace
from unittest.mock import Mock

import numpy as np
import pytest
import yaml

from digitalmodel.hydrodynamics.diffraction import (
    cross_solver_acceptance as acceptance,
    diffraction_cli,
    diffraction_scorer,
    diffraction_units as units,
    equilibrium_checks as equilibrium,
    fleet_decks,
)
from digitalmodel.hydrodynamics.diffraction.benchmark_runner import BenchmarkConfig, BenchmarkRunner
from digitalmodel.hydrodynamics.diffraction.benchmark_verdict import derive_status
from digitalmodel.hydrodynamics.diffraction.convergence_compare import compare_mesh_variants
from digitalmodel.hydrodynamics.diffraction.output_schemas import DOF, HydrostaticResults
from digitalmodel.marine_ops.vessel_db.loader import Record


@pytest.fixture
def runner(tmp_path):
    return BenchmarkRunner(BenchmarkConfig(
        output_dir=tmp_path, solver_relative_uncertainty=0.025,
        response_absolute_resolution=1e-10, minimum_explained_variance=0.9801,
        comparison_justification="Two 2.5% shares for a synthetic response",
    ))


@pytest.mark.parametrize("field", [
    "solver_relative_uncertainty", "response_absolute_resolution", "minimum_explained_variance",
])
def test_boolean_budget(field):
    with pytest.raises(ValueError, match=field):
        BenchmarkConfig(**{field: True})


def test_opposite_response(runner, two_identical_results):
    for dof in DOF:
        component = getattr(two_identical_results["SolverB"].raos, dof.name.lower())
        component.magnitude *= 1.01
        component.phase += 180
    report = runner._compare(two_identical_results)
    pair = next(iter(report.pairwise_results.values()))
    # RMS of opposite phasors, normalized by the pooled RMS amplitude.
    expected = 2.01 / np.sqrt((1 + 1.01**2) / 2)
    roll = pair.rao_comparisons["roll"]
    assert roll.relative_rms_error == pytest.approx(0.0099501256)
    assert roll.complex_relative_rms_error == pytest.approx(expected)
    assert pair.overall_agreement == "POOR"
    assert report.overall_consensus != "FULL"


def test_null_response_complex_error(runner, two_identical_results):
    runner.config.response_absolute_resolution = 0.001
    for i, result in enumerate(two_identical_results.values()):
        heave = result.raos.heave
        heave.magnitude.fill(0.0015)
        heave.phase = np.full(heave.phase.shape, i * 180, dtype=np.int32)
    report = runner._compare(two_identical_results)
    data = json.loads(runner._generate_json_report(report).read_text())
    pair = next(iter(data["pairwise_results"].values()))
    row = pair["rao_comparisons"]["heave"]
    assert row["phase_quality"] == "NULL_RESPONSE"
    # Opposite phasors differ by 0.003. The pair floor is 2 x 0.001.
    assert row["complex_relative_rms_error"] == pytest.approx(1.5)


@pytest.mark.parametrize("field", ["phase", "magnitude"])
def test_invalid_response_samples(runner, two_identical_results, field):
    heave = two_identical_results["SolverB"].raos.heave
    original = getattr(heave, field)
    for value in (True, np.bool_(False), np.timedelta64(1, "s"), np.datetime64("2025-01-01"),
                  1 + 0j, "bad", None, np.nan, np.ma.masked):
        samples = np.ma.array(original) if value is np.ma.masked else original.astype(object)
        samples[:, 0] = value
        setattr(heave, field, samples)
        report = runner._compare(two_identical_results)
        pair = next(iter(report.pairwise_results.values()))
        assert pair.rao_comparisons["heave"].complex_relative_rms_error is None, value
        assert report.overall_consensus != "FULL"


def test_masked_response_axis(runner, two_identical_results):
    axis = two_identical_results["SolverA"].raos.heave.frequencies
    axis.values = np.ma.array(axis.values)
    axis.values[0] = np.ma.masked
    report = runner._compare(two_identical_results)
    pair = next(iter(report.pairwise_results.values()))
    assert pair.rao_comparisons["heave"].complex_relative_rms_error is None
    assert report.overall_consensus != "FULL"


@pytest.mark.parametrize("field,value", [
    ("phase", np.nan), ("magnitude", np.nan), ("phase", None),
    ("phase", np.ma.masked), ("magnitude", np.bool_(True)),
])
def test_refused_response_reports(runner, two_identical_results, field, value):
    runner.config.dry_run = True
    roll = two_identical_results["SolverB"].raos.roll
    samples = getattr(roll, field)
    samples = np.ma.array(samples) if value is np.ma.masked else samples.astype(object)
    samples[:, 0] = value
    setattr(roll, field, samples)
    result = runner.run_from_results(two_identical_results)
    assert result.success, result.error_message
    report = json.loads(result.report_json_path.read_text())
    assert report["comparison_status"] == "REFUSED"
    pair = next(iter(report["pairwise_results"].values()))
    assert pair["rao_comparisons"]["roll"]["complex_relative_rms_error"] is None
    assert "REFUSED" in result.report_html_path.read_text()
    data = yaml.safe_load(result.hydro_data_yaml_path.read_text())
    solver = data["solvers"]["SolverB"]
    key = "phase_deg" if field == "phase" else field
    rows = solver["raos"]["roll"][key]
    assert all(row[0] is None and row[1] is not None for row in rows)
    assert solver["raw_data_refusals"] == [
        f"roll.{key}:{i},0" for i in range(len(samples))
    ]


@pytest.mark.parametrize("label", ["added_mass", "damping"])
@pytest.mark.parametrize("invalid", ["nan", "complex", "timedelta"])
def test_refused_sample_frequency_reports(runner, two_identical_results, label, invalid):
    runner.config.dry_run = True
    group = getattr(two_identical_results["SolverB"], label)
    sample = group.matrices[0]
    sample.frequency = {"nan": np.nan, "complex": complex(sample.frequency),
                        "timedelta": np.timedelta64(1, "s")}[invalid]
    result = runner.run_from_results(two_identical_results)
    assert result.success, result.error_message
    assert result.report.comparison_status == "REFUSED"
    assert result.report_json_path.is_file() and result.report_html_path.is_file()
    data = yaml.safe_load(result.hydro_data_yaml_path.read_text())
    solver = data["solvers"]["SolverB"]
    assert solver[f"{label}_frequencies_rad_s"] == [
        None, *(round(m.frequency, 6) for m in group.matrices[1:])
    ]
    assert solver["raw_data_refusals"] == [f"{label}.frequency:0"]


@pytest.mark.parametrize("field", ["frequency", "matrix", "axis", "count"])
def test_matrix_inputs_before_coercion(two_identical_results, field):
    from digitalmodel.hydrodynamics.diffraction.benchmark_abscissa import AbscissaOrderError
    from digitalmodel.hydrodynamics.diffraction.benchmark_matrix_alignment import _matrix_samples

    group = two_identical_results["SolverA"].added_mass
    axis = group.frequencies
    axis.values = np.arange(1, len(group.matrices) + 1, dtype=np.int32)
    axis.count = np.int32(len(axis.values))
    for matrix, frequency in zip(group.matrices, axis.values):
        matrix.frequency = frequency
    np.testing.assert_array_equal(_matrix_samples(group)[0], axis.values)
    for bad in (True, np.bool_(True), np.timedelta64(1, "s"), np.datetime64("2025-01-01"),
                1 + 0j, "bad", None, np.nan, np.ma.masked):
        if field == "frequency":
            group.matrices[0].frequency = bad
        elif field == "matrix":
            group.matrices[0].matrix = np.full((6, 6), 1, dtype=object)
            group.matrices[0].matrix[0, 0] = bad
        elif field == "axis":
            axis.values = np.arange(1, len(group.matrices) + 1, dtype=object)
            axis.values[0] = bad
        else:
            axis.count = complex(len(axis.values)) if isinstance(bad, complex) else bad
        with pytest.raises(AbscissaOrderError):
            _matrix_samples(group)


def _convention_pair(results, phase_b_sign):
    results["SolverA"].phase_convention = "iso_lead"
    results["SolverB"].phase_convention = "orcina_lag"
    for dof in DOF:
        a = getattr(results["SolverA"].raos, dof.name.lower())
        b = getattr(results["SolverB"].raos, dof.name.lower())
        a.phase = np.broadcast_to(np.linspace(89.0, 91.0, a.phase.shape[0])[:, None], a.phase.shape).copy()
        b.phase = phase_b_sign * a.phase


def test_phase_convention_same_angles(runner, two_identical_results):
    _convention_pair(two_identical_results, 1.0)
    report = runner._compare(two_identical_results)
    pair = next(iter(report.pairwise_results.values()))
    roll_a = two_identical_results["SolverA"].raos.roll
    # The same lead and lag angles are conjugate phasors.
    lead = roll_a.magnitude * np.exp(1j * np.deg2rad(roll_a.phase))
    lag_as_lead = roll_a.magnitude * np.exp(-1j * np.deg2rad(roll_a.phase))
    expected = np.sqrt(np.mean(np.abs(lead - lag_as_lead) ** 2)) / np.sqrt(
        (np.mean(np.abs(lead) ** 2) + np.mean(np.abs(lag_as_lead) ** 2)) / 2)
    assert expected > 1.99
    assert pair.rao_comparisons["roll"].complex_relative_rms_error == pytest.approx(expected, rel=1e-9)
    assert report.overall_consensus != "FULL"


def test_phase_convention_negated_angles(runner, two_identical_results):
    _convention_pair(two_identical_results, -1.0)
    report = runner._compare(two_identical_results)
    pair = next(iter(report.pairwise_results.values()))
    assert pair.rao_comparisons["roll"].complex_relative_rms_error == pytest.approx(0.0, abs=1e-12)
    assert report.overall_consensus == "FULL"


def test_phase_convention_unknown_refused(runner, two_identical_results):
    two_identical_results["SolverA"].phase_convention = "iso_lead"
    two_identical_results["SolverB"].phase_convention = "unknown"
    report = runner._compare(two_identical_results)
    roll = next(iter(report.pairwise_results.values())).rao_comparisons["roll"]
    assert roll.refusal_reason.startswith("PHASE_CONVENTION")
    assert roll.complex_relative_rms_error is None
    assert report.overall_consensus != "FULL"


def test_matrix_axes(runner, two_identical_results):
    a = two_identical_results["SolverA"]
    for group, start in [(a.added_mass, 0.8), (a.damping, 0.9)]:
        axis = group.frequencies
        axis.values = np.geomspace(start, 2, axis.count)
        axis.periods = 2 * np.pi / axis.values
        axis.min_freq, axis.max_freq = start, 2
        for m, w in zip(group.matrices, axis.values):
            m.frequency = float(w)
            m.matrix[0, 0] = 1000 * w
    report = runner._compare(two_identical_results)
    data = yaml.safe_load(runner._generate_hydro_data_yaml(two_identical_results, report).read_text())
    result = data["solvers"]["SolverA"]
    assert result["added_mass_frequencies_rad_s"][0] == 0.8
    assert result["added_mass"][0][0][0] == 800
    assert result["damping_frequencies_rad_s"][0] == 0.9


def test_unavailable_errors(runner, two_identical_results):
    for scale, result in enumerate(two_identical_results.values(), 1):
        c = result.raos.heave
        axis = c.frequencies
        axis.values = np.array([1, 1.05, 1.1, 1.15])
        axis.periods = 2 * np.pi / axis.values
        axis.min_freq, axis.max_freq, axis.count = 1, 1.15, 4
        c.phase = c.phase[:4]
        c.magnitude = scale * axis.values[:, None] * np.ones_like(c.phase)
    report = runner._compare(two_identical_results)
    key = next(iter(report.pairwise_results))
    data = yaml.safe_load(runner._generate_hydro_data_yaml(two_identical_results, report).read_text())
    row = data["comparison"][key]["rao_correlations"]["heave"]
    assert row["magnitude_quality"] == "INSUFFICIENT_SAMPLING"
    assert row["max_magnitude_diff"] is row["max_phase_diff_deg"] is row["magnitude_rms"] is None
    assert "<td>unavailable</td><td>unavailable</td>" in runner._build_benchmark_executive_html(report)


@pytest.mark.parametrize("depth", [0, -1, None])
def test_benchmark_depth(runner, two_identical_results, depth):
    report = runner._compare(two_identical_results)
    for result in two_identical_results.values():
        result.water_depth = depth
    with pytest.raises(ValueError, match="water depth"):
        runner._compare(two_identical_results)
    with pytest.raises(ValueError, match="water depth"):
        runner._generate_hydro_data_yaml(two_identical_results, report)


def test_missing_source(mock_diffraction_results):
    matrices = mock_diffraction_results.added_mass.matrices[:2]
    matrices[0].source, matrices[1].source = "solver", None
    verdict = derive_status(matrices=matrices, correlation=0.995, quality="COMPARED", consensus="FULL")
    assert verdict.status == "suspect" and "unknown" in verdict.reason


def test_masked_sample(mock_diffraction_results):
    a = mock_diffraction_results
    b = deepcopy(a)
    a.raos.heave.magnitude = np.ma.array(a.raos.heave.magnitude)
    a.raos.heave.magnitude[0, 0] = np.ma.masked
    with pytest.raises(ValueError, match="masked"):
        compare_mesh_variants([("a", a), ("b", b)])


@pytest.mark.parametrize("mass, volume", [(-10250, 10), (10250, 0)])
def test_hydrostatic_convergence(mock_diffraction_results, mass, volume):
    a = mock_diffraction_results
    a.hydrostatics = HydrostaticResults(a.vessel_name, volume, mass, [0]*3, [0]*3, 1, np.eye(6))
    with pytest.raises(ValueError, match="positive"):
        compare_mesh_variants([("a", a), ("b", deepcopy(a))])


@pytest.mark.parametrize("field", ["difference", "residual_a", "residual_b", "fraction"])
def test_acceptance_boolean(field):
    category = acceptance.Category.ADDED_MASS
    args = dict(residual_a=0.04, residual_b=0.03, category=category, basis="grid study")
    if field == "difference":
        convergence = acceptance.convergence_from_self_study(**args)
        with pytest.raises(ValueError):
            acceptance.evaluate(category, False, convergence, irregular_frequencies_removed=True)
    else:
        args[field] = True
        with pytest.raises(ValueError):
            acceptance.convergence_from_self_study(**args)


def test_fleet_collision(tmp_path, monkeypatch):
    records = [
        Record(name="Synthetic " + suffix, scope="floating", layer="particulars",
               vessel_type="spar", raw_fields=dict(loa_m=80, beam_m=30, draft_m=draft))
        for suffix, draft in [("Ⅰ", 20), ("Ⅱ", 25)]
    ]
    monkeypatch.setattr(fleet_decks, "iter_fleet_records", lambda scopes: records)
    with pytest.raises(ValueError, match="duplicate"):
        fleet_decks.generate_fleet_decks(tmp_path)
    assert not list(tmp_path.iterdir())


def test_scorer_mapping():
    with pytest.raises(ValueError, match="sequence"):
        diffraction_scorer.validate_result(dict(
            solver="a", periods_s=[5, 10], headings_deg=[0],
            added_mass={"heave": {5: 100000, 10: 200000}},
        ))


def test_mass_tolerance():
    with pytest.raises(ValueError):
        equilibrium.check_mass_displacement(1500000, 1000, 1025, True)


@pytest.mark.parametrize("forces", ["100", b"100", {1: 0, 2: 0, 3: 0}, np.array([100+900j, 0, 0])])
def test_force_vector(forces):
    with pytest.raises(ValueError):
        equilibrium.check_force_balance(forces, [100, 0, 0], 0, 0)


@pytest.mark.parametrize("convert", [units.rad_per_s_to_period_s, units.period_s_to_rad_per_s])
def test_reciprocal_limit(convert):
    assert convert(0.0) == np.inf
    np.testing.assert_allclose(convert(np.array([-0.0, 2, np.inf])), [np.inf, np.pi, 0])


@pytest.mark.parametrize("value", [True, np.array([True, False])])
def test_density_boolean(value):
    with pytest.raises(ValueError):
        units.density_t_m3_to_kg_m3(value)


@pytest.mark.parametrize("dry, phase, method", [
    (True, None, "_phase1_setup_validation"), (False, "setup", "_phase1_setup_validation"),
    (False, "process", "_phase3_results_processing"), (False, None, "run_complete_workflow"),
])
def test_workflow_routes(monkeypatch, tmp_path, dry, phase, method):
    from importlib import import_module
    orchestrator = import_module("digitalmodel.orcawave.diffraction.orchestrator")
    factory = Mock()
    monkeypatch.setattr(orchestrator, "OrcaWaveOrchestrator", factory)
    args = SimpleNamespace(list_vessels=False, config=None, vessel="synthetic",
                           verbose=False, dry_run=dry, phase=phase)
    workflow = factory.return_value
    workflow.vessel_name = "synthetic"
    workflow.results_dir = tmp_path
    (tmp_path / "synthetic").mkdir()
    diffraction_cli.run_orcawave(args)
    assert [call[0] for call in workflow.method_calls] == [method]
    getattr(workflow, method).return_value = False
    with pytest.raises(SystemExit) as error:
        diffraction_cli.run_orcawave(args)
    assert error.value.code == 1


@pytest.mark.parametrize("deliverable", [None, "Test_vessel_type.yml"])
def test_standalone_package(monkeypatch, tmp_path, capsys, deliverable):
    from importlib import import_module
    module = import_module("digitalmodel.orcawave.diffraction.orchestrator")
    real = module.OrcaWaveOrchestrator

    def factory(**kwargs):
        workflow = real(**kwargs)
        workflow.results_dir = tmp_path / "results"
        return workflow

    monkeypatch.setattr(module, "OrcaWaveOrchestrator", factory)
    vessel = tmp_path / "results" / "Test"
    vessel.mkdir(parents=True)
    if deliverable:
        (vessel / deliverable).write_text("VesselTypes: []\n")
    config = tmp_path / "config.yml"
    config.write_text("analysis: {vessel: {name: Test}}\n")
    args = SimpleNamespace(list_vessels=False, config=str(config), vessel=None,
                           verbose=False, dry_run=False, phase="package")
    if deliverable is None:
        with pytest.raises(SystemExit) as error:
            diffraction_cli.run_orcawave(args)
        assert error.value.code == 1
        assert "no deliverables" in capsys.readouterr().out
        assert not list(vessel.glob("Test_package_*"))
    else:
        diffraction_cli.run_orcawave(args)
        (package,) = vessel.glob("Test_package_*")
        assert sorted(p.name for p in package.iterdir()) == ["README.md", deliverable]


def test_complex_error_by_heading(runner, two_identical_results):
    a, b = two_identical_results.values()
    a.phase_convention = b.phase_convention = "iso_lead"
    roll = b.raos.roll
    roll.headings.values = roll.headings.values[::-1].astype(np.int32)
    z = roll.magnitude * np.exp(1j * np.deg2rad(roll.phase))
    expected = np.linalg.norm(z - z[:, ::-1]) / np.linalg.norm(z)
    report = runner._compare(two_identical_results)
    pair = next(iter(report.pairwise_results.values()))
    assert pair.rao_comparisons["roll"].complex_relative_rms_error == pytest.approx(expected)
    assert report.overall_consensus != "FULL"


@pytest.mark.parametrize("unit", ["rad/m", "Hz"])
def test_complex_error_refuses_units(runner, two_identical_results, unit):
    a, b = two_identical_results.values()
    a.phase_convention = b.phase_convention = "iso_lead"
    roll = b.raos.roll
    if unit == "Hz":
        roll.frequencies.unit = unit
        roll.frequencies.periods = 1 / roll.frequencies.values
    else:
        roll.unit = unit
        for result in (a, b):
            result.raos.roll.magnitude *= 0.03
    report = runner._compare(two_identical_results)
    pair = next(iter(report.pairwise_results.values()))
    assert pair.rao_comparisons["roll"].complex_relative_rms_error is None
    assert report.overall_consensus != "FULL"


@pytest.mark.parametrize("label", ["added_mass", "damping"])
def test_export_refuses_hz(runner, two_identical_results, label):
    group = getattr(two_identical_results["SolverB"], label)
    axis = group.frequencies
    axis.unit = "Hz"
    axis.min_freq, axis.max_freq = 0.1, 0.3
    axis.values = np.geomspace(axis.min_freq, axis.max_freq, axis.count)
    axis.periods = 1 / axis.values
    for sample, frequency in zip(group.matrices, axis.values):
        sample.frequency = frequency
    report = runner._compare(two_identical_results)
    with pytest.raises(ValueError, match="rad/s"):
        runner._generate_hydro_data_yaml(two_identical_results, report)
    assert not (runner.config.output_dir / "hydro_data.yml").exists()


@pytest.mark.parametrize("field", ["headings", "added_mass", "damping"])
def test_invalid_axis_entries(runner, two_identical_results, field):
    result = two_identical_results["SolverB"]
    axis = (result.raos.roll.headings if field == "headings"
            else getattr(result, field).frequencies)
    original = axis.values
    report = runner._compare(two_identical_results)
    for value in (True, np.bool_(False), np.timedelta64(1, "s"), np.datetime64("2025-01-01"),
                  1 + 0j, "bad", None, np.nan, np.ma.masked):
        axis.values = np.ma.array(original) if value is np.ma.masked else original.astype(object)
        axis.values[0] = value
        if field == "headings":
            report = runner._compare(two_identical_results)
            pair = next(iter(report.pairwise_results.values()))
            assert pair.rao_comparisons["roll"].complex_relative_rms_error is None, value
            assert report.overall_consensus != "FULL"
        else:
            with pytest.raises(ValueError, match="frequencies"):
                runner._generate_hydro_data_yaml(two_identical_results, report)


def test_unknown_roll_unit(runner, two_identical_results):
    for result in two_identical_results.values():
        result.raos.roll.unit = "invalid"
    report = runner._compare(two_identical_results)
    pair = next(iter(report.pairwise_results.values()))
    assert pair.rao_comparisons["roll"].complex_relative_rms_error is None
    assert report.overall_consensus != "FULL"


def test_matrix_axis_must_match_samples(runner, two_identical_results):
    report = runner._compare(two_identical_results)
    group = two_identical_results["SolverA"].added_mass
    group.frequencies.values = np.arange(1, group.frequencies.count + 1, dtype=np.int32)
    with pytest.raises(ValueError, match="frequencies"):
        runner._generate_hydro_data_yaml(two_identical_results, report)
    for sample, frequency in zip(group.matrices, group.frequencies.values):
        sample.frequency = frequency
    path = runner._generate_hydro_data_yaml(two_identical_results, report)
    data = yaml.safe_load(path.read_text(encoding="utf-8"))
    assert data["solvers"]["SolverA"]["added_mass_frequencies_rad_s"][0] == 1


def test_export_only_sampled_matrix_frequencies(runner, two_identical_results):
    group = two_identical_results["SolverB"].added_mass
    group.matrices = group.matrices[::2]
    report = runner._compare(two_identical_results)
    assert report.comparison_status == "REFUSED"
    path = runner._generate_hydro_data_yaml(two_identical_results, report)
    data = yaml.safe_load(path.read_text(encoding="utf-8"))
    solver = data["solvers"]["SolverB"]
    assert solver["added_mass_frequencies_rad_s"] == [
        round(m.frequency, 6) for m in group.matrices
    ]


@pytest.mark.parametrize("label", ["added_mass", "damping"])
@pytest.mark.parametrize("round_trip", [False, True])
def test_incompatible_matrix_axis(runner, two_identical_results, label, round_trip):
    runner.config.dry_run = True
    b = two_identical_results["SolverB"]
    axis = getattr(b, label).frequencies
    axis.unit = "Hz"
    axis.periods = 1 / axis.values
    if round_trip:
        two_identical_results["SolverB"] = type(b).from_dict(b.to_dict())
    report = runner._compare(two_identical_results)
    assert report.comparison_status == "REFUSED"
    assert "INVALID_ABSCISSA" in report.refusal_reasons
    result = runner.run_from_results(two_identical_results)
    assert not result.success and "rad/s" in result.error_message
    assert not (runner.config.output_dir / "benchmark_report.json").exists()


@pytest.mark.parametrize("field", [
    "added_mass", "damping", "both", "serialized", "surge", "headings", "absent_phase",
])
def test_unusable_grid(runner, two_identical_results, field):
    runner.config.dry_run = True
    b = two_identical_results["SolverB"]
    if field == "serialized":
        raw = b.to_dict()
        raw["added_mass"]["frequencies"]["values"][0] = None
        two_identical_results["SolverB"] = type(b).from_dict(raw)
    elif field == "absent_phase":
        b.raos.roll.phase = None
    elif field == "headings":
        b.raos.roll.headings.values[:] = np.nan
    elif field == "surge":
        b.raos.surge.frequencies.values[0] = np.nan
    else:
        group = b.damping if field == "damping" else b.added_mass
        group.frequencies.values[0] = np.nan
        if field == "both":
            group.matrices[0].frequency = np.nan
    result = runner.run_from_results(two_identical_results)
    assert result.report.comparison_status == "REFUSED"
    assert not result.success and result.error_message
    assert not list(runner.config.output_dir.iterdir())


@pytest.mark.parametrize("round_trip", [False, True])
def test_export_component_grid(runner, two_identical_results, round_trip):
    runner.config.dry_run = True
    a, b = two_identical_results.values()
    a.phase_convention = b.phase_convention = "iso_lead"
    roll = b.raos.roll
    roll.headings.values = roll.headings.values[::-1].astype(np.int32)
    roll.magnitude = roll.magnitude[:, ::-1]
    roll.phase = roll.phase[:, ::-1]
    if round_trip:
        two_identical_results["SolverB"] = type(b).from_dict(b.to_dict())
    result = runner.run_from_results(two_identical_results)
    assert result.success and result.report.overall_consensus == "FULL"
    data = yaml.safe_load(result.hydro_data_yaml_path.read_text())
    exported = data["solvers"]["SolverB"]["raos"]["roll"]
    grid = exported.get("grid", data["grid"])
    for j, heading in enumerate(a.raos.roll.headings.values):
        col = grid["headings_deg"].index(heading)
        for key, expected, decimals in (
            ("magnitude", a.raos.roll.magnitude, 6), ("phase_deg", a.raos.roll.phase, 4),
        ):
            assert [row[col] for row in exported[key]] == [
                round(float(v), decimals) for v in expected[:, j]
            ]


@pytest.mark.parametrize("field", ["added_mass", "damping", "roll", "headings"])
def test_reconstructed_axis_types(two_identical_results, field):
    b = two_identical_results["SolverB"]
    raw = b.to_dict()
    component = raw["raos"]["raos"]["roll"] if field in ("roll", "headings") else raw[field]
    axis = component["headings" if field == "headings" else "frequencies"]["values"]
    axis[-1] = np.int32(axis[-1])
    type(b).from_dict(raw)
    for value in (True, np.bool_(False), np.timedelta64(1, "s"), np.datetime64("2025-01-01"),
                  1 + 0j, "bad", np.ma.masked):
        axis[0] = value
        with pytest.raises((TypeError, ValueError), match="frequency|heading"):
            type(b).from_dict(raw)


@pytest.mark.parametrize("position", range(4))
def test_diagnostic_requires_real_arrays(position):
    from digitalmodel.hydrodynamics.diffraction.benchmark_evidence import matrix_diagnostic

    axis = np.linspace(1.0, 1.32, 5)
    values = np.broadcast_to(np.arange(5, dtype=np.int32)[:, None, None], (5, 6, 6))
    args = [values, values, axis, axis]
    assert matrix_diagnostic(*args)["comparison_status"] == "DIAGNOSTIC"
    original = args[position]
    for bad in (True, np.bool_(False), np.timedelta64(1, "s"), np.datetime64("2025-01-01"),
                1 + 0j, "bad", None, np.nan, np.ma.masked):
        array = np.ma.array(original, copy=True) if bad is np.ma.masked else original.astype(object)
        array[(0,) * array.ndim] = bad
        args[position] = array
        assert matrix_diagnostic(*args)["comparison_status"] == "REFUSED"
