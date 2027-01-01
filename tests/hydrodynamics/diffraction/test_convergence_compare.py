"""Offline convergence evidence from synthetic matrices and public box meshes."""

from copy import deepcopy
import json
from pathlib import Path

from click.testing import CliRunner
import numpy as np
import pytest
import yaml

from digitalmodel.hydrodynamics.diffraction.cli import cli
from digitalmodel.hydrodynamics.diffraction.convergence_compare import (
    compare_grid_variants,
    compare_mesh_variants,
    relative_max_change,
)
from digitalmodel.hydrodynamics.diffraction.convergence_study_schema import (
    ConvergenceCriteria,
)
from digitalmodel.hydrodynamics.diffraction.output_schemas import (
    DiffractionResults,
    HydrostaticResults,
)


def _row(report, quantity, component="heave"):
    return [
        r
        for r in report.to_rows()
        if r["quantity"] == quantity and r["component"] == component
    ][-1]


def _rows(report, quantity, component="heave"):
    return [
        r
        for r in report.to_rows()
        if r["quantity"] == quantity and r["component"] == component
    ]


def _excitation(result):
    force = deepcopy(result.raos)
    for name in ("surge", "sway", "heave", "roll", "pitch", "yaw"):
        component = getattr(force, name)
        component.unit = "N/m" if name in ("surge", "sway", "heave") else "N.m/m"
        component.magnitude[:] = 3.0
    return force


def test_known_changes_and_growth(mock_diffraction_results):
    # Changes 1/10 and 10/20. Last change exceeds twice the previous one.
    variants = []
    for value in (9, 10, 20):
        result = deepcopy(mock_diffraction_results)
        result.phase_convention = "orcina_lag"
        for matrix in result.added_mass.matrices:
            matrix.matrix[2, 2] = value
        result.raos.heave.magnitude[:] = 1
        result.raos.heave.phase[:] = 180 if value == 20 else 0
        result.hydrostatics = HydrostaticResults(
            "TestVessel", 1, value, [0] * 3, [0] * 3, 1, np.eye(6)
        )
        variants.append((str(value), result))
    criteria = ConvergenceCriteria(
        tolerances={"added_mass": 0.4, "rao": 1, "hydrostatics": 0.5},
        outlier_rule={"max_growth_ratio": 2},
    )
    report = compare_mesh_variants(variants, criteria)
    first, row = _rows(report, "added_mass")
    assert first["pair"] == ["9", "10"] and first["measure"] == pytest.approx(0.1)
    assert first["verdict"] == "CONVERGED"
    assert first["outlier"] == "NOT_EVALUATED"  # no predecessor
    assert row["pair"] == ["10", "20"] and row["measure"] == 0.5
    assert row["outlier"] == "FLAGGED"
    assert report.verdicts["added_mass"] == "NOT_CONVERGED"
    assert _row(report, "hydrostatics", "mass")["verdict"] == "CONVERGED"
    assert _row(report, "rao")["measure"] == pytest.approx(2)
    assert _row(report, "damping")["verdict"] == "NOT_EVALUATED"
    assert "absent" in _row(report, "excitation")["reason"]
    assert all(r["measure_definition"] for r in report.rows)
    json.dumps(report.to_dict(), allow_nan=False)
    # growth boundary: 0.5 against 0.1 flags above a ratio of 5, not at or below it
    for ratio, flag in ((4.9, "FLAGGED"), (5, "NOT_FLAGGED"), (6, "NOT_FLAGGED")):
        rule = ConvergenceCriteria(
            tolerances={"added_mass": 0.4}, outlier_rule={"max_growth_ratio": ratio}
        )
        assert _row(compare_mesh_variants(variants, rule), "added_mass")["outlier"] == flag


def _via_json(result, edit):
    data = json.loads(json.dumps(result.to_dict()))
    edit(data)
    return DiffractionResults.from_dict(data)


def _set(path, value):
    def edit(data):
        target = data
        for key in path[:-1]:
            target = target[key]
        target[path[-1]] = value
    return edit


@pytest.mark.parametrize(
    "path, value",
    [
        (("added_mass", "vessel_name"), "OtherVessel"),
        (("added_mass", "water_depth"), 999.0),
        (("damping", "vessel_name"), "OtherVessel"),
        (("damping", "water_depth"), 999.0),
        (("hydrostatics", "vessel_name"), "OtherVessel"),
    ],
)
def test_matrix_and_hydrostatic_metadata_must_match(
    mock_diffraction_results, path, value
):
    # identical nonzero matrices would otherwise measure 0 and converge
    base = mock_diffraction_results
    base.phase_convention = "orcina_lag"
    base.hydrostatics = HydrostaticResults(
        base.vessel_name, 1, 1, [0] * 3, [0] * 3, 1, np.eye(6)
    )
    for group in (base.added_mass, base.damping):
        for matrix in group.matrices:
            matrix.source = "solver"
            matrix.matrix[2, 2] = 5.0
    good = _via_json(base, lambda data: None)
    criteria = ConvergenceCriteria(
        tolerances={"added_mass": 0.1, "damping": 0.1, "hydrostatics": 0.1}
    )
    report = compare_mesh_variants([("a", good), ("b", good)], criteria)
    assert report.verdicts["added_mass"] == "CONVERGED"
    bad = _via_json(base, _set(path, value))
    with pytest.raises(ValueError, match="mismatch"):
        compare_mesh_variants([("a", good), ("b", bad)], criteria)


@pytest.mark.parametrize("absent", ["coarse", "fine"])
def test_missing_evidence_blocks_only_its_own_pairs(mock_diffraction_results, absent):
    result = mock_diffraction_results
    result.phase_convention = "orcina_lag"
    labels = ("coarse", "medium", "fine")
    variants = [(label, deepcopy(result)) for label in labels]
    excitations = {label: _excitation(result) for label in labels}
    excitations[absent] = None
    criteria = ConvergenceCriteria(
        tolerances={"excitation": 0.1}, outlier_rule={"max_growth_ratio": 2}
    )
    report = compare_mesh_variants(variants, criteria, excitations=excitations)
    first, last = _rows(report, "excitation")
    blocked, open_ = (first, last) if absent == "coarse" else (last, first)
    assert blocked["verdict"] == "NOT_EVALUATED"
    assert blocked["measure"] is None
    assert blocked["reason"].startswith(f"{absent}: ") and "absent" in blocked["reason"]
    assert open_["verdict"] == "CONVERGED" and open_["measure"] == 0
    assert open_["reason"] == ""
    # growth needs two defined changes; a missing predecessor leaves it unevaluated
    assert last["outlier"] == "NOT_EVALUATED"
    expected = "CONVERGED" if absent == "coarse" else "NOT_EVALUATED"
    assert report.verdicts["excitation"] == expected


@pytest.mark.parametrize("invalid", [True, 0, -1, float("nan"), float("inf"), "1"])
def test_criteria_have_no_implicit_limits(invalid):
    with pytest.raises(ValueError):
        ConvergenceCriteria(tolerances={"rao": invalid})
    with pytest.raises(ValueError):
        ConvergenceCriteria(outlier_rule={"max_growth_ratio": invalid})


def test_no_false_convergence(mock_diffraction_results):
    result = mock_diffraction_results
    result.added_mass.matrices[0].source = "placeholder"
    for matrix in result.damping.matrices:
        matrix.matrix[2, 2] = 0
    criteria = ConvergenceCriteria(tolerances={"added_mass": 1, "rao": 1, "damping": 1})
    report = compare_mesh_variants([("a", result), ("b", result)], criteria)
    assert "placeholder" in _row(report, "added_mass")["reason"]
    assert "zero" in _row(report, "damping")["reason"]
    assert "unknown phase" in _row(report, "rao")["reason"]
    assert set(report.verdicts.values()) == {"NOT_EVALUATED"}
    assert relative_max_change([5], [0]) is None
    one = compare_mesh_variants([("a", result)], criteria)
    assert set(one.verdicts.values()) == {"NOT_EVALUATED"}


@pytest.mark.parametrize(
    "change", ["grid", "frequency", "matrix", "unit", "phase", "nan"]
)
def test_incompatible_inputs_refused(mock_diffraction_results, change):
    other = deepcopy(mock_diffraction_results)
    if change == "grid":
        other.raos.pitch.headings.values[0] = 1
    elif change == "frequency":
        other.damping.matrices[0].frequency += 1
    elif change == "matrix":
        other.added_mass.matrices = other.added_mass.matrices[1:]
    elif change == "unit":
        other.unit_system = "orcaflex"
    elif change == "phase":
        other.phase_convention = "iso_lead"
    else:
        other.raos.yaw.phase[0, 0] = np.nan
    with pytest.raises(ValueError):
        compare_mesh_variants([("a", mock_diffraction_results), ("b", other)])


def test_dry_run_and_compare_exported_cases(
    tmp_path, mock_diffraction_results, monkeypatch
):
    from digitalmodel.hydrodynamics.diffraction.orcawave_runner import OrcaWaveRunner

    def no_solver(*args, **kwargs):
        pytest.fail("offline planning cannot launch a solver")

    monkeypatch.setattr(OrcaWaveRunner, "run", no_solver)
    fixture = Path(__file__).parent / "fixtures/spec_ship_raos.yml"
    box = Path(__file__).parents[1] / "bemrosetta/fixtures/sample_box.gdf"
    sources = {
        "coarse": box.read_bytes(),
        "fine": box.read_bytes().replace(b"Unit box", b"Unit box, fine variant", 1),
    }
    assert sources["coarse"] != sources["fine"]
    for label, content in sources.items():
        (tmp_path / f"{label}.gdf").write_bytes(content)
    result = mock_diffraction_results
    result.phase_convention = "orcina_lag"
    freqs = result.raos.surge.frequencies.values.tolist()
    headings = result.raos.surge.headings.values.tolist()
    study = tmp_path / "study.yml"
    study.write_text(
        yaml.safe_dump(
            {
                "mesh_variants": [
                    {"label": label, "mesh_file": f"{label}.gdf"}
                    for label in ("coarse", "fine")
                ],
                "frequency_grids": [{"label": "f", "frequencies": freqs}],
                "heading_grids": [
                    {"label": "h", "headings": headings},
                    {"label": "short", "headings": headings[:2]},
                ],
                "criteria": {"tolerances": {"excitation": 0.1}},
            }
        )
    )
    base = yaml.safe_load(fixture.read_text())
    base["vessel"]["name"] = result.vessel_name
    base["environment"]["water_depth"] = result.water_depth
    spec = tmp_path / "base.yml"
    spec.write_text(yaml.safe_dump(base))
    out = tmp_path / "study"
    args = ["plan-study", str(study), str(spec), "-o", str(out), "--max-cases"]
    runner = CliRunner()
    assert runner.invoke(cli, [*args, "3"]).exit_code == 1
    assert not out.exists()
    plan = runner.invoke(cli, [*args, "4"])
    assert plan.exit_code == 0, plan.output
    assert "DRY_RUN" in plan.output and "memory" in plan.output
    manifest = json.loads((out / "study.json").read_text())
    assert len(manifest["cases"]) == 4
    # OrcaWave decks hold periods, sorted and rounded to 4 decimals
    expected_periods = sorted(round(2 * np.pi / w, 4) for w in freqs)
    assert len(set(expected_periods)) == len(freqs)
    for case in manifest["cases"]:
        folder = out / case["directory"]
        packaged = folder / f"{case['mesh_label']}.gdf"
        assert packaged.read_bytes() == sources[case["mesh_label"]]
        other = "fine" if case["mesh_label"] == "coarse" else "coarse"
        assert not (folder / f"{other}.gdf").exists()
        deck = yaml.safe_load((folder / case["deck"]).read_text())
        assert deck["WaveHeading"] == case["headings"]
        assert deck["PeriodOrFrequency"] == expected_periods
        assert case["periods"] == expected_periods
        # export as OrcaWave would report it: frequencies from the deck periods
        exported = (2 * np.pi / np.asarray(deck["PeriodOrFrequency"]))[::-1].tolist()
        assert exported == pytest.approx(freqs, rel=1e-4) and exported != freqs
        data = result.to_dict()
        for group in (data["added_mass"], data["damping"]):
            group["frequencies"]["values"] = exported
            group["frequencies"]["periods"] = [2 * np.pi / w for w in exported]
            for matrix, w in zip(group["matrices"], exported):
                matrix["frequency"] = w
        n = len(case["headings"])
        for component in data["raos"]["raos"].values():
            component["frequencies"]["values"] = exported
            component["frequencies"]["periods"] = [2 * np.pi / w for w in exported]
            component["headings"]["values"] = case["headings"]
            for field in ("magnitude", "phase"):
                component[field] = [row[:n] for row in component[field]]
        data["excitation"] = deepcopy(data["raos"])
        for name, component in data["excitation"]["raos"].items():
            component["unit"] = "N/m" if name in ("surge", "sway", "heave") else "N.m/m"
        if case["mesh_label"] == "fine":
            data["warnings"] = ["synthetic warning"]
        (folder / "results.json").write_text(json.dumps(data))

    comparison = runner.invoke(cli, ["compare-study", str(out)])
    assert comparison.exit_code == 0, comparison.output
    groups = json.loads(comparison.output)["comparisons"]
    assert len(groups) == 4
    assert all(g["last_pair_verdicts"]["excitation"] == "CONVERGED" for g in groups)
    for group in groups:
        if group["axis"] == "mesh":
            assert "synthetic warning" in group["warning_changes"][0]["added"]
        else:
            assert group["shared_coordinates"] == headings[:2]

    # The original deck and results still agree, but the plan has changed.
    grid = manifest["study"]["frequency_grids"][0]
    grid["frequencies"] = [2 * w for w in freqs]
    (out / "study.json").write_text(json.dumps(manifest))
    refused = runner.invoke(cli, ["compare-study", str(out)])
    assert refused.exit_code != 0 and "periods" in refused.output
    grid["frequencies"] = freqs
    (out / "study.json").write_text(json.dumps(manifest))

    # a same-length but different frequency grid is refused
    target = out / manifest["cases"][0]["directory"] / "results.json"
    data = json.loads(target.read_text())
    for component in data["raos"]["raos"].values():
        component["frequencies"]["values"] = [
            w * 1.01 for w in component["frequencies"]["values"]
        ]
    target.write_text(json.dumps(data))
    refused = runner.invoke(cli, ["compare-study", str(out)])
    assert refused.exit_code != 0
    assert "differs from planned vessel or grid" in refused.output


def test_frequency_sensitivity_uses_only_common_coordinates(mock_diffraction_results):
    original = mock_diffraction_results
    other = deepcopy(original)
    # Change the first frequency only. A large coefficient there is outside
    # the intersection and must not alter the shared-sample measure.
    new_frequency = original.raos.surge.frequencies.values[0] / 2
    for name in ("surge", "sway", "heave", "roll", "pitch", "yaw"):
        getattr(other.raos, name).frequencies.values[0] = new_frequency
    for group in (other.added_mass, other.damping):
        group.frequencies.values[0] = new_frequency
        group.matrices[0].frequency = new_frequency
        group.matrices[0].matrix[2, 2] = 1e6
    report = compare_grid_variants(
        [("a", original), ("b", other)], None, axis="frequency", excitations=None
    )
    assert (
        report.shared_coordinates == original.raos.surge.frequencies.values[1:].tolist()
    )
    assert _row(report, "added_mass")["measure"] == 0
    assert _row(report, "added_mass")["verdict"] == "NOT_EVALUATED"
