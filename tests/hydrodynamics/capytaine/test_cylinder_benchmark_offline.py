"""Cylinder comparison on recorded arrays, without any solver.

The computed arrays are synthetic. They are built from the held reference or from
small hand examples and show the arithmetic only.
"""
import copy
import json
import subprocess
import sys
from pathlib import Path

import numpy as np
import pytest
import yaml

from digitalmodel.hydrodynamics.capytaine.cylinder_benchmark import (
    CASE, DOFS, UNITS, compare_cylinder_coefficients, load_cylinder_reference,
)
from digitalmodel.hydrodynamics.capytaine.cylinder_benchmark_report import (
    write_cylinder_report,
)

REFERENCE = (Path(__file__).resolve().parents[3]
             / "docs/domains/orcawave/L00_validation_wamit/2.1/benchmark/hydro_data.yml")


@pytest.fixture(scope="module")
def held():
    return load_cylinder_reference(REFERENCE)


def record(omegas, a11, a33, b33, **changes):
    """Build computed or reference data from three coefficient curves."""
    added = np.zeros((len(omegas), 6, 6))
    damping = np.zeros_like(added)
    added[:, 0, 0], added[:, 2, 2], damping[:, 2, 2] = a11, a33, b33
    return {"omegas": np.array(omegas, dtype=float), "added_mass": added, "damping": damping,
            "units": dict(UNITS), "dofs": list(DOFS), "case": dict(CASE),
            "source": "synthetic example", "source_sha256": "0" * 64, "kind": "synthetic",
            **changes}


GRID = [0.5, 1.0, 1.5]


def example(**changes):
    return record(GRID, [1.0, 2.0, 3.0], [10.0, 20.0, 30.0], [1.0, 3.0, 5.0], **changes)


def status(result):
    return [metric["status"] for metric in result["metrics"]]


def test_reference_matches_the_file(held):
    """A direct read of the named entry, in tonnes and kN.s/m, gives the same arrays."""
    data = yaml.safe_load(REFERENCE.read_bytes())
    entry = data["solvers"]["OrcaWave (.owd)"]
    np.testing.assert_array_equal(held["omegas"], data["grid"]["frequencies_rad_s"])
    np.testing.assert_allclose(held["added_mass"] / 1000.0, entry["added_mass"], rtol=1e-15)
    np.testing.assert_allclose(held["damping"] / 1000.0, entry["damping"], rtol=1e-15)
    np.testing.assert_array_equal(held["surge_rao"], entry["raos"]["surge"]["magnitude"])
    np.testing.assert_array_equal(held["heave_rao"], entry["raos"]["heave"]["magnitude"])
    assert held["omegas"].shape == (50,) and held["source"] == "OrcaWave (.owd)"
    assert len(held["source_sha256"]) == 64


def small_file(tmp_path, names):
    matrix = {name: [[[float(i + 1)] * 6] * 6] * 2 for i, name in enumerate(sorted(names))}
    path = tmp_path / "hydro_data.yml"
    path.write_text(yaml.safe_dump({
        "metadata": {"vessel_name": "Test01_cylinder"},
        "grid": {"frequencies_rad_s": [0.5, 1.0]},
        "solvers": {name: {"water_depth": -1.0, "added_mass": matrix[name],
                           "damping": matrix[name],
                           "raos": {"surge": {"magnitude": [[1.0]]},
                                    "heave": {"magnitude": [[1.0]]}}} for name in names},
    }, sort_keys=False), encoding="utf-8")
    return path


def test_source_is_chosen_by_name_not_by_order(tmp_path):
    names = ["OrcaWave (.owd)", "OrcaWave (spec.yml)"]
    first = load_cylinder_reference(small_file(tmp_path, names))["added_mass"]
    second = load_cylinder_reference(small_file(tmp_path, names[::-1]))["added_mass"]
    np.testing.assert_array_equal(first, second)
    assert first[0, 0, 0] == 1000.0
    with pytest.raises(ValueError, match="not in the file"):
        load_cylinder_reference(small_file(tmp_path, names[1:]))


def test_reference_itself_passes_all_criteria(held):
    computed = {**held, "source": "copy of the reference", "kind": "synthetic"}
    result = compare_cylinder_coefficients(computed, held)
    assert result["status"] == "PASS" and status(result) == ["PASS"] * 4
    assert [m["value"] for m in result["metrics"]] == pytest.approx([1.0, 1.0, 1.0, 0.0])
    assert [(m["channel"], m["operator"], m["limit"]) for m in result["metrics"]] == [
        ("A11", ">", 0.95), ("A33", ">", 0.95), ("B33", ">", 0.90), ("A33", "<", 0.20)]


@pytest.mark.parametrize("angle_cosine,expected", [(0.96, "PASS"), (0.94, "FAIL")])
def test_correlation_on_both_sides_of_the_limit(angle_cosine, expected):
    """(-1, 0, 1) and (1, -2, 1) are orthogonal with zero mean.

    So c u/|u| + sqrt(1 - c^2) v/|v| has correlation c with u.
    """
    u, v = np.array([-1.0, 0.0, 1.0]), np.array([1.0, -2.0, 1.0])
    mixed = angle_cosine * u / 2**0.5 + (1 - angle_cosine**2) ** 0.5 * v / 6**0.5
    result = compare_cylinder_coefficients(
        record(GRID, 5.0 + mixed, [10.0, 20.0, 30.0], [1.0, 3.0, 5.0]),
        record(GRID, 5.0 + u, [10.0, 20.0, 30.0], [1.0, 3.0, 5.0]))
    assert result["metrics"][0]["value"] == pytest.approx(angle_cosine)
    assert status(result) == [expected, "PASS", "PASS", "PASS"]
    assert result["status"] == expected


@pytest.mark.parametrize("factor,expected", [(1.1875, "PASS"), (1.2, "FAIL"), (1.25, "FAIL")])
def test_magnitude_limit_is_strict(factor, expected):
    """Ten times 1.2 is 12, an error of exactly 20 percent, which does not pass."""
    computed = record(GRID, [1.0, 2.0, 3.0], np.array([10.0, 20.0, 30.0]) * factor,
                      [1.0, 3.0, 5.0])
    result = compare_cylinder_coefficients(computed, example())
    assert status(result) == ["PASS", "PASS", "PASS", expected]


def changed(**values):
    data = example()
    data.update(values)
    return data


def not_finite():
    data = example()
    data["added_mass"][1, 2, 2] = np.nan
    return data


@pytest.mark.parametrize("computed,reason", [
    (changed(units=None), "units"),
    (changed(units={**UNITS, "added_mass": "te"}), "units"),
    (changed(dofs=list(DOFS[::-1])), "dofs"),
    (changed(case=None), "case"),
    (changed(case={**CASE, "origin": "keel"}), "case"),
    (changed(case={**CASE, "water_density_kg_m3": 1025.0}), "case"),
    (changed(omegas=[0.5, 1.5, 1.0]), "increasing"),
    (changed(omegas=[0.5, 1.0, 1.6]), "outside"),
    (changed(omegas=[0.4, 1.0, 1.5]), "outside"),
    (changed(added_mass=np.zeros((2, 6, 6))), "6 x 6"),
    (not_finite(), "not finite"),
])
def test_weak_evidence_blocks_every_metric(computed, reason):
    result = compare_cylinder_coefficients(computed, example())
    assert result["status"] == "NOT_EVALUATED" and status(result) == ["NOT_EVALUATED"] * 4
    assert all(reason in metric["reason"] for metric in result["metrics"])


def test_weak_evidence_for_one_metric_prevents_a_pass():
    flat = record(GRID, [2.0, 2.0, 2.0], [10.0, 20.0, 30.0], [1.0, 3.0, 5.0])
    result = compare_cylinder_coefficients(flat, example())
    assert status(result) == ["NOT_EVALUATED", "PASS", "PASS", "PASS"]
    assert result["status"] == "NOT_EVALUATED"

    zero = record(GRID, [1.0, 2.0, 3.0], [0.0, 20.0, 30.0], [1.0, 3.0, 5.0])
    assert "zero" in compare_cylinder_coefficients(example(), zero)["metrics"][3]["reason"]

    few = record([0.5, 1.0], [1.0, 2.0], [10.0, 20.0], [1.0, 3.0])
    assert status(compare_cylinder_coefficients(few, example())) == ["NOT_EVALUATED"] * 3 + ["PASS"]

    no_point = record([0.75, 1.0, 1.5], [1.5, 2.0, 3.0], [15.0, 20.0, 30.0], [2.0, 3.0, 5.0])
    result = compare_cylinder_coefficients(no_point, example())
    assert status(result) == ["PASS"] * 3 + ["NOT_EVALUATED"]


def test_a_failure_outranks_missing_evidence():
    computed = record(GRID, [2.0, 2.0, 2.0], [30.0, 20.0, 10.0], [1.0, 3.0, 5.0])
    assert compare_cylinder_coefficients(computed, example())["status"] == "FAIL"


def test_report_holds_the_result_and_shows_a_failure(tmp_path):
    computed = record(GRID, [1.0, 2.0, 3.0], [13.0, 26.0, 39.0], [1.0, 3.0, 5.0],
                      source="<b>example</b>")
    result = compare_cylinder_coefficients(computed, example())
    before = copy.deepcopy(result)
    html_path, json_path = write_cylinder_report(result, tmp_path / "out")
    assert json.loads(json_path.read_text(encoding="utf-8")) == result == before
    page = html_path.read_text(encoding="utf-8")
    assert "Cylinder benchmark: FAIL" in page and "0.30000" in page
    assert "&lt;b&gt;example&lt;/b&gt;" in page and "synthetic" in page
    assert page.count('class="plotly-graph-div"') == 3
    assert "[13.0,26.0,39.0]" in page
    assert "<script src=" not in page


def test_report_without_evidence_has_no_plots(tmp_path):
    result = compare_cylinder_coefficients(changed(units=None), example())
    page = write_cylinder_report(result, tmp_path)[0].read_text(encoding="utf-8")
    assert "Cylinder benchmark: NOT_EVALUATED" in page and "plotly-graph-div" not in page


def test_no_solver_package_is_imported():
    code = ("import sys\n"
            "for name in ('capytaine', 'OrcFxAPI'): sys.modules[name] = None\n"
            "import digitalmodel.hydrodynamics.capytaine.cylinder_benchmark_report\n"
            "import digitalmodel.hydrodynamics.capytaine.cylinder_benchmark\n")
    done = subprocess.run([sys.executable, "-c", code], capture_output=True, text=True)
    assert done.returncode == 0, done.stderr


def test_masked_heave():
    computed = example()
    added = np.ma.array(computed["added_mass"])
    added[0, 2, 2] = np.ma.masked
    computed["added_mass"] = added
    assert compare_cylinder_coefficients(computed, example())["status"] == "NOT_EVALUATED"
