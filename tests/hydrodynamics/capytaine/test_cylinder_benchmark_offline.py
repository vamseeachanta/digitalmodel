"""Offline cylinder evaluator (#465): no solver runs; synthetic arrays test arithmetic only.
Expected correlations come from an orthogonal construction (corr = cos theta)."""

import hashlib
import json
import math
import os
import subprocess
import sys
from pathlib import Path

import numpy as np
import pytest
import yaml

from digitalmodel.hydrodynamics.capytaine.cylinder_benchmark import (
    CRITERIA_VERSION, DOF_ORDER, REFERENCE_KEY, compare_cylinder_coefficients,
    load_cylinder_reference,
)
from digitalmodel.hydrodynamics.capytaine.cylinder_benchmark_report import (
    overlay_figures, write_cylinder_report,
)

ROOT = Path(__file__).resolve().parents[3]
HYDRO = ROOT / "docs/domains/orcawave/L00_validation_wamit/2.1/benchmark/hydro_data.yml"
CASE = {"radius_m": 1.0, "draft_m": 0.5, "rho_kg_m3": 1000.0,
        "water_depth_m": math.inf, "origin_m": [0.0, 0.0, 0.0]}
GRID = [0.3, 0.5, 0.8, 1.2, 2.0]  # GRID[1] is 0.5 rad/s, where the reference A33 is 100
CURVES = {"a11": np.array([5.0, 4.0, 3.5, 3.0, 2.0]),
          "a33": np.array([100.0, 100.0, 90.0, 70.0, 60.0]),
          "b33": np.array([1.0, 3.0, 4.0, 3.5, 2.0])}


def fresh(**curves):
    curves = {**CURVES, **curves}
    am, b = np.zeros((5, 6, 6)), np.zeros((5, 6, 6))
    am[:, 0, 0], am[:, 2, 2], b[:, 2, 2] = curves["a11"], curves["a33"], curves["b33"]
    return {"omegas": np.array(GRID), "added_mass": am, "damping": b, "units": "SI",
            "dof_order": DOF_ORDER, "case": dict(CASE), "kind": "synthetic"}


def at_correlation(reference, target):
    """A curve whose Pearson correlation with ``reference`` is exactly ``target``."""
    u = (reference - reference.mean()) / np.linalg.norm(reference - reference.mean())
    w = np.array([1.0, -2.0, 0.5, 3.0, -1.0]) - 0.3
    v = (w - w @ u * u) / np.linalg.norm(w - w @ u * u)
    return 7.0 * (target * u + math.sqrt(1 - target**2) * v) + 3.0


def metric(result, name):
    return next(m for m in result["metrics"] if m["name"] == name)


REF = fresh()


def test_reference_reader_matches_direct_extraction():
    ref = load_cylinder_reference(HYDRO)
    raw = yaml.safe_load(HYDRO.read_text(encoding="utf-8"))
    src = raw["solvers"][REFERENCE_KEY]
    np.testing.assert_array_equal(ref["omegas"], raw["grid"]["frequencies_rad_s"])
    np.testing.assert_array_equal(ref["added_mass"], np.array(src["added_mass"]) * 1000.0)
    np.testing.assert_array_equal(ref["damping"], np.array(src["damping"]) * 1000.0)
    np.testing.assert_array_equal(ref["surge_rao"], src["raos"]["surge"]["magnitude"])
    np.testing.assert_array_equal(ref["heave_rao"], src["raos"]["heave"]["magnitude"])
    assert ref["source"]["solver_key"] == REFERENCE_KEY
    assert ref["source"]["sha256"] == hashlib.sha256(HYDRO.read_bytes()).hexdigest()
    assert ref["case"] == {}  # the file records no geometry, density or origin


@pytest.mark.parametrize("edit, error, match", [
    (lambda d: d.__setitem__("solvers", {"OrcaWave (spec.yml)": {**d["solvers"][REFERENCE_KEY], "added_mass": (
        d["solvers"][REFERENCE_KEY]["added_mass"][::-1])}, REFERENCE_KEY: d["solvers"][REFERENCE_KEY]}), None, None),
    (lambda d: d["solvers"].pop(REFERENCE_KEY), KeyError, "not found"),
    (lambda d: d["grid"]["frequencies_rad_s"].__setitem__(1, 0.1), ValueError, "strictly increasing"),
])
def test_reference_selection_and_grid_validation(tmp_path, edit, error, match):
    raw = yaml.safe_load(HYDRO.read_text(encoding="utf-8"))
    edit(raw)
    path = tmp_path / "edited.yml"
    path.write_text(yaml.safe_dump(raw, sort_keys=False), encoding="utf-8")
    if error is None:  # a differing source listed first is never selected
        np.testing.assert_array_equal(load_cylinder_reference(path)["added_mass"],
                                      load_cylinder_reference(HYDRO)["added_mass"])
    else:
        with pytest.raises(error, match=match):
            load_cylinder_reference(path)


def test_affine_curves_pass_all_four_criteria():
    computed = fresh(a11=2 * CURVES["a11"] + 5, a33=1.1 * CURVES["a33"], b33=0.5 * CURVES["b33"])
    result = compare_cylinder_coefficients(computed, REF)
    assert result["criteria_version"] == CRITERIA_VERSION
    assert [m["status"] for m in result["metrics"]] == ["PASS"] * 4
    assert metric(result, "A33 at 0.5 rad/s")["value"] == pytest.approx(0.1)
    assert result["overall"] == "PASS"


@pytest.mark.parametrize("name, channel, target, expected", [
    ("A11 correlation", "a11", 0.96, "PASS"), ("A11 correlation", "a11", 0.94, "FAIL"),
    ("A33 correlation", "a33", 0.94, "FAIL"),
    ("B33 correlation", "b33", 0.91, "PASS"), ("B33 correlation", "b33", 0.89, "FAIL"),
])
def test_correlation_limits_are_strict(name, channel, target, expected):
    computed = fresh(**{channel: at_correlation(CURVES[channel], target)})
    result = compare_cylinder_coefficients(computed, REF)
    assert (metric(result, name)["value"], result["overall"]) == (pytest.approx(target), expected)
    assert metric(result, name)["status"] == expected


@pytest.mark.parametrize("a33_at_half, expected", [
    (119.0, "PASS"), (120.0, "FAIL"), (121.0, "FAIL"), (81.0, "PASS"), (80.0, "FAIL")])
def test_magnitude_limit_is_strict(a33_at_half, expected):
    a33 = CURVES["a33"].copy()
    a33[1] = a33_at_half
    result = compare_cylinder_coefficients(fresh(a33=a33), REF)
    assert metric(result, "A33 at 0.5 rad/s")["status"] == expected


@pytest.mark.parametrize("side, edit, name, reason", [
    ("computed", lambda d: d["omegas"].__setitem__(-1, 2.5), "A11 correlation", "outside"),
    ("computed", lambda d: d["omegas"].__setitem__(1, 0.55), "A33 at 0.5 rad/s", "both grids"),
    ("reference", lambda d: d["added_mass"].__setitem__((1, 2, 2), 0.0), "A33 at 0.5 rad/s", "zero"),
    ("computed", lambda d: d["damping"][:, 2, 2].fill(4.0), "B33 correlation", "constant"),
    ("computed", lambda d: d["added_mass"].__setitem__((2, 0, 0), np.nan), "A11 correlation",
     "non-finite"),
])
def test_incomplete_evidence_is_not_evaluated(side, edit, name, reason):
    records = {"computed": fresh(), "reference": fresh()}
    edit(records[side])
    result = compare_cylinder_coefficients(records["computed"], records["reference"])
    assert (metric(result, name)["status"], result["overall"] == "PASS") == ("NOT_EVALUATED", False)
    assert reason in metric(result, name)["reason"]


@pytest.mark.parametrize("change, reason", [
    ({"units": "orcaflex"}, "units"), ({"case": {**CASE, "draft_m": 0.6}}, "draft_m differs"),
    ({"case": {k: v for k, v in CASE.items() if k != "rho_kg_m3"}}, "rho_kg_m3"),
    ({"dof_order": DOF_ORDER[::-1]}, "DOF order"),
])
def test_metadata_gaps_block_a_pass(change, reason):
    result = compare_cylinder_coefficients({**REF, **change}, REF)
    assert [m["status"] for m in result["metrics"]] == ["PASS"] * 4
    assert result["overall"] == "NOT_EVALUATED"
    assert any(reason in r for r in result["qualification"]["reasons"])


def test_checked_in_reference_cannot_pass_without_case_metadata():
    reference = load_cylinder_reference(HYDRO)
    result = compare_cylinder_coefficients({**reference, "case": CASE}, reference)
    assert result["overall"] == "NOT_EVALUATED"
    assert any("reference case does not record" in r for r in result["qualification"]["reasons"])


def test_report_json_and_html_carry_the_same_result(tmp_path):
    result = compare_cylinder_coefficients(fresh(a33=1.3 * CURVES["a33"]), REF)
    json_path, html_path = write_cylinder_report(result, tmp_path)
    assert json.loads(json_path.read_text(encoding="utf-8")) == result
    html = html_path.read_text(encoding="utf-8")
    assert "Overall: FAIL" in html and "<td>A33 at 0.5 rad/s</td>" in html
    assert CRITERIA_VERSION in html
    for label, figure in overlay_figures(result).items():
        for trace in figure.data:
            assert list(trace.x) == result["curves"][label][trace.name]["omega"]
            assert list(trace.y) == result["curves"][label][trace.name]["value"]


def test_modules_refuse_native_solver_imports():
    code = ("import sys\nclass Block:\n    def find_spec(self, name, path=None, target=None):\n"
            "        if name.split('.')[0] in {'capytaine', 'OrcFxAPI', 'meshmagick'}:\n"
            "            raise ImportError('native solver import refused: ' + name)\n"
            "sys.meta_path.insert(0, Block())\n"
            "import digitalmodel.hydrodynamics.capytaine.cylinder_benchmark_report\n")
    env = {**os.environ, "PYTHONPATH": str(ROOT / "src")}
    done = subprocess.run([sys.executable, "-c", code], env=env, capture_output=True, text=True)
    assert done.returncode == 0, done.stderr
