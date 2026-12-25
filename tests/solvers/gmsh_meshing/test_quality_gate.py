"""Mesh quality gate (#6965): YAML thresholds in, PASS/FAIL verdict out.

NumPy only; gmsh is not needed. Regular unit-edge tetrahedron metrics
(J = 2**(-4/3) = 0.397, AR = sqrt(3/2) = 1.225, skewness 0) are derived in
test_tetra_quality_invariants.py. The sliver below has its largest face
(the base) of area 0.5 and two smallest faces of area 0.5*sqrt(0.1**2 +
0.02**2), so its skewness is 1 - sqrt(0.0104) = 0.898; its height above the
base is 0.02 and its longest edge sqrt(2), so AR = sqrt(2)/0.02 = 70.7.
"""

from math import sqrt

import numpy as np
import pytest
import yaml

from digitalmodel.solvers.gmsh_meshing.quality_gate import (
    evaluate_mesh,
    load_thresholds,
    run_gate,
)

ONE_TET = np.array([[0, 1, 2, 3]])
REGULAR = np.array(
    [[0, 0, 0], [1, 0, 0], [0.5, sqrt(3) / 2, 0], [0.5, sqrt(3) / 6, sqrt(2 / 3)]]
)
SLIVER = np.array([[0, 0, 0], [1, 0, 0], [0, 1, 0], [0.1, 0.1, 0.02]])

THRESHOLDS = {
    "min_jacobian": {"value": 0.3, "source": "test fixture"},
    "max_aspect_ratio": {"value": 5.0, "source": "test fixture"},
    "max_skewness": {"value": 0.7, "source": "test fixture"},
}


@pytest.fixture
def thresholds_file(tmp_path):
    path = tmp_path / "thresholds.yml"
    path.write_text(yaml.safe_dump(THRESHOLDS))
    return path


def test_regular_tetrahedron_passes(thresholds_file):
    verdict = evaluate_mesh(REGULAR, ONE_TET, load_thresholds(thresholds_file))
    assert verdict["verdict"] == "PASS"
    assert verdict["reasons"] == []
    m = verdict["metrics"]
    assert m["min_jacobian"]["worst"] == pytest.approx(2 ** (-4 / 3), rel=1e-9)
    assert m["max_aspect_ratio"]["worst"] == pytest.approx(sqrt(1.5), rel=1e-9)
    assert m["max_skewness"]["worst"] == pytest.approx(0.0, abs=1e-12)
    assert all(v["n_failing"] == 0 for v in m.values())


def test_sliver_fails_on_skewness_and_aspect_ratio(thresholds_file):
    verdict = evaluate_mesh(SLIVER, ONE_TET, load_thresholds(thresholds_file))
    assert verdict["verdict"] == "FAIL"
    m = verdict["metrics"]
    assert m["max_skewness"]["n_failing"] == 1
    assert m["max_skewness"]["worst"] == pytest.approx(1 - sqrt(0.0104), rel=1e-9)
    assert m["max_aspect_ratio"]["n_failing"] == 1
    assert m["max_aspect_ratio"]["worst"] == pytest.approx(sqrt(2) / 0.02, rel=1e-9)


@pytest.mark.parametrize(
    "bad",
    [
        {k: v for k, v in THRESHOLDS.items() if k != "max_skewness"},
        {**THRESHOLDS, "min_volume": {"value": 0.0, "source": "x"}},
        {**THRESHOLDS, "max_skewness": {"value": 0.7}},
        {**THRESHOLDS, "max_skewness": {"value": float("nan"), "source": "x"}},
    ],
    ids=["missing-key", "unknown-key", "missing-source", "non-finite"],
)
def test_bad_thresholds_file_is_refused(tmp_path, bad):
    path = tmp_path / "bad.yml"
    path.write_text(yaml.safe_dump(bad))
    with pytest.raises(ValueError):
        load_thresholds(path)


def test_verdict_file_is_byte_identical_across_runs(tmp_path, thresholds_file):
    nodes = np.vstack([REGULAR, SLIVER])
    elements = np.array([[0, 1, 2, 3], [4, 5, 6, 7]])
    a, b = tmp_path / "a.yml", tmp_path / "b.yml"
    run_gate(nodes, elements, thresholds_file, a)
    run_gate(nodes, elements, thresholds_file, b)
    assert a.read_bytes() == b.read_bytes()
    assert yaml.safe_load(a.read_text())["verdict"] == "FAIL"


@pytest.mark.parametrize(
    "nodes, elements, reason",
    [
        (np.zeros((0, 3)), np.zeros((0, 4), dtype=int), "empty"),
        (REGULAR[[1, 0, 2, 3]], ONE_TET, "inverted"),
        (np.where(np.arange(12).reshape(4, 3) == 11, np.nan, REGULAR), ONE_TET, "non-finite"),
    ],
    ids=["empty", "inverted", "non-finite"],
)
def test_degenerate_meshes_fail_with_reason(thresholds_file, nodes, elements, reason):
    verdict = evaluate_mesh(nodes, elements, load_thresholds(thresholds_file))
    assert verdict["verdict"] == "FAIL"
    assert any(reason in r for r in verdict["reasons"])
