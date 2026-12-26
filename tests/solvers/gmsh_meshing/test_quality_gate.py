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
        # Finite coordinates whose metrics overflow (volume ~ 1e600). A non-finite
        # coordinate is refused with ValueError (test_malformed_mesh_is_refused).
        (REGULAR * 1e200, ONE_TET, "non-finite"),
    ],
    ids=["empty", "inverted", "non-finite-metrics"],
)
@pytest.mark.filterwarnings("ignore::RuntimeWarning")
def test_degenerate_meshes_fail_with_reason(thresholds_file, nodes, elements, reason):
    verdict = evaluate_mesh(nodes, elements, load_thresholds(thresholds_file))
    assert verdict["verdict"] == "FAIL"
    assert any(reason in r for r in verdict["reasons"])


# After-merge read of #6970: input domain of evaluate_mesh.
# nodes: N x 3 finite real coordinates (validate.finite_values), every node,
# used by an element or not. elements: M x 4 integer indices in [0, N)
# (validate.non_negative_values plus an integer dtype and an upper bound).
# thresholds: the three keys, each {value: finite real, source: text}.
UNUSED_NAN = np.vstack([REGULAR, [np.nan] * 3])
UNUSED_INF = np.vstack([REGULAR, [0.0, np.inf, 0.0]])


@pytest.mark.parametrize(
    "nodes, elements",
    [
        (UNUSED_NAN, ONE_TET),
        (UNUSED_INF, ONE_TET),
        (np.where(np.arange(12).reshape(4, 3) == 11, np.nan, REGULAR), ONE_TET),
        (np.column_stack([REGULAR[:, :2], np.full(4, np.nan)]), ONE_TET),
        (REGULAR[:, :2], ONE_TET),
        (None, ONE_TET),
        (REGULAR.astype(bool), ONE_TET),
        (REGULAR.astype(complex), ONE_TET),
        (np.ma.masked_array(REGULAR, mask=np.eye(4, 3, dtype=bool)), ONE_TET),
        (REGULAR.astype("timedelta64[s]"), ONE_TET),
        (np.array([["0", "0", "0"]] * 4), ONE_TET),
        (REGULAR, [[0, 1, 2, -1]]),
        (REGULAR, [[0, 1, 2, 4]]),
        (REGULAR, [[1, 2, 3, 4]]),
        (REGULAR, np.array([[0, 1, 2, -1]], dtype=np.int32)),
        (REGULAR, np.array([[0, 1, 2, 3]], dtype=np.uint64) + np.uint64(2**63)),
        (REGULAR, [[0.0, 1.0, 2.0, 3.0]]),
        (REGULAR, [[0, 1, 2, np.nan]]),
        (REGULAR, [[0, 1, 2, None]]),
        (REGULAR, [[True, False, True, True]]),
        (REGULAR, [[0, 1, 2, np.timedelta64(3, "s")]]),
        (REGULAR, np.array([[0, 1, 2, 3]], dtype="timedelta64[s]")),
        (REGULAR, [[0, 1, 2, 3j]]),
        (REGULAR, np.ma.masked_array([[0, 1, 2, 3]], mask=[[0, 0, 0, 1]])),
        (REGULAR, [["0", "1", "2", "3"]]),
        (REGULAR, None),
        (REGULAR, np.int64(0)),
        (REGULAR, [0, 1, 2, 3]),
        (REGULAR, [[0, 1, 2]]),
    ],
    ids=[
        "nan-unused-node", "inf-unused-node", "nan-used-node", "missing-z-column",
        "n-by-2-nodes", "nodes-none", "bool-nodes", "complex-nodes", "masked-node",
        "timedelta-nodes", "text-nodes", "index-minus-1", "index-too-large",
        "one-based", "int32-minus-1", "uint64-huge", "float-indices", "nan-index",
        "none-index", "bool-indices", "timedelta-index", "timedelta-indices",
        "complex-index", "masked-index", "text-indices", "elements-none",
        "scalar-elements", "1d-elements", "m-by-3",
    ],
)
def test_malformed_mesh_is_refused(thresholds_file, nodes, elements):
    with pytest.raises(ValueError):
        evaluate_mesh(nodes, elements, load_thresholds(thresholds_file))


def test_numpy_integer_connectivity_is_accepted(thresholds_file):
    for dtype in (np.int8, np.int32, np.int64, np.uint16, np.uint64):
        verdict = evaluate_mesh(REGULAR, ONE_TET.astype(dtype), load_thresholds(thresholds_file))
        assert verdict["verdict"] == "PASS", dtype


@pytest.mark.parametrize(
    "key, value",
    [
        ("min_jacobian", float("nan")),
        ("max_skewness", True),
        ("max_skewness", np.bool_(True)),
        ("max_aspect_ratio", np.timedelta64(5, "s")),
        ("max_aspect_ratio", 5 + 0j),
        ("max_aspect_ratio", "5.0"),
        ("max_aspect_ratio", None),
        ("max_aspect_ratio", np.ma.masked),
    ],
)
def test_bad_thresholds_dict_is_refused(key, value):
    bad = {**THRESHOLDS, key: {"value": value, "source": "x"}}
    with pytest.raises(ValueError):
        evaluate_mesh(REGULAR, ONE_TET, bad)


def test_thresholds_dict_with_missing_key_is_refused():
    with pytest.raises(ValueError):
        evaluate_mesh(REGULAR, ONE_TET, {k: v for k, v in THRESHOLDS.items() if k != "max_skewness"})


def test_numpy_scalar_thresholds_are_accepted():
    numpy_thresholds = {
        "min_jacobian": {"value": np.float32(0.3), "source": "x"},
        "max_aspect_ratio": {"value": np.int64(5), "source": "x"},
        "max_skewness": {"value": np.float64(0.7), "source": "x"},
    }
    assert evaluate_mesh(REGULAR, ONE_TET, numpy_thresholds)["verdict"] == "PASS"
