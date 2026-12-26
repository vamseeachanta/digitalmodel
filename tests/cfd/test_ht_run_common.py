"""Shared helpers of the heat-transfer runs: dictionary writer, lattice mesh, grid uncertainty."""

import importlib.util
import sys
from pathlib import Path

import numpy as np
import pytest

COMMON = Path(__file__).resolve().parents[2] / "docs/domains/cfd/runs/common"


def load(name):
    spec = importlib.util.spec_from_file_location(f"ht_common_{name}", COMMON / f"{name}.py")
    mod = importlib.util.module_from_spec(spec)
    sys.modules[spec.name] = mod
    spec.loader.exec_module(mod)
    return mod


def test_second_order_sequence_is_recovered():
    u = load("study").uncertainty([4, 2, 1], [1.16, 1.04, 1.01])
    assert u["state"] == "monotonic"
    assert u["order"] == pytest.approx(2.0)
    assert u["extrapolated"] == pytest.approx(1.0)
    assert u["U_fine_pct"] == pytest.approx(100 * 1.25 * 0.01 / 1.01)


def test_high_observed_order_is_capped():
    u = load("study").uncertainty([4, 2, 1], [1.64, 1.04, 1.01])
    assert u["order"] > 4 and u["order_used"] == 2.0
    assert u["U_fine_pct"] == pytest.approx(100 * 1.25 * 0.01 / 1.01)


@pytest.mark.parametrize("f, state", [([1.0, 1.1, 1.05], "oscillatory"), ([1.0, 1.1, 1.3], "divergent"),
                                      ([1.0, 1.1, 0.9], "divergent")])
def test_other_triplets_are_not_called_converged(f, state):
    u = load("study").uncertainty([4, 2, 1], f)
    assert u["state"] == state
    assert (u["U_fine_pct"] is None) == (state == "divergent")


def test_oscillatory_uncertainty_is_half_the_range():
    # ITTC 7.5-03-01-01 (rev. 03, 2017), condition (ii): U = 1/2 (S_U - S_L).
    # Coarse to fine 1.0, 1.1, 1.05: R = e21/e32 = 0.05/-0.1 = -0.5 (oscillatory);
    # U = (1.1 - 1.0) / 2 = 0.05, which is 100 x 0.05 / 1.05 = 4.76190 % of the fine value.
    u = load("study").uncertainty([4, 2, 1], [1.0, 1.1, 1.05])
    assert u["R"] == pytest.approx(-0.5, rel=1e-12)
    assert u["U_fine_pct"] == pytest.approx(100 * 0.05 / 1.05, rel=1e-12)



@pytest.mark.parametrize("f", [[1.0, 1.0, 1.1], [1.0, 1.0, 0.9], [2, 2, 3]])
def test_equal_coarse_pair_with_moving_fine_grid_claims_no_uncertainty(f):
    # e32 = 0 with e21 != 0: R = e21/e32 is undefined (#5970), so no uncertainty is claimed.
    u = load("study").uncertainty([4, 2, 1], f)
    assert u["state"] == "undefined"
    assert u["U_fine_pct"] is None


@pytest.mark.parametrize("f", [[1.0, 1.0, 1.0], [np.int32(3)] * 3, np.array([2.5, 2.5, 2.5])])
def test_three_equal_values_give_zero_uncertainty(f):
    u = load("study").uncertainty([4, 2, 1], f)
    assert u["state"] == "no change"
    assert u["U_fine_pct"] == 0.0


def test_nan_value_claims_no_uncertainty():
    u = load("study").uncertainty([4, 2, 1], [1.0, 1.0, float("nan")])
    assert u["U_fine_pct"] is None

def test_patterns_are_quoted_and_lattice_has_every_outer_face(tmp_path):
    of = load("ofcase")
    of.write(tmp_path / "T", {"boundaryField": {"duct.*": {"type": "zeroGradient"}}})
    assert '"duct.*"' in (tmp_path / "T").read_text(encoding="utf-8")
    lat = of.Lattice(([0, 1, 2], [0, 1], [0, 1]), ([(2, 1), (3, 1)], [(4, 1)], [(5, 1)]),
                     lambda i, j, k: "ab"[i], lambda i, j, k, side: "wall" + side[1], {"wallx": "wall"})
    assert lat.counts() == {"a": 40, "b": 60}
    lat.write(tmp_path / "blockMeshDict")
    txt = (tmp_path / "blockMeshDict").read_text(encoding="utf-8")
    assert txt.count("hex (") == 2
    faces = txt[txt.index("boundary"):].count("(") - 1 - 3        # list brackets
    assert faces == 10                                             # 2 x 6 less the shared face twice


def test_zero_fine_value_gives_no_percentages():
    """#6339: a fine value of 0 raised ZeroDivisionError; the percentages are undefined."""
    u = load("study").uncertainty([4, 2, 1], [1.0, 1.1, 0.0])
    assert u["change_fine_pct"] is None
    assert u["U_fine_pct"] is None
    assert u["R"] == pytest.approx(-1.1 / 0.1)


def test_zero_fine_value_with_monotonic_triplet_keeps_state():
    # e21 = 0.25, e32 = 1: order 2, extrapolated -1/12; only the percent of 0 is undefined.
    u = load("study").uncertainty([4, 2, 1], [1.25, 0.25, 0.0])
    assert u["state"] == "monotonic"
    assert u["order"] == pytest.approx(2.0)
    assert u["extrapolated"] == pytest.approx(-0.25 / 3)
    assert u["U_fine_pct"] is None


def test_all_zero_values_are_no_change():
    u = load("study").uncertainty([4, 2, 1], [np.int32(0), np.int64(0), 0.0])
    assert u["state"] == "no change"
    assert u["U_fine_pct"] == 0.0
