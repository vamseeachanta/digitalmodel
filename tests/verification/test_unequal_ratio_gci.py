"""Three-grid copies solve for the order with r21 and r32 separately (#5968).

Celik et al. (2008) Eq. (3). A mean refinement ratio gives the wrong order
and GCI when the two ratios differ. Reference cases:

* manufactured f = 1 + 0.2 h**1.7 on h = 1, 1.5, 3 (exact p 1.7, f_ext 1,
  fine-grid GCI 1.25 * 0.2 / 1.2 = 20.833 %);
* Celik et al. (2008) Table 1, column 1 (2-D, N = 18 000, 8 000, 4 500;
  phi = 6.063, 5.972, 5.863): published p 1.53, phi_ext 6.1685, GCI 2.2 %.
"""

import importlib.util
import math
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.solvers.openfoam.validation.referent_free_resistance import (
    GridLevel,
    grid_uncertainty,
)
from digitalmodel import verification
from digitalmodel.verification import GridConvergenceError, grid_convergence, mesh_independence

ROOT = Path(__file__).resolve().parents[2]


def _load(name, path):
    spec = importlib.util.spec_from_file_location(name, path)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


study = _load("cfd_runs_common_study", ROOT / "docs/domains/cfd/runs/common/study.py")
sloshing = _load("run_sloshing_convergence", ROOT / "scripts/cfd/run_sloshing_convergence.py")

H = (1.0, 1.5, 3.0)  # fine -> coarse


def _f(h):
    return 1.0 + 0.2 * h**1.7


GCI_EXACT_PCT = 100 * 1.25 * 0.2 / 1.2  # 20.833


# --- shared solver -----------------------------------------------------------

def test_observed_order_unequal_ratios_is_exact():
    e21, e32 = _f(H[1]) - _f(H[0]), _f(H[2]) - _f(H[1])
    assert verification.observed_order(e32 / e21, 1.5, 2.0) == pytest.approx(1.7, rel=1e-9)


def test_observed_order_equal_ratios_uses_closed_form():
    assert verification.observed_order(4.0, 2.0, 2.0) == pytest.approx(2.0, rel=1e-12)


def test_observed_order_accepts_numpy_scalars():
    p = verification.observed_order(np.float32(4.0), np.int32(2), np.int32(2))
    assert p == pytest.approx(2.0, rel=1e-6)


@pytest.mark.parametrize("ratio", [math.nan, math.inf, -2.0, 0.0])
def test_observed_order_refuses_bad_ratio(ratio):
    with pytest.raises(GridConvergenceError):
        verification.observed_order(ratio, 1.5, 2.0)


# --- referent_free_resistance.grid_uncertainty --------------------------------

def _levels(cells_dtype=int):
    # 3-D cells with h = (1000/cells)**(1/3) * 3 -> h = 1, 1.5, 3.
    cells = [27_000, 8_000, 1_000]
    return [GridLevel(name=n, cells=cells_dtype(c), value=_f(h))
            for n, c, h in zip(("fine", "medium", "coarse"), cells, H)]


@pytest.mark.parametrize("dtype", [int, np.int32])
def test_grid_uncertainty_unequal_ratios(dtype):
    out = grid_uncertainty(_levels(dtype))
    assert out["classification"] == "monotonic"
    assert out["constant_refinement_ratio"] is False
    assert out["observed_order"] == pytest.approx(1.7, rel=1e-6)
    assert out["extrapolated_value"] == pytest.approx(1.0, rel=1e-6)
    assert out["u_g"] == pytest.approx(1.25 * 0.2, rel=1e-6)


def test_grid_uncertainty_celik_table1_column1():
    # 2-D cell counts; convert to an equivalent 3-D count with the same h.
    n2d = [18_000, 8_000, 4_500]
    levels = [GridLevel(name=str(n), cells=n ** 1.5, value=v)
              for n, v in zip(n2d, (6.063, 5.972, 5.863))]
    out = grid_uncertainty(levels)
    assert out["observed_order"] == pytest.approx(1.53, abs=0.005)
    assert out["extrapolated_value"] == pytest.approx(6.1685, abs=5e-5)
    assert 100 * out["u_g"] / 6.063 == pytest.approx(2.2, abs=0.05)


# --- docs/domains/cfd/runs/common/study.py ------------------------------------

def test_study_uncertainty_unequal_ratios_is_exact():
    # Values 2.294601568, 1.398460372, 1.2 (coarse first). The old geometric
    # mean ratio sqrt(3) gave p = 2.744387; uncapped that is U 5.880572 %, and
    # with the default cap p_theory = 2 the old study.py reported
    # 125 * 0.198460372 / (1.2 * 2) = 10.336478 %. Exact: p 1.7, U 20.833333 %.
    out = study.uncertainty(H[::-1], [_f(h) for h in H[::-1]])
    assert out["state"] == "monotonic"
    assert out["order"] == pytest.approx(1.7, rel=1e-9)
    assert out["order_used"] == pytest.approx(1.7, rel=1e-9)
    assert out["extrapolated"] == pytest.approx(1.0, rel=1e-9)
    assert out["U_fine_pct"] == pytest.approx(GCI_EXACT_PCT, rel=1e-9)


@pytest.mark.parametrize("h", [
    [2.25, 1.5, 1.0],                                # VS-01 / HT-02, ratio 1.5
    [1.0, 2**-0.5, 0.5],                             # HT-03, ratio 1.414
    [1 / 1.0, 1 / 1.3, 1 / 1.69],                    # HT-04, ratio 1.3
    np.array([9, 6, 4], dtype=np.int32),             # NumPy integers
])
def test_study_uncertainty_constant_ratio_accepted(h):
    hs = [float(x) for x in h]
    out = study.uncertainty(h, [10 + 0.1 * x**2 for x in hs])
    assert out["state"] == "monotonic"
    assert out["order"] == pytest.approx(2.0, rel=1e-9)


# --- scripts/cfd/run_sloshing_convergence.py ----------------------------------

@pytest.mark.parametrize("dtype", [int, np.int32])
def test_sloshing_richardson_unequal_ratios(dtype):
    cpbs = [dtype(c) for c in (20, 40, 60)]  # h ∝ 1/cpb -> 3, 1.5, 1
    freqs = [_f(60 / c) for c in (20, 40, 60)]
    out = sloshing._richardson(cpbs, freqs)
    assert out["observed_order_p"] == pytest.approx(1.7, abs=1e-3)
    assert out["extrapolated_freq_hz"] == pytest.approx(1.0, abs=1e-6)
    assert out["gci_fine_pct"] == pytest.approx(GCI_EXACT_PCT, abs=1e-3)


def test_sloshing_richardson_nan_frequency_gives_none():
    assert sloshing._richardson([80, 120, 160], [1.0, math.nan, 1.1]) is None


# --- second-reader review, round 2 ---------------------------------------------

def test_observed_order_near_equal_ratios_below_limit_has_no_order():
    # ln(1.500000001)/ln(1.5) = 1.0000000016: e32/e21 below it has no p > 0.
    with pytest.raises(GridConvergenceError):
        verification.observed_order(1.0000000005, 1.5, 1.500000001)


@pytest.mark.parametrize("dtype", [int, np.int32, np.int64])
def test_grid_uncertainty_unequal_ratios_with_r_above_one_converges(dtype):
    # Cube roots give h = 1, 3, 4 and f = 1 + h exactly: R = 2/1 = 2, yet p = 1.
    levels = [GridLevel(str(n), dtype(n), f) for n, f in [(1728000, 2), (64000, 4), (27000, 5)]]
    out = grid_uncertainty(levels)
    assert out["classification"] == "monotonic"
    assert out["estimable"] is True
    assert out["convergence_ratio"] == pytest.approx(2.0)
    assert out["observed_order"] == pytest.approx(1.0, rel=1e-9)
    assert out["extrapolated_value"] == pytest.approx(1.0, rel=1e-9)
    assert out["u_g"] == pytest.approx(1.25, rel=1e-9)  # 1.25 * 2 / (3 - 1)
    assert verification.grid_convergence([1, 3, 4], [2, 4, 5]).p == pytest.approx(1.0)


def test_grid_uncertainty_equal_ratios_with_r_above_one_is_divergent():
    # 2x refinement each step (8x cells); changes 2 then 1 -> R = 2, divergent.
    levels = [GridLevel(str(n), n, f) for n, f in [(512_000, 2.0), (64_000, 4.0), (8_000, 5.0)]]
    out = grid_uncertainty(levels)
    assert out["classification"] == "divergent"
    assert out["estimable"] is False


def test_grid_uncertainty_unequal_ratios_no_positive_order_is_divergent():
    # h = 1, 1.25, 4 (r21 1.25, r32 3.2); e32/e21 = 1.2 < ln(3.2)/ln(1.25) = 5.21.
    levels = [GridLevel(str(n), n, f) for n, f in [(64_000, 1.0), (32_768, 1.5), (1_000, 2.1)]]
    out = grid_uncertainty(levels)
    assert out["classification"] == "divergent"
    assert out["estimable"] is False


def test_grid_uncertainty_nan_value_is_not_estimable():
    levels = [GridLevel(str(n), n, f) for n, f in [(27_000, 1.0), (8_000, math.nan), (1_000, 1.3)]]
    out = grid_uncertainty(levels)
    assert out["estimable"] is False
    assert out["classification"] == "non_finite_input"


def test_study_uncertainty_small_ratio_difference_solves_both_ratios():
    # Ratios 1.512 and 1.5 differ by 0.8 %. Exact p = 0.1, f_ext = 1,
    # U = 125 * 0.01 / 1.01 = 1.237624 %; a mean ratio gave 0.822416 %.
    h = [2.268, 1.5, 1.0]
    out = study.uncertainty(h, [1 + 0.01 * x**0.1 for x in h])
    assert out["state"] == "monotonic"
    assert out["order"] == pytest.approx(0.1, rel=1e-9)
    assert out["extrapolated"] == pytest.approx(1.0, rel=1e-9)
    assert out["U_fine_pct"] == pytest.approx(125 * 0.01 / 1.01, rel=1e-9)


@pytest.mark.parametrize("h", [[4.04, 2, 1], [4.0401, 2, 1], [4.0399, 2, 1]])
def test_study_uncertainty_no_ratio_cutoff(h):
    # The former 1 % cutoff sat at 4.04/2/1; every side now solves Eq. (3).
    out = study.uncertainty(h, [1 + 0.1 * x**2 for x in h])
    assert out["state"] == "monotonic"
    assert out["order"] == pytest.approx(2.0, rel=1e-9)


def test_study_uncertainty_unequal_ratios_r_above_one_converges():
    # Same data as the grid_uncertainty case: h = 4, 3, 1, f = 1 + h, R = 2.
    out = study.uncertainty([4, 3, 1], [5, 4, 2])
    assert out["state"] == "monotonic"
    assert out["order"] == pytest.approx(1.0, rel=1e-9)
    assert out["U_fine_pct"] == pytest.approx(100 * 1.25 * 1 / 2, rel=1e-9)


@pytest.mark.parametrize("f", [[1.3, math.nan, 1.0], [math.nan, math.nan, math.nan]])
def test_study_uncertainty_nan_value_is_undefined(f):
    out = study.uncertainty([3, 1.5, 1], f)
    assert out["state"] == "undefined"
    assert out["U_fine_pct"] is None


@pytest.mark.parametrize("h", [[1, 1.5, 3], [3, 3, 1], [3, math.nan, 1]])
def test_study_uncertainty_refuses_misordered_spacing(h):
    with pytest.raises(ValueError, match="spacing"):
        study.uncertainty(h, [1.3, 1.1, 1.0])


# --- round 3: the zero-order limit, spacing checks, non-finite values ---------
# Fine first h = 27, 48, 64 (or cells 262 144 / 46 656 / 19 683, cube roots
# 64 / 36 / 27): r21 = 16/9 = (4/3)**2 and r32 = 4/3, so the p -> 0 limit
# ln(r32)/ln(r21) is exactly 1/2. Values 1, 3, 4 give e32/e21 = 1/2, equal to
# the limit. With x = (4/3)**p > 1 Eq. (3) needs x**2/(x + 1) > 1/2, so no
# positive order exists; floating point rounds the limit to 0.4999999999999999.
# h = 27, 45, 125 is the analogous limit of 2: r21 = 5/3, r32 = 25/9.

def test_observed_order_refuses_the_zero_order_limit():
    with pytest.raises(GridConvergenceError):
        verification.observed_order(0.5, 48 / 27, 64 / 48)
    with pytest.raises(GridConvergenceError):
        verification.observed_order(2.0, 45 / 27, 125 / 45)


@pytest.mark.parametrize("ratio", [1.0 + 2.2e-16, 1.0 + 4.4e-16])
def test_observed_order_equal_ratios_refuses_rounding_above_one(ratio):
    with pytest.raises(GridConvergenceError):
        verification.observed_order(ratio, 2.0, 2.0)


def test_observed_order_just_above_the_limit_still_solves():
    # Manufactured f = 1 + h**0.01 on h = 1, 16/9, 64/27 (r21 16/9, r32 4/3).
    h = (1.0, 16 / 9, 64 / 27)
    f = [1 + x**0.01 for x in h]
    p = verification.observed_order((f[2] - f[1]) / (f[1] - f[0]), h[1] / h[0], h[2] / h[1])
    assert p == pytest.approx(0.01, rel=1e-6)


@pytest.mark.parametrize("h,f", [([64, 48, 27], [4, 3, 1]), ([125, 45, 27], [4, 2, 1]),
                                 (np.array([64, 48, 27], dtype=np.int32), [4, 3, 1])])
def test_study_uncertainty_zero_order_limit_has_no_estimate(h, f):
    out = study.uncertainty(h, f)
    assert out["state"] == "divergent"
    assert out["U_fine_pct"] is None
    assert "order" not in out


def test_grid_uncertainty_zero_order_limit_has_no_estimate():
    levels = [GridLevel(str(n), n, v) for n, v in [(262_144, 1), (46_656, 3), (19_683, 4)]]
    out = grid_uncertainty(levels)
    assert out["estimable"] is False
    assert out["u_g"] is None
    assert out["classification"] == "divergent"


def test_sloshing_richardson_zero_order_limit_gives_none():
    # cpb 27, 36, 64: fine-first h = 1/64, 1/36, 1/27, r = 16/9 then 4/3.
    assert sloshing._richardson([27, 36, 64], [4.0, 3.0, 1.0]) is None


@pytest.mark.parametrize("h", [[-4, -2, -1], [4, 2, 0], [4, 2, -1], [math.inf, 2, 1],
                               [4, 2, math.nan], [4, 4, 1]])
def test_study_uncertainty_refuses_invalid_spacing(h):
    with pytest.raises(ValueError, match="spacing"):
        study.uncertainty(h, [5, 3, 2])


@pytest.mark.parametrize("values", [[math.inf, 2, 3], [1, 2, math.inf], [1, -math.inf, 3],
                                    [math.nan, math.nan, math.nan]])
def test_grid_uncertainty_non_finite_value_is_not_a_result(values):
    # Resistance example of round 1: 1 728 000 / 64 000 / 27 000 cells.
    cells = [1_728_000, 64_000, 27_000]
    out = grid_uncertainty([GridLevel(str(c), c, v) for c, v in zip(cells, values)])
    # #6157 on main labels this "non_finite_input": no ratio, no estimate,
    # and not the divergent branch.
    assert out["classification"] == "non_finite_input"
    assert out["estimable"] is False
    assert out["u_g"] is None
    assert out["convergence_ratio"] is None
    assert "non-finite" in out["note"]


def test_grid_uncertainty_non_finite_value_two_levels_is_not_a_result():
    out = grid_uncertainty([GridLevel("a", 64_000, 1.0), GridLevel("b", 8_000, math.inf)])
    assert out["estimable"] is False
    assert out["classification"] == "non_finite_input"


@pytest.mark.parametrize("h", [[3, 4, 8], [5, 6, 12]])
def test_alternating_quadratic_order(h):
    a, b, c = h
    f = [1000 + a*a, 1000 - b*b, 1000 + c*c]
    result = verification.grid_convergence(h, f)
    assert result.p == pytest.approx(2)
    assert result.gci_fine_pct == pytest.approx(125 * (a*a + b*b) / f[0] / ((b/a)**2 - 1))
    with pytest.raises(GridConvergenceError):
        verification.grid_convergence(h, f, max_iter=1)


@pytest.mark.parametrize("h,f,fs", [
    ([True, 2, 4], [1, 2, 4], 1.25),
    ([1, 2, 4], [np.bool_(True), 2, 4], 1.25),
    ([1, 2, 4], [1, 2, 4], True),
])
def test_grid_refuses_boolean(h, f, fs):
    with pytest.raises((TypeError, ValueError)):
        verification.grid_convergence(h, f, fs=fs)


@pytest.mark.parametrize("first,target", [(True, 1), (1, True)])
def test_recommendation_refuses_boolean(first, target):
    with pytest.raises((TypeError, ValueError)):
        verification.mesh_independence([1, 2, 4], [first, 1.005, 1.015], target_gci_pct=target)


# Refinement ratio exactly on the 1.1 limit, built from decimal sizes (#9059).

# 1.21 / 1.1 = 1.0999999999999999 in floating point: on the limit, not below.
H_LIMIT = [1.0, 1.1, 1.21]
F_LIMIT = [2.0, 2.21, 2.4641]


def test_grid_convergence_accepts_ratio_on_the_limit():
    assert H_LIMIT[2] / H_LIMIT[1] < 1.1  # the rounding the fix must absorb
    study = grid_convergence(H_LIMIT, F_LIMIT)
    assert math.isclose(study.r32, 1.1, rel_tol=1e-9)
    assert study.r21 == 1.1
    assert study.p > 0 and math.isfinite(study.gci_fine_pct)


def test_mesh_independence_accepts_ratio_on_the_limit():
    study = mesh_independence(H_LIMIT, F_LIMIT, target_gci_pct=100)
    assert study.h == (1.0, 1.1, 1.21)
    assert math.isfinite(study.f_ext)


@pytest.mark.parametrize("coarse", [1.0999 * 1.1, 1.1 * 1.1 * (1 - 1e-8)])
def test_ratio_just_below_the_limit_is_still_refused(coarse):
    with pytest.raises(GridConvergenceError):
        grid_convergence([1.0, 1.1, coarse], F_LIMIT)
    with pytest.raises(GridConvergenceError):
        mesh_independence([1.0, 1.1, coarse], F_LIMIT, target_gci_pct=1)


def test_numpy_integer_and_array_inputs():
    study = grid_convergence(np.array([1, 2, 4], dtype=np.int32), np.array([125, 126, 128]))
    assert study.r21 == 2.0 and study.p == pytest.approx(1)
    assert mesh_independence(
        np.array([1, 2, 4], dtype=np.int32), [125, 126, 128], target_gci_pct=10
    ).recommended_h == 2


@pytest.mark.parametrize(
    "h, f",
    [
        ([1.0, True, 4.0], [1.0, 2.0, 4.0]),
        ([1.0, 2.0, 4.0], [1.0, np.bool_(True), 4.0]),
        ([1.0, 2.0, 4.0], [125.0, math.nan, 128.0]),
        ([1.0, 2.0, 4.0], [125.0, 126.0, 1 + 2j]),
        ([1.0, "2", 4.0], [125.0, 126.0, 128.0]),
        ([1.0, 2.0, 4.0], [125.0, None, 128.0]),
        (np.ma.masked_array([1.0, 2.0, 4.0], [0, 1, 0]), [125.0, 126.0, 128.0]),
        (np.array([1, 2, 4], dtype="timedelta64[s]"), [125.0, 126.0, 128.0]),
    ],
)
def test_malformed_values_are_refused(h, f):
    with pytest.raises((TypeError, ValueError)):
        grid_convergence(h, f)
    with pytest.raises((TypeError, ValueError)):
        mesh_independence(h, f, target_gci_pct=10)


@pytest.mark.parametrize("bad", [True, np.bool_(True), None, "1.25", 1 + 0j, math.nan])
def test_malformed_scalars_are_refused(bad):
    with pytest.raises((TypeError, ValueError)):
        grid_convergence([1, 2, 4], [125, 126, 128], fs=bad)
    with pytest.raises((TypeError, ValueError)):
        mesh_independence([1, 2, 4], [125, 126, 128], target_gci_pct=bad)


def test_nan_stays_a_grid_convergence_error_for_callers():
    # openfoam.convergence_guard and grid_convergence catch only this class.
    with pytest.raises(GridConvergenceError):
        grid_convergence([1, 2, 4], [125, math.nan, 128])
    with pytest.raises(GridConvergenceError):
        grid_convergence([1, 2, 4], [125, 126, 128], fs=math.nan)
    with pytest.raises(GridConvergenceError):
        mesh_independence([1, 2, 4], [125, math.inf, 128], target_gci_pct=1)
    from digitalmodel.solvers.openfoam.convergence_guard import Triplet, repository_gci

    assert repository_gci(Triplet("x", (1, 2, 4), (125, math.nan, 128)))["status"] == "NOT_ESTABLISHED"


@pytest.mark.parametrize("h", [[0.1, 0.11, 0.121], [15 * 0.1, 15 * 0.11, 15 * 0.121]])
def test_decimal_triplets_on_the_limit_recover_second_order(h):
    assert min(b / a for a, b in zip(h, h[1:])) < 1.1
    assert grid_convergence(h, [1 + x**2 for x in h]).p == pytest.approx(2, rel=1e-9)


def test_last_unpaired_ratio_on_the_limit_in_a_four_mesh_study():
    h = [0.5, 1.0, 1.1, 1.21]  # last pair 1.21 / 1.1 = 1.0999999999999999
    assert h[3] / h[2] < 1.1
    study = mesh_independence(h, [1 + x**2 for x in h], target_gci_pct=100)
    assert study.p == pytest.approx(2) and len(study.gci_pct) == 3


def test_gmsh_mesh_convergence_passes_the_on_limit_triplet_through():
    from digitalmodel.solvers.gmsh_meshing.convergence import mesh_convergence

    result = mesh_convergence(H_LIMIT[::-1], F_LIMIT[::-1])
    assert result.sizes_used == (1.0, 1.1, 1.21)
    assert result.convergence_class == "monotone"
