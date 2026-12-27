"""Mesh convergence driver (#9051): observed order and GCI from sizes and values.

Worked case (h**2 law, r = 2): h = 0.25, 0.5, 1.0; f = 1 + h**2.
p = ln((2.0 - 1.25) / (1.25 - 1.0625)) / ln 2 = 2.
f_ext = 1.0625 + (1.0625 - 1.25) / (2**2 - 1) = 1.0.
GCI fine = 1.25 * |(1.0625 - 1.25) / 1.0625| / 3 = 7.353 %.
"""

import math

import numpy as np
import pytest

from digitalmodel.solvers.gmsh_meshing.convergence import mesh_convergence

H = [0.25, 0.5, 1.0]
F = [1.0625, 1.25, 2.0]


def test_worked_case_h_squared():
    rec = mesh_convergence(H, F)
    assert rec.p == pytest.approx(2.0, abs=1e-6)
    assert rec.f_ext == pytest.approx(1.0, abs=1e-9)
    assert rec.gci_fine_pct == pytest.approx(7.353, abs=1e-3)
    assert rec.sizes_used == (0.25, 0.5, 1.0)
    assert rec.values_used == (1.0625, 1.25, 2.0)
    assert rec.convergence_class == "monotone"


def test_coarse_first_order_gives_same_result():
    assert mesh_convergence(H[::-1], F[::-1]) == mesh_convergence(H, F)


def test_shuffled_order_and_numpy_float_types():
    rec = mesh_convergence(
        np.array([0.5, 1.0, 0.25], dtype=np.float32), [np.float64(1.25), 2.0, 1.0625]
    )
    assert rec.p == pytest.approx(2.0, abs=1e-6)


def test_numpy_int32_sizes_accepted():
    # f = 10 + h**2 on h = 1, 2, 4 (int32): p = 2, f_ext = 10.
    rec = mesh_convergence(np.array([1, 2, 4], dtype=np.int32), [11, 14, 26])
    assert rec.p == pytest.approx(2.0, abs=1e-9)
    assert rec.f_ext == pytest.approx(10.0, abs=1e-9)


def test_more_than_three_uses_three_finest():
    sizes = [0.25, 0.5, 1.0, 2.0]
    values = [1 + h * h for h in sizes]
    values[-1] = 99.0  # the coarsest mesh must not be read
    rec = mesh_convergence(sizes, values)
    assert rec.sizes_used == (0.25, 0.5, 1.0)
    assert rec.f_ext == pytest.approx(1.0, abs=1e-9)


def test_decimal_built_sizes_on_the_edge():
    # Sizes built from 0.1 steps the way callers build them.
    sizes = [0.1 * 1, 0.1 * 2, 0.1 * 4]
    rec = mesh_convergence(sizes, [1 + h * h for h in sizes])
    assert rec.p == pytest.approx(2.0, abs=1e-6)
    assert rec.f_ext == pytest.approx(1.0, abs=1e-9)


def test_oscillatory_class_reported():
    rec = mesh_convergence(H, [1.0, 1.2, 0.9])
    assert rec.convergence_class == "oscillatory"


def test_fs_passed_through():
    rec = mesh_convergence(H, F, fs=3.0)
    assert rec.gci_fine_pct == pytest.approx(7.353 * 3.0 / 1.25, abs=1e-3)


def test_two_meshes_refused_by_the_driver():
    with pytest.raises(ValueError, match="at least three meshes"):
        mesh_convergence(H[:2], F[:2])


@pytest.mark.parametrize(
    "sizes, values",
    [
        (H[:2], F[:2]),  # two meshes
        ([], []),  # none
        (H, F[:2]),  # length mismatch
        ([0.25, 0.5, 0.5], [1.0, 1.1, 1.2]),  # duplicate size
        ([0.3, 0.1 * 3, 1.0], [1.0, 1.1, 1.2]),  # duplicate size within rounding
        ([0.25, 0.5, 1.0, 1.0], F + [5.0]),  # duplicate outside the three finest
        ([0.25, 0.5, 1.0, 0.1 * 10], F + [5.0]),  # same, built from 0.1 steps
        ([0.25, float("nan"), 1.0], F),  # NaN size
        (H, [1.0625, float("nan"), 2.0]),  # NaN value
        (H, [1.0625, math.inf, 2.0]),  # infinite value
        ([0.0, 0.5, 1.0], F),  # zero size
        ([-0.25, 0.5, 1.0], F),  # negative size
        ([True, 0.5, 1.0], F),  # boolean in a list
        (np.array([True, False, True]), F),  # boolean array
        (H, [1.0625, np.bool_(True), 2.0]),  # NumPy boolean value
        (["0.25", "0.5", "1.0"], F),  # text sizes
        (H, ["a", "b", "c"]),  # text values
        ("0.25,0.5,1.0", F),  # malformed text
        (H, [1.0625, None, 2.0]),  # None value
        (None, F),  # missing column
        (H, [1.0625, 1.25 + 1j, 2.0]),  # complex value
        (np.ma.array(H, mask=[0, 1, 0]), F),  # masked entry
        (np.array([1, 2, 4], dtype="timedelta64[s]"), F),  # time values
        ([[0.25, 0.5, 1.0]], [F]),  # 2-D input
        (0.25, 1.0625),  # scalar input
    ],
)
def test_bad_meshes_refused(sizes, values):
    with pytest.raises(ValueError):
        mesh_convergence(sizes, values)


@pytest.mark.parametrize(
    "fs", [True, np.bool_(True), 0.0, -1.0, math.nan, None, "1.25", 1 + 0j]
)
def test_bad_safety_factor_refused(fs):
    with pytest.raises(ValueError):
        mesh_convergence(H, F, fs=fs)
