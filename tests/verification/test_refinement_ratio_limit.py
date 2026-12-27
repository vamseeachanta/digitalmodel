"""A refinement ratio of exactly 1.1 built from decimal sizes is accepted (#9059).

1.21 / 1.1 evaluates to 1.0999999999999999 in binary floating point. The
values follow f = 1 + h**2, so the closed-form comparator is order p = 2 and
extrapolated value 1.0. Fine-grid GCI (Slater 2021, NPARC, GCI section,
Fs = 1.25): 1.25 * |(2.21 - 2.0) / 2.0| / (1.1**2 - 1) * 100 = 62.5 %.
"""

import pytest

from digitalmodel.verification import (
    GridConvergenceError,
    grid_convergence,
    mesh_independence,
)

SIZES = [1.0, 1.1, 1.21]
VALUES = [2.0, 2.21, 2.4641]


def test_decimal_sizes_fall_just_under_the_limit():
    assert SIZES[2] / SIZES[1] < 1.1


def test_grid_convergence_accepts_ratio_on_limit():
    study = grid_convergence(SIZES, VALUES)
    assert study.p == pytest.approx(2)
    assert study.f_ext == pytest.approx(1.0)
    assert study.gci_fine_pct == pytest.approx(62.5)


def test_mesh_independence_accepts_ratio_on_limit():
    study = mesh_independence(SIZES, VALUES, target_gci_pct=100)
    assert study.p == pytest.approx(2)
    assert study.f_ext == pytest.approx(1.0)
    assert study.gci_pct[0] == pytest.approx(62.5)


@pytest.mark.parametrize("coarse", [1.199, 1.2])
def test_ratio_below_limit_still_refused(coarse):
    # 1.2 / 1.1 = 1.0909 and 1.199 / 1.1 = 1.09 are clearly below 1.1.
    values = [1 + h**2 for h in (1.0, 1.1, coarse)]
    with pytest.raises(GridConvergenceError):
        grid_convergence([1.0, 1.1, coarse], values)
    with pytest.raises(GridConvergenceError):
        mesh_independence([1.0, 1.1, coarse], values, target_gci_pct=100)


def test_gmsh_mesh_convergence_accepts_ratio_on_limit():
    # The #9051 driver passes the three finest meshes to grid_convergence.
    from digitalmodel.solvers.gmsh_meshing.convergence import mesh_convergence

    rec = mesh_convergence(SIZES, VALUES)
    assert rec.p == pytest.approx(2)
    assert rec.f_ext == pytest.approx(1.0)
    assert rec.gci_fine_pct == pytest.approx(62.5)
