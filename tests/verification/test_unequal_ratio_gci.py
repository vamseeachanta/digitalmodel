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
from digitalmodel.verification import GridConvergenceError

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

def test_study_uncertainty_refuses_unequal_ratios():
    # Mean-ratio answer would be p 2.744 and U 5.881 % against exact 20.833 %.
    with pytest.raises(ValueError, match="refinement ratios differ"):
        study.uncertainty(H[::-1], [_f(h) for h in H[::-1]])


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
