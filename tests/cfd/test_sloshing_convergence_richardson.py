"""`_richardson` in scripts/cfd/run_sloshing_convergence.py refuses non-convergent triplets (#5969).

Celik et al. (2008) / ITTC 7.5-03-01-01 give a Richardson estimate only for
monotone convergence (0 < e21/e32 < 1, fine-first), i.e. observed order p > 0.
"""
from __future__ import annotations

import importlib.util
import math
from pathlib import Path

import numpy as np
import pytest

_SCRIPT = Path(__file__).resolve().parents[2] / "scripts" / "cfd" / "run_sloshing_convergence.py"


def _load():
    spec = importlib.util.spec_from_file_location("run_sloshing_convergence_under_test", _SCRIPT)
    mod = importlib.util.module_from_spec(spec)
    try:
        spec.loader.exec_module(mod)
    except ImportError as exc:  # pragma: no cover - solver extras missing
        pytest.skip(f"script imports unavailable: {exc}")
    return mod


rich = _load()._richardson
CPB = [40, 80, 160]


@pytest.mark.parametrize(
    "freqs",
    [
        pytest.param([1.15, 1.10, 1.00], id="divergent"),
        pytest.param([1.2, 1.1, 1.0], id="equal-differences-p0"),
        pytest.param([0.9, math.nan, 1.0], id="nan-middle"),
        pytest.param([math.nan, math.nan, math.nan], id="all-nan"),
        pytest.param([1.0, 1.1, math.inf], id="inf-fine"),
        pytest.param([1.0, 1.2, 1.1], id="oscillatory"),
        pytest.param([1.0, 1.0, 1.0], id="no-change"),
    ],
)
def test_richardson_refuses_non_convergent_triplets(freqs):
    assert rich(CPB, freqs) is None


def test_richardson_monotone_convergent_value_unchanged():
    # Differences halve each refinement at r = 2 -> p = 1 exactly; f_ext = f3 + (f3 - f2).
    out = rich(CPB, [1.00, 1.10, 1.15])
    assert out == {"observed_order_p": 1.0,
                   "extrapolated_freq_hz": 1.2,
                   "gci_fine_pct": pytest.approx(1.25 * 0.05 / 1.15 * 100, abs=1e-4)}
    assert out["gci_fine_pct"] > 0


def test_richardson_accepts_numpy_integer_and_float_inputs():
    cpb = [np.int32(c) for c in CPB]
    freqs = [np.float64(f) for f in (1.00, 1.10, 1.15)]
    out = rich(cpb, freqs)
    assert out is not None and out["observed_order_p"] == pytest.approx(1.0)
    assert rich(cpb, [np.float64(f) for f in (1.15, 1.10, 1.00)]) is None


def test_richardson_needs_three_grids():
    assert rich([40, 80], [1.0, 1.1]) is None
