"""`_richardson` in scripts/cfd/run_sloshing_convergence.py refuses non-convergent triplets (#5969).

ITTC 7.5-03-01-01 Rev. 02 (2008), p. 5, Eqs. 9-12, applies generalized Richardson
extrapolation only to monotonic convergence, 0 < R < 1 with R = e21/e32 fine-first.
Celik et al. (2008) supply the extrapolation and GCI formulas; their procedure itself
also evaluates oscillatory triplets (Table 1, oscillatory column), so the 0 < R < 1
restriction is ITTC's, not Celik's.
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
        # 0.1 Hz decimal steps; binary64 gives 0.10000000000000009 then
        # 0.09999999999999987, an apparent shrink that must not pass.
        pytest.param([1.0, 1.1, 1.2], id="equal-differences-ascending"),
        pytest.param([0.3, 0.6, 0.9], id="equal-differences-0.3"),
        pytest.param([1.0, 1.1, 1.1 + 1e-16], id="fine-step-roundoff-zero"),
        pytest.param([None, None, None], id="missing-column"),
        pytest.param([1.0, None, 1.1], id="missing-middle"),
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
    assert rich(cpb, [np.float32(f) for f in (1.0, 1.1, 1.2)]) is None
    assert rich(np.array(CPB, dtype=np.int32), np.array([1.0, 1.1, 1.2])) is None


@pytest.mark.parametrize("step", [0.1, 0.3, 1e-3, 121e-6])
@pytest.mark.parametrize("base", [0.1, 0.756, 1.0, 3.7, 1234.5])
def test_richardson_refuses_equal_decimal_steps_both_directions(base, step):
    up = [base, base + step, base + 2 * step]
    assert rich(CPB, up) is None
    assert rich(CPB, up[::-1]) is None


@pytest.mark.parametrize("dtype", [np.float32, np.float64, float])
@pytest.mark.parametrize("step", [0.1, 0.3, 0.07, 1e-3, 121e-6])
@pytest.mark.parametrize("base", [0.1, 0.756, 1.0, 3.7, 12.3])
def test_richardson_refuses_equal_steps_at_input_precision(base, step, dtype):
    # float32 values carry ~1.2e-7 relative roundoff; the allowance follows the input type.
    up = [dtype(base + k * step) for k in range(3)]
    cpb = np.array(CPB, dtype=np.int32)
    assert rich(cpb, up) is None
    assert rich(cpb, up[::-1]) is None


def test_richardson_float32_convergent_triplet_still_accepted():
    out = rich(CPB, [np.float32(f) for f in (1.00, 1.10, 1.15)])
    assert out is not None and out["observed_order_p"] == pytest.approx(1.0, abs=1e-3)


def test_richardson_keeps_published_record_triplet():
    # docs/api/cfd/sloshing-convergence.json, 40/80/160 cells per breadth:
    # increments 121 and 106 microHz, p = log2(121/106) = 0.190943,
    # f0 = 0.755807 + 106e-6/(121/106 - 1) = 0.756556 Hz,
    # GCI = 1.25 * (106e-6/0.755807) / 0.141509 = 0.1239 %.
    out = rich(CPB, [0.75558, 0.755701, 0.755807])
    assert out == {"observed_order_p": 0.191,
                   "extrapolated_freq_hz": 0.756556,
                   "gci_fine_pct": 0.1239}


def test_richardson_needs_three_grids():
    assert rich([40, 80], [1.0, 1.1]) is None
