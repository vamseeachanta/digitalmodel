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


# After-merge read of #6165, point 2: a strictly monotone triplet (R = 0.5) whose
# change in step lies inside the float32 roundoff allowance. Steps are exactly
# 16 eps and 8 eps (eps = 2**-23); e21 - e32 = 8 eps <= 8 eps * (1 + 24 eps).
_E32 = 2.0 ** -23
_ROUNDOFF_MONOTONE = [1.0, 1.0 + 16 * _E32, 1.0 + 24 * _E32]


@pytest.mark.parametrize(
    "cpb",
    [
        pytest.param(CPB, id="int"),
        pytest.param([np.int64(c) for c in CPB], id="np-int64"),
        pytest.param(np.array(CPB, dtype=np.int16), id="np-int16-array"),
    ],
)
def test_richardson_rejects_float32_monotone_triplet_within_roundoff(cpb):
    freqs = np.array(_ROUNDOFF_MONOTONE, dtype=np.float32)
    # The float32 values are exact: no rounding hides the intended steps.
    assert [float(x) for x in freqs] == _ROUNDOFF_MONOTONE
    assert rich(cpb, freqs) is None          # intended guard, kept
    assert rich(cpb, freqs[::-1]) is None


def test_richardson_accepts_same_triplet_in_binary64():
    # In binary64 the allowance is 8 * 2**-52 * (1 + 24 eps32) = 1.78e-15, far below
    # the 9.54e-7 change in step, so p = log2(16/8) = 1, f0 = 1 + 32 eps32
    # = 1.0000038147 -> 1.000004 Hz, GCI = 125 * 8 eps32 / (1 + 24 eps32)
    # = 1.19209e-4 % -> 0.0001 %.
    for freqs in (_ROUNDOFF_MONOTONE, np.array(_ROUNDOFF_MONOTONE, dtype=np.float64)):
        assert rich([np.int64(c) for c in CPB], freqs) == {
            "observed_order_p": 1.0,
            "extrapolated_freq_hz": 1.000004,
            "gci_fine_pct": 0.0001,
        }


@pytest.mark.parametrize(
    "freqs",
    [
        pytest.param(np.full(3, np.nan, dtype=np.float32), id="float32-all-nan"),
        pytest.param(np.array([1.0, np.nan, 1.1], dtype=np.float32), id="float32-nan-middle"),
        pytest.param(np.array([None, None, None], dtype=object), id="object-missing-column"),
    ],
)
def test_richardson_unusual_numpy_inputs(freqs):
    assert rich(np.array(CPB, dtype=np.int64), freqs) is None


_CHANGELOG = Path(__file__).resolve().parents[2] / "changelog.d" / "5969-sloshing-richardson-divergence.md"


def test_changelog_does_not_claim_all_monotone_triplets_unchanged():
    # The fragment must not promise unchanged values for every monotone convergent
    # triplet: the float32 case above changed from p = 1 to None.
    text = _CHANGELOG.read_text(encoding="utf-8")
    assert "Monotone convergent triplets and the published record give unchanged values" not in text
    assert "The published record is unchanged" in text
    assert "within the roundoff allowance" in text
