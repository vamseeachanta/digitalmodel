"""P15: repository copies of the three-grid GCI on the matched cases, without pyGCS.

These tests check the repository convergence code named in
docs/domains/cfd/pygcs-matched-cases.md (Table 4): the OpenFOAM guard,
``referent_free_resistance.grid_uncertainty``, ``runs/common/study.py``,
``run_sloshing_convergence._richardson`` and the MYSTRAN two-level
extrapolation. None of them uses pyGCS. They used to sit in
``test_pygcs_matched_cases.py``, which skips without the optional pyGCS
comparator, so CI collected and skipped them (#6634 after-merge read).

The case inputs are the same as in ``test_pygcs_matched_cases.CASES``:
h fine -> coarse, f fine -> coarse.
"""

from __future__ import annotations

import importlib.util
import re
import runpy
from pathlib import Path

import pytest

from digitalmodel.verification import GridConvergenceError, grid_convergence

ROOT = Path(__file__).resolve().parents[3]
REPORT = ROOT / "docs/domains/cfd/pygcs-matched-cases.md"
PYGCS_MODULE = Path(__file__).with_name("test_pygcs_matched_cases.py")
NAN = float("nan")

# Same inputs as test_pygcs_matched_cases.CASES (h fine -> coarse, f fine -> coarse).
CASES = {
    "celik_t1_col1": (tuple(n ** -0.5 for n in (18000, 8000, 4500)), (6.063, 5.972, 5.863)),
    "nparc": ((1.0, 2.0, 4.0), (0.97050, 0.96854, 0.96178)),
    "monotone_constant_ratio": ((1.0, 2.0, 4.0), (1.1, 1.4, 2.6)),
    "monotone_varying_ratio": ((1.0, 1.5, 3.0), tuple(1.0 + 0.2 * x**1.7 for x in (1.0, 1.5, 3.0))),
    "equal_coarse_pair": ((1.0, 2.0, 4.0), (1.1, 1.0, 1.0)),
    "divergent_monotone": ((1.0, 2.0, 4.0), (1.0, 1.1, 1.15)),
    "divergent_oscillatory": ((1.0, 2.0, 4.0), (1.0, 1.1, 1.05)),
    "equal_differences": ((1.0, 2.0, 4.0), (1.0, 1.1, 1.2)),
    "nan_value": ((1.0, 2.0, 4.0), (1.0, NAN, 0.9)),
    "zero_fine_value": ((1.0, 2.0, 4.0), (0.0, 0.01, 0.04)),
}


def ours(h, f):
    try:
        g = grid_convergence(h, f)
    except GridConvergenceError:
        return None
    return {"p": g.p, "f_ext": g.f_ext, "gci": g.gci_fine_pct}


@pytest.fixture(scope="module")
def guard_mod():
    from digitalmodel.solvers.openfoam import convergence_guard

    return convergence_guard


@pytest.fixture(scope="module")
def study():
    spec = importlib.util.spec_from_file_location("p15_study", ROOT / "docs/domains/cfd/runs/common/study.py")
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod.uncertainty


@pytest.fixture(scope="module")
def slosh():
    return runpy.run_path(str(ROOT / "scripts/cfd/run_sloshing_convergence.py"), run_name="p15")["_richardson"]


@pytest.fixture(scope="module")
def referent():
    from digitalmodel.solvers.openfoam.validation.referent_free_resistance import GridLevel, grid_uncertainty

    def run(h, f):
        return grid_uncertainty([GridLevel(n, round(x**-3 * 1e9), v) for n, x, v in zip("fmc", h, f)])

    return run


def _cpb(h):
    return [1 / x for x in h]


# --- OpenFOAM guard -------------------------------------------------------------------------------


def test_divergent_oscillatory_guard_refuses(guard_mod):
    # Case 13: grid_convergence returns diagnostics; the OpenFOAM guard rejects them.
    t = guard_mod.Triplet("divergent oscillatory", *CASES["divergent_oscillatory"], formal_order=2.0)
    assert guard_mod.guard(t, 1.0, use_pygcs=False)["verdict"] == "NOT_ESTABLISHED"


def test_zero_fine_value_is_not_a_pass(guard_mod):
    # Case 16: NaN relative GCI. The guard reported PASS before #6084 (#5967); now NOT_ESTABLISHED.
    t = guard_mod.Triplet("zero fine value", *CASES["zero_fine_value"], formal_order=2.0)
    assert guard_mod.guard(t, 1.0, use_pygcs=False)["verdict"] == "NOT_ESTABLISHED"


def test_mystran_two_level_extrapolation_matches_given_order():
    from digitalmodel.solvers.mystran.convergence import richardson_extrapolation

    for name in ("nparc", "monotone_constant_ratio"):
        h, f = CASES[name]
        out = ours(h, f)
        assert richardson_extrapolation(f[1], f[0], h[1] / h[0], out["p"]) == pytest.approx(out["f_ext"])


# --- #5968: unequal refinement ratios (fixed in #6169) --------------------------------------------


def test_referent_unequal_ratios(referent):
    h, f = CASES["monotone_varying_ratio"]
    assert referent(h, f)["observed_order"] == pytest.approx(1.7, abs=1e-6)


def test_study_unequal_ratios(study):
    h, f = CASES["celik_t1_col1"]
    assert study(h[::-1], f[::-1], p_theory=99)["order"] == pytest.approx(1.534, abs=5e-4)


def test_sloshing_unequal_ratios(slosh):
    # Its own three finest grids: 80, 120, 160 cells per breadth (r21 1.333, r32 1.5).
    cpb = [80, 120, 160]
    f = [1 + 0.2 * (1 / c * 80) ** 1.7 for c in cpb]
    assert slosh(cpb, f)["observed_order_p"] == pytest.approx(1.7, abs=1e-3)


def test_copies_values_in_report(referent, study, slosh):
    # Table 4 values. Case 6 (f = 1 + 0.2 h^1.7, r21 1.5): f_ext 1, so
    # GCI = 125 * (1.2 - 1.0)/1.2 = 20.833333 % for every copy (no cap: p 1.7 < p_theory 2).
    h, f = CASES["monotone_varying_ratio"]
    ref = referent(h, f)
    assert ref["observed_order"] == pytest.approx(1.7, abs=5e-6)
    assert 100 * ref["u_g"] / f[0] == pytest.approx(125 * 0.2 / 1.2, abs=5e-6)
    capped = study(h[::-1], f[::-1])
    assert capped["order_used"] == pytest.approx(1.7, abs=1e-9)
    assert capped["U_fine_pct"] == pytest.approx(125 * 0.2 / 1.2, abs=5e-7)
    assert slosh(_cpb(h), list(f)) == {"observed_order_p": 1.7, "extrapolated_freq_hz": 1.0,
                                       "gci_fine_pct": 20.8333}
    # Case 1 (Celik Table 1 col. 1): p 1.534, GCI 2.175 % in every copy, as grid_convergence (Table 2).
    h, f = CASES["celik_t1_col1"]
    dm = ours(h, f)
    ref = referent(h, f)
    assert ref["observed_order"] == pytest.approx(dm["p"], abs=1e-9)
    assert 100 * ref["u_g"] / f[0] == pytest.approx(dm["gci"], abs=1e-9)
    for p_theory in (2, 99):
        out = study(h[::-1], f[::-1], p_theory=p_theory)
        assert (out["order"], out["U_fine_pct"]) == pytest.approx((dm["p"], dm["gci"]), abs=1e-9)
    assert round(dm["gci"], 3) == 2.175
    assert slosh(_cpb(h), list(f))["gci_fine_pct"] == pytest.approx(2.175, abs=5e-5)


# --- #5969 to #5971: input handling --------------------------------------------------------------


@pytest.mark.parametrize("name", ["divergent_monotone", "equal_differences", "nan_value"])
def test_sloshing_richardson_refuses_divergence(slosh, name):
    # Fixed in #6165 (#5969). Before it (3fee14c): divergent_monotone gave p -1.0, f_ext 1.2 and
    # GCI -25.0 %; equal_differences gave p -3.2e-15, f_ext 4.5e13 Hz and GCI -5.63e15 %
    # (2**p - 1 = e21/e32 - 1 = -2.22e-15, so GCI = -125 * 0.1/2.22e-15 %); nan_value gave NaN.
    h, f = CASES[name]
    assert slosh(_cpb(h), list(f)) is None


def test_study_no_zero_uncertainty_when_fine_grid_moves(study):
    # Fixed in #6119 (#5970): was U 0.0 %.
    h, f = CASES["equal_coarse_pair"]
    assert study(h[::-1], f[::-1])["U_fine_pct"] != 0.0


def test_referent_refuses_nan(referent):
    # Fixed in #6157 (#5971): was classified monotonic with U nan.
    h, f = CASES["nan_value"]
    assert referent(h, f)["estimable"] is False


# --- _richardson with a zero fine value (#6634 after-merge read, NOTES 4) ------------------------


@pytest.mark.parametrize("fine", [0.0, -0.0, 0])
def test_sloshing_richardson_zero_fine_value_returns_none(slosh, fine):
    # Case 16 coarse -> fine: e21 -0.03, e32 -0.01, p = ln 3/ln 2, f0 -0.005; the relative GCI
    # |e32/f_fine| has a zero denominator. It raised ZeroDivisionError; it must return None.
    assert slosh([0.25, 0.5, 1.0], [0.04, 0.01, fine]) is None


def test_sloshing_richardson_unusual_inputs(slosh):
    np = pytest.importorskip("numpy")
    cpb = [40, 80, 160]
    # p = 2 exactly: e21 -0.3, e32 -0.075, e21/e32 = 4 = 2**2; f0 = 1.025 - 0.075/3 = 1.0,
    # GCI = 125 * 0.075/1.025/3 = 3.048780 %.
    f = [1.4, 1.1, 1.025]
    ref = {"observed_order_p": 2.0, "extrapolated_freq_hz": 1.0, "gci_fine_pct": 3.0488}
    assert slosh(cpb, f) == ref
    # NumPy integer cell counts and float64 values give the same dict.
    for dtype in (np.int32, np.int64):
        assert slosh(np.array(cpb, dtype=dtype), np.array(f)) == ref
    # NumPy zero fine value (float64 and int64) returns None, not an exception.
    assert slosh(np.array(cpb), np.array([0.04, 0.01, 0.0])) is None
    assert slosh(np.array(cpb), np.array([4, 1, 0], dtype=np.int64)) is None
    # NaN fine value, a fully missing value column and no values at all.
    assert slosh(cpb, [1.4, 1.1, NAN]) is None
    assert slosh(cpb, [NAN] * 3) is None
    assert slosh(cpb, [None] * 3) is None
    assert slosh(cpb, []) is None


# --- Report counts (#6634 after-merge read, point 1) ---------------------------------------------


def _xfail_markers(path):
    return len(re.findall(r"^@pytest\.mark\.xfail\b", path.read_text(encoding="utf-8"), flags=re.M))


def test_report_xfail_count_matches_module():
    # The report states how many strict xfails the pyGCS module has; the count must match its markers.
    text = REPORT.read_text(encoding="utf-8")
    m = re.search(r"`tests/solvers/openfoam/test_pygcs_matched_cases\.py` gives (\d+) passed and (\w+) strict xfails?",
                  text)
    assert m, "report has no test-count sentence for the pyGCS module"
    stated = 0 if m.group(2) == "no" else int(m.group(2))
    assert stated == _xfail_markers(PYGCS_MODULE)
    # A "--runxfail" line describes xfails; it is only meaningful when there are some.
    runxfail = re.search(r"--runxfail\s*#\s*each of the (\d+)", text)
    assert (int(runxfail.group(1)) if runxfail else 0) == _xfail_markers(PYGCS_MODULE)
