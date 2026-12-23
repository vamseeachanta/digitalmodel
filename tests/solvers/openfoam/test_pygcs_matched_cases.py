"""P15 matched cases: repository three-grid GCI against pyGCS 1.1.1 (batch c158).

Both implementations receive the same three grid results and return the
observed order p, the Richardson extrapolated value and the fine-grid GCI
(Celik et al. 2008, J. Fluids Eng. 130, 078001; safety factor 1.25).
Report: docs/domains/cfd/pygcs-matched-cases.md.

pyGCS (MIT) is optional and not a dependency: this module is skipped unless
pyGCS 1.1.1 is installed (``uv pip install pyGCS==1.1.1``).

Comparator column for each case:

* published: Celik et al. (2008) Table 1 and the NASA NPARC example;
* exact: manufactured f = f0 + c h**p, so p and f_ext are known;
* Celik Eq. (3): the residual of the implicit order equation is shown.

Every case has an expected outcome for each implementation (value, the
refusal message, or the pyGCS exception and the pyGCS function that raised
it), and the test checks it. An exception raised outside ``pyGCS/GCI.py``
(for example a bad adapter keyword) propagates and fails the test; it is never
counted as a refusal.

Strict xfails record defects in other repository copies of the procedure;
they are evidence that a defect exists, not that it is repaired. Each is
limited to ``raises=AssertionError`` with the code under test loaded in a
fixture, so an import or setup error fails instead of counting as an xfail.
"""

from __future__ import annotations

import importlib.util
import math
import runpy
import sys
import traceback
import warnings
from pathlib import Path

import re

import pytest

try:
    from importlib.metadata import PackageNotFoundError, version

    _PYGCS = version("pyGCS")
except PackageNotFoundError:  # pragma: no cover - depends on the environment
    _PYGCS = None
if _PYGCS != "1.1.1":
    pytest.skip("pyGCS 1.1.1 not installed (optional comparator)", allow_module_level=True)

from pyGCS import GCI  # noqa: E402

from digitalmodel.verification import GridConvergenceError, grid_convergence  # noqa: E402

ROOT = Path(__file__).resolve().parents[3]
NAN = float("nan")
REL = 1e-6  # implementations of the same equations agree to round-off


def _h(cells, dim=2):
    return tuple(n ** (-1.0 / dim) for n in cells)


def _manufactured(h, p, c=0.2, f0=1.0):
    return tuple(f0 + c * x**p for x in h)


# name: (h fine->coarse, f fine->coarse, expected agreement, kind)
CASES = {
    "celik_t1_col1": (_h((18000, 8000, 4500)), (6.063, 5.972, 5.863), True,
                      "published, monotone, r21 1.5, r32 1.333"),
    "celik_t1_col2": (_h((18000, 4500, 980)), (10.7880, 10.7250, 10.6050), False,
                      "published, monotone, r21 2.0, r32 2.143"),
    "celik_t1_col3": (_h((18000, 4500, 980)), (6.0042, 5.9624, 6.0909), False,
                      "published, oscillatory, r21 2.0, r32 2.143"),
    "nparc": ((1.0, 2.0, 4.0), (0.97050, 0.96854, 0.96178), True,
              "published, monotone, r 2"),
    "monotone_constant_ratio": ((1.0, 2.0, 4.0), _manufactured((1.0, 2.0, 4.0), 2.0, 0.1), True,
                                "exact p 2, f_ext 1"),
    "monotone_varying_ratio": ((1.0, 1.5, 3.0), _manufactured((1.0, 1.5, 3.0), 1.7), False,
                               "exact p 1.7, f_ext 1"),
    "oscillatory_constant_ratio": ((1.0, 2.0, 4.0), (1.0, 1.02, 0.96), True,
                                   "Celik Eq. 3, s = -1"),
    "oscillatory_varying_ratio": ((1.0, 1.5, 3.0), (1.0, 1.02, 0.96), False,
                                  "Celik Eq. 3, s = -1"),
    "equal_all": ((1.0, 2.0, 4.0), (1.0, 1.0, 1.0), True, "no order"),
    "equal_coarse_pair": ((1.0, 2.0, 4.0), (1.1, 1.0, 1.0), True, "no order"),
    "equal_fine_pair": ((1.0, 2.0, 4.0), (1.0, 1.0, 1.1), True, "no order"),
    "divergent_monotone": ((1.0, 2.0, 4.0), (1.0, 1.1, 1.15), False, "no order"),
    "divergent_oscillatory": ((1.0, 2.0, 4.0), (1.0, 1.1, 1.05), True, "Celik Eq. 3 literal"),
    "equal_differences": ((1.0, 2.0, 4.0), (1.0, 1.1, 1.2), False, "p = 0, no order"),
    "nan_value": ((1.0, 2.0, 4.0), (1.0, NAN, 0.9), True, "no order"),
    "zero_fine_value": ((1.0, 2.0, 4.0), (0.0, 0.01, 0.04), False, "relative GCI undefined"),
}

# name: (digitalmodel outcome, pyGCS 1.1.1 outcome); see outcome_ours and outcome_theirs.
_SAME = "refused: two meshes gave identical values"
_ORDER = "refused: observed order is not positive/finite"
_ITER = " in __find_apparent_order_iteratively"
EXPECTED_OUTCOME = {
    **{k: ("value", "value") for k in (
        "celik_t1_col1", "celik_t1_col2", "celik_t1_col3", "nparc", "monotone_constant_ratio",
        "monotone_varying_ratio", "oscillatory_constant_ratio", "oscillatory_varying_ratio",
        "divergent_oscillatory")},
    "equal_all": (_SAME, "ZeroDivisionError" + _ITER),
    "equal_coarse_pair": (_SAME, "ValueError" + _ITER),
    "equal_fine_pair": (_SAME, "ZeroDivisionError" + _ITER),
    "divergent_monotone": (_ORDER, "value"),
    "equal_differences": (_ORDER, "value"),
    "nan_value": (_ORDER, "TypeError" + _ITER),
    "zero_fine_value": ("value, non-finite gci", "ZeroDivisionError in __calculate_relative_normalised_error"),
}


def _signature(out):
    bad = [k for k in ("p", "f_ext", "gci") if not math.isfinite(out[k])]
    return "value" + (", non-finite " + " ".join(bad) if bad else "")


def outcome_ours(h, f):
    """digitalmodel outcome: 'value' (naming non-finite fields) or 'refused: <reason>'."""
    try:
        g = grid_convergence(h, f)
    except GridConvergenceError as exc:
        return "refused: " + re.split(r"[:;,]", str(exc))[0]
    return _signature({"p": g.p, "f_ext": g.f_ext, "gci": g.gci_fine_pct})


def outcome_theirs(h, f):
    """pyGCS outcome: 'value' (naming non-finite fields) or '<Exception> in <pyGCS function>'."""
    out = theirs(h, f)
    return out["raised"] if "raised" in out else _signature(out)


def ours(h, f):
    """digitalmodel.verification.grid_convergence, or None when it refuses."""
    try:
        g = grid_convergence(h, f)
    except GridConvergenceError:
        return None
    return {"p": g.p, "f_ext": g.f_ext, "gci": g.gci_fine_pct, "oscillatory": g.oscillatory}


def theirs(h, f):
    """pyGCS 1.1.1 GCI, or {"raised": "<Exception> in <function>"} when pyGCS/GCI.py raises.

    An exception whose innermost frame is not in pyGCS/GCI.py is an adapter or
    environment error, not a refusal by pyGCS, and is re-raised.
    """
    try:
        with warnings.catch_warnings():
            warnings.simplefilter("ignore")
            g = GCI(dimension=2, simulation_order=2, cells=[3, 2, 1], grid_size=list(h), solution=list(f))
            return {"p": g.get("apparent_order"), "f_ext": g.get("extrapolated_value"),
                    "gci": 100 * g.get("gci")[0]}
    except Exception as exc:
        frame = traceback.extract_tb(exc.__traceback__)[-1]
        if Path(frame.filename).parts[-2:] != ("pyGCS", "GCI.py"):
            raise
        return {"raised": f"{type(exc).__name__} in {frame.name}"}


def agree(a, b):
    """Values agree to REL (all finite), or digitalmodel refuses and pyGCS raises inside pyGCS."""
    if a is None or b is None or "raised" in b:
        return a is None and b is not None and "raised" in b
    return all(math.isfinite(a[k]) and math.isfinite(b[k])
               and abs(a[k] - b[k]) <= REL * max(abs(a[k]), abs(b[k])) for k in ("p", "f_ext", "gci"))


def celik_residual(h, f, p):
    """Residual of Celik et al. (2008) Eq. (3): p ln r21 - |ln|e32/e21| + q(p)|, s = sign(e32/e21)."""
    r21, r32 = h[1] / h[0], h[2] / h[1]
    e21, e32 = f[1] - f[0], f[2] - f[1]
    s = math.copysign(1.0, e32 / e21)
    return p * math.log(r21) - abs(math.log(abs(e32 / e21)) + math.log((r21**p - s) / (r32**p - s)))


@pytest.mark.parametrize("name", list(CASES))
def test_case_outcome(name):
    h, f, expect_agree, _ = CASES[name]
    assert (outcome_ours(h, f), outcome_theirs(h, f)) == EXPECTED_OUTCOME[name]
    assert agree(ours(h, f), theirs(h, f)) is expect_agree


def test_zero_fine_value_outcome():
    # digitalmodel returns finite p and f_ext with a NaN relative GCI; pyGCS divides by the fine value.
    out = ours(*CASES["zero_fine_value"][:2])
    assert out["p"] == pytest.approx(math.log(3) / math.log(2))
    assert out["f_ext"] == pytest.approx(-0.005)
    assert math.isnan(out["gci"])
    assert theirs(*CASES["zero_fine_value"][:2]) == {
        "raised": "ZeroDivisionError in __calculate_relative_normalised_error"}


@pytest.mark.parametrize("name", ["equal_all", "equal_coarse_pair", "equal_fine_pair", "nan_value",
                                  "zero_fine_value"])
def test_adapter_error_is_not_a_refusal(name, monkeypatch):
    # An exception raised outside pyGCS/GCI.py must fail the test, not score as agreement.
    def bad_adapter(**kwargs):
        raise TypeError("bad adapter keyword")

    monkeypatch.setattr(sys.modules[__name__], "GCI", bad_adapter)
    h, f, _, _ = CASES[name]
    with pytest.raises(TypeError, match="bad adapter keyword"):
        theirs(h, f)


def test_unusual_inputs():
    np = pytest.importorskip("numpy")
    h, f, _, _ = CASES["nparc"]
    ref = ours(h, f)
    # NumPy int32 sizes give the same result as floats in both implementations.
    h32 = np.array([1, 2, 4], dtype=np.int32)
    for out in (ours(h32, np.array(f)), theirs(h32, np.array(f))):
        assert (out["p"], out["f_ext"], out["gci"]) == pytest.approx((ref["p"], ref["f_ext"], ref["gci"]))
    # int32 values: p = ln(7/2)/ln 2, f_ext = 970 + 2/(2**p - 1) = 970.8, GCI = 125 * 0.8/970 %.
    f32 = np.array([970, 968, 961], dtype=np.int32)
    for out in (ours(h32, f32), theirs(h32, f32)):
        assert (out["p"], out["f_ext"], out["gci"]) == pytest.approx(
            (math.log(3.5) / math.log(2), 970.8, 125 * 0.8 / 970))
    # A fully missing (all-NaN) value column, and a NaN size.
    nan3 = [NAN] * 3
    assert (outcome_ours(h, nan3), outcome_theirs(h, nan3)) == (_ORDER, "TypeError" + _ITER)
    h_nan = (1.0, NAN, 4.0)
    assert (outcome_ours(h_nan, f), outcome_theirs(h_nan, f)) == (
        "refused: sizes must increase fine -> coarse",
        "AssertionError in __calculate_refinement_ratio")


def test_match_count_is_nine_of_sixteen():
    outcome = {k: agree(ours(h, f), theirs(h, f)) for k, (h, f, _, _) in CASES.items()}
    assert outcome == {k: v[2] for k, v in CASES.items()}
    assert (sum(outcome.values()), len(outcome)) == (9, 16)


@pytest.mark.parametrize("name", [k for k, v in CASES.items() if v[2]])
def test_agreeing_cases(name):
    h, f, _, _ = CASES[name]
    assert agree(ours(h, f), theirs(h, f))


def _rel_errors(name, out):
    f1, f2 = CASES[name][1][:2]
    return 100 * abs(f2 - f1) / abs(f1), 100 * abs(out["f_ext"] - f1) / abs(out["f_ext"])


def test_celik_table1_published_values():
    # Celik et al. (2008) Table 1 as printed in the ASME J. Fluids Eng. guide (jfenumaccuracy.pdf, PDF p. 9):
    #   col. 1: p 1.53, phi_ext 6.1685, e_a 1.5 %, e_ext 1.7 %, GCI 2.2 %
    #   col. 2: p 0.75, phi_ext 10.8801, e_a 0.6 %, e_ext 0.9 %, GCI 1.1 %
    #   col. 3: p 1.51, phi_ext 6.0269, e_a 0.7 %, e_ext 0.4 %, GCI 0.5 %
    # Percentages are printed to one decimal place; the values below are calculated from the printed inputs.
    c1 = ours(*CASES["celik_t1_col1"][:2])
    assert round(c1["p"], 2) == 1.53
    assert c1["f_ext"] == pytest.approx(6.1685, abs=5e-5)
    assert round(c1["gci"], 1) == 2.2
    assert [round(x, 1) for x in _rel_errors("celik_t1_col1", c1)] == [1.5, 1.7]
    c2 = ours(*CASES["celik_t1_col2"][:2])
    assert round(c2["p"], 2) == 0.75
    assert c2["f_ext"] == pytest.approx(10.8801, abs=5e-5)
    assert round(c2["gci"], 1) == 1.1
    # Calculated e_ext 100 * 0.092103946/10.880103946 = 0.8465 % rounds to 0.8 %; Table 1 prints 0.9 %.
    e_a2, e_ext2 = _rel_errors("celik_t1_col2", c2)
    assert round(e_a2, 1) == 0.6
    assert e_ext2 == pytest.approx(0.846536, abs=5e-7)
    c3 = ours(*CASES["celik_t1_col3"][:2])
    assert c3["oscillatory"]
    assert round(c3["p"], 2) == 1.51
    assert c3["f_ext"] == pytest.approx(6.0269, abs=5e-5)
    # Calculated e_ext 0.376210 % and GCI 0.472038 % round to the printed 0.4 % and 0.5 %.
    e_a3, e_ext3 = _rel_errors("celik_t1_col3", c3)
    assert round(e_a3, 1) == 0.7
    assert e_ext3 == pytest.approx(0.376210, abs=5e-7)
    assert c3["gci"] == pytest.approx(0.472038, abs=5e-7)
    # pyGCS 1.1.1 reproduces column 1 only: its order and extrapolate miss the printed digits in
    # columns 2 and 3; its column 3 GCI (0.487 %) also rounds to 0.5 %, so the GCI does not separate them.
    t2, t3 = theirs(*CASES["celik_t1_col2"][:2]), theirs(*CASES["celik_t1_col3"][:2])
    assert (round(t2["p"], 2), round(t3["p"], 2)) == (0.76, 1.48)
    assert t2["f_ext"] == pytest.approx(10.8794, abs=5e-5)
    assert t3["f_ext"] == pytest.approx(6.0276, abs=5e-5)
    assert round(t3["gci"], 1) == 0.5


def test_nparc_published_values():
    # NASA NPARC example: p 1.786170, f_ext 0.97130, GCI fine 0.103083 %.
    for out in (ours(*CASES["nparc"][:2]), theirs(*CASES["nparc"][:2])):
        assert out["p"] == pytest.approx(1.786170, abs=5e-7)
        assert out["f_ext"] == pytest.approx(0.97130, abs=5e-6)
        assert out["gci"] == pytest.approx(0.103083, abs=5e-7)


def test_manufactured_cases_are_exact_in_digitalmodel():
    for name, p_exact in (("monotone_constant_ratio", 2.0), ("monotone_varying_ratio", 1.7)):
        out = ours(*CASES[name][:2])
        assert out["p"] == pytest.approx(p_exact, abs=1e-9)
        assert out["f_ext"] == pytest.approx(1.0, abs=1e-9)
    # pyGCS stops its fixed point when the residual changes sign: p 1.7646, f_ext 1.0101 (3.8 % and 1 %).
    out = theirs(*CASES["monotone_varying_ratio"][:2])
    assert out["p"] == pytest.approx(1.7646, abs=5e-5)
    assert out["f_ext"] == pytest.approx(1.0101, abs=5e-5)


@pytest.mark.parametrize("name", ["celik_t1_col2", "celik_t1_col3", "monotone_varying_ratio",
                                  "oscillatory_varying_ratio"])
def test_unequal_ratio_order_solves_celik_eq3(name):
    h, f, _, _ = CASES[name]
    assert abs(celik_residual(h, f, ours(h, f)["p"])) < 1e-9
    assert abs(celik_residual(h, f, theirs(h, f)["p"])) > 1e-3


_TABLE3_CASE = {"1": "celik_t1_col1", "2": "celik_t1_col2", "3": "celik_t1_col3",
                "6": "monotone_varying_ratio", "8": "oscillatory_varying_ratio"}


def test_report_table3_residuals_are_at_returned_order():
    # Table 3 reports the Celik Eq. (3) residual at the order each implementation returned,
    # not at an exact or published order (case 6: -6.5e-13 at p = 1.69999999999890, -4.4e-16 at 1.7).
    text = (ROOT / "docs/domains/cfd/pygcs-matched-cases.md").read_text(encoding="utf-8")
    table = text.split("Celik Eq. (3) residuals.")[0].rsplit("| Case | Residual at p, dm", 1)[1]
    rows = re.findall(r"^\| (\d+),[^|]*\| ([^|]+) \| ([^|]+) \|$", table, flags=re.M)
    assert sorted(r[0] for r in rows) == sorted(_TABLE3_CASE)
    for num, dm_txt, py_txt in rows:
        h, f, _, _ = CASES[_TABLE3_CASE[num]]
        dm_doc, py_doc = (float(x.replace("\u2212", "-")) for x in (dm_txt, py_txt))
        dm, py = celik_residual(h, f, ours(h, f)["p"]), celik_residual(h, f, theirs(h, f)["p"])
        # digitalmodel residuals are round-off: same sign, within a factor of 2, below the 1e-9 bound.
        assert abs(dm_doc) < 1e-9 and dm_doc * dm > 0 and 0.5 < dm_doc / dm < 2, (num, dm_doc, dm)
        assert py_doc == float(f"{py:.1e}"), (num, py_doc, py)


def test_oscillatory_constant_ratio_hand_value():
    # r = 2, e21 = 0.02, e32 = -0.06: p = ln 3 / ln 2 = 1.585, f_ext = 1 - 0.02/2 = 0.99, GCI = 1.25*0.02/2 = 1.25 %.
    out = ours(*CASES["oscillatory_constant_ratio"][:2])
    assert (out["p"], out["f_ext"], out["gci"]) == pytest.approx((math.log(3) / math.log(2), 0.99, 1.25))


def test_oscillatory_varying_ratio_pygcs_iteration():
    # Case 8 (r21 1.5, r32 2, e32/e21 = -3), Celik Eq. (3) iterated from p = 2. pyGCS's sign function
    # gives s = 0 and its stopping test ends after two steps; Celik's s = -1 gives different iterates.
    def step(p, s, r21=1.5, r32=2.0):
        return abs(math.log(3.0) + math.log((r21**p - s) / (r32**p - s))) / math.log(r21)

    p1 = step(2.0, 0.0)
    assert (p1, step(p1, 0.0)) == pytest.approx((1.290489, 1.793895), abs=5e-7)
    p1 = step(2.0, -1.0)
    assert (p1, step(p1, -1.0)) == pytest.approx((1.647070, 1.878493), abs=5e-7)
    assert theirs(*CASES["oscillatory_varying_ratio"][:2])["p"] == pytest.approx(1.793895, abs=5e-7)


def test_divergence_and_degenerate_inputs():
    # digitalmodel refuses; pyGCS 1.1.1 takes |ln| and returns an order.
    assert ours(*CASES["divergent_monotone"][:2]) is None
    assert theirs(*CASES["divergent_monotone"][:2])["gci"] == pytest.approx(12.5)
    assert ours(*CASES["equal_differences"][:2]) is None
    assert theirs(*CASES["equal_differences"][:2])["gci"] > 1e12
    # Growing oscillation: both return p = 1 (Celik Eq. 3 as printed); digitalmodel flags it oscillatory.
    out = ours(*CASES["divergent_oscillatory"][:2])
    assert out["oscillatory"] and out["p"] == pytest.approx(1.0)


def test_divergent_oscillatory_guard_refuses(guard_mod):
    # Case 13: grid_convergence returns diagnostics; the OpenFOAM guard rejects them.
    t = guard_mod.Triplet("divergent oscillatory", *CASES["divergent_oscillatory"][:2], formal_order=2.0)
    assert guard_mod.guard(t, 1.0, use_pygcs=False)["verdict"] == "NOT_ESTABLISHED"


def test_mystran_two_level_extrapolation_matches_given_order():
    from digitalmodel.solvers.mystran.convergence import richardson_extrapolation

    for name in ("nparc", "monotone_constant_ratio"):
        h, f, _, _ = CASES[name]
        out = ours(h, f)
        assert richardson_extrapolation(f[1], f[0], h[1] / h[0], out["p"]) == pytest.approx(out["f_ext"])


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


def test_zero_fine_value_guard_verdict_at_this_head(guard_mod):
    # The defect itself: a NaN relative GCI and the verdict PASS (#5967, open).
    t = guard_mod.Triplet("zero fine value", *CASES["zero_fine_value"][:2], formal_order=2.0)
    assert guard_mod.guard(t, 1.0, use_pygcs=False)["verdict"] == "PASS"


@pytest.mark.xfail(strict=True, raises=AssertionError, reason="#5967: NaN fine-grid GCI gives verdict PASS")
def test_zero_fine_value_is_not_a_pass(guard_mod):
    t = guard_mod.Triplet("zero fine value", *CASES["zero_fine_value"][:2], formal_order=2.0)
    assert guard_mod.guard(t, 1.0, use_pygcs=False)["verdict"] != "PASS"


@pytest.mark.xfail(strict=True, raises=AssertionError, reason="#5968: mean refinement ratio in referent grid_uncertainty")
def test_referent_unequal_ratios(referent):
    h, f, _, _ = CASES["monotone_varying_ratio"]
    assert referent(h, f)["observed_order"] == pytest.approx(1.7, abs=1e-6)


@pytest.mark.xfail(strict=True, raises=AssertionError, reason="#5968: mean refinement ratio in common/study.py")
def test_study_unequal_ratios(study):
    h, f, _, _ = CASES["celik_t1_col1"]
    assert study(h[::-1], f[::-1], p_theory=99)["order"] == pytest.approx(1.534, abs=5e-4)


@pytest.mark.xfail(strict=True, raises=AssertionError, reason="#5968: mean refinement ratio in run_sloshing_convergence")
def test_sloshing_unequal_ratios(slosh):
    # Its own three finest grids: 80, 120, 160 cells per breadth (r21 1.333, r32 1.5).
    cpb = [80, 120, 160]
    f = [1 + 0.2 * (1 / c * 80) ** 1.7 for c in cpb]
    assert slosh(cpb, f)["observed_order_p"] == pytest.approx(1.7, abs=1e-3)


def test_mean_ratio_values_in_report(referent, study, slosh):
    h, f, _, _ = CASES["monotone_varying_ratio"]
    assert referent(h, f)["observed_order"] == pytest.approx(2.7444, abs=5e-5)
    # Order cap lifted (p_theory=99): GCI 125 * 0.198460372/[1.2 * (3**(2.744386820/2) - 1)] = 5.880572 %.
    assert study(h[::-1], f[::-1], p_theory=99)["U_fine_pct"] == pytest.approx(5.880572, abs=5e-7)
    # Default cap p_theory=2: p 2.744387 is capped at 2, GCI 125 * 0.198460372/[1.2 * (3 - 1)] = 10.336478 %.
    capped = study(h[::-1], f[::-1])
    assert capped["order_used"] == 2.0
    assert capped["U_fine_pct"] == pytest.approx(10.336478, abs=5e-7)
    assert slosh([1 / x for x in h], list(f))["observed_order_p"] == pytest.approx(2.694)
    h, f, _, _ = CASES["celik_t1_col1"]
    # p 0.521 is below the cap, so the default and p_theory=99 give the same GCI.
    assert study(h[::-1], f[::-1])["U_fine_pct"] == pytest.approx(9.484899, abs=5e-7)
    assert study(h[::-1], f[::-1], p_theory=99)["U_fine_pct"] == pytest.approx(9.484899, abs=5e-7)


@pytest.mark.xfail(strict=True, raises=AssertionError, reason="#5969: no positive-order check in sloshing _richardson")
def test_sloshing_richardson_refuses_divergence(slosh):
    h, f, _, _ = CASES["divergent_monotone"]
    assert slosh([1 / x for x in h], list(f)) is None


def test_sloshing_divergence_values_in_report(slosh):
    h, f, _, _ = CASES["divergent_monotone"]
    assert slosh([1 / x for x in h], list(f)) == {
        "observed_order_p": -1.0, "extrapolated_freq_hz": 1.2, "gci_fine_pct": -25.0}


@pytest.mark.xfail(strict=True, raises=AssertionError, reason="#5970: zero uncertainty when the two coarse values are equal")
def test_study_no_zero_uncertainty_when_fine_grid_moves(study):
    h, f, _, _ = CASES["equal_coarse_pair"]
    assert study(h[::-1], f[::-1])["U_fine_pct"] != 0.0


@pytest.mark.xfail(strict=True, raises=AssertionError, reason="#5971: NaN value classified monotonic")
def test_referent_refuses_nan(referent):
    h, f, _, _ = CASES["nan_value"]
    assert referent(h, f)["estimable"] is False
