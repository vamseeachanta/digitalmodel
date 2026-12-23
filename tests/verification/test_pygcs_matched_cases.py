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

Strict xfails record defects in other repository copies of the procedure;
they are evidence that a defect exists, not that it is repaired.
"""

from __future__ import annotations

import importlib.util
import math
import runpy
import warnings
from pathlib import Path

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

ROOT = Path(__file__).resolve().parents[2]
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


def ours(h, f):
    """digitalmodel.verification.grid_convergence, or None when it refuses."""
    try:
        g = grid_convergence(h, f)
    except GridConvergenceError:
        return None
    return {"p": g.p, "f_ext": g.f_ext, "gci": g.gci_fine_pct, "oscillatory": g.oscillatory}


def theirs(h, f):
    """pyGCS 1.1.1 GCI, or None when it raises."""
    try:
        with warnings.catch_warnings():
            warnings.simplefilter("ignore")
            g = GCI(dimension=2, simulation_order=2, cells=[3, 2, 1], grid_size=list(h), solution=list(f))
            return {"p": g.get("apparent_order"), "f_ext": g.get("extrapolated_value"),
                    "gci": 100 * g.get("gci")[0]}
    except (ArithmeticError, ValueError, TypeError):
        return None


def agree(a, b):
    if a is None or b is None:
        return a is None and b is None
    return all(math.isfinite(a[k]) and math.isfinite(b[k])
               and abs(a[k] - b[k]) <= REL * max(abs(a[k]), abs(b[k])) for k in ("p", "f_ext", "gci"))


def celik_residual(h, f, p):
    """Residual of Celik et al. (2008) Eq. (3): p ln r21 - |ln|e32/e21| + q(p)|, s = sign(e32/e21)."""
    r21, r32 = h[1] / h[0], h[2] / h[1]
    e21, e32 = f[1] - f[0], f[2] - f[1]
    s = math.copysign(1.0, e32 / e21)
    return p * math.log(r21) - abs(math.log(abs(e32 / e21)) + math.log((r21**p - s) / (r32**p - s)))


def test_match_count_is_nine_of_sixteen():
    outcome = {k: agree(ours(h, f), theirs(h, f)) for k, (h, f, _, _) in CASES.items()}
    assert outcome == {k: v[2] for k, v in CASES.items()}
    assert (sum(outcome.values()), len(outcome)) == (9, 16)


@pytest.mark.parametrize("name", [k for k, v in CASES.items() if v[2]])
def test_agreeing_cases(name):
    h, f, _, _ = CASES[name]
    assert agree(ours(h, f), theirs(h, f))


def test_celik_table1_published_values():
    # Celik et al. (2008) Table 1, read through secondary sources in this run (primary PDF not reachable):
    # column 1 p 1.53, phi_ext 6.1685, e_a 1.5 %, e_ext 1.7 %, GCI 2.2 %; column 2 phi_ext 10.8801,
    # GCI 1.1 %; column 3 (oscillatory) phi_ext 6.0269, e_ext 0.38 %, GCI 0.47 %.
    c1 = ours(*CASES["celik_t1_col1"][:2])
    assert c1["p"] == pytest.approx(1.53, abs=0.005)
    assert c1["f_ext"] == pytest.approx(6.1685, abs=5e-5)
    assert c1["gci"] == pytest.approx(2.2, abs=0.05)
    f1 = CASES["celik_t1_col1"][1][0]
    assert 100 * abs(c1["f_ext"] - f1) / c1["f_ext"] == pytest.approx(1.7, abs=0.05)
    c2 = ours(*CASES["celik_t1_col2"][:2])
    assert c2["f_ext"] == pytest.approx(10.8801, abs=5e-5)
    assert c2["gci"] == pytest.approx(1.1, abs=0.05)
    c3 = ours(*CASES["celik_t1_col3"][:2])
    assert c3["oscillatory"]
    assert c3["f_ext"] == pytest.approx(6.0269, abs=5e-5)
    assert c3["gci"] == pytest.approx(0.47, abs=0.005)
    # pyGCS 1.1.1 reproduces column 1 only.
    assert theirs(*CASES["celik_t1_col2"][:2])["f_ext"] == pytest.approx(10.8794, abs=5e-5)
    assert theirs(*CASES["celik_t1_col3"][:2])["f_ext"] == pytest.approx(6.0276, abs=5e-5)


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


def test_oscillatory_constant_ratio_hand_value():
    # r = 2, e21 = 0.02, e32 = -0.06: p = ln 3 / ln 2 = 1.585, f_ext = 1 - 0.02/2 = 0.99, GCI = 1.25*0.02/2 = 1.25 %.
    out = ours(*CASES["oscillatory_constant_ratio"][:2])
    assert (out["p"], out["f_ext"], out["gci"]) == pytest.approx((math.log(3) / math.log(2), 0.99, 1.25))


def test_divergence_and_degenerate_inputs():
    # digitalmodel refuses; pyGCS 1.1.1 takes |ln| and returns an order.
    assert ours(*CASES["divergent_monotone"][:2]) is None
    assert theirs(*CASES["divergent_monotone"][:2])["gci"] == pytest.approx(12.5)
    assert ours(*CASES["equal_differences"][:2]) is None
    assert theirs(*CASES["equal_differences"][:2])["gci"] > 1e12
    # Growing oscillation: both return p = 1 (Celik Eq. 3 as printed); digitalmodel flags it oscillatory.
    out = ours(*CASES["divergent_oscillatory"][:2])
    assert out["oscillatory"] and out["p"] == pytest.approx(1.0)


def test_mystran_two_level_extrapolation_matches_given_order():
    from digitalmodel.solvers.mystran.convergence import richardson_extrapolation

    for name in ("nparc", "monotone_constant_ratio"):
        h, f, _, _ = CASES[name]
        out = ours(h, f)
        assert richardson_extrapolation(f[1], f[0], h[1] / h[0], out["p"]) == pytest.approx(out["f_ext"])


@pytest.mark.xfail(strict=True, reason="#5967: NaN fine-grid GCI gives verdict PASS")
def test_zero_fine_value_is_not_a_pass():
    from digitalmodel.solvers.openfoam.convergence_guard import Triplet, guard

    t = Triplet("zero fine value", *CASES["zero_fine_value"][:2], formal_order=2.0)
    assert guard(t, 1.0, use_pygcs=False)["verdict"] != "PASS"


def _study():
    spec = importlib.util.spec_from_file_location("p15_study", ROOT / "docs/domains/cfd/runs/common/study.py")
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod.uncertainty


def _slosh():
    return runpy.run_path(str(ROOT / "scripts/cfd/run_sloshing_convergence.py"), run_name="p15")["_richardson"]


def _referent(h, f):
    from digitalmodel.solvers.openfoam.validation.referent_free_resistance import GridLevel, grid_uncertainty

    return grid_uncertainty([GridLevel(n, round(x**-3 * 1e9), v) for n, x, v in zip("fmc", h, f)])


@pytest.mark.xfail(strict=True, reason="#5968: mean refinement ratio in referent grid_uncertainty")
def test_referent_unequal_ratios():
    h, f, _, _ = CASES["monotone_varying_ratio"]
    assert _referent(h, f)["observed_order"] == pytest.approx(1.7, abs=1e-6)


@pytest.mark.xfail(strict=True, reason="#5968: mean refinement ratio in common/study.py")
def test_study_unequal_ratios():
    h, f, _, _ = CASES["celik_t1_col1"]
    assert _study()(h[::-1], f[::-1], p_theory=99)["order"] == pytest.approx(1.534, abs=5e-4)


@pytest.mark.xfail(strict=True, reason="#5968: mean refinement ratio in run_sloshing_convergence")
def test_sloshing_unequal_ratios():
    # Its own three finest grids: 80, 120, 160 cells per breadth (r21 1.333, r32 1.5).
    cpb = [80, 120, 160]
    f = [1 + 0.2 * (1 / c * 80) ** 1.7 for c in cpb]
    assert _slosh()(cpb, f)["observed_order_p"] == pytest.approx(1.7, abs=1e-3)


def test_mean_ratio_values_in_report():
    h, f, _, _ = CASES["monotone_varying_ratio"]
    assert _referent(h, f)["observed_order"] == pytest.approx(2.7444, abs=5e-5)
    assert _study()(h[::-1], f[::-1], p_theory=99)["U_fine_pct"] == pytest.approx(5.8806, abs=5e-5)
    assert _slosh()([1 / x for x in h], list(f))["observed_order_p"] == pytest.approx(2.694)
    h, f, _, _ = CASES["celik_t1_col1"]
    assert _study()(h[::-1], f[::-1], p_theory=99)["U_fine_pct"] == pytest.approx(9.4849, abs=5e-5)


@pytest.mark.xfail(strict=True, reason="#5969: no positive-order check in sloshing _richardson")
def test_sloshing_richardson_refuses_divergence():
    h, f, _, _ = CASES["divergent_monotone"]
    assert _slosh()([1 / x for x in h], list(f)) is None


def test_sloshing_divergence_values_in_report():
    h, f, _, _ = CASES["divergent_monotone"]
    assert _slosh()([1 / x for x in h], list(f)) == {
        "observed_order_p": -1.0, "extrapolated_freq_hz": 1.2, "gci_fine_pct": -25.0}


@pytest.mark.xfail(strict=True, reason="#5970: zero uncertainty when the two coarse values are equal")
def test_study_no_zero_uncertainty_when_fine_grid_moves():
    h, f, _, _ = CASES["equal_coarse_pair"]
    assert _study()(h[::-1], f[::-1])["U_fine_pct"] != 0.0


@pytest.mark.xfail(strict=True, reason="#5971: NaN value classified monotonic")
def test_referent_refuses_nan():
    h, f, _, _ = CASES["nan_value"]
    assert _referent(h, f)["estimable"] is False
