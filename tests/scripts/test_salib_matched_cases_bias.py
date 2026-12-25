"""Finite-n bias of the in-house Sobol estimator (#5770, review round 2).

Runs without SALib: it uses only the pilot's closed forms and digitalmodel.
For the fatigue case, q = S_stress = 0.9. The unclipped mean of the in-house
S_sn estimate is 1 - 2(n-1)[q^2/(2n-1) + q(1-q)/(2n-3)]:
n = 2 gives 1 - 2(0.81/3 + 0.09/1) = 0.28;
n = 5 gives 1 - 8(0.81/9 + 0.09/7) = 0.177143;
n = 5000 gives 0.1000720054. The closed-form index is 0.1.
"""

import importlib.util
import sys
from pathlib import Path

import numpy as np
import pytest

_PILOT = (
    Path(__file__).resolve().parents[2]
    / "scripts"
    / "oss_pilots"
    / "salib_matched_cases.py"
)
_spec = importlib.util.spec_from_file_location("salib_matched_cases_bias", _PILOT)
mc = importlib.util.module_from_spec(_spec)
sys.modules[_spec.name] = mc
_spec.loader.exec_module(mc)


@pytest.mark.parametrize(
    "n, expected",
    [(2, 0.28), (5, 1 - 8 * (0.81 / 9 + 0.09 / 7)), (5000, 0.1000720054)],
)
def test_jansen_variant_mean_closed_form(n, expected):
    assert mc.jansen_variant_mean_sn(n, 0.9) == pytest.approx(expected, abs=1e-10)


def test_jansen_variant_mean_accepts_numpy_integers():
    assert mc.jansen_variant_mean_sn(np.int32(2), 0.9) == pytest.approx(0.28)
    assert mc.jansen_variant_mean_sn(np.int64(5000), np.float32(0.9)) == pytest.approx(
        0.1000720054, abs=1e-7
    )


@pytest.mark.parametrize("n", [1, 0, -3])
def test_jansen_variant_mean_rejects_small_n(n):
    with pytest.raises(ValueError):
        mc.jansen_variant_mean_sn(n, 0.9)


@pytest.mark.parametrize(
    "n", [2.0, True, "5", None, np.timedelta64(5, "ns"), np.timedelta64(5)]
)
def test_jansen_variant_mean_rejects_non_integer_n(n):
    with pytest.raises(TypeError):
        mc.jansen_variant_mean_sn(n, 0.9)


@pytest.mark.parametrize("q", [float("nan"), -0.1, 1.5])
def test_jansen_variant_mean_rejects_bad_share(q):
    with pytest.raises(ValueError):
        mc.jansen_variant_mean_sn(5, q)


@pytest.mark.parametrize(
    "q", [True, np.True_, "0.9", b"0.9", np.timedelta64(1), None, 0.9 + 0j]
)
def test_jansen_variant_mean_rejects_non_real_share(q):
    with pytest.raises(TypeError):
        mc.jansen_variant_mean_sn(5, q)


def test_in_house_estimator_is_biased_at_small_n():
    # The in-house estimate at n = 5, over 2,000 seeds. Unclipped mean 0.177;
    # clipping raises it (0.289 in a 400,000-replicate replay). Either way it
    # is well above the closed-form 0.1, so "unbiased" does not hold.
    case = mc.fatigue_case()
    x = np.array(
        [mc.digitalmodel_fatigue_sobol(case, 5, seed)[0][1] for seed in range(2000)]
    )
    assert mc.fatigue_indices(3.0, 0.1, 0.1)[1] == pytest.approx(0.1)
    assert x.mean() > mc.jansen_variant_mean_sn(5, 0.9) > 0.15
    assert x.mean() == pytest.approx(0.289, abs=0.03)


def test_in_house_estimator_accepts_numpy_integer_sample_size():
    est, n_eval = mc.digitalmodel_fatigue_sobol(mc.fatigue_case(), np.int32(1000), 1)
    assert n_eval == 4000
    assert np.all(np.isfinite(est))


def test_g_mu_star_1_numerator_rounding_matches_report():
    # Review round 3: the exact product is 12468774084319/4811400000000
    # = 2.591506439772. The earlier draft used 5.833, 10.333 and 100.333 in
    # the numerators (2.591240326111); rounding every factor to four
    # significant figures gives 2.588929887680 instead.
    from fractions import Fraction
    from math import prod

    f = [Fraction(7, 6), Fraction(35, 33), Fraction(31, 30)] + [Fraction(301, 300)] * 4
    exact = 2 * prod(f)
    assert exact == Fraction(12468774084319, 4811400000000)
    assert float(exact) == pytest.approx(2.591506439772, abs=1e-12)
    numerators = 2 * (7 / 6) * (5.833 / 5.5) * (10.333 / 10) * (100.333 / 100) ** 4
    assert numerators == pytest.approx(2.591240326111, abs=1e-12)
    four_sig = 2 * prod(float(format(float(x), ".4g")) for x in f)
    assert four_sig == pytest.approx(2.588929887680, abs=1e-12)
    report = (
        Path(__file__).resolve().parents[2]
        / "docs"
        / "oss-landscape"
        / "salib-matched-cases.md"
    ).read_text(encoding="utf-8")
    assert "used 5.833, 10.333 and 100.333 in the numerators, giving 2.591240" in report
    assert "four significant figures first gives 2.591240" not in report
