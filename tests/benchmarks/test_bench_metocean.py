"""Metocean benchmark: every case in benchmarks/metocean/cases.yaml.

Each case runs through the public API (benchmarks/metocean/run.py) and is
compared with a reference value that a second, independent method confirms.
Most references are closed forms. The JONSWAP gamma = 3.3 values have no
closed form; they are numerical references, recomputed below by two
integration methods. The Gumbel likelihood fit (extreme-gumbel-mle-seed-maxima)
and the Weibull moment fit (weibull-fit-over-threshold) are numerical roots,
checked against their defining equations. The GEV fits (extreme-gev-fit-*) are
likelihood maxima, re-fitted below by a second optimiser. The
metocean_statistics exponential POT case (stats-pot-exponential-closed-form)
is a closed-form likelihood maximum, re-derived below. A case that disagrees is a finding
with an open benchmark-gap issue;
it is marked xfail (strict) here until the module is fixed, so a fix shows up
as XPASS. Cases marked ``assumed`` run, but are kept out of the score.
"""

from __future__ import annotations

import importlib.util
import io
import math
import sys
from datetime import date, datetime, timedelta
from pathlib import Path

import numpy as np
import pytest
import yaml

ROOT = Path(__file__).resolve().parents[2]
RUNNER = ROOT / "benchmarks" / "metocean" / "run.py"

_spec = importlib.util.spec_from_file_location("bench_metocean_run", RUNNER)
run = importlib.util.module_from_spec(_spec)
sys.modules[_spec.name] = run
_spec.loader.exec_module(run)

CASES = run.load_cases()

# Case id -> issue for a known discrepancy (do not change the module here).
# #6210 (#6347), #6211, #6212, #6213, #6214 (#6337), #7273 (#7285), #7272 (#7329)
# and #7275 and #7413 (#7420) are fixed on main; their cases now pass.
KNOWN_GAPS: dict[str, str] = {}

SOURCE_TYPES = {"textbook", "standard", "published_table", "hand_calculation"}

# Topics the benchmark must keep covering (case id prefix -> minimum count).
TOPICS = {"spectrum-": 15, "extreme-": 12, "return-": 5, "contour-": 6, "weibull-": 6,
          "persistence-": 4, "profile-": 4, "profile-froya-": 8, "stats-": 10}


def _param(case):
    marks = []
    if case["id"] in KNOWN_GAPS:
        marks.append(pytest.mark.xfail(reason=KNOWN_GAPS[case["id"]], strict=True))
    return pytest.param(case, id=case["id"], marks=marks)


@pytest.mark.parametrize("case", [_param(c) for c in CASES])
def test_case_matches_reference(case):
    result = run.run_case(case)
    failures = [
        f"{row['output']}: expected {row['expected']!r}, got {row['actual']!r}"
        for row in result["rows"] if not row["passes"]
    ]
    assert result["passes"], "; ".join(failures)


@pytest.mark.parametrize("case", CASES, ids=[c["id"] for c in CASES])
def test_case_is_documented(case):
    source = case["source"]
    assert source["type"] in SOURCE_TYPES
    assert source["ref"].strip()
    assert case.get("hand_calculation", "").strip(), "show the arithmetic"
    assert case["function"].count(":") == 1
    assert case["expected"]
    run._check_units(case)  # every input and output carries a unit


def test_case_count_in_scope():
    # The issue aims at 40 to 100; the metocean_statistics cases take it to 108.
    assert 40 <= len(CASES) <= 110


def test_topics_are_covered():
    for prefix, minimum in TOPICS.items():
        count = sum(c["id"].startswith(prefix) for c in CASES)
        assert count >= minimum, f"{prefix}: {count} cases, want {minimum}"


def test_unusual_inputs_are_covered():
    text = (ROOT / "benchmarks" / "metocean" / "cases.yaml").read_text(encoding="utf-8")
    assert text.count("int64") >= 5
    assert text.count(".nan") >= 4
    assert sum("raises" in c["expected"] for c in CASES) >= 10


def test_known_gaps_name_existing_cases():
    ids = {c["id"] for c in CASES}
    assert set(KNOWN_GAPS) <= ids


def test_runner_prints_pass_count():
    out = io.StringIO()
    results = run.run(CASES)
    passed = run.report(results, out=out)
    scored = [c for c in CASES if not c.get("assumed")]
    assert f"{passed}/{len(scored)} cases pass" in out.getvalue()
    assert passed == len(scored) - sum(1 for c in scored if c["id"] in KNOWN_GAPS)


# ---------------------------------------------------------------------------
# Runner behaviour (review round 2)
# ---------------------------------------------------------------------------
def _case(case_id):
    return next(c for c in CASES if c["id"] == case_id)


@pytest.mark.parametrize("maxima", [
    [101.2, 98.7], [101.2, 98.7, 105.3, 140.0], {2001: 101.2, 2002: 98.7, 2003: 105.3},
])
def test_unpaired_maxima_cannot_earn_refusal_credit(maxima):
    case = dict(_case("stats-annual-max-nan-maximum"))
    case["inputs"] = dict(case["inputs"], maxima=maxima)
    with pytest.raises(RuntimeError, match="input construction failed"):
        run.run_case(case)


@pytest.mark.parametrize("field", ["years", "maxima"])
def test_annual_mapping_cannot_earn_refusal_credit(tmp_path, field):
    case = dict(_case("stats-annual-max-nan-maximum"))
    mapping = {2001: 101.2, 2002: 98.7, 2003: 105.3}
    case["inputs"] = {**case["inputs"], field: mapping}
    path = tmp_path / "cases.yaml"
    path.write_text(yaml.safe_dump({"cases": [case]}), encoding="utf-8")
    with pytest.raises(RuntimeError, match="input construction failed.*positional"):
        run.run_case(run.load_cases(path)[0])


@pytest.mark.parametrize("bad", [
    True, np.bool_(False), np.ma.masked, None, "2.5", complex(2, 1),
    timedelta(days=1), np.timedelta64(1, "D"), datetime(2020, 3, 2), np.datetime64("2020-03-02"),
])
def test_observations_reject_coercion(bad):
    annual = _case("stats-annual-max-nan-maximum")["inputs"]
    with pytest.raises((TypeError, ValueError), match="maxim"):
        run._metocean_statistics(dict(annual, maxima=[1, bad, 3]))
    pot = _case("stats-pot-exponential-closed-form")["inputs"]
    with pytest.raises((TypeError, ValueError), match="peak"):
        run._metocean_statistics(dict(pot, peaks=[["2020-03-02", bad]]))


@pytest.mark.parametrize("field", ["values", "thresholds"])
def test_hourly_nanoseconds_are_not_measurements(field):
    inputs = _case("stats-hours-below-year-boundary")["inputs"]
    with pytest.raises((TypeError, ValueError), match=field):
        run._metocean_statistics({**inputs, field: [np.timedelta64(3, "ns"), 4]})


@pytest.mark.parametrize("duration", [np.nan, "NaT", timedelta(days=1), np.timedelta64(1, "D")])
def test_declustering_requires_a_duration_string(duration):
    inputs = _case("stats-pot-exponential-closed-form")["inputs"]
    with pytest.raises(ValueError, match="declustering"):
        run._metocean_statistics(dict(inputs, declustering=duration))


def test_negative_annual_maximum_is_preserved():
    inputs = dict(_case("stats-annual-max-gumbel-seed-maxima")["inputs"],
                  years=[2001, 2002, 2003, 2004], maxima=[-1, 0.2, 0.4, 0.6])
    # Independent Gumbel MLE of the four supplied maxima, evaluated at F = 0.99.
    assert run._metocean_statistics(inputs)()[100] == pytest.approx(2.804040, abs=1e-6)


@pytest.mark.parametrize("stamp", [
    "18:00", "2022-09-01", "2023-01-01", "2020-01-01T12:00", "2020-W10", "2020W10",
])
def test_peak_requires_unique_day_in_record(stamp):
    inputs = _case("stats-pot-exponential-closed-form")["inputs"]
    with pytest.raises(ValueError, match="peak"):
        run._metocean_statistics(dict(inputs, peaks=[*inputs["peaks"], [stamp, 2.0]]))


@pytest.mark.parametrize("stamp", ["2020-W10", "2020W10", 20200302, np.datetime64("2020-03-02")])
def test_peak_cannot_infer_a_day(stamp):
    inputs = _case("stats-pot-exponential-closed-form")["inputs"]
    with pytest.raises(ValueError, match="complete peak date"):
        run._metocean_statistics(dict(inputs, peaks=[*inputs["peaks"], [stamp, 2.5]]))


@pytest.mark.parametrize("stamp", ["2020-W10-5", "2020W105", date(2020, 3, 6)])
def test_explicit_friday_keeps_the_seventh_peak(stamp):
    inputs = _case("stats-pot-exponential-closed-form")["inputs"]
    peaks = [*inputs["peaks"], [stamp, 2.5]]
    levels = run._metocean_statistics(dict(inputs, peaks=peaks, first_year=np.int32(2020)))()
    # Friday is five days after Sunday. All seven peaks survive declustering.
    heights = [value for _, value in peaks]
    scale = sum(heights) / len(heights) - min(heights)
    assert levels[100] == pytest.approx(min(heights) + scale * math.log(7 * 100 / 3))


def test_close_thresholds_keep_separate_counts():
    case = dict(_case("stats-hours-below-year-boundary"))
    case["inputs"] = dict(case["inputs"], thresholds=[2.5, 2.500001])
    actual = run._run_adapter(case)
    # The first 2021 sample equals 2.5 m and represents three hours.
    assert actual["below_2.5_2021"] == 0
    assert actual["below_2.500001_2021"] == 3


def test_refusal_credit_needs_the_generator_to_refuse():
    """A generator that accepts Hs < 0 must fail, even if a reducer later raises."""
    from unittest.mock import patch

    import numpy as np

    from digitalmodel.orcawave import wave_spectrum as ow

    case = _case("spectrum-orcawave-negative-hs")
    with patch.object(ow, "pierson_moskowitz", return_value=np.zeros(101)):
        result = run.run_case(case)
    assert not result["passes"]
    assert result["rows"][0]["actual"].startswith("no exception")


def test_refusal_credit_ignores_a_reducer_rejecting_nonfinite_output():
    """WaveSpectra.jonswap returning NaN densities must not pass a refusal case."""
    from unittest.mock import patch

    import numpy as np

    from digitalmodel.hydrodynamics.wave_spectra import WaveSpectra

    w = np.linspace(0.1, 3.0, 50)
    for case_id in ("spectrum-jonswap-nan-hs", "spectrum-jonswap-gamma-above-range"):
        with patch.object(WaveSpectra, "jonswap", return_value=(w, np.full(50, np.nan))):
            assert not run.run_case(_case(case_id))["passes"], case_id


def test_refusal_from_the_generator_still_passes():
    for case_id in ("spectrum-orcawave-negative-hs", "spectrum-jonswap-nan-hs",
                    "spectrum-jonswap-gamma-above-range", "spectrum-pm-zero-tp"):
        assert run.run_case(_case(case_id))["passes"], case_id


@pytest.mark.parametrize("hs", [-1, float("nan")])
def test_refusal_with_unusual_heights(hs):
    """NumPy int32 and NaN heights reach the generator unchanged and are refused there."""
    import numpy as np

    case = dict(_case("spectrum-orcawave-negative-hs"))
    case["inputs"] = dict(case["inputs"], hs=np.int32(hs) if hs == -1 else hs)
    assert run.run_case(case)["passes"]


def test_refusal_case_with_a_missing_input_is_a_crash_not_a_pass():
    case = dict(_case("spectrum-pm-zero-tp"))
    case["inputs"] = {k: v for k, v in case["inputs"].items() if k != "tp"}
    with pytest.raises(RuntimeError, match="input construction failed"):
        run.run_case(case)
    assert not run.run([case])[0]["passes"]


def test_refusal_case_must_name_its_generator():
    case = dict(_case("spectrum-pm-zero-tp"))
    case["function"] = "digitalmodel.hydrodynamics.wave_spectra:WaveSpectra.spectral_moment"
    with pytest.raises(RuntimeError, match="input construction failed"):
        run.run_case(case)


@pytest.mark.parametrize("case_id, function", [
    # same last name, other module: the orcawave case labelled as the WaveSpectra method
    ("spectrum-orcawave-negative-hs",
     "digitalmodel.hydrodynamics.wave_spectra:WaveSpectra.pierson_moskowitz"),
    # same last name, other module: the WaveSpectra case labelled as the orcawave function
    ("spectrum-pm-zero-tp", "digitalmodel.orcawave.wave_spectrum:pierson_moskowitz"),
    # same module, other generator than the kind selects
    ("spectrum-jonswap-nan-hs",
     "digitalmodel.hydrodynamics.wave_spectra:WaveSpectra.pierson_moskowitz"),
    ("spectrum-orcawave-negative-hs", None),
])
def test_refusal_case_must_name_the_full_path_of_its_generator(case_id, function):
    """A label that is not the generator the adapter calls is a broken case, not a pass."""
    from unittest.mock import patch

    from digitalmodel.hydrodynamics.wave_spectra import WaveSpectra

    case = dict(_case(case_id))
    if function is None:
        case.pop("function")
    else:
        case["function"] = function
    with patch.object(WaveSpectra, "pierson_moskowitz", return_value=None) as named:
        with pytest.raises(RuntimeError, match="must name the generator it calls"):
            run.run_case(case)
        assert not run.run([case])[0]["passes"]
        assert named.call_count == 0


@pytest.mark.parametrize("kind", [None, 3, float("nan")])
def test_refusal_case_with_a_non_string_kind_is_a_crash(kind):
    case = dict(_case("spectrum-pm-zero-tp"))
    case["inputs"] = dict(case["inputs"], kind=kind)
    with pytest.raises(RuntimeError, match="string kind"):
        run.run_case(case)


@pytest.mark.parametrize("ids", [
    ["persistence-zero-time-stepp"],
    ["persistence-zero-time-stepp", "spectrum-pm-hs-recovered"],
])
def test_unknown_case_id_is_refused(ids, capsys):
    argv = ["--strict"] + [a for i in ids for a in ("--id", i)]
    with pytest.raises(SystemExit) as stop:
        run.main(argv)
    assert stop.value.code == 2
    assert "persistence-zero-time-stepp" in capsys.readouterr().err


def test_known_case_id_runs():
    assert run.main(["--strict", "--id", "spectrum-pm-hs-recovered"]) == 0


def test_froya_cases_read_the_package_register():
    """The Froya cases score the register coefficients, not a copy kept in the case."""
    from digitalmodel.wind.averaging import FroyaTypeModel
    from digitalmodel.wind.sources import load_register

    case = _case("profile-froya-dnv-3s-50m")
    model = run._build(case["instance"])
    assert isinstance(model, FroyaTypeModel)
    assert model.c1 == load_register()["froya.dnv.coefficients"].value["c1"] == 0.148


@pytest.mark.parametrize("case_id", [
    "profile-froya-dnv-10min-10m", "profile-froya-dnv-3s-50m", "profile-froya-dnv-1h-100m",
    "profile-froya-api2int-3s-50m", "profile-froya-dnv-convert-10min-to-1h",
])
def test_froya_cases_catch_a_lost_term(case_id):
    """Dropping the profile term or the gust term must fail every case that uses it."""
    import dataclasses
    from unittest.mock import patch

    case = _case(case_id)
    built = run._build(case["instance"])
    uses_profile = case["kwargs"].get("z", 10.0) != 10.0
    broken = dataclasses.replace(built, c0=0.0) if uses_profile else dataclasses.replace(built, a=0.0)
    with patch.object(run, "_build", side_effect=lambda v: broken if v is case["instance"]
                      else _real_build(v)):
        assert not run.run_case(case)["passes"]


_real_build = run._build


# ---------------------------------------------------------------------------
# JONSWAP gamma = 3.3 numerical references: two independent integrations
# ---------------------------------------------------------------------------
_WP = 2 * math.pi / 10.0  # Tp = 10 s
_GAMMA_FACTOR = 1 - 0.287 * math.log(3.3)  # orcawave analytic normaliser


def _moments_t_quad(hs):
    """m_n by scipy quad after t = wp/w; sigma 0.09 for t < 1 (w > wp), 0.07 above."""
    from scipy.integrate import quad

    def integrand(t, n):
        s = 0.09 if t < 1 else 0.07
        return t ** -n * 5 * t**3 * math.exp(-1.25 * t**4) * 3.3 ** math.exp(
            -0.5 * ((1 / t - 1) / s) ** 2)

    def m(n):
        total = sum(quad(integrand, a, b, args=(n,), epsabs=1e-14, epsrel=1e-12, limit=200)[0]
                    for a, b in ((0, 1), (1, math.inf)))
        return hs**2 / 16 * _WP**n * total
    return {n: m(n) for n in (-1, 0, 1, 2)}


def _moments_w_simpson(hs):
    """m_n by composite Simpson in w to 60 wp, plus the analytic omega^-5 tail."""
    import numpy as np
    from scipy.integrate import simpson

    top = 60 * _WP
    w = np.linspace(1e-3, top, 400001)
    sigma = np.where(w <= _WP, 0.07, 0.09)
    s = (5 / 16 * hs**2 * _WP**4 * w**-5 * np.exp(-1.25 * (_WP / w) ** 4)
         * 3.3 ** np.exp(-((w - _WP) ** 2) / (2 * sigma**2 * _WP**2)))
    return {n: simpson(w**n * s, x=w) + 5 / 16 * hs**2 * _WP**4 * top ** (n - 4) / (4 - n)
            for n in (-1, 0, 1, 2)}


@pytest.mark.parametrize("method", [_moments_t_quad, _moments_w_simpson])
def test_jonswap_references_by_two_integrations(method):
    m = method(5.0)
    tz = _case("spectrum-jonswap-3p3-tz")["expected"]["Tz"]
    te = _case("spectrum-jonswap-3p3-te")["expected"]
    assert m[0] == pytest.approx(2.382732, rel=1e-6)
    assert 2 * math.pi * math.sqrt(m[0] / m[2]) == pytest.approx(tz, rel=1e-6)
    assert 2 * math.pi * m[-1] / m[0] == pytest.approx(te["Te"], rel=1e-6)
    assert 2 * math.pi * m[0] / m[1] == pytest.approx(te["T01"], rel=1e-6)
    hm0 = 4 * math.sqrt(method(4.0)[0] * _GAMMA_FACTOR)
    expected = _case("spectrum-orcawave-jonswap-normaliser")["expected"]["Hm0"]
    assert hm0 == pytest.approx(expected, rel=1e-6)


# ---------------------------------------------------------------------------
# Numerical fits: each target re-solved from its defining equation by bisection
# ---------------------------------------------------------------------------
def _bisect(f, lo, hi, steps=200):
    assert f(lo) * f(hi) < 0
    for _ in range(steps):
        mid = (lo + hi) / 2
        lo, hi = (lo, mid) if f(lo) * f(mid) <= 0 else (mid, hi)
    return (lo + hi) / 2


def test_gumbel_likelihood_fit_solves_its_equations():
    case = _case("extreme-gumbel-mle-seed-maxima")
    x = case["args"][0]
    mean = sum(x) / len(x)

    def residual(b):
        w = [math.exp(-xi / b) for xi in x]
        return b - (mean - sum(xi * wi for xi, wi in zip(x, w)) / sum(w))

    b = _bisect(residual, 0.5, 20.0)
    loc = -b * math.log(sum(math.exp(-xi / b) for xi in x) / len(x))
    assert b == pytest.approx(3.409185781, rel=1e-9)
    assert loc == pytest.approx(case["expected"]["mpm"], rel=1e-12)


def test_weibull_moment_fit_solves_its_equation():
    case = _case("weibull-fit-over-threshold")
    data, location = case["args"]
    e = [v - location for v in data]
    mean = sum(e) / len(e)
    var = sum((v - mean) ** 2 for v in e) / len(e)
    assert var / mean**2 == pytest.approx(3.5 / 9, rel=1e-15)
    k = _bisect(lambda k: math.lgamma(1 + 2 / k) - 2 * math.lgamma(1 + 1 / k)
                - math.log(1 + var / mean**2), 0.3, 20.0)
    scale = mean / math.gamma(1 + 1 / k)
    median = location + scale * math.log(2) ** (1 / k)
    expected = case["expected"]
    for got, name in ((k, "shape"), (scale, "scale"), (median, "median")):
        assert got == pytest.approx(expected[name], rel=1e-12), name


def _gev_nll(theta, x):
    """GEV negative log-likelihood from the CDF of Gilleland and Katz (2016) eq. (2)."""
    import numpy as np

    mu, log_sigma, xi = theta
    sigma = math.exp(log_sigma)
    t = 1 + xi * (np.asarray(x, dtype=float) - mu) / sigma
    if np.any(t <= 0):
        return 1e300
    return (len(x) * log_sigma + (1 + 1 / xi) * float(np.sum(np.log(t)))
            + float(np.sum(t ** (-1 / xi))))


def _gev_mle(x):
    """Second fit, independent of scipy.stats.genextreme.fit: Nelder-Mead, two starts."""
    import numpy as np
    from scipy.optimize import minimize

    x = np.asarray(x, dtype=float)
    best = None
    for xi0 in (0.05, -0.1):
        r = minimize(_gev_nll, (x.mean(), math.log(x.std()), xi0), args=(x,),
                     method="Nelder-Mead",
                     options={"xatol": 1e-12, "fatol": 1e-14, "maxiter": 40000,
                              "maxfev": 80000})
        if best is None or r.fun < best.fun:
            best = r
    mu, log_sigma, xi = best.x
    return mu, math.exp(log_sigma), xi


def _gev_sample(case):
    arg = case["args"][0]
    return arg["int32_array"] if isinstance(arg, dict) else arg


@pytest.mark.parametrize("case_id", ["extreme-gev-fit-heavy-tail",
                                     "extreme-gev-fit-bounded-tail",
                                     "extreme-gev-fit-int32-maxima"])
def test_gev_fit_references_by_independent_likelihood(case_id):
    case = _case(case_id)
    mu, sigma, xi = _gev_mle(_gev_sample(case))
    expected = case["expected"]
    assert mu == pytest.approx(expected["loc"], rel=1e-7)
    assert sigma == pytest.approx(expected["scale"], rel=1e-6)
    assert xi == pytest.approx(expected["xi"], abs=1e-6)


def test_gev_fit_return_level_follows_eq4():
    fit = _case("extreme-gev-fit-heavy-tail")["expected"]
    case = _case("extreme-gev-fit-return-level-T100")
    assert case["args"][0]["args"][0] == _case("extreme-gev-fit-heavy-tail")["args"][0]
    y = -math.log1p(-1 / case["kwargs"]["return_period_years"])
    level = fit["loc"] + fit["scale"] * (y ** -fit["xi"] - 1) / fit["xi"]
    assert level == pytest.approx(case["expected"]["level"], rel=1e-9)


def test_pot_exponential_reference_is_the_likelihood_maximum():
    """loc = min(e), scale = mean(e) - min(e) maximises the shifted-exponential likelihood."""
    case = _case("stats-pot-exponential-closed-form")
    inputs = case["inputs"]
    u = inputs["threshold"]
    excess = [value - u for _, value in inputs["peaks"]]
    n_years = inputs["last_year"] - inputs["first_year"] + 1

    def loglik(loc, scale):
        return -len(excess) * math.log(scale) - sum(e - loc for e in excess) / scale

    loc = min(excess)
    scale = sum(excess) / len(excess) - loc
    for d_loc, d_scale in ((-1e-3, 0), (0, 1e-3), (0, -1e-3), (-1e-3, 1e-3)):
        assert loglik(loc + d_loc, scale + d_scale) < loglik(loc, scale)
    for period in inputs["return_periods"]:
        level = u + loc + scale * math.log(len(excess) * period / n_years)
        assert level == pytest.approx(case["expected"][f"T{period}"], rel=1e-9)


def test_explicit_peak_weekday():
    inputs = _case("stats-pot-exponential-closed-form")["inputs"]
    # Friday 6 March is outside the 48 h cluster of the 1 March peak.
    case = dict(inputs, peaks=[*inputs["peaks"], ["2020-W10-5", 2.5]])
    assert run._metocean_statistics(case)()[100] == pytest.approx(8.620854, abs=1e-6)


@pytest.mark.parametrize("stamp, expected", [
    # Monday 2 March is 24 h after the 1 March 2.0 m peak: one cluster, max 2.5 m.
    ("2020-W10-1", 7.356791),
    # Friday 6 March is 120 h after 1 March: a seventh isolated peak.
    ("2020-W10-5", 8.620854),
])
def test_weekday_peak_levels_by_hand(stamp, expected):
    """T100 = u + loc + scale ln(n T / N) with loc = min(e), scale = mean(e) - loc."""
    inputs = _case("stats-pot-exponential-closed-form")["inputs"]
    u = inputs["threshold"]
    excess = [value - u for _, value in inputs["peaks"]]  # 1, 2, 1.5, 3, 2.5, 4
    if stamp.endswith("-1"):
        excess[0] = 2.5 - u  # Monday: 1.5, 2, 1.5, 3, 2.5, 4 -> loc 1.5, scale 0.916667
    else:
        excess.append(2.5 - u)  # Friday: n = 7 -> loc 1, scale 15.5 / 7 - 1 = 1.214286
    n_years = inputs["last_year"] - inputs["first_year"] + 1
    loc = min(excess)
    scale = sum(excess) / len(excess) - loc
    level = u + loc + scale * math.log(len(excess) * 100 / n_years)
    assert level == pytest.approx(expected, abs=1e-6)
    case = dict(inputs, peaks=[*inputs["peaks"], [stamp, 2.5]])
    assert run._metocean_statistics(case)()[100] == pytest.approx(level, rel=1e-9)
