"""One-dimensional tolerance stack-up screen (issue #8063).

Published values: NIST/SEMATECH e-Handbook of Statistical Methods, section 6.1.6
"What is Process Capability?", worked example: USL = 20, LSL = 8, mean = 16,
s = 2 gives Cp = 1.0, Cpk = 0.6667, Cpu = 0.6667, Cpl = 1.3333.

Hand evaluation of the closed form for the three-dimension chain below
(housing 40.40 +/- 0.20 less parts 25.00 +/- 0.10 and 15.00 +/- 0.05):
nominal gap 0.40; worst case 0.40 +/- 0.35; RSS 0.40 +/- sqrt(0.0525) =
0.40 +/- 0.229129.
"""

from __future__ import annotations

import math

import numpy as np
import pytest

from digitalmodel.specialized.manufacturing.tolerance_stackup import (
    SCREENING_NOTICE,
    process_capability,
    tolerance_stackup_1d,
)

CHAIN = [
    {"name": "housing", "nominal": 40.40, "plus": 0.20, "minus": 0.20, "direction": 1},
    {"name": "part A", "nominal": 25.00, "plus": 0.10, "minus": 0.10, "direction": -1},
    {"name": "part B", "nominal": 15.00, "plus": 0.05, "minus": 0.05, "direction": -1},
]
RSS_HALF = math.sqrt(0.20**2 + 0.10**2 + 0.05**2)


def test_nist_6_1_6_worked_example():
    cap = process_capability(16.0, 2.0, lsl=8.0, usl=20.0)
    assert cap["cp"] == pytest.approx(1.0, abs=1e-12)
    assert cap["cpk"] == pytest.approx(0.6667, abs=1e-4)
    assert cap["cpu"] == pytest.approx(0.6667, abs=1e-4)
    assert cap["cpl"] == pytest.approx(1.3333, abs=1e-4)


def test_worst_case_closed_form():
    r = tolerance_stackup_1d(CHAIN, method="worst_case")
    assert r["gap_nominal"] == pytest.approx(0.40, abs=1e-12)
    assert r["worst_case"]["min"] == pytest.approx(0.05, abs=1e-12)
    assert r["worst_case"]["max"] == pytest.approx(0.75, abs=1e-12)
    assert r["limits"] == r["worst_case"]
    assert r["screening_notice"] == SCREENING_NOTICE


def test_rss_three_dimension_chain_closed_form():
    r = tolerance_stackup_1d(CHAIN, method="rss")
    assert RSS_HALF == pytest.approx(0.229129, abs=1e-6)
    assert r["rss"]["min"] == pytest.approx(0.40 - RSS_HALF, abs=1e-12)
    assert r["rss"]["max"] == pytest.approx(0.40 + RSS_HALF, abs=1e-12)
    assert r["rss"]["sigma"] == pytest.approx(RSS_HALF / 3.0, abs=1e-12)
    assert r["limits"] == r["rss"]


def test_asymmetric_tolerance_shifts_the_mean():
    chain = [
        {"nominal": 10.0, "plus": 0.3, "minus": 0.1, "direction": 1},
        {"nominal": 9.0, "plus": 0.0, "minus": 0.2, "direction": -1},
    ]
    r = tolerance_stackup_1d(chain, method="rss")
    # worst case: max 10.3 - 8.8 = 1.5, min 9.9 - 9.0 = 0.9
    assert r["worst_case"]["min"] == pytest.approx(0.9)
    assert r["worst_case"]["max"] == pytest.approx(1.5)
    # mean of each band: 10.1 and 8.9, so gap mean 1.2
    assert r["rss"]["mean"] == pytest.approx(1.2)
    assert r["rss"]["max"] - r["rss"]["mean"] == pytest.approx(math.hypot(0.2, 0.1))


def test_monte_carlo_converges_to_rss_at_fixed_seed():
    r = tolerance_stackup_1d(CHAIN, method="monte_carlo", samples=200_000, seed=8063)
    mc = r["monte_carlo"]
    assert mc["mean"] == pytest.approx(0.40, abs=1e-3)
    assert mc["std"] == pytest.approx(RSS_HALF / 3.0, rel=1e-2)
    # 0.135 and 99.865 percentiles are the +/- 3 sigma (RSS) limits
    assert mc["percentiles"]["0.135"] == pytest.approx(0.40 - RSS_HALF, abs=5e-3)
    assert mc["percentiles"]["99.865"] == pytest.approx(0.40 + RSS_HALF, abs=5e-3)
    assert r["limits"]["min"] == mc["percentiles"]["0.135"]
    again = tolerance_stackup_1d(CHAIN, method="monte_carlo", samples=200_000, seed=8063)
    assert again["monte_carlo"] == mc


def test_out_of_spec_and_cpk_against_normal_tail():
    # spec on the gap: 0.20 .. 0.80; sigma = RSS_HALF / 3
    r = tolerance_stackup_1d(CHAIN, method="monte_carlo", samples=400_000, seed=1,
                             lower_spec=0.20, upper_spec=0.80)
    sigma = RSS_HALF / 3.0
    z_lo, z_hi = (0.40 - 0.20) / sigma, (0.80 - 0.40) / sigma
    tail = 0.5 * math.erfc(z_lo / math.sqrt(2)) + 0.5 * math.erfc(z_hi / math.sqrt(2))
    assert r["rss"]["percent_out_of_spec"] == pytest.approx(100 * tail, rel=1e-9)
    assert r["monte_carlo"]["percent_out_of_spec"] == pytest.approx(100 * tail, rel=0.05)
    assert r["rss"]["capability"]["cpk"] == pytest.approx(0.20 / (3 * sigma), rel=1e-12)
    assert r["rss"]["capability"]["cp"] == pytest.approx(0.60 / (6 * sigma), rel=1e-12)
    assert r["worst_case"]["within_spec"] is False


def test_uniform_distribution_sigma():
    chain = [{"nominal": 5.0, "plus": 0.3, "minus": 0.3, "distribution": "uniform"}]
    r = tolerance_stackup_1d(chain, method="monte_carlo", samples=200_000, seed=3)
    assert r["rss"]["sigma"] == pytest.approx(0.3 / math.sqrt(3))
    assert r["monte_carlo"]["std"] == pytest.approx(0.3 / math.sqrt(3), rel=1e-2)
    assert r["monte_carlo"]["min"] >= 4.7 and r["monte_carlo"]["max"] <= 5.3


@pytest.mark.parametrize(
    "chain, kwargs",
    [
        ([], {}),
        ([{"nominal": 1.0, "plus": -0.1, "minus": 0.1}], {}),
        ([{"nominal": float("nan"), "plus": 0.1, "minus": 0.1}], {}),
        ([{"nominal": True, "plus": 0.1, "minus": 0.1}], {}),
        ([{"nominal": 1.0, "plus": 0.1, "minus": 0.1, "direction": 2}], {}),
        ([{"nominal": 1.0, "plus": 0.1, "minus": 0.1, "distribution": "beta"}], {}),
        ([{"nominal": 1.0, "plus": 0.1, "minus": 0.1}], {"method": "mean"}),
        ([{"nominal": 1.0, "plus": 0.1, "minus": 0.1}], {"method": "monte_carlo", "samples": 10}),
        ([{"nominal": 1.0, "plus": 0.1, "minus": 0.1}], {"lower_spec": 2.0, "upper_spec": 1.0}),
        ("not a chain", {}),
    ],
)
def test_bad_input_is_refused(chain, kwargs):
    with pytest.raises((ValueError, TypeError)):
        tolerance_stackup_1d(chain, **kwargs)


def test_zero_tolerance_chain_has_no_capability_but_no_crash():
    chain = [{"nominal": 1.0, "plus": 0.0, "minus": 0.0}]
    r = tolerance_stackup_1d(chain, method="rss", lower_spec=0.5, upper_spec=1.5)
    assert r["rss"]["sigma"] == 0.0
    assert r["rss"]["capability"]["cpk"] is None
    assert r["rss"]["percent_out_of_spec"] == 0.0


def test_duplicate_link_names_keep_every_variance_contribution():
    chain = [
        {"name": "washer", "nominal": 2.0, "tol": 0.1},
        {"name": "washer", "nominal": 2.0, "tol": 0.2},
    ]
    contrib = tolerance_stackup_1d(chain, method="rss")["variance_contribution_percent"]
    assert contrib == {"washer": pytest.approx(100.0)}


def test_contradictory_tolerances():
    with pytest.raises(ValueError):
        tolerance_stackup_1d([dict(nominal=10, tol=0.01, plus=0.2, minus=0.1)], upper_spec=10.05)


@pytest.mark.parametrize("lower,expected", [(0.1, 0), (0.10001, 100)])
def test_deterministic_boundary(lower, expected):
    # Exact decimal difference 10.1 - 10 = 0.1.
    result = tolerance_stackup_1d([dict(nominal=10.1, tol=0), dict(nominal=10, direction=-1, tol=0)],
                                  method="monte_carlo", lower_spec=lower)
    assert result["worst_case"]["within_spec"] == (expected == 0)
    for key in ("rss", "monte_carlo"):
        assert result[key]["percent_out_of_spec"] == expected
        assert result[key]["capability"]["cpk"] is None
    assert result["monte_carlo"]["std"] == 0


def test_constant_draws_have_no_capability_indices():
    mc = tolerance_stackup_1d([{"nominal": 0.1, "tol": 0}], "monte_carlo",
                              lower_spec=0, upper_spec=0.2)["monte_carlo"]
    assert mc["mean"] == 0.1 and mc["std"] == 0
    assert mc["capability"] == dict.fromkeys(("cp", "cpk", "cpu", "cpl"))


def test_decimal_gap_at_inclusive_spec():
    links = [{"nominal": 10.1, "tol": 0}, {"nominal": 10, "tol": 0, "direction": -1}]
    result = tolerance_stackup_1d(links, "monte_carlo", lower_spec=0.1, upper_spec=0.2)
    assert result["worst_case"] == {"min": 0.1, "max": 0.1, "within_spec": True}
    for method in ("rss", "monte_carlo"):
        assert result[method]["mean"] == 0.1
        assert result[method]["percent_out_of_spec"] == 0
    # 0.40 +/- 0.35. A genuinely narrower interval must still fail.
    assert tolerance_stackup_1d(CHAIN, lower_spec=0.05, upper_spec=0.75)["worst_case"]["within_spec"]
    assert not tolerance_stackup_1d(CHAIN, lower_spec=math.nextafter(0.05, 1))["worst_case"]["within_spec"]


@pytest.mark.parametrize("extra", [{"plus": 0.3}, {"minus": 0.2}, {"plus": 0.3, "minus": 0.2}])
def test_conflicting_bands_are_refused(extra):
    with pytest.raises(ValueError, match="tol"):
        tolerance_stackup_1d([{"nominal": 10, "tol": 0.01, **extra}], lower_spec=9.9, upper_spec=10.1)


def test_numpy_boolean_is_not_a_direction():
    with pytest.raises(ValueError, match="direction"):
        tolerance_stackup_1d([{"nominal": 10, "tol": 0.01, "direction": np.bool_(True)}])


def test_rss_warning_depends_on_computed_band():
    links = [{"nominal": 1, "tol": 0.25, "sigma_level": 5},
             *[{"nominal": 1, "tol": 0.1, "distribution": "uniform"}] * 2]
    result = tolerance_stackup_1d(links)
    # 0.25² + 2(0.1²) = 9(0.05² + 2(0.1²/3)).
    assert (3 * result["rss"]["sigma"])**2 == pytest.approx(0.0825)
    assert not result["warnings"]
    assert tolerance_stackup_1d(links[:1])["warnings"]
