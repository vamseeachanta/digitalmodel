"""Trawl-board pull-over force on a pipeline (issue 7833).

Golden cases: the issue's table, computed from the legacy workbook's own
formulas with synthetic inputs. Relative tolerance 1e-6.
"""

from __future__ import annotations

import math

import pytest

from digitalmodel.subsea.pipeline.trawl_interaction import (
    TrawlPullover,
    trawl_board_pullover,
)

# (V, m_t, L_w, OD, B, H_sp) -> (H_bar, k_w, C_F, F_p)
GOLDEN = [
    ((2.0, 3000, 1000, 0.4, 1.0, 0.0), (0.4, 35000.0, 2.190808, 44898.197349)),
    ((2.5, 5000, 600, 0.6, 1.5, 1.0), (1.0, 58333.333333, 4.405368, 188089.966431)),
    ((3.0, 2000, 1500, 0.3, 1.2, 2.5), (2.375, 23333.333333, 6.803451, 139429.255818)),
    ((1.5, 4000, 800, 1.0, 2.0, 5.0), (2.85, 43750.0, 7.181726, 142507.964223)),
]


@pytest.mark.parametrize(("inputs", "expected"), GOLDEN)
def test_golden_cases(inputs, expected):
    v, m_t, l_w, od, b, h_sp = inputs
    r = trawl_board_pullover(v, m_t, l_w, od, b, h_sp)
    assert isinstance(r, TrawlPullover)
    for got, want in zip((r.H_bar, r.k_w, r.C_F, r.F_p), expected):
        assert got == pytest.approx(want, rel=1e-6)


def test_result_is_frozen():
    r = trawl_board_pullover(2.0, 3000, 1000, 0.4, 1.0, 0.0)
    with pytest.raises(AttributeError):
        r.F_p = 0.0  # type: ignore[misc]


def test_keyword_coefficients_change_cf():
    base = trawl_board_pullover(2.5, 5000, 600, 0.6, 1.5, 1.0)
    other = trawl_board_pullover(2.5, 5000, 600, 0.6, 1.5, 1.0, a=6.0, b=1.0)
    assert other.C_F == pytest.approx(6.0 * (1.0 - math.exp(-1.0)), rel=1e-12)
    assert other.C_F != base.C_F
    stiff = trawl_board_pullover(2.5, 5000, 600, 0.6, 1.5, 1.0, k_w0=7.0e7)
    assert stiff.k_w == pytest.approx(7.0e7 / 600, rel=1e-12)
    gap = trawl_board_pullover(2.5, 5000, 600, 0.6, 1.5, 1.0, delta=0.5)
    assert gap.H_bar == pytest.approx((1.0 + 0.3 + 0.5) / 1.5, rel=1e-12)


@pytest.mark.parametrize(
    "name", ["V", "m_t", "L_w", "OD", "B"]
)
@pytest.mark.parametrize("bad", [0.0, -1.0, float("nan"), float("inf")])
def test_rejects_non_positive_or_non_finite(name, bad):
    kwargs = dict(V=2.0, m_t=3000, L_w=1000, OD=0.4, B=1.0, H_sp=0.0)
    kwargs[name] = bad
    with pytest.raises(ValueError, match=name):
        trawl_board_pullover(**kwargs)


@pytest.mark.parametrize("bad", [-0.1, float("nan"), float("inf")])
def test_rejects_negative_or_non_finite_span(bad):
    with pytest.raises(ValueError, match="H_sp"):
        trawl_board_pullover(2.0, 3000, 1000, 0.4, 1.0, bad)


def test_pipe_on_seabed_allowed():
    assert trawl_board_pullover(2.0, 3000, 1000, 0.4, 1.0, 0.0).F_p > 0.0
