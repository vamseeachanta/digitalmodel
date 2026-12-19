"""IRR of the NumPy fallback follows worldenergydata #2420 (#5235).

A cash flow that ends with a decommissioning (ABEX) cost changes sign twice and
has two rates. NumPy Financial ``irr`` keeps the one closest to zero, which can
be negative for a profitable field. The rule: a single rate is the IRR; of
several, the only one at or above zero; otherwise no IRR, with the reason.
"""

from __future__ import annotations

from unittest.mock import patch

import numpy as np
import pytest

from digitalmodel.field_development import economics
from digitalmodel.field_development.economics import (
    EconomicsInput,
    FiscalRegime,
    _numpy_financial_metrics,
    evaluate_economics,
    internal_rates_of_return,
    select_internal_rate,
)


def _npv(flows, rate):
    return sum(cf / (1.0 + rate) ** t for t, cf in enumerate(flows))


# -100 (1 - 1.5 x)(1 - 0.8 x) = -100 + 230 x - 120 x**2, x = 1 / (1 + r).
# Capital -100, net revenue +230, ABEX -120.
# Hand check: r = 0.5: -100 + 230/1.5 - 120/2.25 = -100 + 153.333 - 53.333 = 0.
#             r = -0.2: -100 + 230/0.8 - 120/0.64 = -100 + 287.5 - 187.5 = 0.
ABEX_FLOWS = [-100.0, 230.0, -120.0]


def test_published_irr_example():
    """NumPy Financial 1.0.0, irr Examples (2019): 0.28095, rounded to five decimals."""
    rate, others = select_internal_rate(internal_rates_of_return([-100, 39, 59, 55, 20]))
    assert rate == pytest.approx(0.28095, rel=0, abs=0.000005)
    assert others == []


def test_abex_stream_reports_the_rate_at_or_above_zero():
    assert _npv(ABEX_FLOWS, 0.5) == pytest.approx(0.0, abs=1e-12)
    assert _npv(ABEX_FLOWS, -0.2) == pytest.approx(0.0, abs=1e-12)
    assert internal_rates_of_return(ABEX_FLOWS) == pytest.approx([-0.2, 0.5], abs=1e-9)
    out = _numpy_financial_metrics(np.array(ABEX_FLOWS), 0.10)
    assert out["irr_annual"] == pytest.approx(0.5, abs=1e-9)
    assert out["irr_other_annual"] == pytest.approx([-0.2], abs=1e-9)
    assert out["irr_error"] is None


def test_numpy_financial_returned_the_negative_root():
    """The defect: the root closest to zero, -0.2, for the profitable stream."""
    npf = pytest.importorskip("numpy_financial")
    assert npf.irr(ABEX_FLOWS) == pytest.approx(-0.2, abs=1e-9)


def test_repeated_root_is_one_rate():
    """-100 (1 - 1.15 x)**2 = [-100, 230, -132.25]: NPV touches zero at 0.15 only."""
    flows = [-100.0, 230.0, -132.25]
    assert internal_rates_of_return(flows) == pytest.approx([0.15], abs=1e-7)
    assert _numpy_financial_metrics(np.array(flows), 0.1)["irr_annual"] == pytest.approx(
        0.15, abs=1e-7)


def test_single_negative_rate_is_kept():
    """[-100, 80]: one rate, -100 + 80 / (1 + r) = 0 at r = -0.2."""
    out = _numpy_financial_metrics(np.array([-100.0, 80.0]), 0.1)
    assert out["irr_annual"] == pytest.approx(-0.2, abs=1e-12)


def test_break_even_counts_as_zero():
    """[-100, 30, 70] at r = 0: -100 + 30 + 70 = 0."""
    out = _numpy_financial_metrics(np.array([-100.0, 30.0, 70.0]), 0.1)
    assert out["irr_annual"] == pytest.approx(0.0, abs=1e-12)


def test_two_positive_rates_are_refused_with_the_rates():
    """-100 (1 - 1.1 x)(1 - 1.2 x) = [-100, 230, -132]: rates 0.1 and 0.2."""
    out = _numpy_financial_metrics(np.array([-100.0, 230.0, -132.0]), 0.1)
    assert out["irr_annual"] is None
    assert "not unique" in out["irr_error"]
    assert "0.1" in out["irr_error"] and "0.2" in out["irr_error"]


@pytest.mark.parametrize("flows", [[-100.0, -1.0], [0.0, 0.0], [100.0, -300.0, 250.0]])
def test_no_rate_is_refused(flows):
    out = _numpy_financial_metrics(np.array(flows), 0.1)
    assert out["irr_annual"] is None
    assert "no rate gives a net present value of zero" in out["irr_error"]


def _input() -> EconomicsInput:
    return EconomicsInput(
        field_name="IRR rule", water_depth_m=1500.0, host_type="Spar",
        production_capacity_bopd=50_000.0, reservoir_size_mmbbl=100.0,
        oil_price_usd_per_bbl=70.0, discount_rate=0.10,
        fiscal_regime=FiscalRegime.US, field_life_years=2,
        capex_usd_mm=100.0, abex_usd_mm=120.0,
    )


@pytest.mark.parametrize("flows,irr,other,error", [
    (ABEX_FLOWS, 0.5, [-0.2], None),
    ([-100.0, 230.0, -132.0], None, [], "not unique"),
])
def test_evaluate_economics_carries_the_rate_and_the_reason(flows, irr, other, error):
    with patch.object(economics, "_build_annual_cashflows", return_value=np.array(flows)), \
         patch.object(economics, "_apply_fiscal_regime", side_effect=lambda cf, *a, **k: cf), \
         patch.object(economics, "_resolve_financial_adapter",
                      return_value=_numpy_financial_metrics):
        m = evaluate_economics(_input()).metrics
    assert m.npv_usd_mm == pytest.approx(_npv(flows, 0.10))
    if irr is None:
        assert m.irr is None and error in m.irr_error
    else:
        assert m.irr == pytest.approx(irr, abs=1e-9) and m.irr_error is None
    assert m.irr_other == pytest.approx(other, abs=1e-9)
