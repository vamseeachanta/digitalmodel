"""Counterexamples from the module-report code review (#7995)."""

import pytest

from digitalmodel.well.intervention import Band, screen_economics


def economics(price):
    return screen_economics(
        baseline_bopd=400.0, uplift_bopd=Band(50.0, 100.0),
        cost_usd=Band(300000.0, 500000.0), duration_days=Band(4.0, 14.0),
        net_price_usd_per_bbl=price, horizon_days=365.0, basis="review 7995",
    )


@pytest.mark.parametrize("price", [True, False, "50", None])
def test_non_real_net_price_is_refused(price):
    # F1: float(True) gave 1 USD/bbl and float("50") gave 50 USD/bbl silently.
    with pytest.raises(ValueError, match="net price must be a finite real number"):
        economics(price)


@pytest.mark.parametrize("price", [50, 50.0, -5.0])
def test_real_net_price_is_accepted(price):
    assert economics(price).basis == "review 7995"


def test_numpy_real_net_price_is_accepted():
    numpy = pytest.importorskip("numpy")
    assert economics(numpy.int64(50)).net_cash_usd == economics(50.0).net_cash_usd


@pytest.mark.parametrize("duration", [(50, "ns"), (50, "D"), ("NaT",)])
def test_duration_cannot_supply_net_price(duration):
    numpy = pytest.importorskip("numpy")
    with pytest.raises(ValueError, match="net price"):
        economics(numpy.timedelta64(*duration))
