"""Basis-risk band of a PPA from caller node and hub price series (#8068, item 2)."""

import math
from datetime import datetime, timedelta

import numpy as np
import pytest

from digitalmodel.economics.ppa_vs_grid_screen import (
    NOT_ESTABLISHED,
    basis_risk_band,
    ppa_vs_grid_cost_screen,
)

NODE = [30.0, 25.0, 20.0, 40.0]
HUB = [32.0, 30.0, 18.0, 35.0]
VOLUME = [0.0, 5.0, 15.0, 10.0]


def test_band_matches_hand_check():
    # Basis node - hub: -2, -5, 2, 5. Hours with volume: -5, 2, 5 (5, 15, 10 MWh).
    # Weighted mean (-25 + 30 + 50) / 30 = 1.8333; settlement 55 USD.
    # Linear percentiles of [-5, 2, 5]: P10 = -5 + 0.2 x 7 = -3.6, P50 = 2, P90 = 2 + 0.8 x 3 = 4.4.
    band = basis_risk_band(NODE, HUB, VOLUME)
    assert band["hours"] == 3
    assert band["mean_basis_usd_per_mwh"] == pytest.approx(55.0 / 30.0, rel=1e-12)
    assert band["basis_settlement_usd"] == pytest.approx(55.0, rel=1e-12)
    assert band["p10_basis_usd_per_mwh"] == pytest.approx(-3.6, rel=1e-12)
    assert band["p50_basis_usd_per_mwh"] == pytest.approx(2.0, rel=1e-12)
    assert band["p90_basis_usd_per_mwh"] == pytest.approx(4.4, rel=1e-12)
    assert band["min_basis_usd_per_mwh"] == -5.0
    assert band["max_basis_usd_per_mwh"] == 5.0


def test_band_without_volume_weights_every_hour_equally():
    band = basis_risk_band(NODE, HUB)
    assert band["hours"] == 4
    assert band["mean_basis_usd_per_mwh"] == 0.0
    assert band["basis_settlement_usd"] is None
    # Linear P10 of [-5, -2, 2, 5]: index 0.3, -5 + 0.3 x 3 = -4.1.
    assert band["p10_basis_usd_per_mwh"] == pytest.approx(-4.1, rel=1e-12)
    assert band["p50_basis_usd_per_mwh"] == 0.0


def test_negative_prices_and_numpy_integers_are_accepted():
    band = basis_risk_band(np.array([-10, 5], dtype=np.int32), np.array([2, 5], dtype=np.int64),
                           np.array([1, 1], dtype=np.int32))
    assert band["mean_basis_usd_per_mwh"] == -6.0
    assert band["min_basis_usd_per_mwh"] == -12.0


def test_zero_basis_built_from_decimals_is_zero_within_rounding():
    hub = [0.1 * k for k in range(1, 25)]
    node = [h + 0.0 for h in hub]
    band = basis_risk_band(node, hub)
    assert band["p90_basis_usd_per_mwh"] == 0.0
    # 0.1 + 0.2 against 0.3 differs by one rounding step only.
    band = basis_risk_band([0.1 + 0.2], [0.3])
    assert math.isclose(band["mean_basis_usd_per_mwh"], 0.0, abs_tol=1e-12)


def test_first_last_and_single_hour():
    # Volume only in the first and the last hour.
    band = basis_risk_band(NODE, HUB, [1.0, 0.0, 0.0, 1.0])
    assert band["hours"] == 2
    assert band["mean_basis_usd_per_mwh"] == pytest.approx(1.5)
    single = basis_risk_band([7.0], [4.0])
    assert single["p10_basis_usd_per_mwh"] == single["p90_basis_usd_per_mwh"] == 3.0


def test_screen_output_is_unchanged_and_the_band_is_a_separate_call():
    result = ppa_vs_grid_cost_screen(
        50.0, 3, 2.0, [10.0] * 4, "ERCT", carbon_free_shape_mwh=VOLUME, discount_rate=0.07
    )
    assert result["basis_risk_band"].startswith(NOT_ESTABLISHED)
    # Weighted by the contracted generation, as a caller settles a PPA.
    band = basis_risk_band(NODE, HUB, VOLUME)
    assert band["basis_settlement_usd"] == pytest.approx(55.0)


@pytest.mark.parametrize("position", [0, 1, 2])
@pytest.mark.parametrize("bad", [
    [1.0, math.nan], [1.0, math.inf], [1.0, True], [np.bool_(True), 1.0],
    np.ma.masked_array([1.0, 2.0], mask=[0, 1]), np.array([1 + 1j, 2.0]), [], None,
    np.array([timedelta(hours=1)] * 2), np.array([datetime(2026, 1, 1)] * 2, dtype="datetime64[h]"),
    [[1.0, 2.0], [3.0, 4.0]], ["a", "b"], "12", bytearray(b"00"), 5.0,
])
def test_series_refuse_bad_entries(position, bad):
    if bad is None and position == 2:
        pytest.skip("None means the volume is left out")
    args = [[1.0, 2.0], [1.0, 2.0], [1.0, 1.0]]
    args[position] = bad
    with pytest.raises((TypeError, ValueError)):
        basis_risk_band(*args)


@pytest.mark.parametrize("volume", [[1.0, -1.0], [0.0, 0.0], [1.0]])
def test_volume_must_be_non_negative_with_a_positive_total_and_equal_length(volume):
    with pytest.raises(ValueError):
        basis_risk_band([1.0, 2.0], [1.0, 2.0], volume)


def test_unequal_price_lengths_are_refused():
    with pytest.raises(ValueError, match="same length"):
        basis_risk_band([1.0, 2.0, 3.0], [1.0, 2.0])
