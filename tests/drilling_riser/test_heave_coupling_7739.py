"""Heave natural period with riser tensioner stiffness and deck air gap (#7739).

Golden cases are the issue's evaluation of the workbook formulas with
synthetic inputs. Hand check of case 1: 64 x 2500 x 4 = 640000 lbf/ft;
20 / sqrt(1 + 300000/640000) = 16.50274 s; air gap (30 - 20) + 6.25 - 15 = 1.25 m.
"""

import math
from datetime import datetime, timedelta

import numpy as np
import pytest

from digitalmodel.drilling_riser import heave_coupling
from digitalmodel.drilling_riser.heave_coupling import (
    deck_air_gap,
    heave_period_with_risers,
    waterplane_heave_stiffness,
)

# gamma_w, A_col, k_r, T0, (deck, draft, Hmax, crest), k_wp4, T(1, 2, 4), heave_up, air_gap
CASES = [
    (64.0, 2500.0, 300000.0, 20.0, (30.0, 20.0, 25.0, 15.0), 640000.0,
     (16.50274, 14.368424, 11.795356), 6.25, 1.25),
    (64.0, 4000.0, 500000.0, 22.0, (35.0, 21.0, 30.0, 19.0), 1024000.0,
     (18.033506, 15.648309, 12.802116), 7.5, 2.5),
    (64.0, 1500.0, 100000.0, 18.0, (26.0, 15.0, 20.0, 12.0), 384000.0,
     (16.033024, 14.595927, 12.597376), 5.0, 4.0),
]


@pytest.mark.parametrize("gw, a, kr, t0, deck, kwp4, periods, heave_up, gap", CASES)
def test_golden_cases(gw, a, kr, t0, deck, kwp4, periods, heave_up, gap):
    k_wp = waterplane_heave_stiffness(gw, a, 4)
    assert k_wp == pytest.approx(kwp4, abs=1e-6)
    for n_r, t in zip((1, 2, 4), periods):
        # Issue #7739 specifies an absolute tolerance of one microsecond.
        assert heave_period_with_risers(t0, k_wp, kr, n_r) == pytest.approx(t, abs=1e-6)
    result = deck_air_gap(*deck)
    assert result["heave_up"] == pytest.approx(heave_up, abs=1e-6)
    assert result["air_gap"] == pytest.approx(gap, abs=1e-6)


@pytest.mark.parametrize("k_wp, k_r, n_r", [(1.0, 1.0, 1), (640000.0, 3e5, 3), (5.0, 0.2, 7)])
def test_period_ratio_matches_parallel_spring_identity(k_wp, k_r, n_r):
    t0 = 17.0
    ratio = heave_period_with_risers(t0, k_wp, k_r, n_r) / t0
    assert ratio == pytest.approx(math.sqrt(k_wp / (k_wp + n_r * k_r)), rel=1e-12)


def test_workbook_stiffness_units():
    assert "(lbf/ft^3) * ft^2 = lbf/ft" in heave_coupling.__doc__
    assert waterplane_heave_stiffness(64, 2500, 4) == 640000


def test_oscillator_equation_numbers_are_assumed():
    assert "15.9 and 15.10 assumed" in heave_coupling.__doc__


def test_no_risers_leaves_period_unchanged():
    assert heave_period_with_risers(20.0, 640000.0, 300000.0, 0) == pytest.approx(20.0, abs=1e-12)


def test_negative_air_gap_means_wave_impact():
    result = deck_air_gap(25.0, 20.0, 30.0, 18.0)
    assert result["air_gap"] == pytest.approx(5.0 + 7.5 - 18.0, abs=1e-12)
    assert result["impact"] is True


@pytest.mark.parametrize("draft, crest", [(-20, 18), (20, -18)])
def test_negative_magnitudes_cannot_hide_impact(draft, crest):
    with pytest.raises(ValueError):
        deck_air_gap(25, draft, 30, crest)


@pytest.mark.parametrize("direction", [0, 24, math.inf])
def test_gap_sign_at_contact(direction):
    height = math.nextafter(24, direction)
    result = deck_air_gap(30, 20, height, 16)
    assert result["air_gap"] == (height - 24) / 4
    assert result["impact"] is (height < 24)


@pytest.mark.parametrize("rao", [math.nextafter(0.4, 0), 0.4, math.nextafter(0.4, math.inf)])
def test_custom_response_at_contact(rao):
    # Contact is exactly 2/5. The float 0.4 lies just above it.
    # Evaluate 25 * rao / 2 - 5 with integers before the final division.
    p, q = rao.as_integer_ratio()
    expected = (25 * p - 10 * q) / (2 * q)
    result = deck_air_gap(30, 20, 25, 15, rao)
    assert result["air_gap"] == expected
    assert result["impact"] is (expected < 0)
    assert result["heave_up"] == 25 * p / (2 * q)


@pytest.mark.parametrize("name", ["deck_elevation", "draft", "H_max", "crest", "heave_rao"])
def test_air_gap_requires_finite_real_scalars(name):
    inputs = dict(deck_elevation=30, draft=20, H_max=25, crest=15, heave_rao=0.5)
    for invalid in (
        True, np.bool_(True), None, math.nan, math.inf, -math.inf,
        np.ma.masked, np.ma.array(1.0, mask=True), np.full(3, np.nan),
        timedelta(days=1), np.timedelta64(1, "D"), datetime(2026, 1, 1),
        np.datetime64("2026-01-01"), 1 + 0j, np.complex128(1), "1", "bad",
    ):
        with pytest.raises((TypeError, ValueError), match=name):
            deck_air_gap(**{**inputs, name: invalid})


def test_air_gap_with_numpy_integers():
    # A unit response raises the deck by half the wave height, exactly to contact.
    result = deck_air_gap(np.uint64(30), np.int32(20), np.int64(10), np.uint8(15), np.int8(1))
    assert result == {"heave_up": 5.0, "air_gap": 0.0, "impact": False}


@pytest.mark.parametrize(
    "call",
    [
        lambda: waterplane_heave_stiffness(0.0, 2500.0, 4),
        lambda: waterplane_heave_stiffness(64.0, -1.0, 4),
        lambda: waterplane_heave_stiffness(64.0, 2500.0, 0),
        lambda: heave_period_with_risers(0.0, 640000.0, 3e5, 1),
        lambda: heave_period_with_risers(20.0, 0.0, 3e5, 1),
        lambda: heave_period_with_risers(20.0, 640000.0, -3e5, 1),
        lambda: heave_period_with_risers(20.0, 640000.0, 3e5, -1),
        lambda: heave_period_with_risers(math.nan, 640000.0, 3e5, 1),
        lambda: deck_air_gap(30.0, 20.0, -1.0, 15.0),
        lambda: deck_air_gap(30.0, 20.0, 25.0, math.inf),
        lambda: deck_air_gap(30.0, 20.0, 25.0, 15.0, heave_rao=-0.1),
    ],
)
def test_invalid_input_raises(call):
    with pytest.raises(ValueError):
        call()
