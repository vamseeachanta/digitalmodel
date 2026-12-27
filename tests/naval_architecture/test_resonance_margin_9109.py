"""Resonance margin against encounter-shifted wave peak periods (#9109)."""

import math
from datetime import datetime, timedelta

import numpy as np
import pytest

from digitalmodel.hydrodynamics.capytaine.screening import natural_period
from digitalmodel.naval_architecture.seakeeping import (
    G,
    encounter_frequency,
    natural_heave_period,
    resonance_margin,
)


def _wave_period_for_encounter(te_s, speed_ms, heading_deg):
    """Wave period whose encounter period is te_s (head-sea branch)."""
    we = 2 * math.pi / te_s
    a = speed_ms * math.cos(math.radians(heading_deg)) / G
    # omega_e = omega - a * omega**2, solved for omega (root that tends to we).
    omega = (1 - math.sqrt(1 - 4 * a * we)) / (2 * a)
    return 2 * math.pi / omega


def test_zero_speed_encounter_period_is_wave_period():
    r = resonance_margin(10.0, "dry", 12.0, 0.0, 180.0, 0.15)
    assert r.natural_period_s == 10.0
    assert r.basis == "dry"
    assert r.wave_peak_period_s == 12.0
    assert r.encounter_peak_period_s == pytest.approx(12.0, rel=1e-12)
    # |12 - 10| / 10 = 0.2 > 0.15
    assert r.separation == pytest.approx(0.2, rel=1e-12)
    assert r.required_margin == 0.15
    assert r.clear is True


def test_head_seas_shorten_the_encounter_period():
    # Tp = 10 s, V = 5 m/s, head seas: omega = 0.6283 rad/s,
    # omega_e = 0.6283 + 0.6283**2 * 5 / 9.81 = 0.8295 rad/s, Te = 7.574 s.
    r = resonance_margin(7.5, "solver", 10.0, 5.0, 180.0, 0.10)
    omega = 2 * math.pi / 10.0
    te = 2 * math.pi / (omega + omega**2 * 5.0 / 9.81)
    assert r.encounter_peak_period_s == pytest.approx(te, rel=1e-12)
    assert r.encounter_peak_period_s == pytest.approx(7.574, abs=1e-3)
    assert r.encounter_peak_period_s == pytest.approx(
        2 * math.pi / encounter_frequency(omega, 5.0, 180.0), rel=1e-12)
    assert r.clear is False


def test_following_seas_lengthen_the_encounter_period():
    # omega_e = 0.6283 - 0.6283**2 * 5 / 9.81 = 0.4271 rad/s, Te = 14.71 s.
    r = resonance_margin(10.0, "added_inertia", 10.0, 5.0, 0.0, 0.10)
    assert r.encounter_peak_period_s == pytest.approx(14.71, abs=1e-2)
    assert r.clear is True


def test_following_seas_overtaking_waves_use_absolute_frequency():
    # V cos(mu) larger than the wave phase speed: omega_e < 0.
    omega = 2 * math.pi / 4.0
    r = resonance_margin(10.0, "dry", 4.0, 10.0, 0.0, 0.10)
    we = omega - omega**2 * 10.0 / G
    assert we < 0
    assert r.encounter_peak_period_s == pytest.approx(2 * math.pi / -we, rel=1e-12)


def test_waves_at_the_ship_speed_give_an_infinite_encounter_period():
    # omega * V / g = 1 built from decimal inputs: V = g * Tp / (2 pi).
    tp = 8.0
    speed = G * tp / (2 * math.pi)
    r = resonance_margin(10.0, "dry", tp, speed, 0.0, 0.10)
    assert r.encounter_peak_period_s == math.inf
    assert r.separation == math.inf
    assert r.clear is True


@pytest.mark.parametrize(
    ("basis", "period"),
    [
        ("dry", natural_heave_period(5000.0, 1000.0)),
        ("added_inertia", natural_period(
            np.array([5.0, 20.0]), np.array([4.0e6, 4.0e6]), 5.0e6, 1.0e7)),
        ("solver", 9.0),
    ],
)
def test_each_basis_is_reported(basis, period):
    r = resonance_margin(period, basis, period, 0.0, 90.0, 0.10)
    assert r.basis == basis
    assert r.natural_period_s == period
    assert r.separation == pytest.approx(0.0, abs=1e-12)
    assert r.clear is False


def test_added_inertia_period_from_capytaine_screening():
    # T = 2 pi sqrt((5e6 + 4e6) / 1e7) = 5.961 s
    t = natural_period(np.array([5.0, 20.0]), np.array([4.0e6, 4.0e6]), 5.0e6, 1.0e7)
    assert t == pytest.approx(2 * math.pi * math.sqrt(0.9), rel=1e-6)


@pytest.mark.parametrize("side", [1.15, 0.85])
def test_period_exactly_on_the_margin_edge_is_not_clear(side):
    # Tn = 10 s, margin 0.15: Te = 11.5 s or 8.5 s sits on the edge.
    te = 10.0 * side
    tp = _wave_period_for_encounter(te, 3.0, 180.0)
    r = resonance_margin(10.0, "dry", tp, 3.0, 180.0, 0.15)
    assert math.isclose(r.separation, 0.15, rel_tol=1e-9)
    assert r.clear is False


@pytest.mark.parametrize(
    ("tn", "tp", "margin"), [(8.0, 8.8, 0.1), (12.0, 10.2, 0.15), (7.0, 8.4, 0.2)])
def test_decimal_edge_that_rounds_above_the_margin_is_not_clear(tn, tp, margin):
    # |8.8 - 8| / 8 evaluates to 0.10000000000000009 > 0.1 in floats; the
    # edge still counts as on the margin.
    r = resonance_margin(tn, "dry", tp, 0.0, 180.0, margin)
    assert r.separation > margin
    assert r.clear is False


def test_period_just_outside_the_margin_is_clear():
    r = resonance_margin(10.0, "dry", 11.5001, 0.0, 180.0, 0.15)
    assert r.clear is True


def test_numpy_scalars_are_accepted():
    r = resonance_margin(np.int32(10), "dry", np.float32(12.0), np.int64(0),
                         np.int32(180), np.float64(0.15))
    assert r.encounter_peak_period_s == pytest.approx(12.0, rel=1e-6)
    assert isinstance(r.natural_period_s, float)


GOOD = dict(natural_period_s=10.0, basis="dry", wave_peak_period_s=12.0,
            speed_ms=2.0, heading_deg=180.0, margin=0.15)
NUMERIC = ["natural_period_s", "wave_peak_period_s", "speed_ms",
           "heading_deg", "margin"]
BAD_VALUES = [math.nan, math.inf, None, True, np.bool_(True), "10",
              1 + 2j, timedelta(seconds=1), datetime(2026, 1, 1),
              np.ma.masked]


@pytest.mark.parametrize("name", NUMERIC)
@pytest.mark.parametrize("bad", BAD_VALUES, ids=repr)
def test_non_real_or_nonfinite_inputs_are_refused(name, bad):
    with pytest.raises((TypeError, ValueError)):
        resonance_margin(**{**GOOD, name: bad})


@pytest.mark.parametrize(
    ("name", "bad"),
    [("natural_period_s", 0.0), ("natural_period_s", -1.0),
     ("wave_peak_period_s", 0.0), ("speed_ms", -0.1),
     ("heading_deg", -0.1), ("heading_deg", 360.1),
     ("margin", 0.0), ("margin", -0.1)],
)
def test_out_of_domain_values_are_refused(name, bad):
    with pytest.raises(ValueError):
        resonance_margin(**{**GOOD, name: bad})


@pytest.mark.parametrize("bad", ["wet", "", "DRY", None, True, 1, b"dry"])
def test_unknown_basis_is_refused(bad):
    with pytest.raises((TypeError, ValueError)):
        resonance_margin(**{**GOOD, "basis": bad})


@pytest.mark.parametrize("heading", [0, 90, 180, 360])
def test_heading_range_edges_are_accepted(heading):
    r = resonance_margin(**{**GOOD, "heading_deg": heading})
    assert r.encounter_peak_period_s > 0
