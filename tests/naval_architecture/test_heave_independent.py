"""Synthetic waves. Integrate pressure and its vertical derivative independently."""

import math

import pytest
from scipy.integrate import quad
from scipy.optimize import brentq

from digitalmodel.naval_architecture.semisub_heave import (
    HeaveInput,
    Member,
    heave_force_per_amplitude,
    heave_screen,
)

G = 9.80665
COLUMN = Member("column", 0, 0, -10, 2, length_m=6, width_m=4)
BASE = Member("pontoon", 0, 0, -18, -10, length_m=12, width_m=8)


def excitation(t, depth, added, angle, phase=True):
    omega = 2 * math.pi / t
    k = (
        omega**2 / G
        if math.isinf(depth)
        else brentq(lambda x: G * x * math.tanh(depth * x) - omega**2, 0, 1, xtol=1e-15)
    )

    def pressure(z):
        if math.isinf(depth):
            return G * math.exp(k * z)
        return G * math.cosh(k * (depth + z)) / math.cosh(k * depth)

    def mean(length, width):
        if not phase:
            return 1

        def average(side, direction):
            return quad(lambda x: math.cos(k * x * direction), -side / 2, side / 2)[0] / side

        return average(length, math.cos(math.radians(angle))) * average(
            width, math.sin(math.radians(angle))
        )

    # Linear vertical momentum per tonne, -dp/dz/rho. Here rho = 1 t/m³.
    acceleration = (
        -G
        * k
        * (
            math.exp(-14 * k)
            if math.isinf(depth)
            else math.sinh(k * (depth - 14)) / math.cosh(k * depth)
        )
    )
    return 24 * pressure(-10) * mean(6, 4) + (
        96 * (pressure(-18) - pressure(-10)) + added * acceleration
    ) * mean(12, 8)


@pytest.mark.parametrize(
    "depth,added,angle", [(math.inf, 0, 0), (math.inf, 400, 90), (200, 0, 30), (25, 0, 0), (25, 400, 0)]
)
@pytest.mark.parametrize("t", [5, 10, 13, 15, 17, 30])
def test_harmonic_response(depth, added, angle, t):
    # 24*10 + 96*8 = 1008 t at unit density.
    inp = HeaveInput((COLUMN, BASE), 1008, depth, 80, added, heading_deg=angle, rho_t_m3=1)
    tn = 2 * math.pi * math.sqrt((1008 + added) / (24 * G))
    omega = 2 * math.pi / t
    force = excitation(t, depth, added, angle)
    rao = abs(force) / math.hypot(24 * G * (1 - (tn / t) ** 2), 80 * omega)
    tc = brentq(lambda p: excitation(p, depth, added, angle, False), 4, 30)
    result = heave_screen(inp, [t])
    assert result.stiffness_kn_m == pytest.approx(24 * G)
    assert result.natural_period_s == pytest.approx(tn)
    assert [
        heave_force_per_amplitude(inp, omega).real,
        result.rao_m_m[0],
        result.cancellation_period_s,
    ] == pytest.approx([force, rao, tc], rel=1e-9)


def oscillator(damping=20, tn=10):
    # Set Tn from prescribed mass and restoring stiffness.
    return HeaveInput(
        (COLUMN,), 24 * G * (tn / (2 * math.pi)) ** 2, added_mass_t=0, damping_kn_s_m=damping, rho_t_m3=1
    )


def column_response(t, tn=10, damping=20):
    w = 2 * math.pi / t
    k = w * w / G
    force = 4 * G * math.exp(-10 * k) * 2 * math.sin(3 * k) / k
    return force / math.hypot(24 * G * (1 - (tn / t) ** 2), w * damping)


def test_zero_damping_cannot_supply_resonance_band():
    r = heave_screen(oscillator(0), [8.5, 10, 11.5])
    assert r.rao_m_m == (None, None, None)


def test_reference_needs_both_ends():
    r = heave_screen(oscillator(), reference=dict(periods_s=[15], rao_m_m=[column_response(15)]))
    assert r.rao_m_m is None and "cover" in r.refused


@pytest.mark.parametrize(
    "tn,periods,request_s", [(15, [13, 17], 15), (15.25, [13, 14, 15, 16, 17], 15.24)]
)
def test_check_requested_period_between_reference_samples(tn, periods, request_s):
    # All reference knots match. Interpolating between them misses the narrow peak.
    reference = dict(periods_s=periods, rao_m_m=[column_response(t, tn, 1) for t in periods])
    r = heave_screen(oscillator(1, tn), [request_s], reference=reference)
    assert r.rao_m_m is None and r.comparison.band_max_difference > 0.2
    assert request_s in r.comparison.band_periods_s and tn in r.comparison.band_periods_s


@pytest.mark.parametrize("values", [[1], [-1, -2], [math.nan, 0.2], [math.inf, 0]])
def test_invalid_reference(values):
    with pytest.raises(ValueError, match="rao_m_m"):
        heave_screen(oscillator(), reference=dict(periods_s=[13, 17], rao_m_m=values))


def test_zero_reference_cannot_pass_nonzero_estimate():
    result = heave_screen(oscillator(), reference=dict(periods_s=[13, 17], rao_m_m=[0, 0]))
    assert result.rao_m_m is None and result.refused


@pytest.mark.parametrize("periods", [[13, 13], [float("nan"), 17], [0, 17], []])
def test_invalid_reference_periods(periods):
    with pytest.raises(ValueError, match="periods_s"):
        heave_screen(oscillator(), reference=dict(periods_s=periods, rao_m_m=[1] * len(periods)))


@pytest.mark.parametrize(
    "change,key",
    [
        (dict(water_depth_m=17), "water_depth_m"),
        (dict(rho_t_m3=-1), "rho_t_m3"),
        (dict(gravity_m_s2=0), "gravity_m_s2"),
        (dict(heading_deg=math.nan), "heading_deg"),
        (
            dict(added_mass_t=None, pontoon_added_mass_coefficient=1, coefficient_source="  "),
            "coefficient_source",
        ),
    ],
)
def test_invalid_environment(change, key):
    with pytest.raises(ValueError, match=key):
        HeaveInput(**dict(dict(members=(COLUMN, BASE), mass_t=1008, added_mass_t=0), **change))


def test_unknown_heave_input():
    with pytest.raises(ValueError, match="depth_m"):
        HeaveInput.from_dict(dict(members=[vars(COLUMN)], mass_t=1008, added_mass_t=0, depth_m=25))


def test_deep_column_has_no_force_cancellation():
    # In phase, a single wetted face has positive pressure at every finite frequency.
    deep = Member("long column", 0, 0, -1000, 2, length_m=5, width_m=5)
    r = heave_screen(HeaveInput((deep,), 25000, added_mass_t=0), [30])
    assert r.cancellation_period_s is None
