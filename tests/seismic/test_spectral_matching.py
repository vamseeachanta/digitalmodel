"""Time-domain spectral matching of a record to a target spectrum (#1184).

The matched record is checked against an independent spectrum: Newmark
(integrate_sdof) on 20 sub-steps per sample of the linearly interpolated
record, read at the record's samples. At h = T/200 its period error is
about (w h)²/12 = 8e-5, so it does not share the matcher's integrator or
the 3 % period shift of Newmark at h = T/10 (#7446 read).
"""

from __future__ import annotations

import datetime
import math

import numpy as np
import pytest

from digitalmodel.seismic.matching import _displacement, match_to_target_spectrum
from digitalmodel.seismic.sdof import integrate_sdof

TIME = np.arange(1000) * 0.01  # dt = 0.01 s, exactly T/10 for T = 0.1 s
RECORD = np.random.default_rng(1).normal(0.0, 1.0, TIME.size) * np.exp(
    -(((TIME - 3.0) / 2.0) ** 2)
)
PERIODS = np.array([0.1, 0.2, 0.4, 0.7, 1.0])


def _substep_psa(time, acc, periods, zeta, n=20):
    fine = np.linspace(time[0], time[-1], (time.size - 1) * n + 1)
    ground = np.interp(fine, time, acc)
    return np.array([
        (2.0 * math.pi / p) ** 2 * np.max(np.abs(integrate_sdof(
            fine, ground, natural_period_s=float(p), damping_ratio=zeta,
        ).relative_displacement_m[::n]))
        for p in periods
    ])


def _own_psa(time, acc, periods, zeta=0.05):
    """The matcher's PSA of an unchanged record (any target, huge tolerance)."""
    return match_to_target_spectrum(time, acc, periods, np.ones(len(periods)),
                                    damping_ratio=zeta, tolerance_ln=1e300).psa_m_s2


def test_flat_target_is_matched_at_every_period():
    target = np.full(PERIODS.size, 5.0)
    match = match_to_target_spectrum(TIME, RECORD, PERIODS, target)
    assert match.converged and match.iterations >= 1
    check = _substep_psa(TIME, match.acceleration_m_s2, PERIODS, 0.05)
    # T = 0.1 s is 10 dt. Tolerance 0.05 in ln, plus 1e-3 for the check's
    # own error; main's Newmark-judged match was +0.064 at T = 0.1 s.
    assert np.max(np.abs(np.log(check / target))) <= 0.051
    np.testing.assert_allclose(match.psa_m_s2, check, rtol=2e-4)


@pytest.mark.parametrize("dt, zeta, seed", [
    (0.005, 0.02, 3), (0.005, 0.02, 18), (0.01, 0.02, 7), (0.005, 0.1, 5),
])
def test_match_at_ten_steps_per_period_holds_on_independent_spectrum(dt, zeta, seed):
    time = np.arange(1200) * dt
    record = np.random.default_rng(seed).normal(0.0, 1.0, time.size) * np.exp(
        -(((time - time[-1] / 3.0) / (time[-1] / 5.0)) ** 2)
    )
    periods = np.array([10, 15, 25, 50]) * dt  # shortest at T = 10 dt
    target = np.array([3.0, 4.0, 4.0, 3.5])
    match = match_to_target_spectrum(time, record, periods, target,
                                     damping_ratio=zeta)
    assert match.converged
    check = _substep_psa(time, match.acceleration_m_s2, periods, zeta)
    assert np.max(np.abs(np.log(check / target))) <= 0.051


def test_exact_response_to_constant_ground_motion():
    # Constant ag = a from rest: u = -(a/w²)[1 - e^(-z w t)(cos wd t
    # + z/sqrt(1-z²) sin wd t)], wd = w sqrt(1-z²). Any step size is exact.
    time = np.arange(400) * 0.01
    period, zeta, a = 0.5, 0.05, 2.0
    w = 2.0 * math.pi / period
    wd = w * math.sqrt(1.0 - zeta * zeta)
    exact = -(a / w**2) * (1.0 - np.exp(-zeta * w * time) * (
        np.cos(wd * time) + zeta / math.sqrt(1.0 - zeta * zeta) * np.sin(wd * time)))
    u = _displacement(time, np.full(time.size, a), period, zeta)
    np.testing.assert_allclose(u, exact, rtol=0.0, atol=1e-12 * a / w**2)


def test_record_already_on_target_is_returned_unchanged():
    target = _own_psa(TIME, RECORD, PERIODS)
    match = match_to_target_spectrum(TIME, RECORD, PERIODS, target)
    assert match.iterations == 0 and match.converged
    np.testing.assert_array_equal(match.acceleration_m_s2, RECORD)


def test_misfit_exactly_on_tolerance_counts_as_matched():
    psa = _own_psa(TIME, RECORD, PERIODS)
    target = psa * 1.1  # |ln(PSA/target)| = ln 1.1 at every period
    match = match_to_target_spectrum(TIME, RECORD, PERIODS, target,
                                     tolerance_ln=float(np.log(1.1)))
    assert match.iterations == 0 and match.converged


def test_iteration_budget_stops_and_reports_not_converged():
    target = np.full(PERIODS.size, 5.0)
    match = match_to_target_spectrum(TIME, RECORD, PERIODS, target,
                                     tolerance_ln=1e-30, max_iterations=np.int32(1))
    assert match.iterations == 1 and not match.converged


def test_numpy_integer_inputs_are_accepted():
    match = match_to_target_spectrum(
        TIME, (RECORD * 100).astype(np.int32), np.array([1, 2], dtype=np.int32),
        np.array([300, 300], dtype=np.int32),
    )
    assert match.converged


@pytest.mark.parametrize("limit", [np.uint8(3), np.int64(3), np.uint64(2**64 - 1)])
def test_numpy_integer_iteration_limits_are_accepted(limit):
    match = match_to_target_spectrum(TIME, RECORD, PERIODS, np.full(PERIODS.size, 5.0),
                                     max_iterations=limit)
    assert match.converged


GOOD = dict(time_s=TIME, ground_acceleration_m_s2=RECORD,
            periods_s=PERIODS, target_psa_m_s2=np.full(PERIODS.size, 5.0))


@pytest.mark.parametrize("bad", [
    True, np.bool_(True), None, "1.0", float("nan"), 1 + 0j,
    datetime.timedelta(seconds=1), np.datetime64("2026-01-01"),
    np.timedelta64(3), np.timedelta64(3, "s"), np.datetime64("NaT"),
    datetime.date(2026, 1, 1), datetime.time(1), np.array(True),
    np.complex128(1.0), "abc",
])
@pytest.mark.parametrize("name", [
    "damping_ratio", "tolerance_ln", "max_iterations",
])
def test_bad_scalars_are_refused(name, bad):
    with pytest.raises((TypeError, ValueError)):
        match_to_target_spectrum(**GOOD, **{name: bad})


@pytest.mark.parametrize("name", list(GOOD))
@pytest.mark.parametrize("bad", [
    lambda a: np.where(np.arange(a.size) == 0, np.nan, a),
    lambda a: np.where(np.arange(a.size) == a.size - 1, np.nan, a),
    lambda a: np.full(a.shape, np.nan),  # a fully missing column
    lambda a: [None] + list(a[1:]),
    lambda a: list(a[:-1]) + [np.timedelta64(1)],
    lambda a: a.astype("timedelta64[s]"),
    lambda a: [datetime.date(2026, 1, 1)] * a.size,
    lambda a: a.astype(complex),
    lambda a: np.ma.masked_array(a, mask=np.arange(a.size) == 0),
    lambda a: [True] + list(a[1:]),
    lambda a: a[:0],
    lambda a: ["x"] * a.size,
])
def test_bad_arrays_are_refused(name, bad):
    with pytest.raises((TypeError, ValueError)):
        match_to_target_spectrum(**{**GOOD, name: bad(np.asarray(GOOD[name]))})


@pytest.mark.parametrize("change", [
    {"damping_ratio": 0.0}, {"damping_ratio": 1.0}, {"max_iterations": 0},
    {"max_iterations": 1.5}, {"max_iterations": 2.0}, {"max_iterations": np.array(3)},
    {"tolerance_ln": 0.0},
    {"periods_s": [0.2, 0.2], "target_psa_m_s2": [1.0, 1.0]},
    {"periods_s": [0.05], "target_psa_m_s2": [1.0]},  # dt 0.01 > T/10
    {"target_psa_m_s2": [5.0] * 4},  # one target ordinate missing
    {"target_psa_m_s2": [5.0, 5.0, 0.0, 5.0, 5.0]},
    {"ground_acceleration_m_s2": np.zeros(TIME.size)},
])
def test_out_of_domain_inputs_are_refused(change):
    with pytest.raises(ValueError):
        match_to_target_spectrum(**{**GOOD, **change})
