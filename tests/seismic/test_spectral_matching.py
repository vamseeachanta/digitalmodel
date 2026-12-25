"""Time-domain spectral matching of a record to a target spectrum (#1184).

The matched record is checked against an independent spectrum from
elastic_response_spectrum, not against the matcher's own PSA.
"""

from __future__ import annotations

import datetime

import numpy as np
import pytest

from digitalmodel.seismic.matching import match_to_target_spectrum
from digitalmodel.seismic.spectrum import elastic_response_spectrum

TIME = np.arange(1000) * 0.01  # dt = 0.01 s, exactly T/10 for T = 0.1 s
RECORD = np.random.default_rng(1).normal(0.0, 1.0, TIME.size) * np.exp(
    -(((TIME - 3.0) / 2.0) ** 2)
)
PERIODS = np.array([0.1, 0.2, 0.4, 0.7, 1.0])


def test_flat_target_is_matched_at_every_period():
    target = np.full(PERIODS.size, 5.0)
    match = match_to_target_spectrum(TIME, RECORD, PERIODS, target)
    assert match.converged and match.iterations >= 1
    check = elastic_response_spectrum(TIME, match.acceleration_m_s2, PERIODS)
    # First and last periods included; tolerance 0.05 in ln, so within 5.2%.
    np.testing.assert_allclose(check.psa_m_s2, target, rtol=0.052)
    np.testing.assert_allclose(match.psa_m_s2, check.psa_m_s2, rtol=1e-12)


def test_record_already_on_target_is_returned_unchanged():
    target = elastic_response_spectrum(TIME, RECORD, PERIODS).psa_m_s2
    match = match_to_target_spectrum(TIME, RECORD, PERIODS, target)
    assert match.iterations == 0 and match.converged
    np.testing.assert_array_equal(match.acceleration_m_s2, RECORD)


def test_misfit_exactly_on_tolerance_counts_as_matched():
    psa = elastic_response_spectrum(TIME, RECORD, PERIODS).psa_m_s2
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


GOOD = dict(time_s=TIME, ground_acceleration_m_s2=RECORD,
            periods_s=PERIODS, target_psa_m_s2=np.full(PERIODS.size, 5.0))


@pytest.mark.parametrize("bad", [
    True, np.bool_(True), None, "1.0", float("nan"), 1 + 0j,
    datetime.timedelta(seconds=1), np.datetime64("2026-01-01"),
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
    {"max_iterations": 1.5}, {"tolerance_ln": 0.0},
    {"periods_s": [0.2, 0.2], "target_psa_m_s2": [1.0, 1.0]},
    {"periods_s": [0.05], "target_psa_m_s2": [1.0]},  # dt 0.01 > T/10
    {"target_psa_m_s2": [5.0] * 4},  # one target ordinate missing
    {"target_psa_m_s2": [5.0, 5.0, 0.0, 5.0, 5.0]},
    {"ground_acceleration_m_s2": np.zeros(TIME.size)},
])
def test_out_of_domain_inputs_are_refused(change):
    with pytest.raises(ValueError):
        match_to_target_spectrum(**{**GOOD, **change})
