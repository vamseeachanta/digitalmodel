"""F15 of the production_engineering module report (#7109): triage refuses invalid test records.

A NaN choke compared as equal (``abs(nan - x) > tol`` is False), so the
triage went on to diagnose skin damage from an unrecorded choke. At 800 STB/d after
1000 STB/d, a water cut of 1.5 or a GOR of -100 scf/STB was accepted
and triggered mobility_change at step 3. Each now raises ValueError before any diagnosis.
"""

import math

import pytest

from digitalmodel.production_engineering.pi_diagnostics import (
    ReservoirRockFluid,
    TriageCause,
    TriageThresholds,
    WellTestPoint,
    pre_stimulation_triage,
)

# Synthetic inputs, not a field case: J falls from 1.0 to 0.8 STB/d/psi at Pr 3000 psi.
THRESHOLDS = TriageThresholds(0.05, 0.05, 0.05, 0.10, 2.0, 50.0, 50.0)
ROCK = ReservoirRockFluid(100.0, 50.0, 1.0, 1.2, 1000.0, 0.25)


def point(q, **changes):
    values = dict(q_oil_stb_d=q, pr_psi=3000.0, pwf_psi=2000.0, pwf_source="measured",
                  pwf_error_psi=None, water_cut_fraction=0.1, gor_scf_stb=500.0,
                  stabilised=True, flow_regime="radial", choke_64ths=32.0, lift_setting="none")
    values.update(changes)
    return WellTestPoint(**values)


@pytest.mark.parametrize("rate_tolerance", [0.05, 0.10])
def test_inclusive_pi_tolerance(rate_tolerance):
    thresholds = TriageThresholds(0.05, rate_tolerance, 0.05, 0.10, 2.0, 50.0, 50.0)
    result = pre_stimulation_triage(point(950), point(1000), ROCK, thresholds)
    assert result.cause is TriageCause.NO_DECLINE


def test_valid_records_still_reach_the_skin_step():
    result = pre_stimulation_triage(point(800.0), point(1000.0), ROCK, THRESHOLDS)
    assert result.cause is TriageCause.SKIN_DAMAGE and result.step == 5


@pytest.mark.parametrize("changes,match", [
    ({"stabilised": "false"}, "stabilised"),
    ({"stabilised": math.nan}, "stabilised"),
    ({"choke_64ths": math.nan}, "choke_64ths"),
    ({"choke_64ths": math.inf}, "choke_64ths"),
    ({"choke_64ths": -5.0}, "choke_64ths"),
    ({"water_cut_fraction": 1.5}, "water_cut_fraction"),
    ({"water_cut_fraction": -0.1}, "water_cut_fraction"),
    ({"gor_scf_stb": -100.0}, "gor_scf_stb"),
])
@pytest.mark.parametrize("which", ["current", "previous"])
def test_invalid_record_is_refused_before_diagnosis(changes, match, which):
    current, previous = point(800.0), point(1000.0)
    if which == "current":
        current = point(800.0, **changes)
    else:
        previous = point(1000.0, **changes)
    with pytest.raises(ValueError, match=match):
        pre_stimulation_triage(current, previous, ROCK, THRESHOLDS)


def test_choke_unrecorded_on_both_tests_is_still_accepted():
    # None means "not recorded" and stays a valid record; only NaN, inf and negatives are refused.
    result = pre_stimulation_triage(point(800.0, choke_64ths=None), point(1000.0, choke_64ths=None),
                                    ROCK, THRESHOLDS)
    assert result.cause is TriageCause.SKIN_DAMAGE and result.step == 5
