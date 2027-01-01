"""Tests for the API RP 1102 girth- and longitudinal-weld fatigue checks (#4670, part).

Independent cross-check (hand calc, recorded here): with design factor
F = 0.72, girth-weld endurance limit S_FG = 12,000 psi and longitudinal-weld
endurance limit S_FL = 21,000 psi, the allowables are 0.72 * 12,000 = 8,640 psi
and 0.72 * 21,000 = 15,120 psi. dS_L = 4,320 psi gives 4,320 / 8,640 = 0.5 and
dS_H = 7,560 psi gives 7,560 / 15,120 = 0.5. The same products are formed in
the published API-1102-Loading calc (app/calculations/shared.py, revision
433a3db, lines 118 and 119).
"""

import datetime
import math
from dataclasses import replace
from decimal import Decimal

import numpy as np
import pytest

from digitalmodel.pipelines.api_rp_1102 import weld_fatigue_check

BASE = dict(
    cyclic_hoop_stress=7560.0, cyclic_longitudinal_stress=4320.0,
    girth_weld_endurance_limit=12000.0, longitudinal_weld_endurance_limit=21000.0,
    design_factor=0.72,
)


def test_hand_calc():
    r = weld_fatigue_check(**BASE)
    assert r.girth_weld_allowable_stress == pytest.approx(8640.0)
    assert r.longitudinal_weld_allowable_stress == pytest.approx(15120.0)
    assert r.girth_weld_utilisation == pytest.approx(0.5)
    assert r.longitudinal_weld_utilisation == pytest.approx(0.5)
    assert r.fatigue_checks_pass


def test_girth_weld_over_its_limit_fails_alone():
    r = weld_fatigue_check(**{**BASE, "cyclic_longitudinal_stress": 8640.1})
    assert r.longitudinal_weld_utilisation < 1 < r.girth_weld_utilisation
    assert not r.fatigue_checks_pass


def test_longitudinal_weld_over_its_limit_fails_alone():
    r = weld_fatigue_check(**{**BASE, "cyclic_hoop_stress": 15120.1})
    assert r.girth_weld_utilisation < 1 < r.longitudinal_weld_utilisation
    assert not r.fatigue_checks_pass


def test_limits_are_not_swapped():
    # dS_H = 10,000 is under 0.72 * 21,000 but over 0.72 * 12,000.
    r = weld_fatigue_check(**{**BASE, "cyclic_hoop_stress": 10000.0})
    assert r.fatigue_checks_pass
    r = weld_fatigue_check(**{**BASE, "cyclic_longitudinal_stress": 10000.0})
    assert not r.fatigue_checks_pass


@pytest.mark.parametrize("f", [0.5, 0.6, 0.72, 0.8])
def test_stress_exactly_on_each_limit_passes(f):
    # Stresses built the way a caller builds them: F * S_F from decimal inputs.
    r = weld_fatigue_check(**{**BASE, "design_factor": f,
                              "cyclic_longitudinal_stress": f * 12000.0,
                              "cyclic_hoop_stress": f * 21000.0})
    assert r.fatigue_checks_pass
    nudged = weld_fatigue_check(**{**BASE, "design_factor": f,
                                   "cyclic_longitudinal_stress": f * 12000.0 * (1 + 1e-6)})
    assert not nudged.fatigue_checks_pass


def test_design_factor_one_and_zero_stress():
    r = weld_fatigue_check(**{**BASE, "design_factor": 1, "cyclic_hoop_stress": 0,
                              "cyclic_longitudinal_stress": 12000})
    assert (r.girth_weld_utilisation, r.longitudinal_weld_utilisation) == (1.0, 0.0)
    assert r.fatigue_checks_pass


def test_numpy_types_match_floats():
    r = weld_fatigue_check(cyclic_hoop_stress=np.int32(7560),
                           cyclic_longitudinal_stress=np.int64(4320),
                           girth_weld_endurance_limit=np.float32(12000),
                           longitudinal_weld_endurance_limit=np.array(21000),
                           design_factor=np.float64(0.72))
    assert r == weld_fatigue_check(**BASE)


@pytest.mark.parametrize("field", sorted(BASE))
@pytest.mark.parametrize(
    "bad",
    [float("nan"), float("inf"), None, True, np.bool_(True), 1 + 0j, "1000",
     np.ma.masked, datetime.timedelta(1), datetime.datetime(2026, 1, 1),
     np.array([1.0])],
    ids=repr,
)
def test_refuses_non_real_inputs(field, bad):
    with pytest.raises((TypeError, ValueError)):
        weld_fatigue_check(**{**BASE, field: bad})


@pytest.mark.parametrize("field,bad", [
    ("cyclic_hoop_stress", -1.0), ("cyclic_longitudinal_stress", -1.0),
    ("girth_weld_endurance_limit", 0.0), ("longitudinal_weld_endurance_limit", -1.0),
    ("design_factor", 0.0), ("design_factor", 1.1),
    ("design_factor", Decimal("1.00000000000000001")),
    ("cyclic_hoop_stress", Decimal("1e-500")),
])
def test_refuses_out_of_domain_inputs(field, bad):
    with pytest.raises(ValueError, match=field):
        weld_fatigue_check(**{**BASE, field: bad})


def test_subnormal_limit_does_not_hide_an_overload():
    tiny = math.ulp(0.0)
    r = weld_fatigue_check(**{**BASE, "girth_weld_endurance_limit": tiny,
                              "design_factor": 0.6, "cyclic_longitudinal_stress": tiny})
    assert r.girth_weld_utilisation == pytest.approx(1 / 0.6)
    assert not r.fatigue_checks_pass


def test_refuses_infinite_utilisation():
    with pytest.raises(ValueError, match="girth_weld_utilisation"):
        weld_fatigue_check(**{**BASE, "girth_weld_endurance_limit": 1e-310,
                              "cyclic_longitudinal_stress": 1e300})


@pytest.mark.parametrize("field,bad", [
    ("girth_weld_utilisation", -1.0), ("girth_weld_allowable_stress", 0.0),
    ("longitudinal_weld_utilisation", math.nan), ("longitudinal_weld_allowable_stress", True),
])
def test_invalid_result_cannot_report_a_pass(field, bad):
    with pytest.raises((TypeError, ValueError), match=field):
        replace(weld_fatigue_check(**BASE), **{field: bad})


def test_stress_summed_from_decimal_steps_on_the_limit_passes():
    # 0.1 + 0.2 is 0.30000000000000004 as a float, one rounding step over 0.3.
    r = weld_fatigue_check(cyclic_hoop_stress=0.1 + 0.2, cyclic_longitudinal_stress=0.1 + 0.2,
                           girth_weld_endurance_limit=0.3,
                           longitudinal_weld_endurance_limit=0.3, design_factor=1.0)
    assert r.girth_weld_utilisation > 1.0
    assert r.fatigue_checks_pass
