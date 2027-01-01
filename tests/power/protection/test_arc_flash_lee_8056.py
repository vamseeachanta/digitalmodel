"""Ralph Lee arc-flash incident energy and boundary (part of #8056)."""

from __future__ import annotations

import datetime
import json
import math
from decimal import Decimal
from functools import partial

import numpy as np
import pytest

from digitalmodel.power.protection.arc_flash import (
    CAL_PER_CM2_IN_J,
    LEE_CONSTANT_J,
    arc_flash_incident_energy,
    arc_flash_incident_energy_lee,
    as_dict,
)

# Hand-worked case: 34.5 kV, 20 kA bolted, 0.1 s clearing, 914.4 mm (36 in).
# V Ibf t = 34.5 x 20 x 0.1 = 69; 2.142e6 x 69 = 147 798 000;
# 914.4^2 = 836 127.36; E = 147 798 000 / 836 127.36 = 176.765 J/cm2.
# Boundary at 1.2 cal/cm2 = 5.0208 J/cm2: sqrt(147 798 000 / 5.0208) = 5425.60 mm.
CASE = dict(
    system_voltage_kv=34.5,
    bolted_fault_current_ka=20.0,
    clearing_time_s=0.1,
    working_distance_mm=914.4,
)


def test_hand_worked_incident_energy_and_boundary():
    r = arc_flash_incident_energy_lee(**CASE)
    assert r.incident_energy_j_per_cm2 == pytest.approx(176.765, rel=1e-5)
    assert r.incident_energy_cal_per_cm2 == pytest.approx(176.765 / 4.184, rel=1e-5)
    assert r.arc_flash_boundary_mm == pytest.approx(5425.60, rel=1e-5)
    assert r.boundary_energy_j_per_cm2 == pytest.approx(5.0208, rel=1e-12)


def test_matches_published_cal_form_constant():
    # Inshaw and Wilson (2004), eqs (9) and (11): E = 5.12e5 V Ibf t / D^2 [cal/cm2].
    r = arc_flash_incident_energy_lee(**CASE)
    published = 5.12e5 * 34.5 * 20.0 * 0.1 / 914.4**2
    assert r.incident_energy_cal_per_cm2 == pytest.approx(published, rel=1e-3)
    assert r.arc_flash_boundary_mm == pytest.approx(
        math.sqrt(5.12e5 * 69.0 / 1.2), rel=1e-3
    )
    assert LEE_CONSTANT_J / CAL_PER_CM2_IN_J == pytest.approx(5.12e5, rel=1e-3)


def test_on_the_boundary_energy_equals_boundary_level():
    r = arc_flash_incident_energy_lee(**CASE)
    at = arc_flash_incident_energy_lee(
        **{**CASE, "working_distance_mm": r.arc_flash_boundary_mm}
    )
    assert math.isclose(at.incident_energy_cal_per_cm2, 1.2, rel_tol=1e-9)


def test_inside_ieee_1584_range_warns_lee_is_fallback():
    r = arc_flash_incident_energy_lee(**{**CASE, "system_voltage_kv": 15.0})
    assert r.within_ieee_1584_voltage_range is True
    assert any("IEEE 1584-2018" in w for w in r.warnings)
    above = arc_flash_incident_energy_lee(**{**CASE, "system_voltage_kv": 15.000001})
    assert above.within_ieee_1584_voltage_range is False
    # 15 kV built from a line-to-neutral value, as callers do, rounds to
    # 15.000000000000007 and still counts as on the edge.
    built = 8.66025403784439 * math.sqrt(3.0)
    assert built > 15.0
    edge = arc_flash_incident_energy_lee(**{**CASE, "system_voltage_kv": built})
    assert edge.within_ieee_1584_voltage_range is True


def test_numpy_and_decimal_inputs_match_float():
    r = arc_flash_incident_energy_lee(
        system_voltage_kv=np.float32(34.5),
        bolted_fault_current_ka=np.int32(20),
        clearing_time_s=Decimal("0.1"),
        working_distance_mm=np.array(914.4),
    )
    assert r.incident_energy_j_per_cm2 == pytest.approx(176.765, rel=1e-5)


@pytest.mark.parametrize("field", list(CASE) + ["boundary_energy_cal_per_cm2"])
@pytest.mark.parametrize(
    "bad",
    [
        0.0, -1.0, math.nan, math.inf, None, True, np.bool_(True), "34.5", 1 + 2j,
        datetime.timedelta(seconds=1), datetime.datetime(2026, 1, 1), np.ma.masked,
        np.timedelta64(1, "D"), np.datetime64("2026-01-01"), "not a number",
        np.array([1.0, 2.0]), np.full((3, 1), np.nan), np.ma.masked_all((3, 1)),
    ],
)
def test_refuses_bad_input_for_every_field(field, bad):
    kwargs = {**CASE, field: bad}
    with pytest.raises((TypeError, ValueError)):
        arc_flash_incident_energy_lee(**kwargs)


@pytest.mark.parametrize(
    "screen",
    [
        arc_flash_incident_energy_lee,
        partial(arc_flash_incident_energy, gap_mm=104, electrode_config="VOA"),
    ],
    ids=["standalone", "dispatcher"],
)
def test_refuses_overflow_and_underflow(screen):
    with pytest.raises(ValueError):
        screen(**{**CASE, "bolted_fault_current_ka": 1e308})
    with pytest.raises(ValueError):
        screen(**{**CASE, "working_distance_mm": 1e200})
    # The rounded energy is still 1e-323 J/cm², but dividing by 4.184 gives zero.
    with pytest.raises(ValueError, match="incident_energy_cal_per_cm2"):
        screen(**{**CASE, "working_distance_mm": 3.7e165})


def test_as_dict_is_json_serialisable_with_units_in_keys():
    d = as_dict(arc_flash_incident_energy_lee(**CASE))
    json.dumps(d)
    assert d["equation_set"].startswith("Ralph Lee")
    assert d["ppe_category"] is None
    assert d["review"] == {}


def test_below_ieee_1584_range_is_not_within_it():
    # IEEE 1584-2018 covers 0.208 kV to 15 kV; 0.12 kV lies below it.
    below = arc_flash_incident_energy_lee(**{**CASE, "system_voltage_kv": 0.12})
    assert below.within_ieee_1584_voltage_range is False
    assert not any("is within the IEEE 1584-2018" in w for w in below.warnings)
    assert any("below the IEEE 1584-2018" in w for w in below.warnings)
    low_edge = arc_flash_incident_energy_lee(**{**CASE, "system_voltage_kv": 0.208})
    assert low_edge.within_ieee_1584_voltage_range is True
    just_below = arc_flash_incident_energy_lee(
        **{**CASE, "system_voltage_kv": 0.207999}
    )
    assert just_below.within_ieee_1584_voltage_range is False


def test_lee_voltage_flag_does_not_establish_model_applicability():
    # 5 MVA, 480 V, 5% impedance on an infinite bus exceeds the 106 kA LV limit.
    current_ka = 5 / (math.sqrt(3) * 0.48 * 0.05)
    assert current_ka > 106
    r = arc_flash_incident_energy_lee(
        system_voltage_kv=0.48, bolted_fault_current_ka=current_ka,
        clearing_time_s=0.1, working_distance_mm=457.2,
    )
    assert r.incident_energy_j_per_cm2 == pytest.approx(59.1625, abs=0.0001)
    assert r.within_ieee_1584_voltage_range is True
    assert any("applicability is not established" in w for w in r.warnings)
    assert not any("governs" in w for w in r.warnings)
