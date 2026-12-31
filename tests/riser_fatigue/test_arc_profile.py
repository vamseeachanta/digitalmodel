"""Damage along the arc length with the critical location (#810)."""

import datetime as dt
import math

import numpy as np
import pytest

from digitalmodel.riser_fatigue import RiserSection, TouchdownFatigueInput
from digitalmodel.riser_fatigue.arc_profile import (
    ArcStation,
    assess_arc_profile,
)

# F1 seawater_cp, WT = t_ref = 25 mm, SCF 1: N(S) = 10**11.299 * S**-3
# (DNV-RP-C203 October 2011, Table 2-2, N <= 1e6). Annual damage = n / N.


def _inp(stress, cycles=1.0e4, dff=10.0):
    return TouchdownFatigueInput(
        section=RiserSection(outer_diameter_mm=323.9, wall_thickness_mm=25.0),
        stress_ranges_mpa=[stress],
        cycles=[cycles],
        sn_class="F1",
        environment="seawater_cp",
        scf=1.0,
        scf_basis="Synthetic hot-spot stress includes concentration",
        sn_basis="Synthetic F1 detail with specified protection",
        histogram_basis={"period_years": 1.0, "evidence": "Synthetic annual counts"},
        design_life_years=25.0,
        dff=dff,
        histogram_period_years=1.0,
    )


def _slwr():
    # Supplied out of arc order on purpose.
    return [
        ArcStation("tdp", 2100.0, "touchdown_zone", _inp(60.0)),
        ArcStation("top", 0.0, "hang_off", _inp(40.0)),
        ArcStation("sag", 1300.0, "sag_bend", _inp(50.0)),
        ArcStation("hog", 1700.0, "hog_bend", _inp(45.0)),
        ArcStation("tdp2", 2200.0, "touchdown_zone", _inp(55.0)),
    ]


def _annual(stress, cycles=1.0e4):
    return cycles / (10**11.299 * stress**-3)


def test_profile_sorted_by_arc_with_hand_damage():
    prof = assess_arc_profile(_slwr())
    df = prof.profile_frame()
    assert list(df["arc_position_m"]) == [0.0, 1300.0, 1700.0, 2100.0, 2200.0]
    assert list(df["station_id"]) == ["top", "sag", "hog", "tdp", "tdp2"]
    # Hand: 1e4 * 60**3 / 10**11.299 = 1.08506e-2 per year; life 92.16 yr.
    tdp = df.set_index("station_id").loc["tdp"]
    assert tdp["annual_damage"] == pytest.approx(_annual(60.0), rel=1e-9)
    assert tdp["annual_damage"] == pytest.approx(1.08506e-2, rel=1e-5)
    assert tdp["fatigue_life_years"] == pytest.approx(92.16, rel=1e-3)
    assert set(df["standard"]) == {"DNV-RP-C203 (October 2011 tables) + DNV-OS-F201 (DFF)"}


def test_governing_per_location_and_critical():
    prof = assess_arc_profile(_slwr())
    assert {k: v.station_id for k, v in prof.governing.items()} == {
        "hang_off": "top", "sag_bend": "sag", "hog_bend": "hog",
        "touchdown_zone": "tdp",
    }
    assert prof.critical.station_id == "tdp"
    # 25 yr * 1.08506e-2 * DFF 10 = 2.713 > 1 -> fail
    assert prof.critical.result.usage_factor == pytest.approx(2.7127, rel=1e-4)
    assert prof.screening_status == "fail"
    summary = prof.summary_frame()
    assert list(summary["governs"])[-1] == "overall"
    assert summary.iloc[-1]["station_id"] == "tdp"


def test_critical_uses_usage_factor_not_damage():
    # B has more damage but DFF 1; A has less damage but DFF 10 and governs.
    a = ArcStation("a", 10.0, "touchdown_zone", _inp(50.0, dff=10.0))
    b = ArcStation("b", 20.0, "touchdown_zone", _inp(60.0, dff=1.0))
    prof = assess_arc_profile([b, a])
    assert prof.critical.station_id == "a"


def test_pass_when_every_station_passes_and_tie_takes_smaller_arc():
    st = [
        ArcStation("far", 900.0, "other", _inp(20.0, cycles=1.0e3)),
        ArcStation("near", 100.0, "other", _inp(20.0, cycles=1.0e3)),
    ]
    prof = assess_arc_profile(st)
    assert prof.screening_status == "pass"
    assert prof.critical.station_id == "near"


@pytest.mark.parametrize("arc", [np.int32(5), np.int64(5), np.float32(5.0), 5])
def test_numpy_and_int_arc_accepted(arc):
    prof = assess_arc_profile([ArcStation("s", arc, "other", _inp(30.0))])
    assert prof.stations[0].arc_position_m == 5.0
    assert type(prof.stations[0].arc_position_m) is float


@pytest.mark.parametrize(
    "arc",
    [True, np.bool_(True), math.nan, math.inf, -1.0, None, "5", 1 + 0j,
     dt.timedelta(1), dt.datetime(2026, 1, 1), np.ma.masked],
)
def test_bad_arc_refused(arc):
    with pytest.raises((TypeError, ValueError)):
        assess_arc_profile([ArcStation("s", arc, "other", _inp(30.0))])


@pytest.mark.parametrize(
    "kwargs",
    [
        {"station_id": ""},
        {"station_id": None},
        {"station_id": 3},
        {"location": "TDZ"},
        {"location": None},
        {"location": True},
        {"fatigue_input": None},
    ],
)
def test_bad_station_fields_refused(kwargs):
    base = {"station_id": "s", "arc_position_m": 1.0, "location": "other",
            "fatigue_input": _inp(30.0)}
    base.update(kwargs)
    with pytest.raises((TypeError, ValueError)):
        assess_arc_profile([ArcStation(**base)])


@pytest.mark.parametrize("stations", [[], None, "abc", [object()]])
def test_bad_station_list_refused(stations):
    with pytest.raises((TypeError, ValueError)):
        assess_arc_profile(stations)


def test_duplicate_id_refused():
    st = [ArcStation("s", 1.0, "other", _inp(30.0)),
          ArcStation("s", 2.0, "other", _inp(30.0))]
    with pytest.raises(ValueError, match="duplicate"):
        assess_arc_profile(st)


def test_station_fatigue_input_still_checked():
    with pytest.raises((TypeError, ValueError)):
        assess_arc_profile([ArcStation("s", 1.0, "other", _inp(math.nan))])
