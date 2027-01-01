"""Non-finite and impossible inputs refused by foam_system.sizing (#7993 F1 to F3)."""

import math

import pytest

from digitalmodel.foam_system.sizing import (
    Citation, FoamCriterion, HoseStream, PipeRun, ProtectedArea, Pump, Terminal,
    concentrate_quantity, foam_demand, hazen_williams_headloss_m,
)

NAN, INF = math.nan, math.inf
CITE = Citation(standard="SYNTHETIC", edition="2026", clause="1.1")


def criterion(rate=6.5, time=10.0):
    return FoamCriterion(key="k", application_rate_lpm_per_m2=rate,
                         discharge_time_min=time, citation=CITE)


@pytest.mark.parametrize("rate,time", [(NAN, 10.0), (INF, 10.0), (6.5, NAN), (6.5, INF)])
def test_criterion_refuses_non_finite(rate, time):
    # F1: NaN <= 0 is False, so NaN and inf rates and times were accepted.
    with pytest.raises(ValueError, match="finite"):
        criterion(rate, time)


@pytest.mark.parametrize("area", [NAN, INF])
def test_protected_area_refuses_non_finite(area):
    with pytest.raises(ValueError, match="finite"):
        ProtectedArea("deck", area, criterion())


@pytest.mark.parametrize("kwargs", [
    {"flow_lpm": NAN}, {"flow_lpm": INF}, {"flow_lpm": 400.0, "duration_min": -20.0},
    {"flow_lpm": 400.0, "duration_min": NAN}, {"flow_lpm": 400.0, "count": True},
    {"flow_lpm": 400.0, "count": 1.5},
])
def test_hose_stream_refuses_impossible_inputs(kwargs):
    # F1: a negative duration gave a negative hose concentrate; a bool or
    # fractional count passed the count >= 1 check.
    with pytest.raises(ValueError):
        HoseStream("hose", **kwargs)


@pytest.mark.parametrize("reserve", [NAN, INF])
def test_concentrate_refuses_non_finite_reserve(reserve):
    # F2: NaN < 0 is False, so a NaN reserve gave a NaN total concentrate.
    demand = foam_demand([ProtectedArea("deck", 300.0, criterion())])
    with pytest.raises(ValueError, match="reserve_percent"):
        concentrate_quantity(demand, 3.0, reserve)


@pytest.mark.parametrize("args", [
    (NAN, 100.0, 200.0), (3400.0, NAN, 200.0), (3400.0, 100.0, NAN),
    (3400.0, 100.0, 200.0, NAN), (INF, 100.0, 200.0), (3400.0, 100.0, INF),
])
def test_hazen_williams_refuses_non_finite(args):
    # F3: NaN passed every sign check and returned NaN head loss.
    with pytest.raises(ValueError, match="finite"):
        hazen_williams_headloss_m(*args)


@pytest.mark.parametrize("make", [
    lambda: PipeRun("P", "J1", NAN, 200.0),
    lambda: PipeRun("P", "J1", 100.0, NAN),
    lambda: PipeRun("P", "J1", 100.0, 200.0, NAN),
    lambda: Terminal("T", NAN, 7.0),
    lambda: Terminal("T", 1950.0, NAN),
    lambda: Terminal("T", 1950.0, 7.0, NAN),
    lambda: Pump("P", NAN, 120.0),
    lambda: Pump("P", 3600.0, INF),
    lambda: Pump("P", 3600.0, 120.0, NAN),
])
def test_network_items_refuse_non_finite(make):
    with pytest.raises(ValueError, match="finite"):
        make()


def test_finite_inputs_still_accepted():
    hose = HoseStream("hose", 400.0, count=2, duration_min=20.0)
    assert hose.total_flow_lpm == 800.0
    with pytest.raises(ValueError, match="duration"):
        HoseStream("hose", 400.0)
    area = ProtectedArea("deck", 100, criterion(10, 20))
    demand = foam_demand([area], [HoseStream("H", 500, duration_min=20)])
    assert concentrate_quantity(demand, 3).total_concentrate_l == 900
    assert hazen_williams_headloss_m(0.0, 100.0, 200.0) == 0.0
