"""Follow-up to #8269 (#7993 F5): area names must identify one fire scenario.

The second reader's repro: under ``max`` two areas named ``deck`` differ in
scenario. Synthetic criteria, 1 L/min/m2 each:

    deck (first):  1000 m2 x 1 = 1000 L/min for 10 min = 10 000 L  (governs flow)
    deck (second):  500 m2 x 1 =  500 L/min for 30 min = 15 000 L  (governs volume)
    concentrate at 3 %, no reserve: 15 000 x 0.03 = 450 L

On main the result named ``deck`` for both and gave no warning, because the
scenario check compared names. Names that coincide are now refused, and the
check compares the governing records themselves.
"""
import datetime
import math

import numpy as np
import pytest

from digitalmodel.foam_system.sizing import (
    Citation, FoamCriterion, FoamDemandResult, ProtectedArea, concentrate_quantity,
    foam_demand,
)
from digitalmodel.foam_system.workflow import router

CITE = Citation(standard="SYNTHETIC", edition="test", clause="none")
TEN = FoamCriterion("ten", 1.0, 10.0, CITE)
THIRTY = FoamCriterion("thirty", 1.0, 30.0, CITE)


def _crit(time):
    return {"application_rate_lpm_per_m2": 1.0, "discharge_time_min": time,
            "citation": {"standard": "SYNTHETIC", "edition": "test", "clause": "none"}}


def _cfg(tmp_path, areas):
    return {
        "basename": "foam_system_sizing",
        "_config_dir_path": str(tmp_path),
        "foam_system_sizing": {
            "criteria": {"ten": _crit(10.0), "thirty": _crit(30.0)},
            "protected_areas": areas,
            "demand_policy": "max",
            "concentrate": {"concentration_percent": 3.0, "reserve_percent": 0.0},
            "output_dir": "results",
        },
    }


@pytest.mark.parametrize("second", ["deck", " deck ", "DECK"])
def test_direct_duplicate_area_names_are_refused(second):
    a = ProtectedArea("deck", 1000.0, TEN)
    b = ProtectedArea(second, 500.0, THIRTY)
    with pytest.raises(ValueError, match="name"):
        foam_demand([a, b], None, "max")


@pytest.mark.parametrize("name", ["", "   ", None, 7, True, np.str_("")])
def test_blank_or_non_text_area_names_are_refused(name):
    with pytest.raises((TypeError, ValueError), match="name"):
        ProtectedArea(name, 1000.0, TEN)


def test_routed_duplicate_area_names_are_refused(tmp_path):
    areas = [{"name": "deck", "area_m2": 1000.0, "criterion": "ten"},
             {"name": "deck", "area_m2": 500.0, "criterion": "thirty"}]
    with pytest.raises(ValueError, match="deck"):
        router(_cfg(tmp_path, areas))


def test_routed_generated_name_colliding_with_a_supplied_name_is_refused(tmp_path):
    # The second area has no name; its generated name area_2 equals the first.
    areas = [{"name": "area_2", "area_m2": 1000.0, "criterion": "ten"},
             {"area_m2": 500.0, "criterion": "thirty"}]
    with pytest.raises(ValueError, match="area_2"):
        router(_cfg(tmp_path, areas))


@pytest.mark.parametrize("name", [None, "", "  ", 12])
def test_routed_null_blank_or_numeric_names_are_refused(tmp_path, name):
    areas = [{"name": name, "area_m2": 1000.0, "criterion": "ten"},
             {"name": "B", "area_m2": 500.0, "criterion": "thirty"}]
    with pytest.raises((TypeError, ValueError), match="name"):
        router(_cfg(tmp_path, areas))


def test_routed_distinct_names_still_warn_with_450_l(tmp_path):
    areas = [{"name": "deck", "area_m2": 1000.0, "criterion": "ten"},
             {"name": "deck aft", "area_m2": 500.0, "criterion": "thirty"}]
    out = router(_cfg(tmp_path, areas))["foam_system_sizing"]
    assert out["demand"]["governing_area"] == "deck"
    conc = out["concentrate_result"]
    assert conc["concentrate_area"] == "deck aft"
    assert conc["area_concentrate_l"] == pytest.approx(450.0, rel=1e-12)
    assert len(conc["warnings"]) == 1


def test_routed_omitted_names_get_unique_generated_names(tmp_path):
    areas = [{"area_m2": 1000.0, "criterion": "ten"},
             {"area_m2": 500.0, "criterion": "thirty"}]
    out = router(_cfg(tmp_path, areas))["foam_system_sizing"]
    assert out["demand"]["governing_area"] == "area_1"
    assert out["concentrate_result"]["concentrate_area"] == "area_2"
    assert len(out["concentrate_result"]["warnings"]) == 1


def test_hand_built_demand_with_coinciding_names_is_refused():
    # A record built by hand bypasses foam_demand; concentrate_quantity must
    # not compare the names of two different scenarios.
    a = ProtectedArea("deck", 1000.0, TEN)
    b = ProtectedArea("deck", 500.0, THIRTY)
    demand = FoamDemandResult(
        per_area=(a, b), demand_policy="max", governing_area="deck",
        governing_area_flow_lpm=1000.0, hose_flow_lpm=0.0, design_solution_flow_lpm=1000.0,
    )
    with pytest.raises(ValueError, match="deck"):
        concentrate_quantity(demand, 3.0, 0.0)


def test_hand_built_demand_naming_no_listed_area_is_refused():
    a = ProtectedArea("deck", 1000.0, TEN)
    demand = FoamDemandResult(
        per_area=(a,), demand_policy="max", governing_area="hangar",
        governing_area_flow_lpm=1000.0, hose_flow_lpm=0.0, design_solution_flow_lpm=1000.0,
    )
    with pytest.raises(ValueError, match="hangar"):
        concentrate_quantity(demand, 3.0, 0.0)


# -- accepted input domains ---------------------------------------------------

BAD_SCALARS = [
    math.nan, math.inf, None, True, np.bool_(True), np.ma.masked, np.timedelta64(5, "D"),
    np.datetime64("2026-01-01"), datetime.timedelta(minutes=5), datetime.date(2026, 1, 1),
    complex(3.0, 0.0), np.complex128(3.0), "3.0", "three",
]


@pytest.mark.parametrize("value", BAD_SCALARS + [0.0, -1.0])
def test_area_m2_domain_is_a_positive_finite_real(value):
    with pytest.raises((TypeError, ValueError)):
        ProtectedArea("deck", value, TEN)


@pytest.mark.parametrize("value", BAD_SCALARS + [0.0, 100.0, -1.0])
def test_concentration_percent_domain_is_open_0_to_100(value):
    demand = foam_demand([ProtectedArea("deck", 1000.0, TEN)])
    with pytest.raises((TypeError, ValueError)):
        concentrate_quantity(demand, value, 0.0)


@pytest.mark.parametrize("value", BAD_SCALARS + [-1.0])
def test_reserve_percent_domain_is_non_negative_finite(value):
    demand = foam_demand([ProtectedArea("deck", 1000.0, TEN)])
    with pytest.raises((TypeError, ValueError)):
        concentrate_quantity(demand, 3.0, value)


@pytest.mark.parametrize("value", BAD_SCALARS + [0.0, -1.0])
def test_routed_area_m2_domain(tmp_path, value):
    areas = [{"name": "deck", "area_m2": value, "criterion": "ten"}]
    with pytest.raises((TypeError, ValueError)):
        router(_cfg(tmp_path, areas))


def test_routed_missing_area_m2_is_refused(tmp_path):
    with pytest.raises(ValueError, match="area_m2"):
        router(_cfg(tmp_path, [{"name": "deck", "criterion": "ten"}]))


def test_numpy_integers_are_accepted():
    area = ProtectedArea("deck", np.int64(1000), TEN)
    assert type(area.area_m2) is float and area.area_m2 == 1000.0
    conc = concentrate_quantity(foam_demand([area]), np.int32(3), np.int16(0))
    # 1000 L/min x 10 min = 10 000 L; x 0.03 = 300 L.
    assert conc.total_concentrate_l == pytest.approx(300.0, rel=1e-12)
