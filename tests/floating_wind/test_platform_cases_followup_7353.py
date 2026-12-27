"""After-merge read of #7353: sea-state checks and unique case IDs.

1. ``expand_cases`` and ``to_modular_spec`` refuse a sea state outside its
   domain (gamma reached OrcaFlex unchecked; a rotor state other than
   "operating" or "parked" got a thrust label with no thrust in the model).
2. Two cases never share a ``case_id`` (also the modular ``metadata.name``).
"""

import copy
import datetime
from decimal import Decimal
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.floating_wind.platform_cases import (
    DEFAULT_SEA_STATES,
    expand_cases,
    load_platforms,
    to_modular_spec,
)
from digitalmodel.solvers.orcaflex.modular_generator.schema import ProjectInputSpec

ROOT = Path(__file__).resolve().parents[2]
CATALOGUE = ROOT / "data" / "floating_wind_platforms"
REFUSED = (TypeError, ValueError)

# Values no numeric field accepts: booleans, NumPy booleans, masked, NaN,
# infinity, None, time values, complex and text.
NOT_A_NUMBER = [True, np.bool_(False), np.ma.masked, float("nan"), float("inf"), None,
                np.timedelta64(3, "s"), np.datetime64("2020-07-01"),
                datetime.timedelta(seconds=3), datetime.datetime(2020, 7, 1),
                complex(2.0, 0.0), "2.75", ""]


@pytest.fixture(scope="module")
def volturnus():
    return next(row for row in load_platforms(CATALOGUE) if row["id"] == "iea15-volturnus-s")


def _state(index=0, **changes):
    return {**DEFAULT_SEA_STATES[index], **changes}


@pytest.mark.parametrize("index", [0, 1])
@pytest.mark.parametrize("key", ["hs_m", "tp_s", "gamma", "wind_speed_m_s"])
@pytest.mark.parametrize("value", NOT_A_NUMBER, ids=repr)
def test_expand_refuses_a_non_number(volturnus, index, key, value):
    with pytest.raises(REFUSED):
        expand_cases([volturnus], sea_states=[_state(index, **{key: value})],
                     headings_deg=[0.0])


@pytest.mark.parametrize("index", [0, 1])
@pytest.mark.parametrize("key,value", [
    ("hs_m", 0.0), ("hs_m", -1.84), ("tp_s", 0.0), ("tp_s", -7.44),
    ("wind_speed_m_s", 0.0), ("wind_speed_m_s", -12.0),
    ("gamma", -1.0), ("gamma", 0.0), ("gamma", 0.5), ("gamma", 0.9999999),
])
def test_expand_refuses_a_value_out_of_range(volturnus, index, key, value):
    with pytest.raises(ValueError):
        expand_cases([volturnus], sea_states=[_state(index, **{key: value})],
                     headings_deg=[0.0])


@pytest.mark.parametrize("rotor", ["idling", "Parked", "parked ", "OPERATING", "", None, 1,
                                   ["parked"]])
def test_expand_refuses_an_unknown_rotor_state(volturnus, rotor):
    # "idling" (an IEC DLC 6.x state) used to get the operating thrust label.
    with pytest.raises(ValueError):
        expand_cases([volturnus], sea_states=[_state(1, rotor=rotor)], headings_deg=[0.0])


@pytest.mark.parametrize("key", ["name", "source"])
@pytest.mark.parametrize("value", ["", "   ", None, 1.0, b"dlc"])
def test_expand_refuses_empty_or_non_text_labels(volturnus, key, value):
    with pytest.raises(ValueError):
        expand_cases([volturnus], sea_states=[_state(0, **{key: value})], headings_deg=[0.0])


@pytest.mark.parametrize("key", ["name", "hs_m", "tp_s", "gamma", "wind_speed_m_s",
                                 "rotor", "source"])
def test_expand_refuses_a_missing_key(volturnus, key):
    state = _state(0)
    del state[key]
    with pytest.raises(ValueError):
        expand_cases([volturnus], sea_states=[state], headings_deg=[0.0])


def test_expand_refuses_a_state_that_is_not_a_mapping(volturnus):
    with pytest.raises(TypeError):
        expand_cases([volturnus], sea_states=[[1.84, 7.44]], headings_deg=[0.0])


def test_gamma_threshold_and_numpy_types_are_accepted(volturnus):
    # Gamma 1 (the threshold, Pierson-Moskowitz) is Table 12 DLC 1.1 itself.
    states = [_state(0, hs_m=np.float32(1.84), tp_s=np.int64(7), gamma=np.int64(1),
                     wind_speed_m_s=Decimal("12")),
              _state(1, gamma=np.float64(2.75))]
    cases = expand_cases([volturnus], sea_states=states, headings_deg=np.arange(0, 60, 30))
    waves = cases[0]["environment"]["waves"]
    assert type(waves["gamma"]) is float and waves["gamma"] == 1.0
    assert type(waves["tp_s"]) is float and waves["tp_s"] == 7.0
    assert type(waves["heading_deg"]) is float
    assert cases[0]["environment"]["wind"]["speed_m_s"] == 12.0
    assert [case["case_id"].rsplit("_", 1)[1] for case in cases] == ["h0", "h30", "h0", "h30"]
    for case in cases:
        ProjectInputSpec(**copy.deepcopy(to_modular_spec(case)))


@pytest.mark.parametrize("value", [None, float("nan"), float("inf"), -1.0, 0.5, "2.75",
                                   True, np.timedelta64(3, "s")], ids=repr)
@pytest.mark.parametrize("index", [0, 1])
def test_modular_spec_refuses_a_hand_edited_gamma(volturnus, index, value):
    # Gamma goes to raw_properties.WaveTrains[0].WaveGamma, which the schema does not check.
    case, = expand_cases([volturnus], sea_states=[_state(index)], headings_deg=[0.0])
    case["environment"]["waves"]["gamma"] = value
    with pytest.raises(REFUSED):
        to_modular_spec(case)


@pytest.mark.parametrize("rotor", ["idling", "Parked", "OPERATING"])
def test_modular_spec_refuses_a_hand_edited_rotor_state(volturnus, rotor):
    case, = expand_cases([volturnus], sea_states=[_state(0)], headings_deg=[0.0])
    case["load_case"]["type"] = rotor
    with pytest.raises(ValueError):
        to_modular_spec(case)


@pytest.mark.parametrize("heading", [360.0, -1.0, float("nan"), None, True])
def test_modular_spec_refuses_a_hand_edited_heading(volturnus, heading):
    case, = expand_cases([volturnus], sea_states=[_state(0)], headings_deg=[0.0])
    case["environment"]["waves"]["heading_deg"] = heading
    case["environment"]["wind"]["heading_deg"] = heading
    with pytest.raises(REFUSED):
        to_modular_spec(case)


def test_modular_spec_refuses_wind_not_collinear_with_waves(volturnus):
    case, = expand_cases([volturnus], sea_states=[_state(0)], headings_deg=[0.0])
    case["environment"]["wind"]["heading_deg"] = 30.0
    with pytest.raises(ValueError):
        to_modular_spec(case)


@pytest.mark.parametrize("headings,tags", [
    ([10.0, 10.0000001], ["h10", "h10p0000001"]),
    ([123.4567, 123.4568], ["h123p4567", "h123p4568"]),
    ([359.9999999], ["h359p9999999"]),
    ([-0.0], ["h0"]),
    ([0.0, 359.5], ["h0", "h359p5"]),
    ([1e-7], ["h1e-07"]),
])
def test_heading_tags_keep_every_digit(volturnus, headings, tags):
    cases = expand_cases([volturnus], sea_states=[_state(0)], headings_deg=headings)
    assert [case["case_id"].rsplit("_", 1)[1] for case in cases] == tags
    assert cases[0]["environment"]["waves"]["heading_deg"] == headings[0]


def test_negative_zero_heading_is_stored_as_zero(volturnus):
    case, = expand_cases([volturnus], sea_states=[_state(0)], headings_deg=[-0.0])
    assert str(case["environment"]["waves"]["heading_deg"]) == "0.0"


@pytest.mark.parametrize("headings", [[0.0, -0.0], [30, 30.0], [np.int64(30), 30.0]])
def test_equal_headings_are_duplicates(volturnus, headings):
    with pytest.raises(ValueError):
        expand_cases([volturnus], sea_states=[_state(0)], headings_deg=headings)


@pytest.mark.parametrize("headings", [
    [True], [np.bool_(True)], [None], ["30"], [np.timedelta64(30, "s")], [complex(30, 0)],
    np.ma.array([0.0, 30.0], mask=[False, True]), [[0.0, 30.0]], [float("inf")],
], ids=repr)
def test_expand_refuses_bad_heading_types(volturnus, headings):
    with pytest.raises(ValueError):
        expand_cases([volturnus], sea_states=[_state(0)], headings_deg=headings)


def test_two_states_with_one_name_are_refused(volturnus):
    # Two DLC 1.1 rows of Table 12 (10 and 12 m/s), both named dlc1p1_operating,
    # used to give the same ID iea15-volturnus-s_dlc1p1_operating_h0.
    states = [_state(0, wind_speed_m_s=10.0), _state(0)]
    with pytest.raises(ValueError, match="unique"):
        expand_cases([volturnus], sea_states=states, headings_deg=[0.0])


def test_the_same_state_twice_is_refused(volturnus):
    with pytest.raises(ValueError, match="unique"):
        expand_cases([volturnus], sea_states=[DEFAULT_SEA_STATES[0]] * 2, headings_deg=[0.0])


def test_the_same_row_twice_is_refused(volturnus):
    with pytest.raises(ValueError, match="share the ID"):
        expand_cases([volturnus, volturnus], sea_states=DEFAULT_SEA_STATES, headings_deg=[0.0])
