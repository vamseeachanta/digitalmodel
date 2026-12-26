"""Environmental load cases into the solver-neutral case spec (#7288 slice 2).

The load-case matrix of #7288 is put into the #7287 case spec and then through
the OrcaFlex modular-generator bridge. Metocean magnitudes, offsets and the
riser base below are synthetic, chosen for hand checking only, with no site or
standards basis.
"""

import copy
import datetime

import numpy as np
import pytest

from digitalmodel.data_systems import environmental_load_cases as elc
from digitalmodel.parametrics.case_spec import (
    CaseSpecError,
    full_factorial,
    validate_case_spec,
)
from digitalmodel.parametrics.case_spec_orcaflex import to_modular_spec

EVENTS = {
    "wave": {"extreme": {"hs_m": 10.0, "tp_s": 14.0},
             "associated": {"hs_m": 8.0, "tp_s": 13.0}},
    "wind": {"extreme": {"speed_m_s": 40.0}, "associated": {"speed_m_s": 32.0}},
    "current": {"extreme": {"speed_m_s": 1.5}, "associated": {"speed_m_s": 1.0}},
}
ALIGNMENTS = {"collinear": {"wind_deg": 0.0, "current_deg": 0.0},
              "spread": {"wind_deg": 30.0, "current_deg": -45.0}}

BASE = {
    "case_id": "riser-elc",
    "basis": {"status": "synthetic", "statement": "generic riser, not a design"},
    "structure": {
        "type": "riser",
        "vessel": {"name": "FPSO", "type_name": "Vessel Type1", "length_m": 103,
                   "position_m": [-35, 0, 0], "orientation_deg": [0, 0, 0]},
        "lines": [{
            "name": "Riser", "configuration": "catenary",
            "end_a": {"type": "vessel", "name": "FPSO", "position_m": [37, 0, -7.5],
                      "declination_deg": 171.5, "azimuth_deg": 0},
            "end_b": {"type": "anchor", "position_m": [57, 0, 0.178],
                      "declination_deg": 90, "azimuth_deg": 0},
            "sections": [{"line_type": "lt", "length_m": 130, "segment_length_m": 3}],
        }],
    },
    "line_types": [{"name": "lt", "outer_diameter_m": 0.3556, "inner_diameter_m": 0.254,
                    "mass_per_length_te_m": 0.18, "bending_stiffness_kn_m2": 125,
                    "axial_stiffness_kn": 711200}],
    "environment": {
        "water_depth_m": 100, "water_density_te_m3": 1.025,
        "wave": {"theory": "jonswap", "gamma": 3.3},
        "current": {"profile": [[0, 1.0], [100, 0.3]]},
    },
    "soil": {"type": "not established"},
    "load_case": {"name": "storm", "type": "dynamic"},
    "analysis": {"solver": "orcaflex"},
}


def _cases():
    return elc.generate_cases(
        rules=elc.load_rules(), rule_id="permanent-mooring-uls", return_period_years=100,
        events=EVENTS, headings=[0, 90, 180], alignments=ALIGNMENTS, basis_id="synthetic")


def test_every_load_case_becomes_a_valid_case_spec():
    load_cases = _cases()
    specs = elc.to_case_specs(load_cases, BASE)
    # 3 governing types (A.6.4.2.2) x 3 headings x 2 alignments
    assert len(specs) == len(load_cases) == 18
    assert len({s["case_id"] for s in specs}) == 18
    for spec, case in zip(specs, load_cases):
        validate_case_spec(spec)
        assert spec["case_id"] == f"riser-elc-{case['case_id']}"
        assert spec["parameters"] == {"environmental_load_case": case["case_id"]}
        assert spec["load_case"]["name"] == "storm"
        assert spec["load_case"]["combination_rule"] == case["load_case"]["combination_rule"]
        assert spec["load_case"]["provenance"] == case["provenance"]
    # the base is not changed
    assert "hs_m" not in BASE["environment"]["wave"]


def test_spread_wind_governed_case_reaches_the_orcaflex_bridge():
    specs = elc.to_case_specs(_cases(), BASE)
    (spec,) = [s for s in specs if s["load_case"]["governing"] == "wind"
               and s["load_case"]["heading_deg"] == 0.0
               and s["load_case"]["alignment"] == "spread"]
    env = spec["environment"]
    # associated wave, extreme wind at 0 + 30 deg, associated current at 0 - 45 deg
    assert env["wave"] == {"theory": "jonswap", "gamma": 3.3, "hs_m": 8.0, "tp_s": 13.0,
                           "heading_deg": 0.0}
    assert env["wind"] == {"speed_m_s": 40.0, "heading_deg": 30.0}
    assert env["current"] == {"profile": [[0, 1.0], [100, 0.3]], "surface_speed_m_s": 1.0,
                              "heading_deg": 315.0}
    modular = to_modular_spec(spec)
    train = modular.environment.waves.trains[0]
    assert (train.height, train.tp, train.direction) == (8.0, 13.0, 0.0)
    assert modular.environment.wind.speed == 40.0
    assert modular.environment.wind.direction == 30.0
    assert modular.environment.current.speed == 1.0
    assert modular.environment.current.direction == 315.0


@pytest.mark.parametrize("section, key, value", [
    ("wave", "hs_m", 5.0), ("wave", "heading_deg", 10.0), ("wind", "speed_m_s", 5.0),
    ("current", "surface_speed_m_s", 0.5), ("current", "heading_deg", 0.0),
])
def test_base_value_the_load_case_sets_is_refused(section, key, value):
    base = copy.deepcopy(BASE)
    base["environment"].setdefault(section, {})[key] = value
    with pytest.raises(CaseSpecError, match=f"environment.{section}.{key}"):
        elc.to_case_specs(_cases(), base)


def test_base_load_case_key_the_load_case_sets_is_refused():
    base = copy.deepcopy(BASE)
    base["load_case"]["heading_deg"] = 45.0
    with pytest.raises(CaseSpecError, match="load_case.heading_deg"):
        elc.to_case_specs(_cases(), base)


def test_base_without_wave_theory_is_refused():
    base = copy.deepcopy(BASE)
    del base["environment"]["wave"]
    with pytest.raises(CaseSpecError, match="environment.wave.theory"):
        elc.to_case_specs(_cases(), base)


def test_invalid_base_or_no_cases_is_refused():
    with pytest.raises(CaseSpecError):
        elc.to_case_specs(_cases(), {"case_id": "x"})
    with pytest.raises(ValueError, match="load_cases"):
        elc.to_case_specs([], BASE)
    with pytest.raises(ValueError, match="load_cases"):
        elc.to_case_specs(None, BASE)


# --- after-merge read of #7402: load-case values, parameters and the profile ---

_VALUE_KEYS = [("wave", "hs_m"), ("wave", "tp_s"), ("wave", "direction_deg"),
               ("wind", "speed_m_s"), ("wind", "direction_deg"),
               ("current", "speed_m_s"), ("current", "direction_deg")]
_BAD_VALUES = [None, float("nan"), float("inf"), True, np.bool_(False),
               np.timedelta64(5, "s"), np.datetime64("2020-01-01"),
               datetime.timedelta(seconds=5), datetime.datetime(2020, 1, 1), 1 + 0j,
               "10.0", np.ma.masked]


@pytest.mark.parametrize("component, key", _VALUE_KEYS)
@pytest.mark.parametrize("value", _BAD_VALUES, ids=repr)
def test_load_case_value_outside_its_domain_is_refused(component, key, value):
    case = copy.deepcopy(_cases()[0])
    case["environment"][component][key] = value
    with pytest.raises(CaseSpecError, match=f"environment.{component}.{key}"):
        elc.to_case_specs([case], BASE)


@pytest.mark.parametrize("component, key", [("wave", "hs_m"), ("wave", "tp_s"),
                                            ("wind", "speed_m_s"), ("current", "speed_m_s")])
def test_negative_load_case_magnitude_is_refused(component, key):
    case = copy.deepcopy(_cases()[0])
    case["environment"][component][key] = -1.0
    with pytest.raises(CaseSpecError, match=f"environment.{component}.{key}"):
        elc.to_case_specs([case], BASE)


def test_zero_peak_period_is_refused_and_zero_hs_is_kept():
    case = copy.deepcopy(_cases()[0])
    case["environment"]["wave"]["tp_s"] = 0.0
    with pytest.raises(CaseSpecError, match="environment.wave.tp_s"):
        elc.to_case_specs([case], BASE)
    case["environment"]["wave"].update(tp_s=14.0, hs_m=0.0)
    assert elc.to_case_specs([case], BASE)[0]["environment"]["wave"]["hs_m"] == 0.0


def test_missing_direction_is_refused_not_read_as_zero():
    # the review's repro: a None wind heading became 0.0 at the bridge
    case = copy.deepcopy(_cases()[0])
    case["environment"]["wind"]["direction_deg"] = None
    with pytest.raises(CaseSpecError, match="environment.wind.direction_deg"):
        elc.to_case_specs([case], BASE)


@pytest.mark.parametrize("component", ["wave", "wind", "current"])
def test_load_case_without_a_component_or_key_is_refused(component):
    case = copy.deepcopy(_cases()[0])
    del case["environment"][component]
    with pytest.raises(CaseSpecError, match=f"environment.{component}"):
        elc.to_case_specs([case], BASE)
    case = copy.deepcopy(_cases()[0])
    del case["environment"][component]["direction_deg"]
    with pytest.raises(CaseSpecError, match=f"environment.{component}.direction_deg"):
        elc.to_case_specs([case], BASE)


@pytest.mark.parametrize("key", ["case_id", "load_case", "environment", "provenance"])
def test_load_case_without_a_section_is_refused(key):
    case = copy.deepcopy(_cases()[0])
    del case[key]
    with pytest.raises(CaseSpecError, match=key):
        elc.to_case_specs([case], BASE)


@pytest.mark.parametrize("load_cases", [{"a": 1}, [1.0], [None], ["case"]], ids=repr)
def test_load_cases_that_are_not_a_sequence_of_mappings_are_refused(load_cases):
    with pytest.raises(CaseSpecError, match="load_cases"):
        elc.to_case_specs(load_cases, BASE)


def test_numpy_numbers_are_taken_as_floats_and_directions_wrapped():
    case = copy.deepcopy(_cases()[0])
    env = case["environment"]
    env["wave"].update(hs_m=np.int64(10), tp_s=np.float32(14.0), direction_deg=np.int32(370))
    env["wind"].update(speed_m_s=np.int16(32), direction_deg=-30.0)
    env["current"].update(speed_m_s=np.float64(1.0), direction_deg=np.uint16(720))
    (spec,) = elc.to_case_specs([case], BASE)
    out = spec["environment"]
    values = [out["wave"]["hs_m"], out["wave"]["tp_s"], out["wave"]["heading_deg"],
              out["wind"]["speed_m_s"], out["wind"]["heading_deg"],
              out["current"]["surface_speed_m_s"], out["current"]["heading_deg"]]
    # 370 - 360 = 10; -30 + 360 = 330; 720 - 2 x 360 = 0
    assert values == [10.0, 14.0, 10.0, 32.0, 330.0, 1.0, 0.0]
    assert all(type(v) is float for v in values)


def test_duplicate_load_cases_are_refused():
    case = _cases()[0]
    with pytest.raises(CaseSpecError, match="duplicate"):
        elc.to_case_specs([case, copy.deepcopy(case)], BASE)


def test_full_factorial_base_keeps_its_parameters():
    # #7287 deliverable 4: a full-factorial matrix, then load cases
    ff = full_factorial(BASE, {"environment.water_depth_m": [100, 120]})
    case = _cases()[0]
    shallow, deep = (elc.to_case_specs([case], base)[0] for base in ff)
    assert shallow["parameters"] == {"environment.water_depth_m": 100,
                                     "environmental_load_case": case["case_id"]}
    assert deep["parameters"] == {"environment.water_depth_m": 120,
                                  "environmental_load_case": case["case_id"]}
    assert deep["environment"]["water_depth_m"] == 120
    assert shallow["case_id"] != deep["case_id"]


def test_base_that_already_names_a_load_case_is_refused():
    base = copy.deepcopy(BASE)
    base["parameters"] = {"environmental_load_case": "elc-0"}
    with pytest.raises(CaseSpecError, match="parameters.environmental_load_case"):
        elc.to_case_specs(_cases(), base)


@pytest.mark.parametrize("profile", [
    [[0, 0.5], [100, 0.3]],          # surface factor 0.5 would halve the load-case speed
    [[10, 1.0], [100, 0.3]],         # first point below the surface
    [[0, float("nan")], [100, 0.3]],
    [[0, True], [100, 0.3]],
    [[0], [100]],                    # factor column missing
    [[0, 1.0, 2.0]],
    [[0, 1.0], [100, -0.3]],
    [[np.timedelta64(0, "s"), 1.0]],
    [],
    "0 1",
    None,
], ids=repr)
def test_current_profile_that_does_not_start_at_surface_speed_is_refused(profile):
    base = copy.deepcopy(BASE)
    base["environment"]["current"]["profile"] = profile
    with pytest.raises(CaseSpecError, match="environment.current.profile"):
        elc.to_case_specs(_cases(), base)


def test_numpy_integer_profile_starting_at_depth_0_factor_1_is_accepted():
    base = copy.deepcopy(BASE)
    base["environment"]["current"]["profile"] = [[np.int64(0), np.int64(1)], [100, 0.3]]
    assert len(elc.to_case_specs(_cases(), base)) == 18


@pytest.mark.parametrize("theory", [None, 1, "  "], ids=repr)
def test_base_wave_theory_must_be_a_nonempty_name(theory):
    base = copy.deepcopy(BASE)
    base["environment"]["wave"]["theory"] = theory
    with pytest.raises(CaseSpecError, match="environment.wave.theory"):
        elc.to_case_specs(_cases(), base)


def test_all_18_case_specs_reach_the_orcaflex_bridge():
    load_cases = _cases()
    for spec, case in zip(elc.to_case_specs(load_cases, BASE), load_cases):
        env = case["environment"]
        modular = to_modular_spec(spec)
        train = modular.environment.waves.trains[0]
        assert (train.height, train.tp, train.direction) == (
            env["wave"]["hs_m"], env["wave"]["tp_s"], env["wave"]["direction_deg"])
        assert (modular.environment.wind.speed, modular.environment.wind.direction) == (
            env["wind"]["speed_m_s"], env["wind"]["direction_deg"])
        assert (modular.environment.current.speed, modular.environment.current.direction) == (
            env["current"]["speed_m_s"], env["current"]["direction_deg"])
