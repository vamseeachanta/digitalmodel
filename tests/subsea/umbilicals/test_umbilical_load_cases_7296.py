"""Umbilical configurations with environmental load cases (#7296).

The catalogue base spec holds no wave or current (``None``), so
``environmental_load_cases.to_case_specs`` refused it. ``load_case_specs``
puts the #7288 load cases into a catalogue configuration. The metocean
magnitudes, offsets, wave theory and current profile below are synthetic,
chosen for hand checking only, with no site or standards basis.
"""

import datetime

import pytest

from digitalmodel.data_systems import environmental_load_cases as elc
from digitalmodel.parametrics.case_spec import CaseSpecError, validate_case_spec
from digitalmodel.subsea.umbilicals.umbilical_catalogue import base_case_spec, load_case_specs

EVENTS = {
    "wave": {"extreme": {"hs_m": 10.0, "tp_s": 14.0},
             "associated": {"hs_m": 8.0, "tp_s": 13.0}},
    "wind": {"extreme": {"speed_m_s": 40.0}, "associated": {"speed_m_s": 32.0}},
    "current": {"extreme": {"speed_m_s": 1.5}, "associated": {"speed_m_s": 1.0}},
}
ALIGNMENTS = {"collinear": {"wind_deg": 0.0, "current_deg": 0.0},
              "spread": {"wind_deg": 30.0, "current_deg": -45.0}}
WAVE = {"theory": "jonswap", "gamma": 3.3}
PROFILE = [[0, 1.0], [200, 0.3]]


def _cases():
    return elc.generate_cases(
        rules=elc.load_rules(), rule_id="permanent-mooring-uls", return_period_years=100,
        events=EVENTS, headings=[0, 90, 180], alignments=ALIGNMENTS, basis_id="synthetic")


def test_catalogue_base_alone_is_refused_by_the_generator():
    with pytest.raises(CaseSpecError, match="wave.theory"):
        elc.to_case_specs(_cases(), base_case_spec("a04-umb"))


def test_every_load_case_becomes_an_umbilical_case_spec():
    cases = _cases()
    specs = load_case_specs("a04-umb", cases, wave=WAVE, current_profile=PROFILE)
    # 3 governing types x 3 headings x 2 alignments, as in the #7288 matrix
    assert len(specs) == len(cases) == 18
    base = base_case_spec("a04-umb")
    for spec, case in zip(specs, cases):
        validate_case_spec(spec)
        assert spec["case_id"] == f"umbilical-a04-umb-{case['case_id']}"
        assert spec["structure"] == base["structure"]
        assert spec["line_types"] == base["line_types"]
        env = spec["environment"]
        assert env["water_depth_m"] == 200
        assert env["wave"]["theory"] == "jonswap" and env["wave"]["gamma"] == 3.3
        assert env["wave"]["hs_m"] == case["environment"]["wave"]["hs_m"]
        assert env["wave"]["tp_s"] == case["environment"]["wave"]["tp_s"]
        assert env["current"]["surface_speed_m_s"] == case["environment"]["current"]["speed_m_s"]
        assert env["current"]["profile"] == PROFILE
        assert env["wind"]["speed_m_s"] == case["environment"]["wind"]["speed_m_s"]
        assert spec["load_case"]["combination_rule"] == case["load_case"]["combination_rule"]
        assert spec["load_case"]["provenance"] == case["provenance"]
        assert spec["parameters"] == {"environmental_load_case": case["case_id"]}
        assert spec["basis"]["status"] == "synthetic"
        assert "a04-umb" in spec["basis"]["statement"]


def test_hand_checked_wave_governed_case():
    specs = load_case_specs("c03-umb-1", _cases(), wave=WAVE)
    wave_gov = [s for s in specs if s["load_case"]["governing"] == "wave"
                and s["load_case"]["heading_deg"] == 90
                and s["load_case"]["alignment"] == "spread"]
    assert len(wave_gov) == 1
    env = wave_gov[0]["environment"]
    assert (env["wave"]["hs_m"], env["wave"]["tp_s"]) == (10.0, 14.0)
    # heading 90; wind offset +30, current offset -45 (spread); others associated
    assert env["wave"]["heading_deg"] == 90.0
    assert env["wind"] == {"speed_m_s": 32.0, "heading_deg": 120.0}
    assert env["current"] == {"surface_speed_m_s": 1.0, "heading_deg": 45.0}
    assert env["water_depth_m"] == 80


def test_base_is_not_changed_and_notes_vessel_motion():
    specs = load_case_specs("a02-umb-upper", _cases(), wave=WAVE)
    assert base_case_spec("a02-umb-upper")["environment"]["wave"] is None
    assert "vessel motion" in specs[0]["load_case"]["note"]
    assert "not established" in specs[0]["load_case"]["note"]


@pytest.mark.parametrize("wave", [None, {}, {"theory": ""}, {"theory": "jonswap", "hs_m": 3.0},
                                  "jonswap"])
def test_bad_wave_is_refused(wave):
    with pytest.raises(CaseSpecError):
        load_case_specs("a04-umb", _cases(), wave=wave)


@pytest.mark.parametrize("profile", [[[10, 1.0]], [[0, 1.0], [50, float("nan")]], "linear"])
def test_bad_current_profile_is_refused(profile):
    with pytest.raises(CaseSpecError):
        load_case_specs("a04-umb", _cases(), wave=WAVE, current_profile=profile)


def test_unknown_configuration_is_refused():
    with pytest.raises(ValueError, match="no umbilical configuration"):
        load_case_specs("nope", _cases(), wave=WAVE)


@pytest.mark.parametrize("gamma", [
    None, float("nan"), float("inf"), True, "3.3", datetime.date(2026, 1, 1),
    datetime.time(12), 1.0, 7.001,
])
def test_invalid_wave_gamma_is_refused_before_writing(gamma):
    with pytest.raises(CaseSpecError, match="gamma"):
        load_case_specs("a04-umb", _cases()[:1], wave=dict(WAVE, gamma=gamma))


def test_wave_gamma_upper_bound_and_omitted_default():
    # Leave the 3.3 default to the modular generator WaveTrain schema.
    cases = _cases()[:1]
    default = load_case_specs("a04-umb", cases, wave={"theory": "jonswap"})[0]
    assert "gamma" not in default["environment"]["wave"]
    upper = load_case_specs("a04-umb", cases, wave=dict(WAVE, gamma=7))[0]
    assert upper["environment"]["wave"]["gamma"] == 7.0
