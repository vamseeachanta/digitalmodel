"""Environmental load cases into the solver-neutral case spec (#7288 slice 2).

The load-case matrix of #7288 is put into the #7287 case spec and then through
the OrcaFlex modular-generator bridge. Metocean magnitudes, offsets and the
riser base below are synthetic, chosen for hand checking only, with no site or
standards basis.
"""

import copy

import pytest

from digitalmodel.data_systems import environmental_load_cases as elc
from digitalmodel.parametrics.case_spec import CaseSpecError, validate_case_spec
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
