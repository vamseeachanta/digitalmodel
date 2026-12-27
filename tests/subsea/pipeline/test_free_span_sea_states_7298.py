"""Wave-induced velocity from sea states in the free-span case matrix (#7298, slice 2).

Pipes, sea states and depths are synthetic inputs. Uw and Tu come from the
existing engine ``free_span.wave_velocity.compute_wave_velocity`` evaluated at
the pipe centre (gap + OD/2), as the facade ``FreespanVIVFatigue`` does; the
tests check the wiring, the case count and the effect on the screen.
"""
from pathlib import Path

import pytest
import yaml

from digitalmodel.subsea.pipeline.free_span.span_cases import (
    CASE_SCHEMA,
    evaluate_case,
    expand_cases,
)
from digitalmodel.subsea.pipeline.free_span.wave_velocity import compute_wave_velocity

ROOT = Path(__file__).resolve().parents[3]
DIRECTORY = ROOT / "data/free_span"
PIPES = [{"name": "p1", "od_m": 0.3239, "wt_m": 0.0159},
         {"name": "p2", "od_m": 0.508, "wt_m": 0.0206}]
SEA_STATES = [{"hs_m": 2.0, "tp_s": 8.0}, {"hs_m": 4.0, "tp_s": 10.0},
              {"hs_m": 6.0, "tp_s": 12.0}]


def _matrix(**overrides):
    kwargs = dict(pipes=PIPES, span_lengths_m=[20.0, 30.0], gaps_m=[0.5, 1.0],
                  current_velocities_ms=[0.3], water_depth_m=60.0,
                  sea_states=SEA_STATES, catalogue=DIRECTORY)
    kwargs.update(overrides)
    return expand_cases(**kwargs)


def test_sea_state_axis_multiplies_the_matrix_and_keeps_neutral_keys():
    cases = _matrix()
    assert len(cases) == 2 * 2 * 2 * 1 * 3 == 24
    assert len({c["case_id"] for c in cases}) == 24
    assert cases[0]["case_id"] == "p1-l20-e0.5-u0.3-hs2-tp8"
    for case in cases:
        assert tuple(case) == CASE_SCHEMA
        yaml.safe_load(yaml.safe_dump(case))


def test_wave_velocity_is_the_engine_value_at_the_pipe_centre():
    case = _matrix()[4]  # p1, 20 m, gap 1.0, current 0.3, Hs 4 Tp 10
    env, geo = case["environment"], case["geometry"]
    assert (geo["seabed_gap_m"], env["sea_state"]) == (1.0, {"hs_m": 4.0, "tp_s": 10.0})
    wave = compute_wave_velocity(Hs=4.0, Tp=10.0, water_depth_m=60.0,
                                 pipe_elevation_m=1.0, pipe_od_m=0.3239)
    assert env["wave_velocity_ms"] == pytest.approx(wave.Uw_ms, rel=1e-12)
    assert env["wave_period_tu_s"] == pytest.approx(wave.Tu_s, rel=1e-12)
    assert env["wave_velocity_ms"] > 0.0
    assert "JONSWAP" in env["wave_velocity_method"]


def test_larger_sea_state_raises_velocity_and_shortens_the_allowable_span():
    cases = [c for c in _matrix() if c["geometry"]["pipe"] == "p2"
             and c["geometry"]["span_length_m"] == 20.0 and c["geometry"]["seabed_gap_m"] == 0.5]
    assert [c["environment"]["sea_state"]["hs_m"] for c in cases] == [2.0, 4.0, 6.0]
    uw = [c["environment"]["wave_velocity_ms"] for c in cases]
    assert uw[0] < uw[1] < uw[2]
    results = [evaluate_case(c) for c in cases]
    assert [r["wave_velocity_ms"] for r in results] == uw
    calm = evaluate_case(_matrix(sea_states=None)[4])  # p2, 20 m, gap 0.5, no waves
    assert calm["wave_velocity_ms"] == 0.0
    assert results[2]["allowable_span_m"] < results[1]["allowable_span_m"] < results[0]["allowable_span_m"]


def test_without_sea_states_the_cases_are_unchanged():
    cases = _matrix(sea_states=None)
    assert len(cases) == 8
    assert cases[0]["case_id"] == "p1-l20-e0.5-u0.3"
    assert cases[0]["environment"]["wave_velocity_ms"] == 0.0
    assert "sea_state" not in cases[0]["environment"]


@pytest.mark.parametrize("overrides,match", [
    ({"water_depth_m": None}, "water_depth_m"),
    ({"sea_states": [{"hs_m": -1.0, "tp_s": 8.0}]}, "hs_m"),
    ({"sea_states": [{"hs_m": 2.0, "tp_s": 0.0}]}, "tp_s"),
    ({"sea_states": [{"hs_m": 2.0}]}, "tp_s"),
    ({"sea_states": []}, "sea_states"),
    ({"water_depth_m": 0.8}, "water_depth_m"),  # pipe centre above the still-water level
])
def test_bad_sea_states_are_refused(overrides, match):
    with pytest.raises(ValueError, match=match):
        _matrix(**overrides)


def test_missing_wave_velocity_cannot_pass_a_30_m_span():
    case = _matrix()[20]
    result = evaluate_case(case)
    assert result["allowable_span_m"] == pytest.approx(21.705915)
    assert result["span_within_screen"] is False
    case["environment"]["wave_velocity_ms"] = None
    with pytest.raises(ValueError, match="wave_velocity_ms"):
        evaluate_case(case)


def test_distinct_periods_cannot_share_a_model_name():
    with pytest.raises(ValueError, match="case_id"):
        _matrix(pipes=PIPES[1:], span_lengths_m=[30], gaps_m=[0.5],
                sea_states=[{"hs_m": 4, "tp_s": tp} for tp in (10.12341, 10.12344)])


def test_wave_dominated_result_identifies_modified_screen():
    result = evaluate_case(_matrix()[20])
    assert result["wave_velocity_ms"] == pytest.approx(0.44893012)
    assert "modified" in result["method"] and "Uc + Uw" in result["method"]
    assert "2.3.3 assumed" in result["method"]
