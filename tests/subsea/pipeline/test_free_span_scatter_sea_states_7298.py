"""Free-span sea states read from a cited wave scatter (#7298).

The sea states are the non-empty bins of ``data/wave_scatter`` row
``ndbc-44008-2023`` (NDBC station 44008, 2023 standard meteorological record,
8,701 valid hours; station water depth 73 m). The bin centres and counts below
are the values of that row. Pipes, spans, gaps and currents are synthetic.
"""
from pathlib import Path

import pytest

from digitalmodel.subsea.pipeline.free_span.span_cases import (
    expand_cases,
    scatter_sea_states,
)
from digitalmodel.subsea.pipeline.free_span.wave_velocity import compute_wave_velocity

ROOT = Path(__file__).resolve().parents[3]
DIRECTORY = ROOT / "data/free_span"
PIPES = [{"name": "p1", "od_m": 0.3239, "wt_m": 0.0159},
         {"name": "p2", "od_m": 0.508, "wt_m": 0.0206}]
ROW = "ndbc-44008-2023"


def test_scatter_bins_above_a_probability_become_sea_states_with_occurrence():
    out = scatter_sea_states(ROW, min_probability=0.05)
    assert out["water_depth_m"] == 73.0
    states = out["sea_states"]
    # Two bins hold at least 5 % of the 8,701 valid hours: Hs [1.0, 1.5) m with
    # Tp [6, 7) s (436 h) and Tp [7, 8) s (544 h).
    assert [(s["hs_m"], s["tp_s"], s["hours"]) for s in states] == [
        (1.25, 6.5, 436), (1.25, 7.5, 544)]
    assert states[0]["probability"] == pytest.approx(436 / 8701, rel=1e-12)
    assert states[0]["scatter_case"] == "seastate-ndbc-44008-2023-hs02-tp04"
    assert "NDBC" in states[0]["basis"] or "National Data Buoy" in states[0]["basis"]
    assert len(scatter_sea_states(ROW)["sea_states"]) == 133  # every non-empty bin


def test_matrix_over_the_scatter_keeps_each_bin_occurrence():
    out = scatter_sea_states(ROW, min_probability=0.05)
    cases = expand_cases(pipes=PIPES, span_lengths_m=[20.0, 30.0], gaps_m=[0.5, 1.0],
                         current_velocities_ms=[0.3], water_depth_m=out["water_depth_m"],
                         sea_states=out["sea_states"], catalogue=DIRECTORY)
    assert len(cases) == 2 * 2 * 2 * 1 * 2 == 16
    first = cases[0]
    assert first["case_id"] == "p1-l20-e0.5-u0.3-hs1.25-tp6.5"
    state = first["environment"]["sea_state"]
    assert state["hours"] == 436
    assert state["probability"] == pytest.approx(436 / 8701, rel=1e-12)
    wave = compute_wave_velocity(Hs=1.25, Tp=6.5, water_depth_m=73.0,
                                 pipe_elevation_m=0.5, pipe_od_m=0.3239)
    assert first["environment"]["wave_velocity_ms"] == pytest.approx(wave.Uw_ms, rel=1e-12)


def test_caller_sea_states_without_occurrence_are_unchanged():
    cases = expand_cases(pipes=PIPES[:1], span_lengths_m=[20.0], gaps_m=[0.5],
                         current_velocities_ms=[0.3], water_depth_m=60.0,
                         sea_states=[{"hs_m": 2.0, "tp_s": 8.0}], catalogue=DIRECTORY)
    assert cases[0]["environment"]["sea_state"] == {"hs_m": 2.0, "tp_s": 8.0}


@pytest.mark.parametrize("extra, match", [
    ({"probability": 1.5}, "probability"),
    ({"probability": float("nan")}, "probability"),
    ({"hours": -1}, "hours"),
    ({"hours": 2.5}, "hours"),
    ({"basis": ""}, "basis"),
    ({"colour": "red"}, "colour"),
])
def test_bad_occurrence_keys_are_refused(extra, match):
    with pytest.raises(ValueError, match=match):
        expand_cases(pipes=PIPES[:1], span_lengths_m=[20.0], gaps_m=[0.5],
                     current_velocities_ms=[0.3], water_depth_m=60.0,
                     sea_states=[{"hs_m": 2.0, "tp_s": 8.0, **extra}], catalogue=DIRECTORY)


def test_bad_probability_floor_is_refused():
    with pytest.raises(ValueError, match="min_probability"):
        scatter_sea_states(ROW, min_probability=1.0)
