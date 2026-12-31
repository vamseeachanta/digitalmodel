"""Free-span sea states selected by region of data/regional_metocean (#7298).

``region_sea_states`` follows a region's scatter references to
``data/wave_scatter``. Region ``us_east_nantucket_44008`` lists row
``ndbc-44008-2023`` (NDBC 44008, 2023, 8,701 valid hours, 73 m water depth).
Row ``dotwa-exmouth-2006-2009`` (Western Australia DoT buoy, Exmouth,
21,555 valid hours, 54 m water depth) gives the Asia-Pacific sea states. The
hours below are the bin counts of those rows. Pipes, spans, gaps and
currents are synthetic.
"""
from pathlib import Path

import pytest

from digitalmodel.subsea.pipeline.free_span.span_cases import (
    expand_cases,
    region_sea_states,
    scatter_sea_states,
)

ROOT = Path(__file__).resolve().parents[3]
DIRECTORY = ROOT / "data/free_span"
PIPE = [{"name": "p1", "od_m": 0.3239, "wt_m": 0.0159}]


def test_region_sea_states_follow_the_scatter_reference():
    out = region_sea_states("us_east_nantucket_44008", min_probability=0.05)
    assert out["region"] == "us_east_nantucket_44008"
    assert out["water_depth_m"] == 73.0
    assert out["scatter_records"] == ["ndbc-44008-2023"]
    assert [(s["hs_m"], s["tp_s"], s["hours"]) for s in out["sea_states"]] == [
        (1.25, 6.5, 436), (1.25, 7.5, 544)]
    direct = scatter_sea_states("ndbc-44008-2023", min_probability=0.05)
    assert out["sea_states"] == direct["sea_states"]


def test_region_without_a_scatter_is_not_established():
    with pytest.raises(ValueError, match="not established"):
        region_sea_states("gom_west")


def test_unknown_region_is_refused():
    with pytest.raises(ValueError, match="unknown region"):
        region_sea_states("nowhere")


def test_asia_pacific_matrix_from_the_exmouth_buoy():
    out = scatter_sea_states("dotwa-exmouth-2006-2009", min_probability=0.05)
    assert out["water_depth_m"] == 54.0
    # Four bins hold at least 5 % of the 21,555 valid hours, all Hs [1.0, 1.5) m.
    assert [(s["tp_s"], s["hours"]) for s in out["sea_states"]] == [
        (11.5, 1636), (12.5, 2045), (13.5, 2286), (14.5, 1324)]
    assert out["sea_states"][2]["probability"] == pytest.approx(2286 / 21555, rel=1e-12)
    cases = expand_cases(pipes=PIPE, span_lengths_m=[20.0, 30.0], gaps_m=[0.5],
                         current_velocities_ms=[0.2, 0.4], water_depth_m=out["water_depth_m"],
                         sea_states=out["sea_states"], catalogue=DIRECTORY)
    assert len(cases) == 1 * 2 * 1 * 2 * 4 == 16
    assert cases[0]["case_id"] == "p1-l20-e0.5-u0.2-hs1.25-tp11.5"
    assert "Exmouth" in cases[0]["environment"]["sea_state"]["basis"]
