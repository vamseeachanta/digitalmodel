"""Pipe sections for expand_cases from the line-pipe catalogue (#7297).

Comparator: ASME B36.10M dimensions as held in ``digitalmodel.materials.line_pipe``
(NPS 12: OD 12.750 in, STD wall 0.375 in; NPS 8: OD 8.625 in, SCH 40 wall
0.322 in), converted at 0.0254 m per inch exactly.
"""

import pytest

from digitalmodel.subsea.on_bottom_stability.stability_cases import (
    catalogue_pipe_sections,
    expand_cases,
)

DENSITIES = {"steel_density_kgm3": 7850.0, "coating_density_kgm3": 3040.0,
             "content_density_kgm3": 0.0, "water_density_kgm3": 1025.0}
LOADS = [{"name": "l1", "peak_horizontal_n_per_m": 500.0, "peak_lift_n_per_m": 200.0}]


def test_nps_and_schedule_give_the_b36_10m_section_in_metres():
    (p12, p8) = catalogue_pipe_sections([{"nps": 12, "schedule": "STD"},
                                         {"nps": 8, "schedule": "SCH 40"}])
    assert p12["name"] == "NPS12-STD"
    assert p12["od_m"] == pytest.approx(12.750 * 0.0254, rel=1e-12)
    assert p12["wt_m"] == pytest.approx(0.375 * 0.0254, rel=1e-12)
    assert p8["name"] == "NPS8-SCH40"
    assert p8["od_m"] == pytest.approx(8.625 * 0.0254, rel=1e-12)
    assert p8["wt_m"] == pytest.approx(0.322 * 0.0254, rel=1e-12)
    assert "ASME B36.10M" in p12["source"]


def test_case_geometry_carries_the_catalogue_source():
    pipes = catalogue_pipe_sections([{"nps": 12, "schedule": "STD"}])
    (case,) = expand_cases(pipes=pipes, coating_thicknesses_m=[0.04], soils=["clay"],
                           peak_load_sets=LOADS, table="3-6", pipe_coating="concrete",
                           **DENSITIES)
    assert case["geometry"]["pipe"] == "NPS12-STD"
    assert case["geometry"]["pipe_source"] == pipes[0]["source"]


def test_caller_pipe_without_source_has_no_pipe_source():
    (case,) = expand_cases(pipes=[{"name": "p", "od_m": 0.3239, "wt_m": 0.0127}],
                           coating_thicknesses_m=[0.04], soils=["clay"], peak_load_sets=LOADS,
                           table="3-6", pipe_coating="concrete", **DENSITIES)
    assert "pipe_source" not in case["geometry"]


def test_untabulated_schedule_is_refused():
    with pytest.raises(KeyError, match="not tabulated"):
        catalogue_pipe_sections([{"nps": 12, "schedule": "SCH 5"}])


def test_empty_and_repeated_sizes_are_refused():
    with pytest.raises(ValueError, match="must not be empty"):
        catalogue_pipe_sections([])
    with pytest.raises(ValueError, match="repeated"):
        catalogue_pipe_sections([{"nps": 12, "schedule": "STD"},
                                 {"nps": 12.0, "schedule": "std"}])


@pytest.mark.parametrize("nps", [True, False, "12"])
def test_boolean_or_text_nps_is_refused(nps):
    # True would hash as 1.0 and find NPS 1; od_for_nps refuses it, so must this.
    with pytest.raises(TypeError, match="nps must be a real number"):
        catalogue_pipe_sections([{"nps": nps, "schedule": "STD"}])
