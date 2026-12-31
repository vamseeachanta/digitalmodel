"""S-lay declared-layout SVG writer: pixel mapping, byte stability and refusals (#2431)."""

import dataclasses
import datetime
import re
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.solvers.orcaflex.slay_layout_reader import SlayLayout, read_layout
from digitalmodel.solvers.orcaflex.slay_layout_svg import render_svg

ROOT = Path(__file__).resolve().parents[3]
MODELS = ROOT / "docs/domains/pipeline-installation/slay-campaign/models"


def layout(**changes):
    base = SlayLayout(
        sea_surface_z=0.0, seabed_z=-50.0, vessel_name="hull", vessel_length=100.0,
        vessel_position=(0.0, 0.0, 0.0), vessel_heading_deg=0.0,
        supports=((-50.0, 0.0, -1.0),), end_a=(-50.0, 0.0, 0.0), end_b=(-250.0, 0.0, -49.5),
    )
    return dataclasses.replace(base, **changes)


def attrs(svg, element_id):
    match = re.search(rf'<[a-z]+ id="{element_id}"([^>]*)/>', svg)
    assert match, element_id
    return dict(re.findall(r'(\w+)="([^"]*)"', match.group(1)))


def test_elevation_pixels_follow_one_scale_from_the_left_margin():
    # x span -250 .. 50 = 300 m; scale min(900 / 300, 220 / 50) = 3 px/m; left margin 60 px.
    # z span 0 .. -50 = 150 px, centred in the 220 px band that starts at 300 + 40:
    # top = 340 + (220 - 150) / 2 = 375 at z max 0.
    svg = render_svg(layout())
    end_b, end_a = attrs(svg, "elevation-end-b"), attrs(svg, "elevation-end-a")
    assert (end_b["cx"], end_b["cy"]) == ("60.000", "523.500")  # 375 + 49.5 * 3
    assert (end_a["cx"], end_a["cy"]) == ("660.000", "375.000")  # 60 + 200 * 3
    seabed = attrs(svg, "elevation-seabed")
    assert seabed["y1"] == seabed["y2"] == "525.000"  # 375 + 50 * 3


def test_plan_hull_turns_with_heading():
    # Heading 90 deg puts the 60 m hull along y: (50, -30) stern to (50, 30) bow.
    # x span -250 .. 50 = 300 m, y span 60 m: scale min(900 / 300, 220 / 60) = 3 px/m.
    svg = render_svg(layout(vessel_heading_deg=90.0, vessel_length=60.0,
                            vessel_position=(50.0, 0.0, 0.0)))
    hull = attrs(svg, "plan-hull")
    assert hull["x1"] == hull["x2"] == "960.000"  # 60 + (50 + 250) * 3
    assert float(hull["y1"]) - float(hull["y2"]) == pytest.approx(180.0)  # 60 m * 3, stern below


def test_output_is_byte_stable_lf_only_and_says_what_it_is_not():
    svg = render_svg(layout())
    assert svg == render_svg(layout())
    assert "\r" not in svg and svg.startswith("<svg ") and svg.endswith("</svg>\n")
    for text in ("Plan (x, y)", "Elevation (x, z)", "suspended configuration not computed",
                 "declared inputs only"):
        assert text in svg
    assert "-0.000" not in svg


def test_colours_match_the_pipeline_schematic_legend():
    from digitalmodel.solvers.orcaflex import slay_layout_svg as svg
    from digitalmodel.solvers.orcaflex.pipeline_schematic import BC_COLORS, BoundaryConditionType as B

    assert (svg._SUPPORT, svg._END_A, svg._END_B) == (
        BC_COLORS[B.VERTICAL_RESTRAINT], BC_COLORS[B.FREE_6DOF], BC_COLORS[B.FIXED_SEABED])


def test_vessel_name_is_escaped():
    assert "a&lt;b&amp;c" in render_svg(layout(vessel_name="a<b&c"))


def test_numpy_integer_inputs_are_accepted():
    svg = render_svg(layout(seabed_z=np.int32(-50), end_a=(np.int64(-50), 0, 0)))
    assert attrs(svg, "elevation-end-a")["cx"] == "660.000"


@pytest.mark.parametrize("case", ["d0-t0", "d1-t2"])
def test_campaign_case_draws_every_support_in_both_panels(case):
    model = read_layout(MODELS / case / "master.yml")
    svg = render_svg(model)
    count = len(model.supports)
    assert count in (25, 31)  # 12 firing-line + 13 or 19 stinger supports
    assert len(re.findall(r'class="support"', svg)) == 2 * count


BAD = [float("nan"), float("inf"), True, np.bool_(False), None, 1j, "1.0", np.ma.masked,
       datetime.timedelta(1), datetime.datetime(2026, 1, 1)]


@pytest.mark.parametrize("bad", BAD, ids=repr)
@pytest.mark.parametrize("field", ["sea_surface_z", "seabed_z", "vessel_length",
                                   "vessel_heading_deg", "vessel_position", "supports",
                                   "end_a", "end_b"])
def test_non_real_values_are_refused_in_every_numeric_input(field, bad):
    if field in ("vessel_position", "end_a", "end_b"):
        value = (0.0, bad, 0.0)
    elif field == "supports":
        value = ((-50.0, 0.0, bad),)
    else:
        value = bad
    with pytest.raises((TypeError, ValueError)):
        render_svg(layout(**{field: value}))


@pytest.mark.parametrize("changes, message", [
    ({"vessel_length": 0.0}, "vessel_length"),
    ({"vessel_length": -1.0}, "vessel_length"),
    ({"seabed_z": 1.0}, "seabed"),
    ({"vessel_name": ""}, "vessel_name"),
    ({"vessel_name": "a\x00b"}, "vessel_name"),
    ({"vessel_name": 5}, "vessel_name"),
    ({"end_a": (1.0, 2.0)}, "end_a"),
    ({"supports": [(0.0, 0.0, 0.0)]}, "supports"),
    ({"supports": ((0.0, 0.0),)}, "supports"),
])
def test_malformed_layout_is_refused(changes, message):
    with pytest.raises((TypeError, ValueError), match=message):
        render_svg(layout(**changes))


def test_non_layout_is_refused():
    with pytest.raises(TypeError, match="SlayLayout"):
        render_svg({"seabed_z": -50.0})
