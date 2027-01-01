"""Figure C-1 SVG rendering from synthetic snapshots (issue 2153).

Fixture values are chosen mathematical inputs. Expected pixel positions are
worked by hand from the module's stated linear mapping
x = x0 + value / vmax * (x1 - x0) and y = TOP + (e_top - e) / (e_top - e_bottom) * H.
"""

import math
import xml.etree.ElementTree as ET
from copy import deepcopy

import pytest
from reportlab.pdfbase.pdfmetrics import stringWidth

from digitalmodel.drilling_riser import model_appendix_figure as fig_mod
from digitalmodel.drilling_riser.model_appendix_figure import render_step_profile_svg
from tests.drilling_riser.test_model_appendix_profile import profile, three_components
from tests.drilling_riser.test_model_data_appendix import DIGEST, component

NS = {"s": "http://www.w3.org/2000/svg"}


def parse(svg):
    return ET.fromstring(svg)


def panel(root, name):
    return root.find(f"s:g[@data-series='{name}']", NS)


def test_svg_parses_has_four_panels_and_digest_caption_below_plot():
    svg = render_step_profile_svg(profile(*three_components()))
    root = parse(svg)
    assert root.tag == "{http://www.w3.org/2000/svg}svg"
    names = [g.get("data-series") for g in root.findall("s:g", NS)]
    assert names == ["hydrodynamic_diameter_m", "ei_n_m2", "dry_mass_kg_m",
                     "added_mass_kg_m"]
    caption = [t for t in root.findall("s:text", NS) if t.text.startswith("Figure C-1")]
    assert len(caption) == 1 and DIGEST in caption[0].text
    # Caption sits below the plot area (TOP + PLOT_HEIGHT).
    assert float(caption[0].get("y")) > fig_mod.TOP + fig_mod.PLOT_HEIGHT


def test_rendering_is_deterministic():
    data = profile(*three_components())
    assert render_step_profile_svg(data) == render_step_profile_svg(deepcopy(data))


def test_step_pixels_match_hand_worked_mapping():
    # Hydrodynamic D steps 4, 4, 8 m over elevations 15-10-5-0 m.
    # vmax = nice ceiling of 1.1*8 = 8.8 -> 10. Panel 0: x0 = LEFT = 70, width 170.
    # x(4) = 70 + 4/10*170 = 138; x(8) = 70 + 8/10*170 = 206.
    # y(e) = 40 + (15 - e)/15 * 420: y(15)=40, y(10)=180, y(5)=320, y(0)=460.
    root = parse(render_step_profile_svg(profile(*three_components())))
    group = panel(root, "hydrodynamic_diameter_m")
    assert float(group.get("data-x0")) == 70 and float(group.get("data-vmax")) == 10
    steps = group.findall("s:line[@class='step']", NS)
    got = [(s.get("data-component"), float(s.get("x1")), float(s.get("y1")),
            float(s.get("y2"))) for s in steps]
    assert got == [("top", 138.0, 40.0, 180.0), ("middle", 138.0, 180.0, 320.0),
                   ("lower", 206.0, 320.0, 460.0)]
    risers = group.findall("s:line[@class='riser']", NS)
    # Joins at 10 m (138 -> 138) and 5 m (138 -> 206).
    assert [(float(r.get("x1")), float(r.get("x2")), float(r.get("y1")))
            for r in risers] == [(138.0, 138.0, 180.0), (138.0, 206.0, 320.0)]


def test_every_step_x_follows_the_panel_mapping():
    root = parse(render_step_profile_svg(profile(*three_components())))
    for group in root.findall("s:g", NS):
        x0, x1 = float(group.get("data-x0")), float(group.get("data-x1"))
        vmax = float(group.get("data-vmax"))
        for step in group.findall("s:line[@class='step']", NS):
            expected = x0 + float(step.get("data-value")) / vmax * (x1 - x0)
            assert math.isclose(float(step.get("x1")), expected, abs_tol=0.005)
            assert float(step.get("x1")) <= x1


def test_added_mass_panel_scale_is_hand_checked():
    # Added mass 16*pi = 50.27 kg/m; 1.1*50.27 = 55.3 -> nice ceiling 100.
    # Dry mass 10 kg/m sits on a tick: 1.1*10 = 11 -> 20, clear of the frame.
    root = parse(render_step_profile_svg(profile(*three_components())))
    assert float(panel(root, "added_mass_kg_m").get("data-vmax")) == 100
    assert float(panel(root, "dry_mass_kg_m").get("data-vmax")) == 20


def test_flagged_interface_is_one_dashed_line_at_its_elevation():
    # Step factor at 5 m is 2 > 1.5, so only that interface is flagged.
    data = profile(*three_components(), limits={"hydrodynamic_diameter_m": 1.5})
    root = parse(render_step_profile_svg(data))
    flags = root.findall("s:line[@class='flag']", NS)
    assert len(flags) == 1
    assert float(flags[0].get("y1")) == 320.0 and flags[0].get("stroke-dasharray")
    labels = [t.text for t in root.findall("s:text", NS)
              if t.text.startswith("screen flag")]
    assert labels == ["screen flag: Hydrodynamic D"]


def test_simultaneous_flags_fit_inside_the_printed_viewport():
    # At fixed Ca and density the added mass factor is (0.8 / 0.5)**2 = 2.56.
    upper = component(hydrodynamic_diameter_m=0.5, added_mass_diameter_m=0.5)
    lower = component("lower", 5, 0, hydrodynamic_diameter_m=0.8, added_mass_diameter_m=0.8,
                      ei_n_m2=60, ea_n=40, dry_mass_kg_m=20)
    limits = {name: 1.5 for name in (*fig_mod.PROFILE_FIELDS, "ea_n")}
    root = parse(render_step_profile_svg(profile(upper, lower, limits=limits)))
    label, = [t for t in root.findall("s:text", NS) if t.text.startswith("screen flag")]
    assert label.text == "screen flag: EI, ea_n, Hydrodynamic D, Mass/m (dry), Added mass/m"
    # Helvetica has the advance widths of the Arial fallback for this label.
    end = float(label.get("x")) + stringWidth(label.text, "Helvetica", float(label.get("font-size")))
    assert end <= float(root.get("viewBox").split()[2])


def test_no_limits_draw_no_flag():
    root = parse(render_step_profile_svg(profile(*three_components())))
    assert root.findall("s:line[@class='flag']", NS) == []


def test_not_evaluated_step_is_not_drawn_and_breaks_the_join():
    data = profile(component(), component("lower", 5, 0, ei_n_m2=None))
    group = panel(parse(render_step_profile_svg(data)), "ei_n_m2")
    assert [s.get("data-component")
            for s in group.findall("s:line[@class='step']", NS)] == ["upper"]
    assert group.findall("s:line[@class='riser']", NS) == []
    marks = group.findall("s:text[@class='not-evaluated']", NS)
    assert [m.get("data-component") for m in marks] == ["lower"]


def test_component_identifiers_are_escaped():
    data = profile(component('a<&>"b'), component("lower", 5, 0))
    root = parse(render_step_profile_svg(data))
    ids = {s.get("data-component") for s in root.iter("{http://www.w3.org/2000/svg}line")}
    assert 'a<&>"b' in ids


def test_no_pdf_unportable_constructs():
    svg = render_step_profile_svg(
        profile(*three_components(), limits={"hydrodynamic_diameter_m": 1.5}))
    for construct in ("<pattern", "clip-path", "<mask", "<filter", "foreignObject"):
        assert construct not in svg


@pytest.mark.parametrize("value", [-1.0, math.nan, math.inf, True, "4"])
def test_refuses_invalid_values(value):
    data = profile(*three_components())
    data["series"]["ei_n_m2"]["steps"][0]["value"] = value
    with pytest.raises(ValueError):
        render_step_profile_svg(data)


def test_refuses_discontinuous_or_mismatched_elevations():
    data = profile(*three_components())
    data["series"]["ei_n_m2"]["steps"][1]["top_elevation_m"] = 11
    with pytest.raises(ValueError):
        render_step_profile_svg(data)
    data = profile(*three_components())
    for step in data["series"]["ei_n_m2"]["steps"]:
        step["top_elevation_m"] += 1
        step["bottom_elevation_m"] += 1
    with pytest.raises(ValueError, match="share"):
        render_step_profile_svg(data)


def test_refuses_missing_series_and_out_of_line_flag():
    data = profile(*three_components())
    del data["series"]["dry_mass_kg_m"]
    with pytest.raises(ValueError, match="dry_mass_kg_m"):
        render_step_profile_svg(data)
    data = profile(*three_components())
    data["flagged_interfaces"] = [{"elevation_m": 20, "metrics": ["ei_n_m2"]}]
    with pytest.raises(ValueError, match="outside"):
        render_step_profile_svg(data)
    with pytest.raises(ValueError):
        render_step_profile_svg({"series": None})


@pytest.mark.parametrize("value, expected", [
    (8, 10), (10, 10), (50.27, 100), (0.3, 0.5), (2.1, 2.5), (1.9, 2), (0, 1),
])
def test_nice_ceiling(value, expected):
    assert math.isclose(fig_mod._nice_ceiling(value), expected)
