"""Padeye FEA for the code-spread report: deck, linearisation, report parts and the committed r3 page."""
import json
import math
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.code_sensitivity import code_sensitivity
from digitalmodel.code_sensitivity.fea_capacity import FEA, PADEYE_ROWS
from digitalmodel.code_sensitivity.padeye_fea import (
    IMPROVEMENTS, PadeyeFe, _line, apdl_deck, change, report_parts, section_utilisation, sketch_svg,
)
from digitalmodel.code_sensitivity.report import Figure, render_report

ROOT = Path(__file__).resolve().parents[2]
FEA_DIR = ROOT / "docs/domains/lifting/padeye-fea"
N001, D273 = "DNVGL-ST-N001 (2016-06)", "DNV 2.7-3 (2011-05)"
PADEYE = dict(gross_mass_t=40., plate_thickness_mm=50., pin_diameter_mm=80.,
              hole_diameter_mm=82., outer_radius_mm=100., yield_strength_mpa=355.)
GEOMETRY = dict(plate_thickness_mm=50., pin_diameter_mm=80., hole_diameter_mm=82., outer_radius_mm=100.)


def results():
    return json.loads((FEA_DIR / "results.json").read_text(encoding="utf-8"))


def test_cosine_deck_applies_the_half_load_as_p0_cos_phi():
    deck = apdl_deck(PadeyeFe(**GEOMETRY, load_kn=925.0, element_mm=2.0))
    assert deck.startswith("/BATCH\n")
    assert "FH = 462500.0" in deck  # half model carries half the load, N
    assert "P0 = 2*(2*FH)/(3.14159265358979*RH*T)" in deck  # p0 = 2F / (pi r t)
    assert "SFGRAD,PRES,0,Y,0,P0/RH" in deck and "CONTA172" not in deck
    assert "ET,1,PLANE183,,,3" in deck and "R,1,T" in deck
    # the resultant of p0 cos(phi) over the loaded half equals F
    r, t, f = 41.0, 50.0, 925_000.0
    p0 = 2 * f / (math.pi * r * t)
    phi = np.linspace(-math.pi / 2, math.pi / 2, 20001)
    y = p0 * np.cos(phi) ** 2 * r * t
    assert float(np.sum((y[1:] + y[:-1]) / 2 * np.diff(phi))) == pytest.approx(f, rel=1e-6)


def test_contact_deck_places_the_pin_on_the_hole_crown():
    deck = apdl_deck(PadeyeFe(**GEOMETRY, load_kn=925.0, element_mm=1.0, load_model="contact"))
    assert "YC = RH-RP" in deck and "RP = 40.0" in deck and "RH = 41.0" in deck
    assert "ET,3,TARGE169" in deck and "ET,4,CONTA172" in deck
    assert deck.count("ESLN,R,0") == 2  # contact and target only on their own bodies
    assert "F,NPC,FY,FH" in deck and "SFGRAD" not in deck


@pytest.mark.parametrize("kwargs, match", [
    (dict(load_model="rigid"), "load_model"),
    (dict(element_mm=0.0), "element_mm"),
    (dict(pin_diameter_mm=90.0), "pin_diameter_mm"),
    (dict(outer_radius_mm=40.0), "outer_radius_mm"),
    (dict(base_depth_mm=30.0), "base_depth_mm"),
])
def test_model_refuses_impossible_inputs(kwargs, match):
    with pytest.raises(ValueError, match=match):
        PadeyeFe(**{**GEOMETRY, "load_kn": 925.0, "element_mm": 2.0, **kwargs})


def test_linearisation_of_a_pure_bending_line():
    # sigma_x = 100 (1 - 2 s / L) along a 60 mm line: Pm = 0, Pm + Pb = 100 MPa at the surfaces
    s = np.linspace(0.0, 60.0, 61)
    sx = 100.0 * (1.0 - 2.0 * s / 60.0)
    table = np.column_stack([np.zeros_like(s), s, s, sx, np.zeros_like(s), np.zeros_like(s), np.abs(sx)])
    line = _line(table)
    assert line["pm_mpa"] == pytest.approx(0.0, abs=1e-9)
    assert line["pm_pb_mpa"] == pytest.approx(100.0)
    assert line["length_mm"] == 60.0


def test_section_utilisation_uses_s_and_1p5_s():
    run = {"tearout": {"pm_mpa": 150.0, "pm_pb_mpa": 300.0}, "net": {"pm_mpa": 100.0, "pm_pb_mpa": 120.0}}
    u = section_utilisation(run, 200.0)
    assert u["parts"]["tear-out Pm"] == 0.75 and u["parts"]["tear-out Pm+Pb"] == 1.0
    assert u["parts"]["net section Pm"] == 0.5
    assert u["governing"] == "tear-out Pm+Pb" and u["value"] == 1.0


def test_change_is_relative_to_the_finer_mesh():
    assert change([100.0, 110.0, 110.0]) == [None, pytest.approx(10 / 110), 0.0]


def test_sketch_is_dimensioned_and_shows_both_check_planes():
    svg = sketch_svg(50.0, 80.0, 82.0, 100.0, 925.3, "N001 design load")
    assert svg.startswith("<svg") and svg.endswith("</svg>")
    for label in ("R = 100", "hole \u230082", "pin \u230080", "t = 50.000", "tear-out 59 mm",
                  "F = 925.3 kN", "bearing", "no cheek plates", "clearance 2 mm"):
        assert label in svg


def test_figure_needs_one_body_and_a_caption():
    with pytest.raises(ValueError):
        Figure("c")
    with pytest.raises(ValueError):
        Figure("", svg="<svg/>")
    with pytest.raises(ValueError):
        Figure("c", svg="<svg/>", png=b"x")


def test_results_hold_a_converged_ladder_with_balanced_reactions():
    data = results()
    assert data["ladder_mm"] == [8.0, 4.0, 2.0, 1.0]
    for run in data["runs"]:
        assert run["errors"] == 0 and run["reaction_error"] < 5e-3
        assert run["program"].startswith("Ansys Mechanical")
    for code in (N001, D273):
        fine = [r for r in data["runs"] if r["code"] == code and r["load_model"] == "contact"
                and r["element_mm"] == 1.0]
        assert len(fine) == 1
        assert all(c is None or c < 0.01 for c in fine[0]["change"].values())  # 2 mm to 1 mm under 1 %


def test_committed_decks_match_the_generator():
    data = results()
    for run in data["runs"]:
        deck = FEA_DIR / run["deck"]
        model = PadeyeFe(**GEOMETRY, load_kn=run["load_kn"], element_mm=run["element_mm"],
                         load_model=run["load_model"],
                         export_mesh=run["load_model"] == "contact" and run["element_mm"] == 1.0
                         and run["code"] == N001)
        assert deck.read_text(encoding="ascii") == apdl_deck(model)


def test_report_parts_fill_the_fea_column_with_evidence():
    result = code_sensitivity("lifting_padeye", PADEYE, N001)
    parts = report_parts(results(), result, b"\x89PNG")
    solved = [r for r in parts["fea"] if r.established]
    assert len(solved) == 4  # 5.2.2 format and the peak screen, at each code's load
    assert all("batch MAPDL" in r.evidence and "SHA-256" in r.evidence for r in solved)
    assert sum(r.verdict is not None for r in solved) == 2
    unsolved = [r for r in parts["fea"] if r.kind == FEA and not r.established]
    assert unsolved and all("elastic-plastic solve not run" in r.status for r in unsolved)
    assert len(parts["fea"]) == len(PADEYE_ROWS) + 2
    doc = render_report(result, revision="r3", improvements=IMPROVEMENTS, **parts)
    assert doc.index("<svg") < doc.index('class="capacity"')  # sketch on page 1
    assert 'id="fea-comparison"' in doc and 'id="fea-convergence"' in doc
    assert "What the FEA shows that the codes do not" in doc and "Limits of the linear model" in doc
    assert "Continual improvement" in doc and "FE input (solved)" in doc
    assert "It has not been solved" not in doc


def test_committed_r3_quotes_the_results():
    data = results()
    doc = (ROOT / "docs/domains/lifting/code-spread-40t.html").read_text(encoding="utf-8")
    fine = next(r for r in data["runs"] if r["code"] == N001 and r["load_model"] == "contact"
                and r["element_mm"] == 1.0)
    assert "Calculation report r3" in doc
    assert f"{fine['peak_seqv_mpa']:.0f} MPa" in doc
    assert f"{fine['tearout']['pm_pb_mpa']:.1f}" in doc
