"""Padeye FEA for the code-spread report: decks, reader, linearisation, limit load, report and the r4 page.

No solver runs here: the solved values come from the committed results.json.
"""
import json
import math
import re
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.code_sensitivity import code_sensitivity
from digitalmodel.code_sensitivity.fea_capacity import FEA
from digitalmodel.code_sensitivity.padeye_fea import (
    IMPROVEMENTS, PLATEAU_TOLERANCE, TANGENT_MPA, TRAVEL_SUBSTEPS, YIELD_15S_SU_MPA, YIELD_MPA, PadeyeFe,
    _line, apdl_deck, at_load, change, curve_svg, first_yield_kn, fraction_above, limit_load, limit_utilisation,
    plastic_record, read_run, report_parts, section_utilisation, sketch_svg, spread_svg,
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


def plastic_model(**kwargs):
    base = dict(**GEOMETRY, load_kn=925.0, element_mm=2.0, load_model="contact", yield_mpa=355.0,
                tangent_mpa=21.0)
    return PadeyeFe(**{**base, **kwargs})


def test_plastic_deck_is_bilinear_force_then_pin_displacement():
    deck = apdl_deck(plastic_model(pin_travel_mm=6.0, travel_substeps=150))
    assert "TB,BISO,1,1,2" in deck and "TBDATA,1,355.0,21.0" in deck
    assert deck.count("TB,BISO") == 1  # the plate only; the pin (material 2) stays elastic
    assert "NLGEOM,OFF" in deck and "OUTRES,ALL,ALL" in deck
    # force to the design load, hold the pin where it stopped, then drive it on by displacement
    order = [deck.index(s) for s in ("F,NPC,FY,FH", "*GET,U2,NODE,NPC,U,Y", "D,NPC,UY,U2\n",
                                     "D,NPC,UY,U2+6.0", "NSUBST,150,1500,150")]
    assert order == sorted(order)
    for name in ("curve", "summary", "ligament_limit", "net_limit"):
        assert f"*CFOPEN,{name},csv" in deck
    assert "SET,2,LAST" in deck  # the summary is read at the design load, the end of step 2
    assert "TB,BISO" not in apdl_deck(PadeyeFe(**GEOMETRY, load_kn=925.0, element_mm=2.0, load_model="contact"))


def test_plastic_deck_names_carry_the_tangent_and_any_other_yield():
    assert plastic_model().name == "padeye_contact_ep21_h2mm_925kN"
    assert plastic_model(tangent_mpa=0.0).name == "padeye_contact_ep0_h2mm_925kN"
    assert plastic_model(yield_mpa=293.75).name == "padeye_contact_ep21_fy293p75_h2mm_925kN"


@pytest.mark.parametrize("kwargs, match", [
    (dict(load_model="rigid"), "load_model"),
    (dict(element_mm=0.0), "element_mm"),
    (dict(pin_diameter_mm=90.0), "pin_diameter_mm"),
    (dict(outer_radius_mm=40.0), "outer_radius_mm"),
    (dict(base_depth_mm=30.0), "base_depth_mm"),
    (dict(yield_mpa=355.0), "pin-contact"),
    (dict(yield_mpa=355.0, load_model="contact", tangent_mpa=210_000.0), "tangent_mpa"),
    (dict(yield_mpa=-1.0, load_model="contact"), "yield_mpa"),
    (dict(yield_mpa=355.0, load_model="contact", travel_substeps=5), "travel_substeps"),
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


def plastic_models(data):
    for run in data["plastic"]["runs"]:
        yield run, PadeyeFe(**GEOMETRY, load_kn=run["load_kn"], element_mm=run["element_mm"], load_model="contact",
                            export_mesh=run["element_mm"] == 1.0 and run["yield_mpa"] == YIELD_MPA,
                            yield_mpa=run["yield_mpa"], tangent_mpa=run["tangent_mpa"],
                            pin_travel_mm=run["pin_travel_mm"], travel_substeps=TRAVEL_SUBSTEPS)


def test_committed_decks_match_the_generator():
    data = results()
    for run in data["runs"]:
        deck = FEA_DIR / run["deck"]
        model = PadeyeFe(**GEOMETRY, load_kn=run["load_kn"], element_mm=run["element_mm"],
                         load_model=run["load_model"],
                         export_mesh=run["load_model"] == "contact" and run["element_mm"] == 1.0
                         and run["code"] == N001)
        assert deck.read_text(encoding="ascii") == apdl_deck(model)
    for run, model in plastic_models(data):
        assert (FEA_DIR / run["deck"]).read_text(encoding="ascii") == apdl_deck(model)
        assert run["deck"] == f"decks/{model.name}.inp"


# ------------------------------------------------------------------ the reader, on synthetic data


def synthetic_record(loads, travel):
    return {"curve_columns": ["load_kn", "pin_uy_mm", "head_uy_mm", "crown_uy_mm", "max_seqv_mpa", "max_epeq",
                              "load_step"],
            "curve": [[p, u, 0.0, 0.0, min(355.0, 0.5 * p), max(0.0, (p - 700.0) / 1e4), 4]
                      for p, u in zip(loads, travel)]}


def test_limit_load_is_the_plateau_and_refuses_a_rising_curve():
    u = np.linspace(0.0, 6.0, 61)
    flat = synthetic_record(list(1450.0 * (1.0 - np.exp(-2.0 * u))), list(u))
    lim = limit_load(flat)
    assert lim["limit_kn"] == pytest.approx(1450.0 * (1.0 - math.exp(-12.0)))
    assert lim["plateau_change"] < PLATEAU_TOLERANCE and lim["plateau_travel_mm"] == pytest.approx(1.0)
    rising = synthetic_record(list(200.0 * u), list(u))
    assert limit_load(rising)["limit_kn"] is None
    short = synthetic_record([0.0, 100.0], [0.0, 0.5])
    assert limit_load(short)["limit_kn"] is None


def test_limit_load_checks_the_whole_window_not_its_two_ends():
    # review round 2, point 3: the load rises 400 kN and falls 400 kN inside the last millimetre
    spike = {"curve": [[0, 0], [1200, 1], [1600, 1.5], [1200, 2]]}
    lim = limit_load(spike)
    assert lim["limit_kn"] is None and lim["plateau_change"] == pytest.approx(0.25)


def test_limit_load_refuses_a_peak_before_the_plateau():
    # flat over the last 1 mm, but the credited peak lies well above that plateau
    softening = {"curve": [[0, 0], [1600, 1], [1300, 3], [1300, 4], [1300, 5]]}
    assert limit_load(softening)["limit_kn"] is None


def test_limit_load_unusual_inputs():
    assert limit_load({"curve": [[0, 0], [1000, 1], [float("nan"), 2], [1000, 3]]})["limit_kn"] is None
    assert limit_load({"curve": []})["limit_kn"] is None
    with pytest.raises(ValueError, match="no curve"):
        limit_load({})
    with pytest.raises(ValueError, match="load and the pin displacement"):
        limit_load({"curve": [[0], [1000]]})  # the displacement column is missing
    ints = {"curve": [[np.int32(0), np.int32(0)], [np.int32(1000), np.int32(1)], [np.int32(1000), np.int32(3)]]}
    assert limit_load(ints)["limit_kn"] == 1000.0


def test_limit_utilisation_refuses_a_missing_limit():
    assert limit_utilisation(np.int32(1500), np.int32(1000), 1.5) == 1.0
    for bad in (float("nan"), 0.0, -1.0):
        with pytest.raises(ValueError):
            limit_utilisation(bad, 925.3, 1.5)
    with pytest.raises(ValueError):
        limit_utilisation(1450.0, float("nan"), 1.5)


def test_fraction_above_interpolates_the_crossings():
    path = [[0.0, 0.0, 0.07], [3.0, 0.0, 0.0], [6.0, 0.0, 0.0], [9.0, 0.0, 0.004]]
    # 0.07 -> 0 crosses 0.002 at 3 x 0.068 / 0.07; 0 -> 0.004 crosses at 6 + 1.5
    assert fraction_above(path, 0.002) == pytest.approx((3.0 * 0.068 / 0.07 + 1.5) / 9.0)
    assert fraction_above([[0, 1, 0.0], [1, 1, 0.0]], 0.002) == 0.0
    with pytest.raises(ValueError):
        fraction_above([[0.0, 0.0, float("nan")], [1.0, 0.0, 0.1]], 0.002)


def test_values_at_a_load_are_interpolated_on_the_rising_branch():
    rec = synthetic_record([0.0, 500.0, 1000.0, 1200.0, 1190.0], [0.0, 0.25, 0.5, 1.0, 2.0])
    assert at_load(rec, 750.0, "pin_uy_mm") == pytest.approx(0.375)
    assert at_load(rec, 1300.0, "pin_uy_mm") is None  # above the peak
    assert at_load(rec, float("nan"), "pin_uy_mm") is None
    # von Mises is 250 MPa at 500 kN and 355 MPa at 1000 kN: 300 MPa is reached in between
    assert first_yield_kn(rec, 300.0) == pytest.approx(500.0 + (300.0 - 250.0) / (355.0 - 250.0) * 500.0)
    assert first_yield_kn(rec, 400.0) is None


BAD_READINGS = (None, math.nan, math.inf, -1, True, np.bool_(False), np.ma.masked,
                np.timedelta64(1, "s"), np.datetime64("2024-01-01"), 1j, "0.1", "bad")


@pytest.mark.parametrize("column", [0, 1])
def test_invalid_load_or_travel_cannot_confirm_an_overload(column):
    for bad in BAD_READINGS:
        record = synthetic_record([0, 1000, 1000], [0, 1, 2])
        record["curve"][0][column] = bad
        assert limit_load(record)["limit_kn"] is None


@pytest.mark.parametrize("bad", BAD_READINGS)
def test_strain_interpolation_needs_valid_loads_and_both_readings(bad):
    rec = synthetic_record([0, 1000], [0, 1])
    rec["curve"][0][5] = bad
    assert at_load(rec, np.int32(500), "max_epeq") is None
    # At the exact sample the adjacent reading is irrelevant. (1000 - 700) / 10000 = 0.03.
    assert at_load(rec, np.int32(1000), "max_epeq") == pytest.approx(0.03)
    rec["curve"][0][5] = np.int32(0)
    assert at_load(rec, bad, "max_epeq") is None
    rec["curve"][0][0] = bad
    assert at_load(rec, 500, "max_epeq") is None


def test_limit_utilisation_is_the_factored_load_over_the_limit():
    assert limit_utilisation(1500.0, 1000.0, 1.5) == 1.0
    assert limit_utilisation(1452.0, 925.3, 1.15) == pytest.approx(925.3 * 1.15 / 1452.0)


def test_plastic_record_is_read_from_the_deck_csv_files(tmp_path):
    rows = {"summary.csv": [[-462500.0, 380.0, 30.0, 20.0, 400.0, -500.0, 100.0, 30.0, 600.0, 0.5]]}
    curve = [[0.5, 1, -500.0, 0.0005, 0.0, 0.0, 5.0, 0.0], [1.9, 2, -462500.0, 0.54, 0.27, 0.39, 380.0, 0.06],
             [3.0, 3, -462500.0, 0.54, 0.27, 0.39, 380.0, 0.06], [4.0, 4, -725000.0, 6.5, 4.5, 6.4, 380.0, 0.8]]
    rows["curve.csv"] = curve
    path_rows = [[0.0, 41.0 + i, float(i), 355.0, 0.01 * i] for i in range(11)]
    rows["ligament_limit.csv"] = path_rows
    rows["net_limit.csv"] = path_rows
    line = [[0.0, 41.0 + i, float(i), 100.0, 50.0, 10.0, 120.0] for i in range(11)]
    for name in ("ligament.csv", "net.csv", "hole.csv"):
        rows[name] = line
    for name, table in rows.items():
        (tmp_path / name).write_text("".join(",".join(f"{v:.10E}" for v in r) + ",\n" for r in table),
                                     encoding="ascii")
    rec = plastic_record(plastic_model(load_kn=925.0), read_run(tmp_path))
    assert rec["curve"][-1][:2] == [1450.0, 6.5] and rec["curve"][1][6] == 2
    assert rec["at_load"] == {"peak_seqv_mpa": 380.0, "max_epeq": 0.06}
    assert rec["reaction_error"] == 0.0 and rec["nodes"] == 100
    assert len(rec["ligament_at_end"]) == 3  # every fifth path point


# ------------------------------------------------------------------ the committed solve


def test_results_hold_a_flat_plastic_ladder_with_balanced_reactions():
    block = results()["plastic"]
    assert block["ladder_mm"] == [4.0, 2.0, 1.0] and block["yield_mpa"] == YIELD_MPA
    for run in block["runs"]:
        assert run["errors"] == 0 and run["program"].startswith("Ansys Mechanical")
        assert run["reaction_error"] < 1e-6  # the force step ends exactly at the N001 load
        assert limit_load(run)["limit_kn"] is not None  # every curve reaches a plateau
    ladder = sorted((r for r in block["runs"] if r["tangent_mpa"] == TANGENT_MPA and r["yield_mpa"] == YIELD_MPA),
                    key=lambda r: -r["element_mm"])
    limits = [limit_load(r)["limit_kn"] for r in ladder]
    assert [r["element_mm"] for r in ladder] == [4.0, 2.0, 1.0]
    assert change(limits)[-1] < 0.01  # 2 mm to 1 mm under 1 %
    zero = next(r for r in block["runs"] if r["tangent_mpa"] == 0.0)
    assert limit_load(zero)["limit_kn"] == pytest.approx(limits[1], rel=0.01)  # hardening is not the plateau
    su = next(r for r in block["runs"] if r["yield_mpa"] == YIELD_15S_SU_MPA)
    # a small-displacement, near-perfectly-plastic limit load scales with the yield stress
    assert limit_load(su)["limit_kn"] / limits[-1] == pytest.approx(YIELD_15S_SU_MPA / YIELD_MPA, rel=0.02)


def test_report_parts_fill_the_fea_column_with_evidence():
    result = code_sensitivity("lifting_padeye", PADEYE, N001)
    data = results()
    parts = report_parts(data, result, b"\x89PNG")
    assert any(fig.png for fig in parts["fea_detail"].plastic_figures)
    solved = [r for r in parts["fea"] if r.established]
    # per code: 5.2.3 at 1.5S = fy and at 1.5S = 1.5 Su/2.4, the code-factor reading, the 5.2.2 and peak screens
    assert len(solved) == 10
    assert all("batch MAPDL" in r.evidence and "SHA-256" in r.evidence for r in solved)
    # review round 2, point 1: the FEA ratios are conditional comparisons, with no code verdict
    assert all(r.verdict is None for r in solved)
    ratio_rows = [r for r in solved if "5.2.3 format" in r.basis]
    assert len(ratio_rows) == 4 and all("no code verdict" in r.acceptance for r in ratio_rows)
    unsolved = [r for r in parts["fea"] if r.kind == FEA and not r.established]
    assert unsolved and all("not a 5.2.3 check" in r.status for r in unsolved)
    assert not any("5.2.3" in r.basis for r in unsolved)
    fine = next(r for r in data["plastic"]["runs"] if r["element_mm"] == 1.0 and r["yield_mpa"] == YIELD_MPA)
    pl = limit_load(fine)["limit_kn"]
    design = {r["code"]: r["steps"]["design load"]["value"] for r in result["codes"] if r["available"]}
    row = next(r for r in ratio_rows if "1.5S = fy" in r.basis and "N001" in r.method)
    assert row.value == pytest.approx(1.5 * design[N001] / pl)
    # review round 2, point 4: the 293.75 MPa run has one mesh and its largest load is below the 2.7-3 load
    su_rows = [r for r in ratio_rows if "Su/2.4" in r.basis]
    assert len(su_rows) == 2
    assert all("mesh change not verified" in r.evidence and "ladder change" not in r.evidence for r in su_rows)
    su_273 = next(r for r in su_rows if "2.7-3" in r.method)
    assert "no reading at that load" in su_273.method and "rising branch" not in su_273.method
    assert all("ladder change 2 mm to 1 mm" in r.evidence for r in ratio_rows if r not in su_rows)
    doc = render_report(result, revision="r4", improvements=IMPROVEMENTS, **parts)
    assert doc.index("<svg") < doc.index('class="capacity"')  # sketch on page 1
    for anchor in ('id="fea-comparison"', 'id="fea-convergence"', 'id="fea-plastic"', 'id="curve-title"',
                   'id="spread-title"'):
        assert anchor in doc
    assert "conditional comparison (no code verdict)" in doc and f"limit load of {pl:.0f} kN" in doc
    assert "FEA capacity, now established" not in doc and "the same verdicts as the codes" not in doc
    # review round 2, point 5: sampled net-section maximum, labelled count and interpolated share
    assert "below 0.4 %" not in doc and "net section beside the hole is 0.43 %" in doc
    assert "9 of 21 sampled points" in doc and "about 41 % of the length" in doc
    # review round 2, point 2: the 568 MPa point is where Su/2.4 starts to govern, not where U = 1
    assert "only when" not in doc and "near Su = 543 MPa" in doc and "1370 kN" in doc
    assert "Limits of the FE model" in doc and "not established until" not in doc
    assert "Continual improvement" in doc and "FE input (solved)" in doc


def test_spread_chart_marks_the_limit_and_the_failures():
    svg = spread_svg([("N001 code", 0.8637, "code"), ("2.7-3 code", 1.4358, "code"), ("FEA", 0.956, "FEA")], "t")
    assert svg.startswith("<svg") and svg.endswith("</svg>")
    assert "limit 1.0" in svg and "1.436 FAIL" in svg and "0.864<" in svg and svg.count("FAIL") == 1
    # review round 2, point 6: an FEA comparison bar above 1.0 shows its value alone
    svg = spread_svg([("2.7-3 code", 1.4358, "code"), ("2.7-3 FEA, code factor", 1.0213, "FEA")], "t")
    assert "1.436 FAIL" in svg and "1.021 FAIL" not in svg and "1.021<" in svg


def test_curve_marks_the_limit_load_and_the_design_loads():
    u = np.linspace(0.0, 6.0, 61)
    rec = synthetic_record(list(1450.0 * (1.0 - np.exp(-2.0 * u))), list(u))
    svg = curve_svg(rec, limit_load(rec), [("N001", 925.3), ("2.7-3", 1260.5)], 1.5)
    assert "limit load 1450 kN" in svg and "N001 design load 925.3 kN" in svg
    assert "1.5 x 2.7-3 load = 1891 kN" in svg and "<polyline" in svg


def visible_text(doc):
    """Page text a reader sees: no embedded picture data, no solver deck, no markup."""
    doc = re.sub(r"<pre>.*?</pre>", "", doc, flags=re.S)
    doc = re.sub(r"<svg.*?</svg>", "", doc, flags=re.S)
    doc = re.sub(r"<img [^>]*>", "", doc)
    return re.sub(r"<[^>]+>", " ", doc)


def test_committed_page_quotes_the_results_in_the_number_style():
    data = results()
    doc = (ROOT / "docs/domains/lifting/code-spread-40t.html").read_text(encoding="utf-8")
    fine = next(r for r in data["plastic"]["runs"] if r["element_mm"] == 1.0 and r["yield_mpa"] == YIELD_MPA)
    assert "Calculation report r5" in doc
    assert f"limit load of {limit_load(fine)['limit_kn']:.0f} kN" in doc
    text = visible_text(doc)
    assert not re.findall(r"\d\.\d{6,}", text), "raw floats in the page"
    assert "2.294427190999916" not in doc and "1260.4665216477138" not in doc
    assert "1.021 FAIL" not in doc and "0.956 PASS" not in doc and "1.302 FAIL" not in doc


# Owner review of r2 (23 Dec 2026): "The number of decimals are not following our ecosystem style".
# fleet-ops reporting/WRITING.md section 8: at most 4 significant figures; inputs keep their own precision.
OWN_PRECISION = {"50.000"}  # the plate thickness input, printed to three decimals by the template


def over_four_significant_figures(text):
    """Decimal numbers in reader text with more than 4 significant figures; whole numbers keep their digits."""
    text = re.sub(r"\b[0-9a-f]{10,64}\b", " ", text)  # SHA-256 and blob ids are names, not values
    found = re.findall(r"(?<![\w.])-?\d+\.\d+(?![\d.])", text)
    return sorted({t for t in found if t not in OWN_PRECISION and len(t.lstrip("-").replace(".", "").lstrip("0")) > 4})


def test_over_four_significant_figures_reads_decimals_only():
    assert over_four_significant_figures("0.86366 and 1451.91 kN, 0.8637, 1452 kN, 0.000 %, 5.2.2, EN 10025-2, "
                                         "t = 50.000 mm, 2064418, 0.0012345") == ["0.0012345", "0.86366", "1451.91"]


def test_committed_page_numbers_have_at_most_four_significant_figures():
    text = visible_text((ROOT / "docs/domains/lifting/code-spread-40t.html").read_text(encoding="utf-8"))
    long = over_four_significant_figures(text)
    assert not long, f"{len(long)} numbers over 4 significant figures: {long[:15]}"


def test_template_doc_does_not_claim_a_code_pass_or_a_568_mpa_threshold():
    doc = (ROOT / "docs/domains/reporting/calculation-report-template.md").read_text(encoding="utf-8")
    assert "only when Su" not in doc and "0.956 PASS" not in doc
    assert "543 MPa" in doc and "335 MPa" in doc


def test_committed_pictures_are_small():
    assert (FEA_DIR / "contour.png").stat().st_size < 200_000
    doc = (ROOT / "docs/domains/lifting/code-spread-40t.html").read_text(encoding="utf-8")
    for svg in re.findall(r"<svg.*?</svg>", doc, flags=re.S):
        assert len(svg.encode("utf-8")) < 200_000


# review round 3, point 1: the curves end at their first maximum, so no text may say the pin went past it
PAST_PEAK = ("past the largest load", "past collapse", "past the limit load", "shears out between them",
             "head above the hole shears out", "until the head shears out", "on the limit-load plateau",
             "shearing out", "the curve ends at its largest load; no step past a peak")


def test_reported_curves_end_at_their_largest_load():
    for run in results()["plastic"]["runs"]:
        if run["element_mm"] == 1.0:
            loads = [p[0] for p in run["curve"]]
            assert loads.index(max(loads)) == len(loads) - 1


def test_report_does_not_claim_a_step_past_the_peak():
    result = code_sensitivity("lifting_padeye", PADEYE, N001)
    parts = report_parts(results(), result, b"\x89PNG")
    doc = render_report(result, revision="r4", improvements=IMPROVEMENTS, **parts)
    committed = (ROOT / "docs/domains/lifting/code-spread-40t.html").read_text(encoding="utf-8")
    template = (ROOT / "docs/domains/reporting/calculation-report-template.md").read_text(encoding="utf-8")
    changelog = (ROOT / "changelog.d/padeye-fea-r4.md").read_text(encoding="utf-8")
    for text in (visible_text(doc), visible_text(committed), template, changelog):
        assert not [p for p in PAST_PEAK if p in text]
    assert "pin driven a further 6 mm and the load flattened" in doc
    assert "model interpretation" in doc and "model interpretation" in template
    assert "P_L 1451.91 kN at 355 MPa" in template and "Class 2" in template and "Class 2" in doc


def test_end_at_maximum_claim_is_scoped_to_the_two_1mm_runs():
    """Review round 4, point 1: both 1 mm curves end at their maximum; the 2 mm zero-tangent check
    peaks at 5.78334 mm (1444.76 kN) and ends at 6.58334 mm (1444.15 kN), still flat."""
    zero = next(r for r in results()["plastic"]["runs"] if r["tangent_mpa"] == 0.0)
    loads = [p[0] for p in zero["curve"]]
    assert loads.index(max(loads)) + 1 == 145 and len(loads) == 165
    assert limit_load(zero)["limit_kn"] == max(loads)
    result = code_sensitivity("lifting_padeye", PADEYE, N001)
    doc = visible_text(render_report(result, revision="r4", improvements=IMPROVEMENTS,
                                     **report_parts(results(), result, b"\x89PNG")))
    assert "the two 1 mm curves end at their largest load" in doc
    assert ("the 2 mm zero-tangent check peaks at 1445 kN at 5.78 mm and ends 0.80 mm later "
            "0.04 % lower, within the flatness test") in doc
    assert "two 1 mm curves end at their largest load" in (ROOT / "src/digitalmodel/code_sensitivity/"
                                                            "padeye_fea.py").read_text(encoding="utf-8")


def test_page_one_mechanism_is_a_suggestion_not_a_record():
    """Review round 4, point 2: page 1 says the strain pattern suggests incipient shear-out."""
    result = code_sensitivity("lifting_padeye", PADEYE, N001)
    parts = report_parts(results(), result, b"\x89PNG")
    assert "the strain pattern suggests incipient shear-out" in parts["fea_detail"].headline
    committed = (ROOT / "docs/domains/lifting/code-spread-40t.html").read_text(encoding="utf-8")
    assert committed.count("the strain pattern suggests incipient shear-out") == 2
    assert "shearing out" not in committed


@pytest.mark.parametrize("travel", [float("nan"), None, 0.0, -1.0, "6"])
def test_each_run_needs_a_finite_pin_travel(travel):
    """Review round 4 note: one bad run (the 293.75 MPa one, last) is refused, not printed as 'nan mm'."""
    result = code_sensitivity("lifting_padeye", PADEYE, N001)
    data = json.loads(json.dumps(results()))
    if travel is None:
        del data["plastic"]["runs"][-1]["pin_travel_mm"]
    else:
        data["plastic"]["runs"][-1]["pin_travel_mm"] = travel
    with pytest.raises(ValueError, match="pin_travel_mm"):
        report_parts(data, result)


def test_committed_contour_titles_name_the_drawn_level():
    """Review round 3, point 2: the picture says 354 MPa, the level drawn, as the caption does."""
    from PIL import Image

    with Image.open(FEA_DIR / "contour.png") as image:
        titles = image.text.get("Title", "")
    assert "white line: 354 MPa (yield 355 MPa less 1 MPa)" in titles
    assert "white line: yield 355 MPa" not in titles and "plateau" not in titles


@pytest.mark.parametrize("travel", [np.int32(6), np.float32(6.0), np.int64(6)])
def test_method_text_takes_numpy_pin_travel(travel):
    result = code_sensitivity("lifting_padeye", PADEYE, N001)
    data = json.loads(json.dumps(results()))
    for run in data["plastic"]["runs"]:
        run["pin_travel_mm"] = travel
    rows = [r for r in report_parts(data, result)["fea"] if "5.2.3 format" in r.basis]
    assert len(rows) == 4 and all("pin driven a further 6 mm and the load flattened" in r.method for r in rows)


@pytest.mark.parametrize("travel", [float("nan"), None])
def test_report_refuses_a_record_without_a_finite_pin_travel(travel):
    """No 'nan mm' in the text: a record without a usable pin travel is refused, not reported."""
    result = code_sensitivity("lifting_padeye", PADEYE, N001)
    data = json.loads(json.dumps(results()))
    for run in data["plastic"]["runs"]:
        if travel is None:
            del run["pin_travel_mm"]
        else:
            run["pin_travel_mm"] = travel
    with pytest.raises((KeyError, ValueError)):
        report_parts(data, result)


def test_end_at_maximum_claim_is_not_exclusive_and_every_endpoint_is_pinned():
    """Review round 5, point 1: four of the five curves end at their largest load, so no text may say
    "only" the 1 mm curves do; the zero-tangent check is the one curve that ends below its maximum."""
    ends = {(r["element_mm"], r["tangent_mpa"], r["yield_mpa"]):
            ([p[0] for p in r["curve"]].index(max(p[0] for p in r["curve"])) + 1, len(r["curve"]),
             r["curve"][-1][0] == max(p[0] for p in r["curve"]))
            for r in results()["plastic"]["runs"]}
    assert ends == {(4.0, 21.0, 355.0): (165, 165, True), (2.0, 21.0, 355.0): (163, 165, True),
                    (1.0, 21.0, 355.0): (165, 165, True), (2.0, 0.0, 355.0): (145, 165, False),
                    (1.0, 21.0, 293.75): (167, 167, True)}
    template = (ROOT / "docs/domains/reporting/calculation-report-template.md").read_text(encoding="utf-8")
    committed = visible_text((ROOT / "docs/domains/lifting/code-spread-40t.html").read_text(encoding="utf-8"))
    module = (ROOT / "src/digitalmodel/code_sensitivity/padeye_fea.py").read_text(encoding="utf-8")
    for text in (template, committed, module):
        assert "nly the two 1 mm curves" not in text and "nly the 1 mm curves" not in text
        assert "the curve the two 1 mm curves" not in text
    assert "Both 1 mm curves end at their largest load" in template
    assert "(the two 1 mm curves end at their largest load" in committed


def test_plastic_ladder_must_match_case_yield():
    case = code_sensitivity("lifting_padeye", dict(PADEYE, yield_strength_mpa=275), N001)
    with pytest.raises(ValueError, match="yield"):
        report_parts(results(), case)


@pytest.mark.parametrize("include_su", [False, True])
def test_su_comparison_uses_only_the_470_mpa_case(include_su):
    data = results()
    runs = data["plastic"]["runs"]
    su = runs.pop()
    assert su["yield_mpa"] == 1.5 * 470 / 2.4
    runs.append(dict(su, yield_mpa=335))
    if include_su:
        runs.append(su)
    parts = report_parts(data, code_sensitivity("lifting_padeye", PADEYE, N001))
    rows = [r for r in parts["fea"] if "1.5 Su/2.4" in r.basis]
    assert len(rows) == (2 if include_su else 0)
    assert all("293.8 MPa" in r.basis for r in rows)


def two_sling_case(mass):
    inputs = dict(PADEYE, gross_mass_t=mass, num_slings=2, skew_load_factor=1.1,
                  most_loaded_share=0.75, sling_angle_deg=60)
    return code_sensitivity("lifting_padeye", inputs, N001)


def test_yield_cap_prevents_tensile_strength_crossover():
    case = two_sling_case(30)
    load = case["codes"][0]["steps"]["design load"]["value"]
    assert load == pytest.approx(1195.232, abs=0.001)
    # Saved 1 mm limit 1451.91 kN. At Su = 2.4 * 355 / 1.5, U = 1.5 * load / 1451.91.
    limits = " ".join(report_parts(results(), case)["fea_detail"].limits)
    assert "568 MPa" in limits and "1.235" in limits
    assert "near Su =" not in limits and "yield cap" in limits


def test_no_strain_trend_above_all_mesh_maxima():
    case = two_sling_case(50)
    assert case["codes"][0]["steps"]["design load"]["value"] == pytest.approx(1851.335, abs=0.001)
    detail = report_parts(results(), case)["fea_detail"]
    assert all(row[-2] == "above the largest load" for row in detail.plastic[1:4])
    text = " ".join(detail.findings + detail.limits)
    assert "grow" not in text and "strain trend is not established" in text


def test_strain_growth_needs_increasing_readings():
    data = results()
    case = code_sensitivity("lifting_padeye", PADEYE, N001)
    assert "it grows" in " ".join(report_parts(data, case)["fea_detail"].findings)
    for run in data["plastic"]["runs"]:
        run["at_load"]["max_epeq"] = 0.05
    detail = report_parts(data, case)["fea_detail"]
    assert "grow" not in " ".join(detail.findings + detail.limits)
    strain = next(row for row in detail.comparison if row[0] == "Plastic strain at the design load")
    assert "grow" not in strain[2]


@pytest.mark.parametrize("bad", BAD_READINGS)
def test_invalid_saved_strain_uses_the_fine_mesh_curve_in_both_tables(bad):
    data = results()
    data["plastic"]["runs"][2]["at_load"]["max_epeq"] = bad
    case = code_sensitivity("lifting_padeye", PADEYE, N001)
    detail = report_parts(data, case)["fea_detail"]
    # 1 mm curve in results.json, adjacent samples at 925.268 and 971.581 kN.
    load = case["codes"][0]["steps"]["design load"]["value"]
    strain = 0.154206 + (load - 925.268) / (971.581 - 925.268) * (0.176846 - 0.154206)
    assert f"{100 * strain:.1f} %" == detail.plastic[3][-2] == "15.4 %"
    assert "largest plastic strain 15.4 %" in detail.comparison[5][2]
    assert "4.7 %, 8.8 %, 15.4 %" in " ".join(detail.findings)


@pytest.mark.parametrize("keep_header", [True, False])
def test_missing_strain_column_is_not_an_overload(keep_header):
    data = results()
    for run in data["plastic"]["runs"]:
        run["at_load"]["max_epeq"] = None
        index = run["curve_columns"].index("max_epeq")
        if not keep_header:
            del run["curve_columns"][index]
        for sample in run["curve"]:
            del sample[index]
    case = code_sensitivity("lifting_padeye", PADEYE, N001)
    detail = report_parts(data, case)["fea_detail"]
    assert all("not established" in detail.comparison[5][i] for i in (2, 4))
    assert all(row[-2] == "not established" for row in detail.plastic[1:])
    assert "grow" not in " ".join(detail.findings + detail.limits)


def test_missing_saved_field_uses_curve_and_preserves_valid_zero():
    data = results()
    fine = data["plastic"]["runs"][2]
    del fine["at_load"]["max_epeq"]
    case = code_sensitivity("lifting_padeye", PADEYE, N001)
    assert "15.4 %" in report_parts(data, case)["fea_detail"].comparison[5][2]
    fine["at_load"]["max_epeq"] = np.int32(0)
    detail = report_parts(data, case)["fea_detail"]
    assert detail.plastic[3][-2] == "0.0 %"
    assert "grow" not in detail.comparison[5][2]


@pytest.mark.parametrize("field", ["yield_mpa", "tangent_mpa", "element_mm", "pin_travel_mm", "load_kn"])
def test_invalid_mesh_properties_cannot_change_the_strain_ladder(field):
    data = results()
    case = two_sling_case(50)  # Validate every mesh even when the load exceeds all peaks.
    for bad in BAD_READINGS:
        data["plastic"]["runs"][1][field] = bad
        with pytest.raises((TypeError, ValueError), match=field):
            report_parts(data, case)


def test_report_rejects_non_bytes_contour():
    case = code_sensitivity("lifting_padeye", PADEYE, N001)
    with pytest.raises(TypeError, match="contour_png"):
        report_parts(results(), case, True)


@pytest.mark.parametrize("step", ["design load", "allowable stress"])
def test_padeye_report_requires_positive_code_inputs(step):
    case = code_sensitivity("lifting_padeye", PADEYE, N001)
    for bad in (*BAD_READINGS, 0):
        case["codes"][0]["steps"][step]["value"] = bad
        with pytest.raises((TypeError, ValueError), match=step):
            report_parts(results(), case)


def test_unavailable_strain_is_distinct_from_exceeding_the_peak():
    data = results()
    fine = data["plastic"]["runs"][2]
    del fine["at_load"]
    fine["curve"][15][5] = math.nan  # upper bracket of the N001 load only
    case = code_sensitivity("lifting_padeye", PADEYE, N001)
    detail = report_parts(data, case)["fea_detail"]
    assert "not established" in detail.comparison[5][2]
    assert detail.plastic[3][-2] == "not established"
    assert "grow" not in " ".join(detail.findings + detail.limits)
    assert "largest plastic strain" in detail.comparison[5][4]
    # The final 1 mm sample is still evidence at the peak, but not beyond it.
    design = case["codes"][0]["steps"]["design load"]
    design["value"] = fine["curve"][0][0] / 2
    assert "not established" in report_parts(data, case)["fea_detail"].comparison[5][2]
    design["value"] = fine["curve"][-1][0]
    assert "87.3 %" in report_parts(data, case)["fea_detail"].comparison[5][2]
    design["value"] = math.nextafter(design["value"], math.inf)
    detail = report_parts(data, case)["fea_detail"]
    assert detail.comparison[5][2] == "above the limit load"
    assert detail.plastic[3][-2] == "above the largest load"


def test_findings_follow_the_load_and_pin_use():
    case = code_sensitivity("lifting_padeye", dict(PADEYE, gross_mass_t=20, padeye_use="pin_rotates"), N001)
    assert case["codes"][1]["value"] == pytest.approx(0.83383, abs=1e-5)
    detail = report_parts(results(), case)["fea_detail"]
    text = " ".join(detail.findings)
    assert "2.7-3" in text and "PASS" in text and "fails on bearing" not in text
    assert "beta = 1.0" in text
    assert "does not bring" not in " ".join(detail.limits)


@pytest.mark.parametrize("key", ["pm_mpa", "pm_pb_mpa"])
@pytest.mark.parametrize("line", ["net", "tearout"])
def test_incomplete_section_has_no_governing_ratio(line, key):
    run = {name: dict(pm_mpa=100., pm_pb_mpa=120.) for name in ("net", "tearout")}
    for bad in (math.nan, -1.):
        run[line][key] = bad
        with pytest.raises(ValueError):
            section_utilisation(run, 200.)


def test_zero_stress_limit_is_invalid():
    line = dict(pm_mpa=100., pm_pb_mpa=120.)
    with pytest.raises(ValueError):
        section_utilisation(dict(net=line, tearout=line), 0.)


@pytest.mark.parametrize("load,factor", [(-800, 1.5), (800, False), (800, 0)])
def test_invalid_load_ratios(load, factor):
    with pytest.raises((ValueError, TypeError)):
        limit_utilisation(1000, load, factor)
    assert limit_utilisation(1000, 800, 1.5) == 1.2


@pytest.mark.parametrize("path,threshold", [
    ([[0, .004], [10, .004]], math.nan), ([[0], [10]], .002),
    ([[0, .004], [10, .004], [2, 0], [5, 0]], .002), ([[0, 1], [0, 1], [1, 1]], .002)])
def test_invalid_strain_paths(path, threshold):
    with pytest.raises(ValueError):
        fraction_above(path, threshold)


def test_strain_path_rejects_a_fully_masked_column():
    path = np.array([[0, 0], [2, 2]], dtype=np.int32)
    with pytest.raises(ValueError, match="path"):
        fraction_above(np.ma.array(path, mask=[[False, True], [False, True]]), np.int32(1))
    assert fraction_above(path, np.int32(1)) == 0.5


@pytest.mark.parametrize("change", [dict(yield_mpa=True), dict(base_depth_mm=math.nan),
                                    dict(poisson=.6), dict(poisson=-1), dict(travel_substeps=10.5),
                                    dict(tangent_mpa=False), dict(pin_travel_mm=math.inf)])
def test_no_deck_for_invalid_properties(change):
    with pytest.raises((ValueError, TypeError)):
        PadeyeFe(50, 80, 82, 100, 800, 1, "contact", **{"yield_mpa": 355, **change})


def test_rising_intermediate_curve_cannot_establish_mesh_change():
    data = results()
    run = data["plastic"]["runs"][1]
    assert run["element_mm"] == 2
    run["curve"] = synthetic_record([0., 1000., 1400., 1450.], [0., 1., 2., 3.])["curve"]
    assert limit_load(run)["limit_kn"] is None
    with pytest.raises(ValueError, match="mesh"):
        report_parts(data, code_sensitivity("lifting_padeye", PADEYE, N001))


def test_solution_evidence_for_another_file_does_not_certify_prepared_input():
    case = code_sensitivity("lifting_padeye", PADEYE, N001)
    parts = report_parts(results(), case)
    del parts["preparation"]  # automatically prepared screening deck differs from the solved deck
    doc = render_report(case, **parts)
    assert "Prepared FE input (not solved)" in doc
    assert "was solved for the values above" not in doc


def test_load_specific_results_need_the_solved_load():
    # second reader, round 2, point 1: the saved 40 t decks were solved at 925.291 kN (N001) and
    # 1260.467 kN (2.7-3); a 20 t rotating-pin case has N001 516.936 kN and 2.7-3 731.998 kN
    case = code_sensitivity("lifting_padeye", dict(PADEYE, gross_mass_t=20, padeye_use="pin_rotates"), N001)
    design = {r["code"]: r["steps"]["design load"]["value"] for r in case["codes"] if r["available"]}
    assert design[N001] == pytest.approx(516.936, abs=1e-3)
    parts = report_parts(results(), case)
    screens = [r for r in parts["fea"] if r.kind == FEA and ("5.2.2 format" in r.basis
                                                              or r.basis.startswith("Screen only"))]
    assert len(screens) == 4 and not any(r.established for r in screens)
    assert all("solved at" in r.status for r in screens)
    assert any("925.3 kN" in r.status for r in screens) and any("1260.5 kN" in r.status for r in screens)
    load_line = next(a for a in parts["preparation"].assumptions if a.startswith("Load:"))
    assert "925.3 kN" in load_line and "516.9 kN" in load_line and "not this case's" in load_line
    text = " ".join(parts["fea_detail"].findings)
    assert "MPa at the N001 load" not in text and "solved load 925.3 kN" in text
    comparison = {row[0]: row for row in parts["fea_detail"].comparison}
    for name in ("Bearing at the hole", "Tear-out above the hole", "Net section beside the hole",
                 "Peak stress in the plate"):
        assert all("not solved at this load" in comparison[name][i] for i in (2, 4))
    assert "925.3 kN" in parts["fea_detail"].convergence_caption
    assert "at the solved load" in parts["fea_detail"].plastic[0][-1]
    doc = render_report(case, **parts)
    assert "925.3 kN by force" in doc


def test_saved_contour_and_methods_follow_the_solved_load():
    case = code_sensitivity("lifting_padeye", dict(PADEYE, gross_mass_t=20, padeye_use="pin_rotates"), N001)
    parts = report_parts(results(), case, (FEA_DIR / "contour.png").read_bytes())
    # The half deck applies 462645.713 N, so the saved stress field is at
    # 2 * 462645.713 / 1000 = 925.291426 kN, above this case's 516.936 kN.
    detail = parts["fea_detail"]
    assert not any(fig.png for fig in detail.plastic_figures)
    assert "the N001 load is applied by force" not in detail.method
    assert "925.3 kN" in detail.method and "516.9 kN" in detail.method
    assert "pin contact at each code's load" not in detail.method
    screens = [r for r in parts["fea"] if "5.2.2 format" in r.basis]
    assert len(screens) == 2
    assert all("solved load" in r.method for r in screens)
    assert "von Mises at the N001 design load" not in render_report(case, **parts)


def test_matching_load_keeps_the_load_specific_results():
    parts = report_parts(results(), code_sensitivity("lifting_padeye", PADEYE, N001))
    screens = [r for r in parts["fea"] if r.kind == FEA and "5.2.2 format" in r.basis]
    assert len(screens) == 2 and all(r.established for r in screens)
    load_line = next(a for a in parts["preparation"].assumptions if a.startswith("Load:"))
    assert load_line.startswith("Load: the N001 design load 925.3 kN by force")


@pytest.mark.parametrize("load", [math.nan, None, True, np.bool_(True), np.timedelta64(925, "s"), -925., "925", "drop"])
def test_solved_load_must_be_a_positive_real(load):
    data = results()
    run = next(r for r in data["runs"] if r["code"] == N001 and r["load_model"] == "contact" and r["element_mm"] == 1)
    if isinstance(load, str) and load == "drop":
        del run["load_kn"]
    else:
        run["load_kn"] = load
    with pytest.raises((ValueError, TypeError)):
        report_parts(data, code_sensitivity("lifting_padeye", PADEYE, N001))


def test_narrow_integer_solved_load_is_compared_as_a_number():
    data = results()
    for run in data["runs"]:
        run["load_kn"] = np.int32(round(run["load_kn"]))  # 925 kN and 1260 kN, not the design loads
    parts = report_parts(data, code_sensitivity("lifting_padeye", PADEYE, N001))
    screens = [r for r in parts["fea"] if r.kind == FEA and "5.2.2 format" in r.basis]
    assert screens and all(not r.established and "solved at 925.0 kN" in r.status for r in screens[:1])
