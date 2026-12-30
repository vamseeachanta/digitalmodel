"""SACS2OrcaFlex matched case (#6070): tripod sacinp vs converted OrcaFlex data.

The data checks of the committed files always run. The converter re-run
skips unless SACS2ORCAFLEX_SCRIPT names a local copy of SACS2OrcaFlex.py
(github.com/Maurina98/SACS2OrcaFlex, commit 2978783b). The PyNite frame
analysis skips without PyNiteFEA.
"""

import json
import math
import os
import shutil
import subprocess
import sys
from pathlib import Path

import pytest
import yaml

import numpy as np

from digitalmodel.orcaflex.sacs_input import SacsInputError, parse_sacinp
from digitalmodel.orcaflex.sacs_matched_case import (
    all_passed,
    check_converted_model,
    converted_line_mass_t,
    load_orcaflex_yml,
    tally,
)

CASE = Path(__file__).resolve().parents[2] / "src/digitalmodel/orcaflex/data/sacs_examples/tripod_test"
SACINP = CASE / "sacinp.tripod_test"
YML = CASE / "tripod_test.yml"


def test_reader_matches_hand_values():
    model = parse_sacinp(SACINP)
    assert len(model.joints) == 6 and len(model.members) == 9 and len(model.plates) == 1
    # LEG tube OD 1.200 m, WT 0.035 m: A = pi/4 (1.2^2 - 1.13^2)
    leg = model.groups["LEG"]
    assert leg.section["A"] == pytest.approx(math.pi / 4 * (1.2**2 - 1.13**2))
    # leg 101-201: dx -7.5 m, dz 57 m
    assert model.member_length(model.members[0]) == pytest.approx(math.hypot(7.5, 57.0))
    # offset brace 201-202 is 1.2 m shorter than joint to joint (2 x 60 cm)
    brace = model.find_member("201", "202")
    joint_len = math.dist(model.joints["201"], model.joints["202"])
    assert model.member_length(brace) == pytest.approx(joint_len - 1.2, abs=1e-4)
    # triangular plate: area of the leg-top triangle x 25 mm x 7.849 t/m3
    sw = model.self_weight()
    assert sw["plate_mass_t"] == pytest.approx(model.plate_area_m2(model.plates[0]) * 0.025 * 7.849)
    assert sw["mass_t"] == pytest.approx(210.65406720, abs=1e-8)
    assert model.load_resultant("1")[0] == pytest.approx((0.0, 0.0, -1500.0))
    # 0.5 kN/m over base brace 101-102
    base = math.dist(model.joints["101"], model.joints["102"])
    assert model.load_resultant("2")[0][2] == pytest.approx(-0.5 * base)
    assert model.load_resultant("3")[0] == pytest.approx((120.0, 0.0, 0.0))


EXPECTED_TALLY = {"passed": 25, "failed": 0, "unsupported": 2}


def test_committed_conversion_matches_sacinp():
    checks = check_converted_model(SACINP, YML)
    failed = [c for c in checks if c.status == "failed"]
    assert not failed, failed
    assert tally(checks) == EXPECTED_TALLY
    # an unsupported check is not a pass: the conversion is not fully covered
    assert not all_passed(checks)


def test_converted_line_mass_equals_member_mass():
    doc = load_orcaflex_yml(YML)
    assert converted_line_mass_t(doc) == pytest.approx(parse_sacinp(SACINP).self_weight()["member_mass_t"],
                                                       rel=1e-6)


def test_horizontal_loads_are_unsupported_not_passed():
    # 3 x 40 kN = 120 kN in +X; the converted model carries none of it
    gap = [c for c in check_converted_model(SACINP, YML) if c.name.startswith("horizontal")]
    assert len(gap) == 1 and gap[0].expected == 120.0 and gap[0].actual == 0.0
    assert gap[0].status == "unsupported" and not gap[0].passed


def test_doubled_wind_is_still_reported_missing(tmp_path):
    # 3 x 80 kN = 240 kN missing
    sacinp = tmp_path / "s.sacinp"
    sacinp.write_text(SACINP.read_text().replace("40.00  0.000  0.000", "80.00  0.000  0.000"))
    (gap,) = [c for c in check_converted_model(sacinp, YML) if c.name.startswith("horizontal")]
    assert gap.expected == 240.0 and gap.status == "unsupported"
    assert not all_passed(check_converted_model(sacinp, YML))


def test_water_depth_gap_is_visible():
    # LDOPT: mudline -45 m, depth 45 m; the converter template writes WaterDepth 100 m
    (depth,) = [c for c in check_converted_model(SACINP, YML) if c.name.startswith("water depth")]
    assert depth.expected == 45.0 and depth.actual == 100.0 and depth.status == "unsupported"


def _edited_yml(tmp_path, edit):
    doc = load_orcaflex_yml(YML)
    edit(doc)
    path = tmp_path / "edited.yml"
    path.write_text(yaml.safe_dump(doc, sort_keys=False))
    return path


def _buoy(doc, name):
    return next(b for b in doc["6DBuoys"] if b["Name"] == name)


def test_moved_reference_buoy_moves_every_line(tmp_path):
    # children are placed relative to the COG buoy: line 101-201 end A goes from x 14 to 24 m
    path = _edited_yml(tmp_path, lambda d: _buoy(d, "COG").update(InitialPosition=[10.0, 0.0, 0.0]))
    checks = {c.name: c for c in check_converted_model(SACINP, path)}
    ends = checks["line end positions vs joints + offsets (max error, m)"]
    assert ends.status == "failed" and ends.actual == pytest.approx(10.0)
    assert checks["bounding box (m)"].status == "failed"


def test_rotated_reference_buoy_is_refused(tmp_path):
    path = _edited_yml(tmp_path, lambda d: _buoy(d, "COG").update(InitialAttitude=[0, 0, 30]))
    checks = check_converted_model(SACINP, path)
    assert any(c.name.startswith("reference buoy") and c.status == "failed" for c in checks)


def test_unknown_parent_connection_fails(tmp_path):
    def edit(doc):
        doc["Lines"][0]["Connection, ConnectionX, ConnectionY, ConnectionZ, ConnectionAzimuth, "
                        "ConnectionDeclination, ConnectionGamma, ConnectionReleaseStage, "
                        "ConnectionzRelativeTo"][0][0] = "Nowhere"
    checks = check_converted_model(SACINP, _edited_yml(tmp_path, edit))
    assert any(c.name.startswith("parent connections") and c.status == "failed" for c in checks)


def test_misplaced_load_buoys_fail_one_by_one(tmp_path):
    def edit(doc):
        for name in ("TOPS_201", "TOPS_202", "TOPS_203"):
            _buoy(doc, name)["InitialPosition"] = [0.0, 0.0, 12.0]
    checks = check_converted_model(SACINP, _edited_yml(tmp_path, edit))
    load_checks = [c for c in checks if c.name.startswith("load buoy:")]
    assert len(load_checks) == 4
    assert sum(c.status == "failed" for c in load_checks) == 3
    assert not all_passed(checks)


def test_wrong_load_buoy_mass_fails(tmp_path):
    path = _edited_yml(tmp_path, lambda d: _buoy(d, "TOPS_202").update(Mass=40.0))
    checks = check_converted_model(SACINP, path)
    assert any(c.name.startswith("load buoy") and c.status == "failed" for c in checks)


def test_non_si_units_fail(tmp_path):
    path = _edited_yml(tmp_path, lambda d: d["General"].update(UnitsSystem="US"))
    checks = check_converted_model(SACINP, path)
    assert any(c.name.startswith("units") and c.status == "failed" for c in checks)


def test_missing_buoy_section_fails_instead_of_crashing(tmp_path):
    path = _edited_yml(tmp_path, lambda d: d.pop("6DBuoys"))
    checks = check_converted_model(SACINP, path)
    assert any(c.status == "failed" for c in checks)


def test_numpy_and_nan_masses(tmp_path):
    doc = load_orcaflex_yml(YML)
    from digitalmodel.orcaflex.sacs_matched_case import check_model

    _buoy(doc, "COG")["Mass"] = np.int32(0)
    model = parse_sacinp(SACINP)
    assert all(c.status != "failed" for c in check_model(model, doc))
    _buoy(doc, "TOPS_201")["Mass"] = float("nan")
    assert any(c.name.startswith("load buoy") and c.status == "failed" for c in check_model(model, doc))


@pytest.mark.parametrize(
    "card, message",
    [
        ("LDOPT +Y", "vertical axis"),
        ("GRUP LEG W24X55 120.00 3.500 20.00 8.00", "named section"),
        # Flag-2 local offsets are read (#6154); a roll angle on them is not.
        ("MEMBER2 101 201 LEG".ljust(35) + "  30.0", "roll angle"),
        ("LOAD    201       0.000  0.000-500.00                       LOCL JOIN   TOPS", "GLOB only"),
    ],
)
def test_reader_refuses_unsupported_cards(card, message):
    text = SACINP.read_text()
    if card.startswith("LDOPT"):
        text = text.replace("NF+Z", "NF+Y", 1)
    elif card.startswith("LOAD"):
        text = text.replace("END\n", card + "\nEND\n", 1)
    else:
        text = text.replace("PLATE\n", card + "\nPLATE\n", 1)
    with pytest.raises(SacsInputError, match=message):
        parse_sacinp(text)


def _converter_script():
    path = os.environ.get("SACS2ORCAFLEX_SCRIPT")
    if not path or not Path(path).is_file():
        pytest.skip("SACS2ORCAFLEX_SCRIPT does not name SACS2OrcaFlex.py")
    return Path(path)


def test_converter_reproduces_committed_model(tmp_path):
    script = _converter_script()
    shutil.copy(SACINP, tmp_path / SACINP.name)
    env = {"HOME": str(tmp_path), "PATH": os.defpath}
    run = subprocess.run([sys.executable, "-I", str(script), SACINP.name, "-o", "out.yml"], cwd=tmp_path,
                         env=env, capture_output=True, text=True, timeout=120)
    assert run.returncode == 0, run.stderr
    produced = yaml.safe_load((tmp_path / "out.yml").read_text())
    assert produced == yaml.safe_load(YML.read_text())
    assert tally(check_converted_model(SACINP, tmp_path / "out.yml")) == EXPECTED_TALLY


def test_frame_reactions_balance_applied_loads():
    pytest.importorskip("Pynite", reason="optional PyNiteFEA is not installed")
    from digitalmodel.orcaflex.sacs_frame_analysis import summary

    result = summary(SACINP)
    for case, applied in result["applied_resultant_kn"].items():
        reaction = result["cases"][case]["base_reaction_kn"]
        assert reaction == pytest.approx([-f for f in applied], abs=1e-3), case
    # self-weight reaction = structural mass x g = converted line + plate buoy mass x g
    doc = load_orcaflex_yml(YML)
    plate = sum(b["Mass"] for b in doc["6DBuoys"] if b["Name"].startswith("PLATE_"))
    assert result["cases"]["SW"]["base_reaction_kn"][2] == pytest.approx(
        (converted_line_mass_t(doc) + plate) * 9.80665, rel=1e-6)
    # reaction moments balance the applied moments about the origin
    for case, applied in result["applied_moment_about_origin_knm"].items():
        assert result["cases"][case]["base_moment_about_origin_knm"] == pytest.approx(
            [-m for m in applied], abs=2e-3), case
    # case 3: 120 kN at z = 12 m -> 1440 kN m overturning about the origin
    assert result["cases"]["3"]["base_moment_about_origin_knm"][1] == pytest.approx(-1440.0, abs=1e-2)
    # case 2: -12.12326689 kN at the brace mid-point (3.5, 6.06, -45): reaction moment (73.467, -42.431, 0)
    assert result["cases"]["2"]["base_moment_about_origin_knm"] == pytest.approx([73.467, -42.431, 0.0], abs=2e-3)
    committed = json.loads((CASE / "frame_analysis.json").read_text())
    for case, row in committed["cases"].items():
        assert result["cases"][case]["base_reaction_kn"] == pytest.approx(row["base_reaction_kn"], abs=1e-3)


def test_fixed_keyword_support_matches_digit_code():
    # FIXED = 111111 (Bentley). With joint 101 left free the wind sway was 0.715026 m; fixed it is 0.140434 m.
    pytest.importorskip("Pynite", reason="optional PyNiteFEA is not installed")
    from digitalmodel.orcaflex.sacs_frame_analysis import run_analysis

    text = SACINP.read_text().replace("JOINT  101   14.00   0.00 -45.00                      111111",
                                      "JOINT  101   14.00   0.00 -45.00                      FIXED", 1)
    model = parse_sacinp(text)
    assert set(model.supports) == {"101", "102", "103"}
    cases = run_analysis(model)
    assert cases["3"]["max_horizontal_displacement_free_joint_m"] == pytest.approx(0.140434, abs=1e-6)
    assert cases["3"]["base_reaction_kn"] == pytest.approx([-120.0, 0.0, 0.0], abs=1e-3)


def test_frame_plate_weight_acts_at_area_centroid():
    # Trapezoid leg face 101-102-202-201. The fixture's rounded leg tops miss coplanarity
    # by 0.002469 m at 201, so the tops are moved to half the base radius: 201 (7, 0, 12),
    # 202 (-3.5, 6.06, 12), 203 (-3.5, -6.06, 12). Both legs then pass through (0, 0, 69)
    # (101 + 2 x (-7, 0, 57) and 102 + 2 x (3.5, -6.06, 57)), so the face is exactly planar.
    # The self-weight moment about the origin must equal the reader's mass x centre of
    # gravity: area-weighted corner loads, not equal quarters at the corner average.
    pytest.importorskip("Pynite", reason="optional PyNiteFEA is not installed")
    from digitalmodel.orcaflex.sacs_frame_analysis import run_analysis

    text = SACINP.read_text().replace("PLATE P001  201 202 203    PL1", "PLATE P001  101 102 202 201PL1")
    text = text.replace("JOINT  201    6.50   0.00", "JOINT  201    7.00   0.00", 1)
    text = text.replace("JOINT  202   -3.25   5.63", "JOINT  202   -3.50   6.06", 1)
    text = text.replace("JOINT  203   -3.25  -5.63", "JOINT  203   -3.50  -6.06", 1)
    model = parse_sacinp(text)
    pts = [np.array(model.joints[j]) for j in ("101", "102", "202", "201")]
    normal = np.cross(pts[1] - pts[0], pts[2] - pts[0])
    assert abs(np.dot(pts[3] - pts[0], normal / np.linalg.norm(normal))) < 1e-9
    sw = model.self_weight()
    w = sw["mass_t"] * 9.80665
    cog = sw["cog_m"]
    moment = run_analysis(model)["SW"]["base_moment_about_origin_knm"]
    assert moment[:2] == pytest.approx([cog[1] * w, -cog[0] * w], abs=2e-3)
    # Parallel edges 24.24653377 and 12.12326689 m, midline 57.107297 m: area 1038.4905 m2,
    # weight 1998.3776 kN. The centroid lies 4/9 up the midline, (2.72222, 4.71333) m; the
    # corner average lies 1/2 up, (2.625, 4.545) m. Equal quarters would miss the moment by
    # W x (0.168333, 0.097222) = (336.394, 194.287) kN m, far above the 2e-3 tolerance.
    plate = model.plates[0]
    assert model.plate_area_m2(plate) == pytest.approx(1038.4905, abs=1e-4)
    average = [sum(model.joints[j][i] for j in plate.joints) / 4 for i in range(3)]
    shift = [model.plate_centroid(plate)[i] - average[i] for i in range(2)]
    assert shift == pytest.approx([0.0972222, 0.1683333], abs=1e-6)


# ---- round 3 -------------------------------------------------------------------
from digitalmodel.orcaflex.sacs_matched_case import check_model  # noqa: E402

TEXT = SACINP.read_text()


def _put(line, first, last, text):
    line = line.ljust(80)
    return (line[:first - 1] + text.rjust(last - first + 1) + line[last:]).rstrip()


def _edit_line(text, start, first, last, value):
    lines = text.splitlines()
    (i,) = [k for k, ln in enumerate(lines) if ln.startswith(start)]
    lines[i] = _put(lines[i], first, last, value)
    return "\n".join(lines) + "\n"


def _depth45(doc):
    doc["Environment"]["WaterDepth"] = 45


def test_opposing_horizontal_loads_are_unsupported_per_load():
    # FX 40, -40, 0 kN cancel in the sum but leave Mz = 40 x 5.63 = 225.2 kN m
    text = _edit_line(TEXT, "LOAD    202       40.00", 17, 23, "-40.00")
    text = _edit_line(text, "LOAD    203       40.00", 17, 23, "0.000")
    model = parse_sacinp(text)
    force, moment = model.load_resultant("3")
    assert force == pytest.approx((0.0, 0.0, 0.0)) and moment[2] == pytest.approx(225.2)
    doc = load_orcaflex_yml(YML)
    _depth45(doc)
    checks = check_model(model, doc)
    (h,) = [c for c in checks if c.name.startswith("horizontal applied loads")]
    assert h.status == "unsupported" and h.expected == pytest.approx(80.0)
    assert tally(checks) == {"passed": 26, "failed": 0, "unsupported": 1}
    assert not all_passed(checks)


def test_zero_net_unif_couple_is_unsupported_without_its_buoy():
    text = _edit_line(TEXT, "LOAD Z  101 102", 38, 44, "0.500")
    doc = load_orcaflex_yml(YML)
    doc["6DBuoys"] = [b for b in doc["6DBuoys"] if b["Name"] != "ANODE_101-102"]
    checks = check_model(parse_sacinp(text), doc)
    (c,) = [c for c in checks if c.name.startswith("load couples")]
    # |(24.48900, 42.43143, 0)| = L^2 / 12 = 48.99120 kN m
    assert c.status == "unsupported" and c.expected == pytest.approx(24.24653377**2 / 12, abs=1e-4)
    assert tally(checks) == {"passed": 24, "failed": 0, "unsupported": 3}


def test_loadcn_factor_doubles_expected_loads():
    text = _edit_line(TEXT, "LOADCN   1", 12, 18, "2.0")
    checks = check_model(parse_sacinp(text), load_orcaflex_yml(YML))
    (v,) = [c for c in checks if c.name.startswith("vertical applied loads")]
    # 3 x 1000 + 12.12326689 kN
    assert v.expected == pytest.approx(3012.1233) and v.status == "failed"
    assert sum(c.status == "failed" for c in checks if c.name.startswith("load buoy: case 1")) == 3


@pytest.mark.parametrize("connection", ["Free", "Fixed", "None"])
def test_detached_load_buoy_is_not_carried(connection):
    doc = load_orcaflex_yml(YML)
    _buoy(doc, "TOPS_201")["Connection"] = connection  # COG at the origin: same global position
    checks = check_model(parse_sacinp(SACINP), doc)
    (c,) = [c for c in checks if c.name.startswith("load buoy: case 1") and "201" in c.name]
    assert c.status == "failed" and "not connected to COG" in c.note
    assert tally(checks) == {"passed": 24, "failed": 1, "unsupported": 2}


def test_detached_plate_buoy_is_not_carried():
    doc = load_orcaflex_yml(YML)
    _buoy(doc, "PLATE_P001")["Connection"] = "Free"
    checks = check_model(parse_sacinp(SACINP), doc)
    assert [c.status for c in checks if c.name.startswith("plate P001 centroid")] == ["failed"]


def test_load_buoy_connected_through_another_buoy_reaches_cog():
    # TOPS_201 hung from PLATE_P001: still loads COG; its local position is relative to the plate buoy
    doc = load_orcaflex_yml(YML)
    plate = _buoy(doc, "PLATE_P001")["InitialPosition"]
    tops = _buoy(doc, "TOPS_201")
    tops["Connection"] = "PLATE_P001"
    tops["InitialPosition"] = [np.float64(6.5) - plate[0], np.int32(0) - plate[1], 12.0 - plate[2]]
    assert tally(check_model(parse_sacinp(SACINP), doc)) == EXPECTED_TALLY


def test_case_named_sw_is_refused_before_solving():
    from digitalmodel.orcaflex import sacs_frame_analysis as fa

    text = _edit_line(TEXT, "LOADCN   1", 7, 10, "SW")
    text = _edit_line(text, "LOADLB   1", 7, 10, "SW")
    model = parse_sacinp(text)
    assert "SW" in model.cases()
    with pytest.raises(SacsInputError, match="reserved"):
        fa.build_frame(model)
    with pytest.raises(SacsInputError, match="reserved"):
        fa.summary(text)


def test_frame_balances_zero_net_unif_couple():
    # the solver and the resultant agree on the couple (24.4890, 42.4314, 0) kN m
    pytest.importorskip("Pynite", reason="optional PyNiteFEA is not installed")
    from digitalmodel.orcaflex.sacs_frame_analysis import run_analysis

    model = parse_sacinp(_edit_line(TEXT, "LOAD Z  101 102", 38, 44, "0.500"))
    result = run_analysis(model)["2"]
    assert result["base_reaction_kn"] == pytest.approx([0.0, 0.0, 0.0], abs=1e-6)
    assert result["base_moment_about_origin_knm"] == pytest.approx([-24.489, -42.431, 0.0], abs=2e-3)


def _line(doc, name):
    (ln,) = [ln for ln in doc["Lines"] if ln["Name"] == name]
    return ln


def test_swapped_line_sections_fail():
    # sacinp 101-102 made LEG; its mirror 103-101 stays HOR; both are 24.24653 m long.
    text = _edit_line(TEXT, "MEMBER  101 102", 17, 19, "LEG")
    model = parse_sacinp(text)
    right = load_orcaflex_yml(YML)
    _line(right, "101-102")["LineType, Length, TargetSegmentLength"][0][0] = "LEG"
    assert tally(check_model(model, right)) == EXPECTED_TALLY
    # wrong conversion: 101-102 HOR, 103-101 LEG; same total line mass, so only the type check sees it
    wrong = load_orcaflex_yml(YML)
    _line(wrong, "103-101")["LineType, Length, TargetSegmentLength"][0][0] = "LEG"
    checks = check_model(model, wrong)
    (c,) = [c for c in checks if c.name.startswith("line types = member GRUP")]
    assert c.status == "failed" and c.actual == 2 and "101-102" in c.note and "103-101" in c.note
    assert tally(checks) == {"passed": 24, "failed": 1, "unsupported": 2}


def test_split_section_of_another_type_fails():
    # 1 m of line 101-201 (LEG) written as HOR: total length unchanged
    doc = load_orcaflex_yml(YML)
    rows = _line(doc, "101-201")["LineType, Length, TargetSegmentLength"]
    length = float(rows[0][1])
    rows[:] = [["LEG", length - 1.0, length - 1.0], ["HOR", 1.0, 1.0]]
    checks = check_model(parse_sacinp(SACINP), doc)
    (c,) = [c for c in checks if c.name.startswith("line types = member GRUP")]
    assert c.status == "failed" and c.note == "101-201"


def test_line_without_a_section_table_fails_not_raises():
    doc = load_orcaflex_yml(YML)
    del _line(doc, "201-202")["LineType, Length, TargetSegmentLength"]  # the offset member
    checks = check_model(parse_sacinp(SACINP), doc)
    (c,) = [c for c in checks if c.name.startswith("line types = member GRUP")]
    assert c.status == "failed" and c.note == "201-202"
    assert all_passed(checks) is False

def test_no_checks_is_not_a_pass():
    assert not all_passed([])


@pytest.mark.parametrize("parent", ["Free", "Fixed", None, "None"])
def test_line_end_must_reach_cog(parent):
    from digitalmodel.orcaflex.sacs_matched_case import K_CONNECTION

    doc = load_orcaflex_yml(YML)
    doc["Lines"][0][K_CONNECTION][0][0] = parent
    assert any(c.name.startswith("parent connections") and not c.passed
               for c in check_model(parse_sacinp(TEXT), doc))


@pytest.mark.parametrize("table", ["6DBuoys", "LineTypes", "Lines"])
def test_duplicate_objects_are_not_hidden_by_name(table):
    doc = load_orcaflex_yml(YML)
    doc[table].append(doc[table][-1])
    assert any(c.status == "failed" for c in check_model(parse_sacinp(TEXT), doc))


@pytest.mark.parametrize("field,value", [
    ("OD", "1.2"), ("OD", None), ("OD", 1e308), ("E", 10**400),
    ("Category", "General"), ("Category", ""), ("PoissonRatio", float("nan")),
    ("PoissonRatio", 0.4), ("PoissonRatio", True),
])
def test_invalid_pipe_properties_fail(field, value):
    # E = 200 GPa, G = 80 GPa give nu = E/(2G) - 1 = 0.25.
    doc = load_orcaflex_yml(YML)
    doc["LineTypes"][0][field] = value
    checks = check_model(parse_sacinp(TEXT), doc)
    assert any(c.name.startswith("GRUP LEG") and c.status == "failed" for c in checks)


@pytest.mark.parametrize("length", [True, 0, -1, None, float("nan"), "1", 10**400])
def test_bad_section_cannot_hide_in_total_length(length):
    from digitalmodel.orcaflex.sacs_matched_case import K_LINE_TYPE

    doc = load_orcaflex_yml(YML)
    rows = doc["Lines"][0][K_LINE_TYPE]
    # A compensating second section keeps the original mass and length for -1, 0 and True.
    rows[0][1] -= length if length in (True, 0, -1) else 1
    rows.append(["LEG", length, 1])
    checks = check_model(parse_sacinp(TEXT), doc)
    assert any(c.name.startswith("line length") and not c.passed for c in checks)


def test_invalid_target_segment_length_fails():
    from digitalmodel.orcaflex.sacs_matched_case import K_LINE_TYPE

    doc = load_orcaflex_yml(YML)
    doc["Lines"][0][K_LINE_TYPE][0][2] = 0
    assert any(c.status == "failed" for c in check_model(parse_sacinp(TEXT), doc))


def test_plate_mass_cannot_be_split_across_unrelated_buoys():
    doc = load_orcaflex_yml(YML)
    plate = _buoy(doc, "PLATE_P001")
    plate["Mass"] -= 1
    doc["6DBuoys"].append(dict(plate, Name="PLATE_extra", Mass=1, InitialPosition=[1, 0, 12]))
    assert any(c.name.startswith("plate mass") and not c.passed for c in check_model(parse_sacinp(TEXT), doc))


def test_colocated_loads_match_by_mass_in_either_order():
    # Two loads at 201 of 500 and 250 kN, with the smaller buoy first.
    card = next(line for line in TEXT.splitlines() if line.startswith("LOAD    201") and "-500" in line)
    model = parse_sacinp(TEXT.replace(card, card + "\n" + card.replace("-500", "-250")))
    doc = load_orcaflex_yml(YML)
    doc["6DBuoys"].insert(0, dict(_buoy(doc, "TOPS_201"), Name="second", Mass=250 / 9.80665))
    assert tally(check_model(model, doc)) == {"passed": 26, "failed": 0, "unsupported": 2}


def test_negative_buoy_mass_cannot_represent_uplift():
    text = _edit_line(TEXT, "LOAD    201       0.000", 31, 37, "500")
    doc = load_orcaflex_yml(YML)
    _buoy(doc, "TOPS_201")["Mass"] *= -1
    assert any(c.status == "failed" for c in check_model(parse_sacinp(text), doc))


def test_frame_with_every_joint_fixed_has_no_free_sway():
    pytest.importorskip("Pynite")
    from digitalmodel.orcaflex.sacs_frame_analysis import run_analysis

    model = parse_sacinp(TEXT)
    model.fixity = dict.fromkeys(model.joints, "111111")
    wind = run_analysis(model)["3"]
    assert wind["max_horizontal_displacement_free_joint_m"] is None
    assert wind["base_reaction_kn"] == pytest.approx([-120, 0, 0])


def test_shared_node_at_position_limit_is_still_one_node():
    from digitalmodel.orcaflex.sacs_matched_case import K_CONNECTION, TOL_POSITION_M

    doc = load_orcaflex_yml(YML)
    for line in doc["Lines"]:
        for end in line[K_CONNECTION]:
            if end[1:4] == [14, 0, -45]:
                end[2] = TOL_POSITION_M
    assert tally(check_model(parse_sacinp(TEXT), doc)) == EXPECTED_TALLY


def test_zero_resultant_axial_horizontal_load_is_not_carried():
    # 102-103 runs along Y. Opposite triangular loads have no net force or moment,
    # but 2 x 12.12 x 0.5 / 2 = 6.06 kN of absolute horizontal load is absent.
    text = TEXT.split("LOADCN   3")[0].replace("LOAD Z  101 102", "LOAD Y  102 103") + "END\n"
    model = parse_sacinp(_edit_line(text, "LOAD Y", 38, 44, "0.500"))
    doc = load_orcaflex_yml(YML)
    _depth45(doc)
    doc["6DBuoys"].remove(_buoy(doc, "ANODE_101-102"))
    checks = check_model(model, doc)
    assert not all_passed(checks)
    assert any(c.name.startswith("horizontal") and c.expected == 6.06 and c.status == "unsupported"
               for c in checks)


@pytest.mark.parametrize("section", ["Environment", "General"])
def test_malformed_settings_fail(section):
    doc = load_orcaflex_yml(YML)
    doc[section] = "invalid"
    assert any(c.status == "failed" for c in check_model(parse_sacinp(TEXT), doc))


def test_tiny_joint_moment_is_still_unsupported():
    model = parse_sacinp(_edit_line(TEXT, "LOAD    201       40.00", 38, 44, "1e-200"))
    checks = check_model(model, load_orcaflex_yml(YML))
    assert any(c.name.startswith("load couples") and c.expected > 0 and c.status == "unsupported" for c in checks)


def test_length_at_inclusive_limit_and_just_outside():
    from digitalmodel.orcaflex.sacs_matched_case import K_LINE_TYPE, TOL_LENGTH_M

    model = parse_sacinp(TEXT)
    doc = load_orcaflex_yml(YML)
    row = doc["Lines"][0][K_LINE_TYPE][0]
    limit = math.hypot(57, 7.5) + TOL_LENGTH_M
    for length, expected in [(limit, True), (math.nextafter(limit, math.inf), False)]:
        row[1] = length
        check = next(c for c in check_model(model, doc) if c.name.startswith("line length"))
        assert check.passed is expected


def test_relative_limit_includes_rounded_endpoint():
    from digitalmodel.orcaflex.sacs_matched_case import TOL_REL, _close

    assert _close(1.0, 1.0 - TOL_REL)
    assert not _close(1.0, math.nextafter(1.0 - TOL_REL, 0.0))


@pytest.mark.parametrize("offset_y_cm, length_m", [(1212, 57.56156), (-1212, 59.76397)])
def test_offset_onto_existing_joint_counts_once(offset_y_cm, length_m):
    from digitalmodel.orcaflex.sacs_matched_case import K_CONNECTION, K_LINE_TYPE

    # Move end A from 201 to 102 or 103. The converter writes five decimals.
    text = _edit_line(TEXT, "MEMBER OFFSETS", 36, 53, f"{-1350:6}{offset_y_cm:6}{-5700:6}")
    doc = load_orcaflex_yml(YML)
    brace = _line(doc, "201-202")
    brace[K_CONNECTION][0][1:4] = [-7, offset_y_cm / 100, -45]
    brace[K_LINE_TYPE][0][1:] = [length_m, length_m]
    checks = check_model(parse_sacinp(text), doc)
    count = next(c for c in checks if c.name.startswith("node count"))
    assert count.expected == count.actual == 7  # six joints plus the remaining offset end
    assert tally(checks) == EXPECTED_TALLY


def test_single_end_at_position_limit_and_just_outside():
    from digitalmodel.orcaflex.sacs_matched_case import K_CONNECTION, TOL_POSITION_M

    model = parse_sacinp(TEXT)
    doc = load_orcaflex_yml(YML)
    end = _line(doc, "101-201")[K_CONNECTION][1]
    limit = 6.5 + TOL_POSITION_M
    for x, expected in [(limit, True), (math.nextafter(limit, math.inf), False)]:
        end[1] = x
        checks = check_model(model, doc)
        assert next(c for c in checks if c.name.startswith("line end positions")).passed is expected
        assert next(c for c in checks if c.name.startswith("node count")).passed is expected


@pytest.mark.parametrize("doc", [None, False, "", {}, {"Lines": [None]}, {"LineTypes": [{}]}])
def test_unusable_model_has_no_line_mass(doc):
    with pytest.raises(ValueError, match="model|Lines|LineTypes"):
        converted_line_mass_t(doc)


@pytest.mark.parametrize("field,value", [
    ("AdditionalEI", 4350383.16), ("CoatingThickness", 0.1), ("LiningThickness", float("nan")),
])
def test_bare_pipe_conversion_refuses_section_modifiers(field, value):
    # The LEG tube alone has EI = E pi (OD^4 - ID^4)/64 = 4,350,383.16 kN m^2.
    model = parse_sacinp(TEXT.split("LOADCN   3")[0] + "END\n")
    assert model.groups["LEG"].section["I"] * 2e8 == pytest.approx(4350383.16)
    doc = load_orcaflex_yml(YML)
    _depth45(doc)
    doc["LineTypes"][0][field] = value
    assert any(c.name.startswith("GRUP LEG") and not c.passed for c in check_model(model, doc))
    if field != "AdditionalEI":
        assert math.isnan(converted_line_mass_t(doc))


def test_frame_refuses_implicit_joint_inside_cantilever():
    pytest.importorskip("Pynite")
    from digitalmodel.orcaflex.sacs_frame_analysis import run_analysis

    tube = next(line for line in TEXT.splitlines() if line.startswith("GRUP HOR"))
    deck = f"""OPTIONS      MN
{tube}
JOINT  101    0.00   0.00   0.00                      111111
JOINT  102   10.00   0.00   0.00
MEMBER  101 102 HOR
LOADCN   1
LOAD    102       0.000 90.000  0.000                       GLOB JOIN
END
"""
    # Tip sway PL^3/(3EI). A fixed node belonging to no member cannot halve L.
    inertia = math.pi * (0.6**4 - 0.565**4) / 64
    sway = run_analysis(parse_sacinp(deck))["1"]["max_horizontal_displacement_free_joint_m"]
    assert sway == pytest.approx(90 * 10**3 / (3 * 2e8 * inertia), abs=5e-7)
    extra = "JOINT  103    5.00   0.00   0.00                      111111\n"
    with pytest.raises(SacsInputError, match="101-102"):
        run_analysis(parse_sacinp(deck.replace("MEMBER", extra + "MEMBER")))


def test_ambiguous_line_type_cannot_reduce_reported_mass():
    doc = load_orcaflex_yml(YML)
    assert converted_line_mass_t(doc) == pytest.approx(199.88278532)
    doc["LineTypes"].append(dict(doc["LineTypes"][0], MaterialDensity=0.7849))
    with pytest.raises(ValueError, match="LineTypes"):
        converted_line_mass_t(doc)
