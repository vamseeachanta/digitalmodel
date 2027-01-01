"""A01 catenary statics: open-source catenary against the committed readback (#9057)."""

import json
import math
import shutil

import numpy as np
import pytest
import yaml

from digitalmodel.riser import a01_statics_comparison as a01
from digitalmodel.riser import catenary_touchdown as ct

READBACK_SHA256 = "7188520f9e718f655ba6aaab1dce2909ae2a1c553e69a4d03e61e912f78c35bf"


def test_worked_case_independent_of_the_kernel():
    # w = 1 kN/m, h = 100 m, H = 50 kN, plain math (Faltinsen 1990, ch. 8)
    w, h, H = 1.0, 100.0, 50.0
    s = math.sqrt(h**2 + 2.0 * h * H / w)
    x = (H / w) * math.asinh(s * w / H)
    assert (round(s, 3), round(x, 3), H + w * h) == (141.421, 88.137, 150.0)
    angle = math.atan(s * w / H)
    assert ct.catenary_length_to_touchdown(h, angle) == pytest.approx(s, rel=1e-9, abs=0)
    assert ct.catenary_span_to_touchdown(h, angle) == pytest.approx(x, rel=1e-9, abs=0)
    assert ct.catenary_top_tension(ct.catenary_horizontal_tension(w, s, angle), angle) == pytest.approx(
        150.0, rel=1e-9, abs=0)
    # Solving from the ends: 20 m on the seabed gives L = s + 20 and X = x + 20.
    cat = a01.catenary_with_touchdown(np.int32(1), h, x + 20.0, s + 20.0)
    assert cat["horizontal_tension_kN"] == pytest.approx(H, rel=1e-9, abs=0)
    assert cat["top_tension_kN"] == pytest.approx(150.0, rel=1e-9, abs=0)
    assert cat["touchdown_horizontal_from_top_m"] == pytest.approx(x, rel=1e-9, abs=0)


def test_extraction_matches_the_committed_total_length():
    inputs = a01.extract_a01_inputs()
    committed = json.loads(a01.A01_READBACK.read_text())["lines"]["Catenary Hose"]["total_length_m"]
    assert inputs["section_lengths_m"] == [90.0, 20.0, 20.0]
    assert inputs["total_length_m"] == committed == 130.0
    assert inputs["water_depth_m"] == 100.0
    assert (inputs["outer_diameter_m"], inputs["inner_diameter_m"]) == (0.3556, 0.254)
    assert inputs["mass_per_length_te_m"] == 0.1842262
    assert inputs["contents_density_te_m3"] == 1.0
    assert inputs["end_a_m"] == [2.0, 0.0, -7.5]  # FPSO at x = -35 plus offset 37
    assert inputs["end_b_m"] == pytest.approx([57.0, 0.0, -99.8222], rel=1e-12, abs=0)


def test_comparison_against_readback():
    out = a01.a01_statics_comparison(seawater_density=1.025)
    assert out["readback"]["sha256"] == READBACK_SHA256
    assert out["assumed"]["seawater_density_te_m3"] == {"value": 1.025, "status": "assumed"}
    assert "bending stiffness" in out["method"] and "axial stretch" in out["method"]
    # Hand check: w = (0.1842262 + pi/4 0.254^2 1.0 - pi/4 0.3556^2 1.025) 9.80665 = 1.30526 kN/m
    assert out["submerged_weight_kN_m"] == pytest.approx(1.3052594, rel=1e-7, abs=0)
    top = out["quantities"]["top_effective_tension_kN"]
    assert top["readback"] == 132.37869525651703
    assert top["open_source"] == pytest.approx(130.23754, rel=1e-6, abs=0)
    assert top["difference_pct"] == pytest.approx(-1.6174, abs=1e-4)
    assert top["within_criterion"] is True
    for key in ("touchdown_horizontal_from_top_m", "touchdown_arc_length_m"):
        row = out["quantities"][key]
        assert row["readback"] == row["difference_pct"] == row["within_criterion"] == a01.NOT_ESTABLISHED


def test_missing_readback_quantity_is_not_established(tmp_path):
    data = json.loads(a01.A01_READBACK.read_text())
    del data["lines"]["Catenary Hose"]["end_a_tension_kN"]
    path = tmp_path / "results.json"
    path.write_text(json.dumps(data))
    top = a01.a01_statics_comparison(1.025, readback_path=path)["quantities"]["top_effective_tension_kN"]
    assert top["readback"] == top["difference_pct"] == top["within_criterion"] == a01.NOT_ESTABLISHED


@pytest.mark.parametrize("bad", [float("nan"), True, "132.4"])
def test_malformed_readback_value_is_refused(tmp_path, bad):
    data = json.loads(a01.A01_READBACK.read_text())
    data["lines"]["Catenary Hose"]["end_a_tension_kN"] = bad
    path = tmp_path / "results.json"
    path.write_text(json.dumps(data))
    with pytest.raises((TypeError, ValueError)):
        a01.a01_statics_comparison(1.025, readback_path=path)


@pytest.mark.parametrize("bad", [float("nan"), float("inf"), 0.0, -1.0, True, np.bool_(True), None, "1.025", 1j])
def test_bad_scalar_inputs_are_refused(bad):
    with pytest.raises((TypeError, ValueError)):
        a01.a01_statics_comparison(bad)
    with pytest.raises((TypeError, ValueError)):
        a01.a01_statics_comparison(1.025, gravity=bad)
    for i in range(4):
        args = [1.0, 100.0, 108.0, 161.0]
        args[i] = bad
        with pytest.raises((TypeError, ValueError)):
            a01.catenary_with_touchdown(*args)


def test_touchdown_domain_edges():
    # (L - X) / h on its limits 0 and 1 is refused, built from decimals as callers do.
    with pytest.raises(ValueError, match=r"\(0, 1\)"):
        a01.catenary_with_touchdown(1.0, 100.0, 0.3, 0.1 * 3)  # L = X
    with pytest.raises(ValueError, match=r"\(0, 1\)"):
        a01.catenary_with_touchdown(1.0, 0.1 * 3, 0.2, 0.2 + 0.1 + 0.2)  # L - X = h
    with pytest.raises(ValueError, match=r"\(0, 1\)"):
        a01.catenary_with_touchdown(1.0, 100.0, 55.0, 155.0)
    # Line too short to reach the seabed.
    with pytest.raises(ValueError, match="too short"):
        a01.catenary_with_touchdown(1.0, 100.0, 110.0, 120.0)
    # Zero grounded length (L = s, X = x of the worked case) counts as touching down.
    # With H = 9.7 kN the kernel's suspended length rounds 4e-14 m above s.
    h, H = 100.0, 9.7
    s = math.sqrt(h**2 + 2.0 * h * H)
    x = H * math.asinh(s / H)
    cat = a01.catenary_with_touchdown(1.0, h, x, s)
    assert cat["top_tension_kN"] == pytest.approx(H + h, rel=1e-9, abs=0)


def test_floating_line_is_refused():
    with pytest.raises(ValueError, match="floats"):
        a01.a01_statics_comparison(seawater_density=3.0)


def _edit_example(tmp_path, filename, key, value):
    includes = tmp_path / "includes"
    shutil.copytree(a01.A01_EXAMPLE_DIR / "includes", includes)
    path = includes / filename
    data = yaml.safe_load(path.read_text(encoding="utf-8"))
    item = next(iter(data.values()))
    if isinstance(item, list):
        item = item[0]
    if key == "anchor":
        ends = next(v for k, v in item.items() if k.startswith("Connection, ConnectionX"))
        if value:
            ends[1][1:4] = value
        else:
            ends[1] = ["Anchored"]
    else:
        item[key] = value
    path.write_text(yaml.safe_dump(data), encoding="utf-8")


def test_water_surface_sets_seabed_elevation(tmp_path):
    _edit_example(tmp_path, "03_environment.yml", "WaterSurfaceZ", -5.0)
    out = a01.a01_statics_comparison(1.025, example_dir=tmp_path)
    # zB = -5 - 100 + 0.1778. With h = 97.3222 m the worked equations
    # give H/w = 11.0057371743 m for s - x = 130 - 55 = 75 m.
    assert out["inputs"]["end_b_m"][2] == pytest.approx(-104.8222)
    top = out["quantities"]["top_effective_tension_kN"]
    assert top["open_source"] == pytest.approx(1.30525938163 * (97.3222 + 11.0057371743))
    assert top["difference_pct"] == pytest.approx(6.811792)
    assert top["within_criterion"] is False


def test_lateral_anchor_with_raised_water_surface_fails_tension_check(tmp_path):
    _edit_example(tmp_path, "07_lines.yml", "anchor", [57, 30, 0.1778])
    path = tmp_path / "includes" / "03_environment.yml"
    data = yaml.safe_load(path.read_text(encoding="utf-8"))
    data["Environment"].update(WaterSurfaceZ=4, WaterDepth=104)
    path.write_text(yaml.safe_dump(data), encoding="utf-8")

    out = a01.a01_statics_comparison(1.025, example_dir=tmp_path)
    # A01 with a 30 m lateral offset. At h = 92.3222 m, solving the worked
    # equations for s - x = 130 - sqrt(55**2 + 30**2) gives H/w in metres.
    a = 14.0201810765228
    top = out["quantities"]["top_effective_tension_kN"]
    assert top["open_source"] == pytest.approx(1.30525938163 * (92.3222 + a), rel=1e-9)
    assert top["difference_pct"] == pytest.approx(4.85402526)
    assert top["within_criterion"] is False


def test_hang_off_above_water_cannot_pass_as_fully_submerged(tmp_path):
    includes = tmp_path / "includes"
    shutil.copytree(a01.A01_EXAMPLE_DIR / "includes", includes)
    path = includes / "03_environment.yml"
    data = yaml.safe_load(path.read_text(encoding="utf-8"))
    # End A at -7.5 m is 2.5 m above water. Using submerged weight
    # throughout would put the tension inside the readback tolerance.
    data["Environment"].update(WaterSurfaceZ=-10, WaterDepth=91.5)
    path.write_text(yaml.safe_dump(data), encoding="utf-8")
    with pytest.raises(ValueError, match="End A.*WaterSurfaceZ"):
        a01.a01_statics_comparison(1.025, example_dir=tmp_path)


def test_hang_off_exactly_at_water_surface_is_supported(tmp_path):
    _edit_example(tmp_path, "06_vessels.yml", "InitialPosition", [-35, 0, 7.5])
    out = a01.a01_statics_comparison(1.025, example_dir=tmp_path)
    assert out["inputs"]["end_a_m"][2] == 0.0


@pytest.mark.parametrize("filename,key,value,field", [
    ("03_environment.yml", "SeabedSlope", 10, "SeabedSlope"),
    ("03_environment.yml", "SeabedType", "3D", "SeabedType"),
    ("05_line_types.yml", "ID", 0.4, "ID"),  # OD = 0.3556 m
    ("05_line_types.yml", "ID", 0.3556, "ID"),
    ("06_vessels.yml", "Orientation", [], "Orientation"),
    ("06_vessels.yml", "InitialPosition", [-35, 0], "InitialPosition"),
    ("07_lines.yml", "anchor", [], "Connection"),
    ("07_lines.yml", "anchor", [57, 0, 5], "End B"),  # contact centre is 0.1778 m above bed
    ("07_lines.yml", "LineType, Length, TargetSegmentLength", [[]], "section"),
    ("07_lines.yml", "LineType, Length, TargetSegmentLength", None, "section"),
])
def test_invalid_geometry_is_refused(tmp_path, filename, key, value, field):
    _edit_example(tmp_path, filename, key, value)
    with pytest.raises(ValueError, match=field):
        a01.extract_a01_inputs(tmp_path)


@pytest.mark.parametrize("key,value", [
    ("end_a_tension_kN", 0),
    ("touchdown_horizontal_from_top_m", 0),
    ("touchdown_arc_length_m", 0),
    ("touchdown_horizontal_from_top_m", -1),
    ("touchdown_arc_length_m", -1),
])
def test_unusable_comparison_reference_is_refused(tmp_path, key, value):
    path = tmp_path / "results.json"
    path.write_text(json.dumps({"lines": {"Catenary Hose": {key: value}}}))
    with pytest.raises(ValueError, match=key):
        a01.a01_statics_comparison(1.025, readback_path=path)
