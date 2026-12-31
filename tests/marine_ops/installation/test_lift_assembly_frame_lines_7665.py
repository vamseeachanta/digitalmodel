"""Framework lines of the F01 Manifold block in the assembly totals (#7665 after-merge read).

The example's 30 lines, Frame 1 to Frame 30, have both ends on the Main Buoy
and are filed with it in the ``Manifold`` group. They are homogeneous pipes:
Steel Tube OD 0.3 / ID 0.295 m and Steel Tube#2 OD 0.2 / ID 0.195 m, steel
7.85 te/m3, flooded (ContentsDensity 1.025 te/m3). Hand sums:

- lengths: Steel Tube 4 x 3.5 + 4 x 3 + 4 x 3.041 = 38.164 m; Steel Tube#2
  12 x 3 + 2 x 3.041 + 4 x 4.272 = 59.170 m; total 97.334 m;
- steel volume pi/4 (0.002975 x 38.164 + 0.001975 x 59.170) = 0.180955 m3,
  so 7850 x 0.180955 = 1420.49 kg;
- weight in water of the flooded tubes: g V_steel (7850 - 1025)
  = 9.80665 x 0.180955 x 6825 = 12 111.4 N.

Frame 1 is one 3 m segment of Steel Tube#2 (128.364 kg with contents): half
its mass at each end, so about its midpoint the transverse inertia is
2 x (m/2) x 1.5^2 = m L^2 / 4 = 288.819 kg.m2, and zero along it.
"""

from __future__ import annotations

import math
import shutil
from pathlib import Path

import numpy as np
import pytest
import yaml

from digitalmodel.marine_ops.installation import lift_structure_cases as lsc
from digitalmodel.marine_ops.installation.lift_structure_cases import assembly_totals

ROOT = Path(__file__).resolve().parents[3]
MANIFOLD = ROOT / "docs/domains/orcaflex/examples/modular/F01/F01 Manifold block"
KEY = ("Connection, ConnectionX, ConnectionY, ConnectionZ, ConnectionAzimuth, "
       "ConnectionDeclination, ConnectionGamma, ConnectionReleaseStage, ConnectionzRelativeTo")

STEEL_M3 = math.pi / 4 * ((0.3**2 - 0.295**2) * 38.164 + (0.2**2 - 0.195**2) * 59.170)


@pytest.fixture(scope="module")
def totals():
    return assembly_totals(MANIFOLD, "Main Buoy")


def test_frame_lines_are_in_the_assembly(totals):
    lines = totals["line_totals"]
    assert lines["line_count"] == 30
    assert [line["name"] for line in totals["lines"]] == [f"Frame {k}" for k in range(1, 31)]
    assert lines["length_m"] == pytest.approx(97.334, abs=1e-9)
    assert lines["steel_volume_m3"] == pytest.approx(STEEL_M3, rel=1e-12)
    assert lines["steel_mass_kg"] == pytest.approx(1420.5, abs=0.05)
    assert lines["submerged_weight_n"] == pytest.approx(
        STEEL_M3 * (7850.0 - 1025.0) * 9.80665, rel=1e-12)
    assert lines["submerged_weight_n"] == pytest.approx(12111.4, abs=0.05)


def test_assembly_weight_in_water_includes_the_frames(totals):
    assert totals["submerged_weight_n"] == pytest.approx(
        totals["buoy_totals"]["submerged_weight_n"] + totals["line_totals"]["submerged_weight_n"],
        rel=1e-12)
    assert totals["submerged_weight_n"] / 1000.0 == pytest.approx(835.2, abs=0.05)
    assert totals["mass_kg"] == pytest.approx(
        totals["buoy_totals"]["mass_kg"] + totals["line_totals"]["mass_kg"], rel=1e-12)


def test_one_segment_line_has_its_mass_at_its_ends(totals):
    frame = totals["lines"][0]
    m = 1000.0 * math.pi / 4 * (7.85 * (0.2**2 - 0.195**2) + 1.025 * 0.195**2) * 3.0
    assert frame["mass_kg"] == pytest.approx(m, rel=1e-12)
    assert frame["centre_of_mass_m"] == pytest.approx((1.5, 3.0, 1.0), abs=1e-9)
    # Frame 1 runs along x: zero inertia about x, m L^2 / 4 about y and z.
    assert np.array(frame["inertia_about_own_centre_kg_m2"]) == pytest.approx(
        np.diag([0.0, m * 9 / 4, m * 9 / 4]), abs=1e-6)
    assert m * 9 / 4 == pytest.approx(288.819, abs=5e-4)


def _edited(tmp_path: Path, name: str, edit) -> Path:
    copy = tmp_path / "m"
    shutil.copytree(MANIFOLD, copy)
    path = copy / "includes" / name
    data = yaml.safe_load(path.read_text(encoding="utf-8"))
    edit(data)
    path.write_text(yaml.safe_dump(data), encoding="utf-8")
    return copy


def test_two_segments_put_half_the_mass_at_the_middle_node(tmp_path):
    def edit(data):
        data["Lines"][0]["Sections"][0]["NumberOfSegments"] = 2
    frame = assembly_totals(_edited(tmp_path, "07_lines.yml", edit), "Main Buoy")["lines"][0]
    m = frame["mass_kg"]
    # Nodes m/4, m/2, m/4 at -1.5, 0, 1.5 m: 2 x m/4 x 1.5^2 = m L^2 / 8.
    assert frame["inertia_about_own_centre_kg_m2"][1][1] == pytest.approx(m * 9 / 8, rel=1e-12)


def test_no_lines_file_gives_the_buoy_sums(tmp_path):
    copy = tmp_path / "m"
    shutil.copytree(MANIFOLD, copy)
    (copy / "includes" / "07_lines.yml").unlink()
    result = assembly_totals(copy, "Main Buoy")
    assert result["line_totals"]["line_count"] == 0
    assert result["mass_kg"] == pytest.approx(119281.0, rel=1e-12)
    assert not any("line nodes" in gap for gap in result["not_established"])


@pytest.mark.parametrize("other_end", ["Fixed", "Block B"])
def test_line_with_an_end_off_the_parent_is_named_not_summed(tmp_path, other_end):
    # Frame 1 (128.364 kg, see above) with end B moved to another object or
    # to a child: its weight is shared, so it is named, not summed (#7675).
    def edit(d):
        d["Lines"][0][KEY][1][0] = other_end
    full = assembly_totals(MANIFOLD, "Main Buoy")
    result = assembly_totals(_edited(tmp_path, "07_lines.yml", edit), "Main Buoy")
    assert result["lines_not_summed"] == ["Frame 1"]
    assert result["line_totals"]["line_count"] == 29
    assert "Frame 1" in result["not_established"][0]
    assert "1 line with an end" in result["not_established"][0]
    assert full["mass_kg"] - result["mass_kg"] == pytest.approx(
        full["lines"][0]["mass_kg"], rel=1e-9)
    assert full["lines"][0]["mass_kg"] == pytest.approx(128.364, abs=5e-4)


@pytest.mark.parametrize("edit, match", [
    (lambda d: d["Lines"][0]["Sections"][0].__setitem__("Length", float("nan")), "finite"),
    (lambda d: d["Lines"][0]["Sections"][0].__setitem__("NumberOfSegments", 1.5), "whole"),
    (lambda d: d["Lines"][0].__setitem__("ContentsDensity", None), "real scalar"),
    (lambda d: d["Lines"][0].__setitem__("ContentsDensity", True), "real scalar"),
    (lambda d: d["Lines"][0].__setitem__("ContentsDensity", "1.025"), "real scalar"),
    (lambda d: d["Lines"][0][KEY][0].__setitem__(2, None), "finite"),
])
def test_line_inputs_outside_the_domain_are_refused(tmp_path, edit, match):
    with pytest.raises((TypeError, ValueError), match=match):
        assembly_totals(_edited(tmp_path, "07_lines.yml", edit), "Main Buoy")


def _target_length(section):
    section.pop("NumberOfSegments")
    section["TargetSegmentLength"] = 1.0


@pytest.mark.parametrize("name, edit, reason", [
    ("07_lines.yml", lambda d: d["Lines"][0][KEY][0].__setitem__(1, 5.0), "not straight"),
    ("07_lines.yml", lambda d: d["Lines"][0].pop("Sections"), "no sections"),
    ("07_lines.yml", lambda d: d["Lines"][0].__setitem__("ContentsMethod", "Free flooding"),
     "contents not uniform"),
    ("07_lines.yml", lambda d: d["Lines"][0].__setitem__("AttachmentType", ["Clump"]),
     "attachments"),
    ("07_lines.yml", lambda d: d["Lines"][0][KEY][0].append("Main Buoy"),
     "z relative"),
    ("05_line_types.yml", lambda d: d["LineTypes"][2].__setitem__("Category", "General"),
     "section 1 is not a homogeneous pipe"),
    ("05_line_types.yml", lambda d: d["LineTypes"][2].__setitem__("CoatingThickness", 0.01),
     "section 1 is coated or lined"),
    # A missing value is named, not a bare KeyError (PR 8310 round 3). OrcaFlex
    # may set segmentation by TargetSegmentLength instead of NumberOfSegments.
    ("07_lines.yml", lambda d: _target_length(d["Lines"][0]["Sections"][0]),
     "section 1 has no NumberOfSegments"),
    ("07_lines.yml", lambda d: d["Lines"][0].pop("ContentsDensity"),
     "line has no ContentsDensity"),
    ("07_lines.yml", lambda d: d["Lines"][0]["Sections"][0].pop("Length"),
     "section 1 has no Length"),
    ("07_lines.yml", lambda d: d["Lines"][0]["Sections"][0].pop("LineType"),
     "section 1 has no LineType"),
    ("07_lines.yml", lambda d: d["Lines"][0]["Sections"][0].__setitem__("LineType", "Rope"),
     "section 1 line type 'Rope' is not in the line types"),
    ("05_line_types.yml", lambda d: d["LineTypes"][2].pop("OD"),
     "line type 'Steel Tube#2' has no OD"),
    ("05_line_types.yml", lambda d: d["LineTypes"][2].pop("ID"),
     "line type 'Steel Tube#2' has no ID"),
    ("05_line_types.yml", lambda d: d["LineTypes"][2].pop("MaterialDensity"),
     "line type 'Steel Tube#2' has no MaterialDensity"),
])
def test_parent_line_not_read_as_a_pipe_is_named_not_summed(tmp_path, name, edit, reason):
    # Frame 1 (Steel Tube#2, the third line type) is left out with its reason;
    # the buoys are still summed (#7675: named, not summed).
    result = assembly_totals(_edited(tmp_path, name, edit), "Main Buoy")
    assert "Frame 1" in result["lines_not_summed"]
    assert "Frame 1" not in [line["name"] for line in result["lines"]]
    assert f"Frame 1: {reason}" in result["not_established"][0]
    assert result["buoy_totals"]["mass_kg"] == pytest.approx(119281.0, rel=1e-12)
    assert result["line_totals"]["line_count"] + len(result["lines_not_summed"]) == 30


@pytest.mark.parametrize("edit, match", [
    (lambda d: d["LineTypes"][2].__setitem__("ID", 0.2), "ID"),
    (lambda d: d["LineTypes"][2].__setitem__("MaterialDensity", float("inf")), "finite"),
])
def test_line_type_inputs_outside_the_domain_are_refused(tmp_path, edit, match):
    with pytest.raises((TypeError, ValueError), match=match):
        assembly_totals(_edited(tmp_path, "05_line_types.yml", edit), "Main Buoy")


def _block_b(d):
    return next(b for b in d["6DBuoys"] if b["Name"] == "Block B")


@pytest.mark.parametrize("edit, match", [
    (lambda d: _block_b(d).__setitem__("Mass", float("nan")), "finite"),
    (lambda d: _block_b(d).__setitem__("Mass", None), "real scalar"),
    (lambda d: _block_b(d).__setitem__("Mass", True), "real scalar"),
    (lambda d: _block_b(d).__setitem__("Mass", "31.4"), "real scalar"),
    (lambda d: _block_b(d).__setitem__("Mass", -1.0), "nonnegative"),
    (lambda d: _block_b(d).__setitem__("Volume", float("nan")), "finite"),
    (lambda d: _block_b(d).pop("Mass"), "Mass"),
    (lambda d: _block_b(d).__setitem__("CentreOfMass", [0, 0]), "3 values"),
    (lambda d: _block_b(d).__setitem__("InitialAttitude", [0, float("nan"), 0]), "finite"),
    (lambda d: _block_b(d).__setitem__("MomentsOfInertia", [1, -1, 1]), "non-negative"),
    (lambda d: _block_b(d).__setitem__("Name", "Block A"), "unique"),
])
def test_buoy_inputs_outside_the_domain_are_refused(tmp_path, edit, match):
    with pytest.raises((TypeError, ValueError, KeyError), match=match):
        assembly_totals(_edited(tmp_path, "08_buoys.yml", edit), "Main Buoy")


def test_nan_water_density_is_refused(tmp_path):
    def edit(d):
        d["Environment"]["Density"] = float("nan")
    with pytest.raises(ValueError, match="finite"):
        assembly_totals(_edited(tmp_path, "03_environment.yml", edit), "Main Buoy")


def _patched(monkeypatch, value):
    """Serve the held example with Block B Mass replaced by a NumPy value."""
    original = lsc._include

    def include(source_dir, name):
        data = original(source_dir, name)
        if name == "08_buoys.yml":
            _block_b(data)["Mass"] = value
        return data
    monkeypatch.setattr(lsc, "_include", include)


def test_numpy_integer_mass_is_accepted(monkeypatch):
    _patched(monkeypatch, np.int64(31))
    result = assembly_totals(MANIFOLD, "Main Buoy")
    assert result["buoy_totals"]["mass_kg"] == pytest.approx(119281.0 - 400.0, rel=1e-12)


@pytest.mark.parametrize("value", [
    np.bool_(True), np.timedelta64(31, "s"), np.datetime64("2026-12-26"), 31.4 + 0j,
    np.ma.masked_array(31.4, mask=True), np.float64("nan"),
])
def test_numpy_non_real_mass_is_refused(monkeypatch, value):
    _patched(monkeypatch, value)
    with pytest.raises((TypeError, ValueError)):
        assembly_totals(MANIFOLD, "Main Buoy")


@pytest.mark.parametrize("source_dir, parent", [
    (None, "Main Buoy"), (True, "Main Buoy"), (np.int64(1), "Main Buoy"),
    (MANIFOLD, None), (MANIFOLD, ""), (MANIFOLD, np.bool_(True)),
])
def test_arguments_outside_the_domain_are_refused(source_dir, parent):
    with pytest.raises(TypeError):
        assembly_totals(source_dir, parent)


def test_massless_assembly_is_refused(tmp_path):
    copy = _edited(tmp_path, "07_lines.yml", lambda d: d.__setitem__("Lines", []))

    def massless(d):
        for b in d["6DBuoys"]:
            b["Mass"] = 0.0
    path = copy / "includes" / "08_buoys.yml"
    data = yaml.safe_load(path.read_text(encoding="utf-8"))
    massless(data)
    path.write_text(yaml.safe_dump(data), encoding="utf-8")
    with pytest.raises(ValueError, match="assembly mass_kg"):
        assembly_totals(copy, "Main Buoy")
