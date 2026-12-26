"""After-merge read of PR 8310: the straightness boundary and a missing line-type table.

1. ``_pipe_line`` takes a line as straight when its length L differs from the
   end-to-end distance S by at most 0.1 % of S. For S = 3 m the boundary is
   L = 2.997 m and L = 3.003 m; in binary floating point both give
   |L - S| = 0.0030000000000001137 m, which is above 1e-3 x 3 = 0.003 m, so
   the merged code left both out. Frame 1 is Steel Tube#2 (OD 0.2, ID 0.195 m,
   7.85 te/m3) flooded at 1.025 te/m3:
   1000 pi/4 (7.85 x 0.001975 + 1.025 x 0.038025) = 42.788001 kg/m, so
   3.003 m weighs 128.492367 kg and 2.997 m weighs 128.235639 kg.
2. ``_parent_lines`` read ``["LineTypes"]`` from ``05_line_types.yml`` before
   the missing-data handler, so an empty file, ``LineTypes: ~`` or no file
   raised ``KeyError``, ``TypeError`` or ``FileNotFoundError``. Now each
   parent line is named, not summed, as for an absent individual line type.
"""

from __future__ import annotations

import math
import shutil
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.marine_ops.installation import lift_structure_cases as lsc
from digitalmodel.marine_ops.installation.lift_structure_cases import assembly_totals

ROOT = Path(__file__).resolve().parents[3]
MANIFOLD = ROOT / "docs/domains/orcaflex/examples/modular/F01/F01 Manifold block"
KEY = ("Connection, ConnectionX, ConnectionY, ConnectionZ, ConnectionAzimuth, "
       "ConnectionDeclination, ConnectionGamma, ConnectionReleaseStage, ConnectionzRelativeTo")
BUOYS_KG = 119281.0
KG_PER_M = 1000.0 * math.pi / 4 * (7.85 * (0.2**2 - 0.195**2) + 1.025 * 0.195**2)


def _serve(monkeypatch, name, edit):
    original = lsc._include

    def include(source_dir, included):
        data = original(source_dir, included)
        return edit(data) if included == name else data
    monkeypatch.setattr(lsc, "_include", include)


def _frame_1(monkeypatch, length, a=(0.0, 0.0, 0.0), b=(3.0, 0.0, 0.0)):
    def edit(d):
        frame = d["Lines"][0]
        frame[KEY][0][1:4] = list(a)
        frame[KEY][1][1:4] = list(b)
        frame["Sections"][0]["Length"] = length
        return d
    _serve(monkeypatch, "07_lines.yml", edit)
    return assembly_totals(MANIFOLD, "Main Buoy")


def test_hand_mass_per_metre():
    assert KG_PER_M == pytest.approx(42.788001, abs=5e-7)
    assert KG_PER_M * 3.003 == pytest.approx(128.492367, abs=5e-7)
    assert KG_PER_M * 2.997 == pytest.approx(128.235639, abs=5e-7)
    assert abs(3.003 - 3.0) > 1e-3 * 3.0  # the roundoff the review found


@pytest.mark.parametrize("length", [2.997, 3.003, np.float64(3.003), 3.0])
def test_line_on_the_straightness_boundary_is_summed(monkeypatch, length):
    result = _frame_1(monkeypatch, length)
    assert result["lines_not_summed"] == []
    frame = result["lines"][0]
    assert frame["name"] == "Frame 1"
    assert frame["mass_kg"] == pytest.approx(KG_PER_M * float(length), rel=1e-12)
    # The nodes lie on the chord: centre at its midpoint, whatever the length.
    assert frame["centre_of_mass_m"] == pytest.approx((1.5, 0.0, 0.0), abs=1e-12)


def test_numpy_integer_length_on_a_straight_line_is_summed(monkeypatch):
    result = _frame_1(monkeypatch, np.int64(3))
    assert result["lines"][0]["mass_kg"] == pytest.approx(KG_PER_M * 3.0, rel=1e-12)


@pytest.mark.parametrize("length", [2.9969, 3.0031, 3.003 + 1e-9, 2.997 - 1e-9, 4.0])
def test_line_outside_the_straightness_boundary_is_named(monkeypatch, length):
    result = _frame_1(monkeypatch, length)
    assert result["lines_not_summed"] == ["Frame 1"]
    assert "Frame 1: not straight" in result["not_established"][0]
    assert result["buoy_totals"]["mass_kg"] == pytest.approx(BUOYS_KG, rel=1e-12)


def test_boundary_holds_on_a_skew_chord(monkeypatch):
    # Chord (0,0,0)-(1,2,2) is exactly 3 m; 3.003 m is on the boundary.
    result = _frame_1(monkeypatch, 3.003, b=(1.0, 2.0, 2.0))
    assert result["lines_not_summed"] == []
    result = _frame_1(monkeypatch, 3.0031, b=(1.0, 2.0, 2.0))
    assert result["lines_not_summed"] == ["Frame 1"]


def test_zero_span_line_is_named(monkeypatch):
    result = _frame_1(monkeypatch, 3.0, b=(0.0, 0.0, 0.0))
    assert result["lines_not_summed"] == ["Frame 1"]


@pytest.mark.parametrize("length", [
    float("nan"), float("inf"), None, True, np.bool_(True), np.timedelta64(3, "s"),
    np.datetime64("2026-12-26"), 3.0 + 0j, np.ma.masked_array(3.0, mask=True), "3.0 m", -3.0, 0.0,
])
def test_length_outside_the_domain_is_refused(monkeypatch, length):
    with pytest.raises((TypeError, ValueError)):
        _frame_1(monkeypatch, length)


@pytest.mark.parametrize("table", [{}, None, {"LineTypes": None}, {"LineTypes": []}])
def test_missing_line_type_table_names_every_parent_line(monkeypatch, table):
    _serve(monkeypatch, "05_line_types.yml", lambda d: table)
    result = assembly_totals(MANIFOLD, "Main Buoy")
    assert result["lines"] == []
    assert result["lines_not_summed"] == [f"Frame {k}" for k in range(1, 31)]
    assert "Frame 1: section 1 line type 'Steel Tube#2' is not in the line types" \
        in result["not_established"][0]
    assert result["buoy_totals"]["mass_kg"] == pytest.approx(BUOYS_KG, rel=1e-12)
    assert result["mass_kg"] == pytest.approx(BUOYS_KG, rel=1e-12)


def test_missing_line_types_file_names_every_parent_line(tmp_path):
    copy = tmp_path / "m"
    shutil.copytree(MANIFOLD, copy)
    (copy / "includes" / "05_line_types.yml").unlink()
    result = assembly_totals(copy, "Main Buoy")
    assert len(result["lines_not_summed"]) == 30
    assert result["mass_kg"] == pytest.approx(BUOYS_KG, rel=1e-12)


@pytest.mark.parametrize("table", [
    {"LineTypes": "Steel Tube"}, {"LineTypes": {"Name": "Steel Tube"}}, {"LineTypes": [None]},
    {"LineTypes": [{"OD": 0.3}]}, {"LineTypes": [{"Name": None}]}, ["Steel Tube"],
])
def test_malformed_line_type_table_is_refused(monkeypatch, table):
    _serve(monkeypatch, "05_line_types.yml", lambda d: table)
    with pytest.raises(ValueError, match="line types"):
        assembly_totals(MANIFOLD, "Main Buoy")
