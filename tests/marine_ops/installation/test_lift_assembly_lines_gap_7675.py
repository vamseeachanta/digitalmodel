"""The F01 assembly totals mark the framework lines they leave out (#7675 read).

``assembly_totals`` sums the 6D buoys of the F01 Manifold block. The 30
framework tubes ``Frame 1`` to ``Frame 30`` in ``07_lines.yml`` have both
ends on ``Main Buoy`` and are not summed, so the reported centre of mass
(-0.0018444, -0.1602938, -1.1278578) m is the buoys' only. The comparator
is the example file itself: the line names are read here with PyYAML,
without the code under test. The values of the buoy sums do not change.

The input-domain tests feed edited copies of the example through the
module's own include reader and check each refusal.
"""

from __future__ import annotations

import copy
import shutil
from pathlib import Path

import numpy as np
import pytest
import yaml

from digitalmodel.marine_ops.installation import lift_structure_cases as lsc

ROOT = Path(__file__).resolve().parents[3]
MANIFOLD = ROOT / "docs/domains/orcaflex/examples/modular/F01/F01 Manifold block"
FRAMES = [f"Frame {k}" for k in range(1, 31)]


def _file_frames() -> list[str]:
    data = yaml.safe_load((MANIFOLD / "includes/07_lines.yml").read_text(encoding="utf-8"))
    key = next(k for k in data["Lines"][0] if k.startswith("Connection,"))
    return [line["Name"] for line in data["Lines"]
            if any(row[0] == "Main Buoy" for row in line[key])]


def test_example_holds_thirty_frames_on_the_parent():
    assert _file_frames() == FRAMES


def test_manifold_totals_name_the_frame_lines_not_summed():
    totals = lsc.assembly_totals(MANIFOLD, "Main Buoy")
    assert totals["lines_not_summed"] == FRAMES
    first = totals["not_established"][0]
    assert first.startswith("lines with an end on the assembly (30: Frame 1, Frame 2,")
    assert "centre of mass" in first and "6D buoys only" in first
    # The buoy sums themselves are unchanged.
    assert totals["mass_kg"] == pytest.approx(119281.0, abs=1e-6)
    assert totals["centre_of_mass_m"] == pytest.approx(
        (-0.0018443842690792336, -0.16029376011267507, -1.1278577476714648), abs=1e-12)


def test_no_lines_file_gives_no_gap_entry(tmp_path):
    work = tmp_path / "m"
    shutil.copytree(MANIFOLD, work)
    (work / "includes/07_lines.yml").unlink()
    totals = lsc.assembly_totals(work, "Main Buoy")
    assert totals["lines_not_summed"] == []
    assert not any("lines with an end" in item for item in totals["not_established"])


def test_a_line_on_a_child_is_named(tmp_path):
    work = tmp_path / "m"
    shutil.copytree(MANIFOLD, work)
    path = work / "includes/07_lines.yml"
    data = yaml.safe_load(path.read_text(encoding="utf-8"))
    key = next(k for k in data["Lines"][0] if k.startswith("Connection,"))
    crane = next(line for line in data["Lines"] if line["Name"] == "Crane Wire")
    crane[key][1][0] = "Block A"
    path.write_text(yaml.safe_dump(data), encoding="utf-8")
    named = lsc.assembly_totals(work, "Main Buoy")["lines_not_summed"]
    assert sorted(named) == sorted([*FRAMES, "Crane Wire"])


def _patched(monkeypatch, edit):
    original = lsc._include

    def include(source_dir, name):
        data = copy.deepcopy(original(source_dir, name))
        return edit(name, data) or data

    monkeypatch.setattr(lsc, "_include", include)


def _set_buoy(buoy, key, value):
    def edit(name, data):
        if name == "08_buoys.yml":
            next(b for b in data["6DBuoys"] if b["Name"] == buoy)[key] = value
    return edit


BAD = [
    pytest.param(float("nan"), id="nan"),
    pytest.param(float("inf"), id="inf"),
    pytest.param(None, id="none"),
    pytest.param(True, id="bool"),
    pytest.param(np.bool_(True), id="numpy-bool"),
    pytest.param(np.timedelta64(1, "s"), id="timedelta64"),
    pytest.param(np.datetime64("2026-12-26"), id="datetime64"),
    pytest.param(1 + 0j, id="complex"),
    pytest.param("31.4", id="text"),
]


@pytest.mark.parametrize("value", BAD)
def test_bad_scalar_mass_is_refused(monkeypatch, value):
    _patched(monkeypatch, _set_buoy("Block B", "Mass", value))
    with pytest.raises((TypeError, ValueError)):
        lsc.assembly_totals(MANIFOLD, "Main Buoy")


@pytest.mark.parametrize("value", BAD)
def test_bad_attitude_entry_is_refused(monkeypatch, value):
    _patched(monkeypatch, _set_buoy("Processor", "InitialAttitude", [90, value, 0]))
    with pytest.raises((TypeError, ValueError)):
        lsc.assembly_totals(MANIFOLD, "Main Buoy")


@pytest.mark.parametrize("key", ["CentreOfMass", "InitialPosition", "MomentsOfInertia"])
@pytest.mark.parametrize("value", [[0.0, float("nan"), 0.0], [0.0, None, 0.0], [0.0, 0.0],
                                   np.ma.masked_array([0.0, 1.0, 2.0], mask=[0, 1, 0])],
                         ids=["nan", "none", "short", "masked"])
def test_bad_vectors_are_refused(monkeypatch, key, value):
    _patched(monkeypatch, _set_buoy("Block A", key, value))
    with pytest.raises((TypeError, ValueError)):
        lsc.assembly_totals(MANIFOLD, "Main Buoy")


@pytest.mark.parametrize("attitude", [[], [90, 0]], ids=["empty", "short"])
def test_short_attitude_is_refused(monkeypatch, attitude):
    _patched(monkeypatch, _set_buoy("Processor", "InitialAttitude", attitude))
    with pytest.raises(ValueError, match="three values"):
        lsc.assembly_totals(MANIFOLD, "Main Buoy")


def test_missing_column_raises_key_error(monkeypatch):
    def edit(name, data):
        if name == "08_buoys.yml":
            del next(b for b in data["6DBuoys"] if b["Name"] == "Block A")["CentreOfMass"]
    _patched(monkeypatch, edit)
    with pytest.raises(KeyError):
        lsc.assembly_totals(MANIFOLD, "Main Buoy")


def test_negative_mass_and_moment_are_refused(monkeypatch):
    _patched(monkeypatch, _set_buoy("Block B", "Mass", -1.0))
    with pytest.raises(ValueError, match="nonnegative"):
        lsc.assembly_totals(MANIFOLD, "Main Buoy")
    _patched(monkeypatch, _set_buoy("Block B", "MomentsOfInertia", [1.0, -1.0, 1.0]))
    with pytest.raises(ValueError, match="non-negative"):
        lsc.assembly_totals(MANIFOLD, "Main Buoy")


def test_massless_assembly_is_refused(monkeypatch):
    def edit(name, data):
        if name == "08_buoys.yml":
            for b in data["6DBuoys"]:
                b["Mass"] = 0
    _patched(monkeypatch, edit)
    with pytest.raises(ValueError, match="assembly mass"):
        lsc.assembly_totals(MANIFOLD, "Main Buoy")


@pytest.mark.parametrize("value", [0.0, float("nan"), True, None], ids=["zero", "nan", "bool", "none"])
def test_bad_water_density_is_refused(monkeypatch, value):
    def edit(name, data):
        if name == "03_environment.yml":
            data["Environment"]["Density"] = value
    _patched(monkeypatch, edit)
    with pytest.raises((TypeError, ValueError)):
        lsc.assembly_totals(MANIFOLD, "Main Buoy")


def test_spar_inner_above_outer_is_refused(monkeypatch):
    def edit(name, data):
        if name == "08_buoys.yml":
            spar = next(b for b in data["6DBuoys"] if b["Name"] == "Processor")
            spar["Cylinders"][0]["CylinderInnerDiameter"] = 9.0
    _patched(monkeypatch, edit)
    with pytest.raises(ValueError, match="exceeds outer"):
        lsc.assembly_totals(MANIFOLD, "Main Buoy")


def test_numpy_numbers_give_the_same_totals(monkeypatch):
    base = lsc.assembly_totals(MANIFOLD, "Main Buoy")

    def edit(name, data):
        if name == "08_buoys.yml":
            b = next(b for b in data["6DBuoys"] if b["Name"] == "Processor")
            b["Mass"] = np.int64(52)
            b["InitialAttitude"] = [np.int32(90), np.float64(0.0), np.int8(0)]
            b["CentreOfMass"] = np.array([0, 0, 2.8])
    _patched(monkeypatch, edit)
    assert lsc.assembly_totals(MANIFOLD, "Main Buoy")["centre_of_mass_m"] == pytest.approx(
        base["centre_of_mass_m"], abs=1e-15)


@pytest.mark.parametrize("name", [None, True, 1, b"Main Buoy"])
def test_parent_name_must_be_text(name):
    with pytest.raises(TypeError):
        lsc.assembly_totals(MANIFOLD, name)


def test_line_with_non_text_end_is_refused(tmp_path):
    work = tmp_path / "m"
    shutil.copytree(MANIFOLD, work)
    path = work / "includes/07_lines.yml"
    data = yaml.safe_load(path.read_text(encoding="utf-8"))
    key = next(k for k in data["Lines"][0] if k.startswith("Connection,"))
    data["Lines"][0][key][0][0] = None
    path.write_text(yaml.safe_dump(data), encoding="utf-8")
    with pytest.raises(TypeError, match="end connections"):
        lsc.assembly_totals(work, "Main Buoy")
