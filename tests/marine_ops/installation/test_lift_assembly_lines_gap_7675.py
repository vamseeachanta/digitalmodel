"""F01 Manifold block: lines on the assembly are summed or named (#7675 read).

``assembly_totals`` sums the buoys in ``08_buoys.yml`` and the lines with
both ends on the parent: the block's 30 framework tubes (``07_lines.yml``,
Frame 1 to Frame 30, both ends on Main Buoy) are summed since the #7665
after-merge read (``test_lift_assembly_frame_lines_7665.py``). A line with
an end on the assembly and an end elsewhere or on a child is not summed;
it is named in ``lines_not_summed`` and in ``not_established``, so the
totals do not read as the whole block's. The comparator below reads the
line ends from the YAML directly, without the code under test.

The input checks follow ``digitalmodel.common.validate``: booleans, None,
NaN, text, complex and time values are refused; NumPy integers are accepted.
"""

from __future__ import annotations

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
BUOY_ONLY_COM_M = (-0.0018444, -0.1602938, -1.1278578)
# Buoys 119 281.0 kg plus frames 5 905.4636 kg (1 420.494 steel + 4 484.969
# contents; test_lift_assembly_frame_lines_7665.py).
WITH_FRAMES_KG = 125186.46360057799


def _hand_lines_on_main_buoy(both_ends: bool) -> list[str]:
    data = yaml.safe_load((MANIFOLD / "includes" / "07_lines.yml").read_text(encoding="utf-8"))
    test = all if both_ends else any
    return [line["Name"] for line in data["Lines"]
            if test(end[0] == "Main Buoy" for end in line[KEY])]


def _edited(tmp_path: Path, name: str, edit) -> Path:
    copy = tmp_path / "m"
    shutil.copytree(MANIFOLD, copy)
    path = copy / "includes" / name
    data = yaml.safe_load(path.read_text(encoding="utf-8"))
    edit(data)
    path.write_text(yaml.safe_dump(data), encoding="utf-8")
    return copy


def _buoy(d, name):
    return next(b for b in d["6DBuoys"] if b["Name"] == name)


def test_frame_lines_are_summed_not_named():
    totals = assembly_totals(MANIFOLD, "Main Buoy")
    hand = _hand_lines_on_main_buoy(both_ends=True)
    assert hand == [f"Frame {i}" for i in range(1, 31)]
    assert _hand_lines_on_main_buoy(both_ends=False) == hand
    assert [line["name"] for line in totals["lines"]] == hand
    assert totals["lines_not_summed"] == []
    assert not any("not summed" in gap for gap in totals["not_established"])
    # The buoy sums themselves are unchanged.
    assert totals["buoy_totals"]["mass_kg"] == pytest.approx(119281.0, rel=1e-12)
    assert totals["mass_kg"] == pytest.approx(WITH_FRAMES_KG, rel=1e-12)


def test_child_as_parent_does_not_claim_the_main_buoy_lines():
    # Block B has no line ends and no children: nothing to name.
    totals = assembly_totals(MANIFOLD, "Block B")
    assert totals["lines_not_summed"] == []
    assert not any("lines" in gap for gap in totals["not_established"])


def test_no_lines_file_has_no_lines_gap(tmp_path):
    copy = tmp_path / "m"
    shutil.copytree(MANIFOLD, copy)
    (copy / "includes" / "07_lines.yml").unlink()
    totals = assembly_totals(copy, "Main Buoy")
    assert totals["lines_not_summed"] == []
    assert totals["centre_of_mass_m"] == pytest.approx(BUOY_ONLY_COM_M, abs=5e-7)


def test_line_on_another_object_is_not_named(tmp_path):
    def edit(d):
        for end in d["Lines"][0][KEY]:
            end[0] = "Fixed"
    totals = assembly_totals(_edited(tmp_path, "07_lines.yml", edit), "Main Buoy")
    assert totals["lines_not_summed"] == []
    assert [line["name"] for line in totals["lines"]] == [f"Frame {i}" for i in range(2, 31)]


@pytest.mark.parametrize("edit", [
    lambda d: d["Lines"][0].pop(KEY),
    lambda d: d["Lines"][0].__setitem__(KEY, None),
    lambda d: d["Lines"][0].__setitem__(KEY, []),
    lambda d: d["Lines"][0].__setitem__(KEY, [[None, 0, 0, 0]]),
])
def test_unreadable_line_ends_are_refused(tmp_path, edit):
    with pytest.raises(ValueError, match="end connections"):
        assembly_totals(_edited(tmp_path, "07_lines.yml", edit), "Main Buoy")


@pytest.mark.parametrize("edit", [
    lambda d: _buoy(d, "Block B").__setitem__("Mass", float("nan")),
    lambda d: _buoy(d, "Block B").__setitem__("Mass", None),
    lambda d: _buoy(d, "Block B").__setitem__("Mass", True),
    lambda d: _buoy(d, "Block B").__setitem__("Mass", "31.4"),
    lambda d: _buoy(d, "Block B").__setitem__("Mass", -1.0),
    lambda d: _buoy(d, "Block B").__setitem__("Volume", float("inf")),
    lambda d: _buoy(d, "Block A").__setitem__("CentreOfMass", [0, 0, float("nan")]),
    lambda d: _buoy(d, "Block A").__setitem__("CentreOfMass", [0, 0]),
    lambda d: _buoy(d, "Processor").__setitem__("InitialAttitude", [90, 0]),
    lambda d: _buoy(d, "Processor").__setitem__("InitialAttitude", []),
    lambda d: _buoy(d, "Processor").__setitem__("InitialAttitude", [90, 0, None]),
    lambda d: _buoy(d, "Processor").__setitem__("InitialAttitude", [True, 0, 0]),
    lambda d: _buoy(d, "Processor").__setitem__("InitialPosition", [-1.8, "x", -1.0]),
    lambda d: _buoy(d, "Processor").__setitem__("MomentsOfInertia", [-1, 1, 1]),
    lambda d: _buoy(d, "Main Buoy").__setitem__("CentreOfMass", [0, 0, float("nan")]),
])
def test_buoy_inputs_outside_the_domain_are_refused(tmp_path, edit):
    with pytest.raises((TypeError, ValueError)):
        assembly_totals(_edited(tmp_path, "08_buoys.yml", edit), "Main Buoy")


def test_spar_cylinder_nan_is_refused(tmp_path):
    def edit(d):
        spar = next(b for b in d["6DBuoys"] if b["BuoyType"] == "Spar buoy")
        spar["Cylinders"][0]["CylinderLength"] = float("nan")
    with pytest.raises(ValueError):
        assembly_totals(_edited(tmp_path, "08_buoys.yml", edit), "Main Buoy")


@pytest.mark.parametrize("density", [float("nan"), 0.0, None, True])
def test_water_density_outside_the_domain_is_refused(tmp_path, density):
    def edit(d):
        d["Environment"]["Density"] = density
    with pytest.raises((TypeError, ValueError)):
        assembly_totals(_edited(tmp_path, "03_environment.yml", edit), "Main Buoy")


def test_massless_assembly_is_refused(tmp_path):
    def edit(d):
        for b in d["6DBuoys"]:
            b["Mass"] = 0
    copy = _edited(tmp_path, "08_buoys.yml", edit)
    # Without the frame lines, which weigh 5 905 kg.
    (copy / "includes" / "07_lines.yml").unlink()
    with pytest.raises(ValueError, match="assembly mass_kg"):
        assembly_totals(copy, "Main Buoy")


def _patched_mass(monkeypatch, value):
    real_include = lsc._include

    def include(source_dir, name):
        data = real_include(source_dir, name)
        if name == "08_buoys.yml":
            _buoy(data, "Block B")["Mass"] = value
        return data
    monkeypatch.setattr(lsc, "_include", include)


def test_numpy_integer_mass_is_accepted(monkeypatch):
    # 31.4 te -> 31 te: the total drops by 0.4 te, 125 186.464 - 400 = 124 786.464 kg.
    _patched_mass(monkeypatch, np.int64(31))
    assert assembly_totals(MANIFOLD, "Main Buoy")["mass_kg"] == pytest.approx(
        WITH_FRAMES_KG - 400.0, rel=1e-12)


@pytest.mark.parametrize("value", [np.timedelta64(31, "s"), np.datetime64("2026-01-01"),
                                   np.bool_(True), 31.4 + 0j, np.ma.masked])
def test_numpy_non_real_mass_is_refused(monkeypatch, value):
    _patched_mass(monkeypatch, value)
    with pytest.raises((TypeError, ValueError)):
        assembly_totals(MANIFOLD, "Main Buoy")


@pytest.mark.parametrize("source_dir, parent", [
    (True, "Main Buoy"), (None, "Main Buoy"), (1, "Main Buoy"),
    (MANIFOLD, True), (MANIFOLD, None), (MANIFOLD, ""), (MANIFOLD, 1),
])
def test_arguments_outside_the_domain_are_refused(source_dir, parent):
    with pytest.raises(TypeError):
        assembly_totals(source_dir, parent)


@pytest.mark.parametrize("cylinders, message", [("inner above outer", "exceeds outer"),
                                                ([], "non-empty"), (None, "non-empty")])
def test_spar_without_a_positive_wall_or_cylinders_is_refused(tmp_path, cylinders, message):
    """An inner diameter above the outer would count a negative displaced volume."""
    def edit(d):
        spar = next(b for b in d["6DBuoys"] if b["BuoyType"] == "Spar buoy")
        if cylinders == "inner above outer":
            spar["Cylinders"][0]["CylinderInnerDiameter"] = spar["Cylinders"][0]["CylinderOuterDiameter"] + 1.0
        else:
            spar["Cylinders"] = cylinders
    with pytest.raises(ValueError, match=message):
        assembly_totals(_edited(tmp_path, "08_buoys.yml", edit), "Main Buoy")
