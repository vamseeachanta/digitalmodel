"""Children of the F01 Manifold block turned by more than one rotation (#7305).

OrcaFlex composes a 6D buoy's ``InitialAttitude`` as successive turns: align
the buoy with the connection (parent) axes, apply rotation 1 about Bx, then
rotation 2 about the new By, then rotation 3 about the new (final) Bz
(``docs/domains/orcaflex/reference/6d-buoys-common-data.md``, "Initial
position and attitude", lines 29-34). Every turn is right-handed
(Orcina, OrcaFlex help, "Coordinate systems": positive rotations are
clockwise looking along the axis).

The comparators turn the buoy axes one step at a time, as the manual words
it, and do not import the code under test.
"""

from __future__ import annotations

import math
import shutil
from pathlib import Path

import numpy as np
import pytest
import yaml

from digitalmodel.marine_ops.installation.lift_structure_cases import assembly_totals

ROOT = Path(__file__).resolve().parents[3]
MANIFOLD = ROOT / "docs/domains/orcaflex/examples/modular/F01/F01 Manifold block"


def _edited_copy(tmp_path: Path, name: str, attitude: list[float]) -> Path:
    copy = tmp_path / "m"
    shutil.copytree(MANIFOLD, copy)
    path = copy / "includes" / "08_buoys.yml"
    data = yaml.safe_load(path.read_text(encoding="utf-8"))
    next(b for b in data["6DBuoys"] if b["Name"] == name)["InitialAttitude"] = attitude
    path.write_text(yaml.safe_dump(data), encoding="utf-8")
    return copy


def _rodrigues(axis: np.ndarray, angle_deg: float, vector: np.ndarray) -> np.ndarray:
    """Right-hand turn of ``vector`` about the unit ``axis`` (Rodrigues formula)."""
    a = math.radians(angle_deg)
    return (vector * math.cos(a) + np.cross(axis, vector) * math.sin(a)
            + axis * (axis @ vector) * (1.0 - math.cos(a)))


def _buoy_axes(attitude_deg: list[float]) -> np.ndarray:
    """Columns Bx, By, Bz in parent axes after the three successive turns."""
    axes = [np.eye(3)[:, i] for i in range(3)]
    for index, angle in enumerate(attitude_deg):
        pivot = axes[index].copy()
        axes = [_rodrigues(pivot, angle, v) for v in axes]
    return np.column_stack(axes)


def test_processor_90_30_moves_its_centre_of_mass_by_hand_turns(tmp_path):
    # Processor: position (-1.8, 2.75, -1.0), local centre of mass (0, 0, 2.8).
    # After 90 deg about Bx, Bz points to parent -y and By to parent +z; 30 deg
    # about that By turns Bz towards Bx (+x): Bz = (sin 30, -cos 30, 0).
    totals = assembly_totals(_edited_copy(tmp_path, "Processor", [90, 30, 0]), "Main Buoy")
    processor = next(c for c in totals["components"] if c["name"] == "Processor")
    hand = (-1.8 + 2.8 * 0.5, 2.75 - 2.8 * math.sqrt(3.0) / 2.0, -1.0)
    assert processor["centre_of_mass_m"] == pytest.approx(hand, abs=1e-12)
    assert totals["centre_of_mass_m"] is not None
    assert not any("composition" in item for item in totals["not_established"])


def test_three_rotations_follow_the_x_new_y_new_z_order(tmp_path):
    attitude = [20.0, -35.0, 50.0]
    totals = assembly_totals(_edited_copy(tmp_path, "Block A", attitude), "Main Buoy")
    block = next(c for c in totals["components"] if c["name"] == "Block A")
    axes = _buoy_axes(attitude)
    # Block A: position (1.6, 1.6, -2.0), local centre of mass (0, 0, 0.5).
    raw = yaml.safe_load((MANIFOLD / "includes" / "08_buoys.yml").read_text(encoding="utf-8"))
    source = next(b for b in raw["6DBuoys"] if b["Name"] == "Block A")
    assert source["MomentsOfInertia"] == [14.455, 14.455, 19.55]  # te.m2
    local = np.array(source["CentreOfMass"], dtype=float)
    expected = np.array(source["InitialPosition"], dtype=float) + axes @ local
    assert block["centre_of_mass_m"] == pytest.approx(expected, abs=1e-12)
    own = np.diag(np.array(source["MomentsOfInertia"], dtype=float) * 1000.0)
    assert np.array(block["inertia_about_own_centre_kg_m2"]) == pytest.approx(
        axes @ own @ axes.T, rel=1e-12, abs=1e-9)
    # The same three turns about the fixed parent axes (x, then y, then z)
    # give a different answer, so the test pins the order.
    other = np.eye(3)
    for index in (0, 1, 2):
        turn = [0.0, 0.0, 0.0]
        turn[index] = attitude[index]
        other = _buoy_axes(turn) @ other
    assert not np.allclose(other @ local, axes @ local, atol=1e-6)


def test_compound_attitude_gives_assembly_inertia(tmp_path):
    totals = assembly_totals(_edited_copy(tmp_path, "Processor", [90, 30, 0]), "Main Buoy")
    inertia = np.array(totals["inertia_kg_m2"])
    assert inertia.shape == (3, 3)
    assert inertia == pytest.approx(inertia.T, abs=1e-6)
    assert not any("assembly inertia" in item for item in totals["not_established"])
