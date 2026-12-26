"""Assembly centre of mass of the held F01 Manifold block (#7305).

The comparator is a hand sum of the example's own inputs (te, m, in the
Main Buoy axes), written out here without importing the code under test.
Each child's centre of mass in the parent axes is its ``InitialPosition``
plus its local ``CentreOfMass`` turned by its ``InitialAttitude``:

- 32 mud-mat buoys, 0.25 te each, at z = -2.1 m, placed symmetrically in x
  and y (x sum and y sum are zero);
- 24 roof buoys, 0.12 te each, at z = 1.1 m, symmetric in x and y;
- Block B 31.4 te at (1.7, -1.8, -1.0), local centre of mass at the origin;
- Block A 25 te at (1.6, 1.6, -2.0) with local centre of mass (0, 0, 0.5),
  no rotation: (1.6, 1.6, -1.5);
- Processor 52 te at (-1.8, 2.75, -1.0), attitude (90, 0, 0) deg, local
  centre of mass (0, 0, 2.8): a right-hand 90 deg turn about x takes local
  z to parent -y, so (-1.8, 2.75 - 2.8, -1.0) = (-1.8, -0.05, -1.0);
- Main Buoy 0.001 te at its own origin.
"""

from __future__ import annotations

import shutil
from pathlib import Path

import pytest
import yaml

from digitalmodel.marine_ops.installation.lift_structure_cases import assembly_totals

ROOT = Path(__file__).resolve().parents[3]
MANIFOLD = ROOT / "docs/domains/orcaflex/examples/modular/F01/F01 Manifold block"

HAND_MASS_TE = 0.001 + 32 * 0.25 + 52 + 25 + 31.4 + 24 * 0.12
HAND_MOMENT_TE_M = (
    31.4 * 1.7 + 25 * 1.6 + 52 * -1.8,
    31.4 * -1.8 + 25 * 1.6 + 52 * -0.05,
    32 * 0.25 * -2.1 + 24 * 0.12 * 1.1 + 31.4 * -1.0 + 25 * -1.5 + 52 * -1.0,
)
HAND_COM_M = tuple(m / HAND_MASS_TE for m in HAND_MOMENT_TE_M)


def test_manifold_centre_of_mass_equals_hand_sum():
    totals = assembly_totals(MANIFOLD, "Main Buoy")
    assert totals["centre_of_mass_m"] == pytest.approx(HAND_COM_M, abs=1e-9)
    # Rounded values for the record: (-0.002, -0.160, -1.128) m.
    assert totals["centre_of_mass_m"] == pytest.approx((-0.0018444, -0.1602938, -1.1278578),
                                                       abs=5e-7)
    # That value is the 6D buoys' only: the 30 frame lines on the Main Buoy
    # are not summed, and the first not_established entry says so (#7675 read).
    assert "centre of mass" in totals["not_established"][0]
    assert "6D buoys only" in totals["not_established"][0]


def test_processor_rotation_moves_its_centre_of_mass_to_parent_minus_y():
    totals = assembly_totals(MANIFOLD, "Main Buoy")
    processor = next(c for c in totals["components"] if c["name"] == "Processor")
    assert processor["centre_of_mass_m"] == pytest.approx((-1.8, -0.05, -1.0), abs=1e-9)


def _edited_copy(tmp_path: Path, name: str, attitude: list[float]) -> Path:
    copy = tmp_path / "m"
    shutil.copytree(MANIFOLD, copy)
    path = copy / "includes" / "08_buoys.yml"
    data = yaml.safe_load(path.read_text(encoding="utf-8"))
    next(b for b in data["6DBuoys"] if b["Name"] == name)["InitialAttitude"] = attitude
    path.write_text(yaml.safe_dump(data), encoding="utf-8")
    return copy


def test_compound_child_attitude_keeps_mass_and_gives_centre_of_mass(tmp_path):
    # The x, new y, new z composition is checked by hand turns in
    # test_lift_assembly_compound_attitude_7305.py.
    totals = assembly_totals(_edited_copy(tmp_path, "Processor", [90, 30, 0]), "Main Buoy")
    assert totals["centre_of_mass_m"] is not None
    assert not any("non-zero rotation" in item for item in totals["not_established"])
    assert totals["mass_kg"] == pytest.approx(HAND_MASS_TE * 1000.0, rel=1e-12)


def test_single_rotation_about_z_turns_local_x(tmp_path):
    # Block A local centre of mass (0, 0, 0.5) lies on z, so a turn about z
    # leaves it in place; the assembly centre of mass is unchanged.
    totals = assembly_totals(_edited_copy(tmp_path, "Block A", [0, 0, 45]), "Main Buoy")
    assert totals["centre_of_mass_m"] == pytest.approx(HAND_COM_M, abs=1e-9)
