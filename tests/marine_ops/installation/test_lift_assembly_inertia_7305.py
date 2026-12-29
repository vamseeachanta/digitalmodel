"""Assembly inertia of the held F01 Manifold block (#7305).

The OrcaFlex 6D buoy ``MomentsOfInertia`` are the diagonal terms of the
structural inertia about the buoy centre of mass, along the buoy axes, with
zero off-diagonal terms (``docs/domains/orcaflex/reference/6d-buoys-common-data.md``,
"Moments of inertia", lines 54 and 58). The assembly inertia about the
assembly centre of mass, in the parent (Main Buoy) axes, is the sum over the
parts of R I R^T plus the parallel-axis term m (|d|^2 E - d d^T), with d the
part centre of mass less the assembly centre of mass.

The comparator below is written with numpy from the example's own inputs and
does not import the code under test's helpers. The Processor is the only
turned part: (90, 0, 0) deg, a right-hand turn about x, which swaps its local
y and z inertias: (129.432, 129.432, 24) te.m2 becomes (129.432, 24, 129.432).

The 30 framework lines with both ends on the Main Buoy are parts too
(#7665 after-merge read). Each is one segment, so OrcaFlex lumps half its
mass at each end node (Orcina, "Line theory: Overview"); the comparator adds
those end nodes as point masses.
"""

from __future__ import annotations

import shutil
from pathlib import Path

import numpy as np
import pytest
import yaml

from digitalmodel.marine_ops.installation.lift_structure_cases import assembly_totals

ROOT = Path(__file__).resolve().parents[3]
MANIFOLD = ROOT / "docs/domains/orcaflex/examples/modular/F01/F01 Manifold block"


def _hand_inertia_kg_m2() -> np.ndarray:
    buoys = yaml.safe_load((MANIFOLD / "includes" / "08_buoys.yml").read_text(encoding="utf-8"))
    parts = [b for b in buoys["6DBuoys"] if b["Name"] == "Main Buoy" or b["Connection"] == "Main Buoy"]
    masses, centres, tensors = [], [], []
    for b in parts:
        own = np.diag(np.array(b["MomentsOfInertia"], dtype=float) * 1000.0)
        local_com = np.array(b["CentreOfMass"], dtype=float)
        if b["Name"] == "Main Buoy":
            rotation, origin = np.eye(3), np.zeros(3)
        else:
            ax, ay, az = np.radians(b["InitialAttitude"])
            assert ay == 0.0 and az == 0.0  # F01: only turns about x
            c, s = np.cos(ax), np.sin(ax)
            rotation = np.array([[1, 0, 0], [0, c, -s], [0, s, c]])
            origin = np.array(b["InitialPosition"], dtype=float)
        masses.append(float(b["Mass"]) * 1000.0)
        centres.append(origin + rotation @ local_com)
        tensors.append(rotation @ own @ rotation.T)
    inc = MANIFOLD / "includes"
    types = {t["Name"]: t for t in yaml.safe_load((inc / "05_line_types.yml").read_text())["LineTypes"]}
    key = ("Connection, ConnectionX, ConnectionY, ConnectionZ, ConnectionAzimuth, "
           "ConnectionDeclination, ConnectionGamma, ConnectionReleaseStage, ConnectionzRelativeTo")
    for line in yaml.safe_load((inc / "07_lines.yml").read_text())["Lines"]:
        if line[key][0][0] != "Main Buoy":
            continue
        (section,) = line["Sections"]
        t = types[section["LineType"]]
        kg = 1000.0 * np.pi / 4 * (t["MaterialDensity"] * (t["OD"] ** 2 - t["ID"] ** 2)
                                   + line["ContentsDensity"] * t["ID"] ** 2) * section["Length"]
        for end in line[key]:
            masses.append(kg / 2)
            centres.append(np.array(end[1:4], dtype=float))
            tensors.append(np.zeros((3, 3)))
    masses = np.array(masses)
    centre = (masses[:, None] * np.array(centres)).sum(axis=0) / masses.sum()
    total = np.zeros((3, 3))
    for m, x, tensor in zip(masses, centres, tensors):
        d = x - centre
        total += tensor + m * (d @ d * np.eye(3) - np.outer(d, d))
    return total


def test_manifold_inertia_equals_numpy_parallel_axis_sum():
    totals = assembly_totals(MANIFOLD, "Main Buoy")
    inertia = np.array(totals["inertia_kg_m2"])
    assert inertia.shape == (3, 3)
    assert inertia == pytest.approx(_hand_inertia_kg_m2(), rel=1e-12, abs=1e-6)
    assert inertia == pytest.approx(inertia.T, abs=1e-6)
    assert not any("assembly inertia" in item for item in totals["not_established"])


def test_processor_turn_about_x_swaps_its_y_and_z_inertia():
    totals = assembly_totals(MANIFOLD, "Main Buoy")
    processor = next(c for c in totals["components"] if c["name"] == "Processor")
    assert np.array(processor["inertia_about_own_centre_kg_m2"]) == pytest.approx(
        np.diag([129432.0, 24000.0, 129432.0]), abs=1e-6)


def test_compound_child_attitude_gives_inertia_with_the_same_trace_shift(tmp_path):
    copy = tmp_path / "m"
    shutil.copytree(MANIFOLD, copy)
    path = copy / "includes" / "08_buoys.yml"
    data = yaml.safe_load(path.read_text(encoding="utf-8"))
    next(b for b in data["6DBuoys"] if b["Name"] == "Processor")["InitialAttitude"] = [90, 30, 0]
    path.write_text(yaml.safe_dump(data), encoding="utf-8")
    totals = assembly_totals(copy, "Main Buoy")
    assert totals["inertia_kg_m2"] is not None
    assert not any("assembly inertia" in item for item in totals["not_established"])
    # A turn keeps each part's own trace (R I R^T), so the assembly trace
    # changes only through the parallel-axis terms of the moved centre.
    processor = next(c for c in totals["components"] if c["name"] == "Processor")
    assert np.trace(np.array(processor["inertia_about_own_centre_kg_m2"])) == pytest.approx(
        (129.432 + 129.432 + 24.0) * 1000.0, rel=1e-12)
