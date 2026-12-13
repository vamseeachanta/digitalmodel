"""Synthetic SI fixture and strict readback for issue #1673, revision 2.

Keyword/output baseline: https://www.dhondt.de/ccx_2.23.pdf (*NODE PRINT).
Connectivity is preordered end/midpoint/end; Gmsh export is not qualified.
"""

import math
import os
import re
import shutil
import subprocess
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.solvers.calculix.inp_writer import INPWriter


def write_cantilever(path, kind, count):
    """Write a 1 m RECT cantilever with a 10 N transverse tip load."""
    if kind not in {"B32", "B31"} or type(count) is not int or count <= 0:
        raise ValueError("Require B32 or B31 and a positive integer element count")
    stride = 2 if kind == "B32" else 1
    nodes = np.zeros((stride * count + 1, 3))
    nodes[:, 0] = np.linspace(0, 1, len(nodes))
    # Synthetic preordered B32 nodes: end, midpoint, end (not Gmsh order).
    connectivity = np.array([[stride * i + j for j in range(stride + 1)]
                             for i in range(count)])
    writer = INPWriter(nodes, {f"Line {stride + 1}": {
        "connectivity": connectivity, "dimension": 1}})
    writer.add_material("STEEL", 210e9, .3)
    writer.add_beam_section(f"EBEAM_{kind}", "STEEL", "RECT", (.02, .02))
    writer.add_node_set("ROOT", [0])
    writer.add_node_set("TIP", [len(nodes) - 1])
    for dof in range(1, 7):
        writer.add_boundary_condition("ROOT", dof)
    writer.add_load("TIP", "cload", 10., direction=(0, 1, 0))
    writer.add_step()
    path = writer.write(path)
    text = path.read_text().replace("*END STEP", "*NODE PRINT, NSET=TIP\nU\n"
                                    "*NODE PRINT, NSET=ROOT\nRF\n*END STEP")
    path.write_text(text)
    return path


def read_vector(text, quantity, name, node):
    """Require exactly one finite three-component row in the named DAT table."""
    header = re.compile(rf"^\s*{re.escape(quantity)}\s+\([^)]+\) for set "
                        rf"{re.escape(name)} and time\s+\S+\s*$", re.IGNORECASE)
    lines = text.splitlines()
    starts = [i for i, line in enumerate(lines) if header.match(line)]
    if len(starts) != 1:
        raise ValueError(f"Expected one {quantity} table for {name}")
    index = starts[0] + 1
    while index < len(lines) and not lines[index].strip():
        index += 1
    rows = []
    while index < len(lines) and lines[index].strip():
        rows.append(lines[index].split())
        index += 1
    if len(rows) != 1 or len(rows[0]) != 4 or int(rows[0][0]) != node:
        raise ValueError(f"Expected one complete row for {name} node {node}")
    values = tuple(float(v.replace("D", "E").replace("d", "e")) for v in rows[0][1:])
    if not all(math.isfinite(value) for value in values):
        raise ValueError(f"Nonfinite {quantity} for {name}")
    return values


def probe_release(executable):
    """CalculiX's official version-only exit is 201; require its banner too."""
    result = subprocess.run([str(executable), "-v"], capture_output=True,
                            text=True, timeout=10)
    banner = re.search(r"\bVersion 2\.23(?=\s|$)", result.stdout + result.stderr)
    if result.returncode not in {0, 201} or not banner:
        raise ValueError("Expected CalculiX Version 2.23 and probe status 0 or 201")


def native_executable():
    """An opted-in native run fails on unavailable or unqualified executables."""
    if os.environ.get("CALCULIX_NATIVE_TESTS") != "1":
        reason = "opt-in unset" if shutil.which("ccx") else "ccx absent from PATH"
        pytest.skip(f"CALCULIX_NATIVE_TESTS=1 required ({reason})")
    value = os.environ.get("CALCULIX_NATIVE_EXECUTABLE")
    if not value or not Path(value).is_file():
        pytest.fail("CALCULIX_NATIVE_EXECUTABLE must name an explicit file")
    executable = Path(value).resolve()
    try:
        probe_release(executable)
    except (OSError, subprocess.TimeoutExpired, ValueError):
        pytest.fail("CalculiX 2.23 version probe failed")
    return executable
