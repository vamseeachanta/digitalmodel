"""CalculiX cards and single-step output for the quarter-nozzle example."""

import os
import subprocess

import numpy as np

from ..owned_process import run_owned
from .result_parser import CalculiXResultParser


def model_cards(xyz, cells):
    yield "*NODE,NSET=ALL"
    for i, (x, y, z) in enumerate(xyz, 1):
        yield f"{i},{x:.12g},{y:.12g},{z:.12g}"
    yield "*ELEMENT,TYPE=C3D20R,ELSET=WALL"
    for i, row in enumerate(cells + 1, 1):
        yield f"{i}," + ",".join(map(str, row[:15])) + ","
        yield ",".join(map(str, row[15:]))
    yield "*MATERIAL,NAME=ELASTIC\n*ELASTIC\n200000.,0.3\n*EXPANSION\n1.2e-5"
    yield "*SOLID SECTION,ELSET=WALL,MATERIAL=ELASTIC"


def pressure_cards(faces):
    yield "*DLOAD"
    for face, ids, load in faces:
        for i in ids:
            yield f"{i + 1},P{face},{load:.12g}"


def boundary_cards(fixed):
    if not np.isin(fixed, (0, 1)).all():
        raise ValueError("Restraints must be Boolean or binary")
    yield "*BOUNDARY"
    for i, dof in np.argwhere(fixed):
        yield f"{i + 1},{dof + 1},{dof + 1}"
    yield "*STEP\n*STATIC"


def run_deck(directory, cards):
    directory.mkdir(parents=True, exist_ok=True)
    path = directory / "vessel.inp"
    path.write_text("\n".join(cards) + "\n")
    argv, env = ["ccx", "-i", "vessel"], {**os.environ, "OMP_NUM_THREADS": "1"}
    if os.name == "posix":  # kill the whole process group on timeout (#2096)
        result = run_owned(argv, 180, cwd=directory, env=env)
    else:
        result = subprocess.run(argv, cwd=directory, timeout=180, env=env,
                                stdout=subprocess.PIPE, stderr=subprocess.STDOUT, text=True)
    if (
        result.returncode
        or "*ERROR" in result.stdout
        or "Job finished" not in result.stdout
    ):
        raise RuntimeError(result.stdout[-2000:])
    parser = CalculiXResultParser("vessel", directory)
    last = parser.parse_sta_file()["last_converged"]
    if not last or not np.isclose(last["step_time"], 1, atol=1e-6, rtol=0):
        raise RuntimeError("Static step did not reach full load")
    return parser.parse_frd_file()


def stress_tensors(results, ids):
    """Select FRD tensors by zero-based mesh node indices."""
    components = ("sxx", "syy", "szz", "sxy", "syz", "szx")
    return np.array([[results["stresses"][i + 1][k] for k in components] for i in ids])


def nodal_forces(directory, count):
    """Read the single full-load RF table for ALL in mesh order (N)."""
    lines = (directory / "vessel.dat").read_text().splitlines()
    header = "forces (fx,fy,fz) for set ALL and time"
    rows = [i for i, line in enumerate(lines) if line.strip().startswith("forces ")]
    if len(rows) != 1:
        raise ValueError("Expected one RF table")
    start = rows[0]
    label, time = lines[start].rsplit(maxsplit=1)
    if " ".join(label.split()) != header or float(time.replace("D", "E")) != 1:
        raise ValueError("Expected full-load forces for ALL")
    forces = np.full((count, 3), np.nan)
    for line in lines[start + 1 :]:
        if not line.strip():
            continue
        node, fx, fy, fz = line.split()
        i = int(node) - 1
        if not 0 <= i < count or not np.isnan(forces[i]).all():
            raise ValueError("Invalid or duplicate RF node")
        vector = [float(value.replace("D", "E")) for value in (fx, fy, fz)]
        if not np.isfinite(vector).all():
            raise ValueError("Nonfinite RF vector")
        forces[i] = vector
    if not np.isfinite(forces).all():
        raise ValueError("Missing or nonfinite RF vector")
    return forces
