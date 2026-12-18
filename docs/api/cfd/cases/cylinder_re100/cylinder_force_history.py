"""Read time, total drag and total lift from an OpenFOAM cylinder case."""
import re

import numpy as np


_COLUMN = re.compile(r"t|time|c(?:d|l|s|m(?:roll|pitch|yaw)?)(?:\(\w+\))?")


def read_force_history(case):
    paths = sorted(case.glob("postProcessing/forceCoeffs/*/coefficient*.dat"))
    if not paths:
        paths = sorted(case.glob("postProcessing/forceCoeffs/*/forceCoeffs*.dat"))
    path = paths[0]

    names = []
    with path.open() as history:
        for line in history:
            line = line.strip()
            if line.startswith("#"):
                tokens = line.lstrip("#").lower().split()
                if tokens and all(_COLUMN.fullmatch(token) for token in tokens):
                    names = tokens
            elif line:
                break

    rows = np.loadtxt(path, comments="#", ndmin=2)
    if len(rows) < 2:
        raise ValueError("insufficient force history: at least two time samples required")
    if names:
        if names[0] not in ("t", "time"):
            names.insert(0, "time")
        if (
            len(names) != rows.shape[1]
            or names.count("cd") != 1
            or names.count("cl") != 1
            or any(name in ("t", "time") for name in names[1:])
        ):
            raise ValueError("force history header must identify time, Cd and Cl unambiguously")
        cd_col, cl_col = names.index("cd"), names.index("cl")
    else:
        if rows.shape[1] < 4:
            raise ValueError("classic force history requires at least four columns: t Cm Cd Cl")
        cd_col, cl_col = 2, 3

    t = rows[:, 0]
    if np.any(t[1:] < t[:-1]):
        raise ValueError("force history time decreases")
    repeated = t[1:] == t[:-1]
    if np.any(rows[1:][repeated] != rows[:-1][repeated]):
        raise ValueError("force history has conflicting samples at the same time")
    return t, rows[:, cd_col], rows[:, cl_col]
