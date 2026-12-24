"""Three-mesh convergence of the elbow peak moment (#6444).

Runs :func:`~.elbow_deck.elbow_bending_deck` with CalculiX on three S8R shell
meshes of the same elbow, reads each moment against end-rotation curve with
:func:`~.elbow_deck.moment_rotation`, takes its peak with
:func:`~.elbow_response.peak_moment` and passes the three peaks to
:func:`digitalmodel.verification.grid_convergence` (Richardson extrapolation
and grid convergence index, safety factor 1.25).

The representative element size is h = sqrt(A / n), with A the analytic
mid-surface area 2 pi r (pi R / 2 + 2 L) and n the element count
nc (nb + 2 nt). Doubling every division count halves h (ratio 2).

A run that stops before its peak gives a lower bound only, so the study
refuses it (raise ``end_rotation``). Each level's ``passed`` flag and drop
are kept in the result. The peak is the largest printed increment, so its
resolution is one rotation increment (``end_rotation / increments``); keep
that fixed across the three meshes.

Accepted input: bend radius, pipe radius and tangent length as for
:func:`~digitalmodel.fea.mesh_machine.components.elbow.elbow_mesh`;
``levels`` exactly three (circumferential, along_bend, along_tangent)
triples of plain or NumPy integers (not booleans), giving three distinct
element sizes; deck keywords as for ``elbow_bending_deck``. NaN, infinity,
None, booleans, complex, text and time values are refused for every input.
"""

from __future__ import annotations

import math
import shutil
import subprocess
from dataclasses import dataclass
from pathlib import Path

from digitalmodel.common.validate import non_negative, positive
from digitalmodel.fea.mesh_machine.components.elbow import _count, elbow_mesh
from digitalmodel.verification import GridConvergence, grid_convergence

from .elbow_deck import elbow_bending_deck, moment_rotation
from .elbow_response import PeakMoment, peak_moment


@dataclass(frozen=True)
class ElbowLevel:
    divisions: tuple[int, int, int]  # circumferential, along_bend, along_tangent
    element_size: float  # sqrt(mid-surface area / element count), length unit
    peak: PeakMoment


@dataclass(frozen=True)
class ElbowStudy:
    levels: tuple[ElbowLevel, ElbowLevel, ElbowLevel]  # fine, medium, coarse
    gci: GridConvergence  # of the peak moment


def element_size(bend_radius, pipe_radius, tangent_length, divisions) -> float:
    """Return sqrt(mid-surface area / element count) of the elbow shell mesh."""
    big_r = positive("bend_radius", bend_radius)
    r = positive("pipe_radius", pipe_radius)
    length = non_negative("tangent_length", tangent_length)
    nc, nb, nt = _divisions(divisions)
    area = 2 * math.pi * r * (math.pi * big_r / 2 + 2 * length)
    return math.sqrt(area / (nc * (nb + 2 * nt)))


def _divisions(level) -> tuple[int, int, int]:
    if isinstance(level, (str, bytes)) or len(level) != 3:
        raise ValueError("each level is (circumferential, along_bend, along_tangent)")
    return (_count("circumferential", level[0], 4),
            _count("along_bend", level[1], 2),
            _count("along_tangent", level[2], 0))


def peak_moment_study(
    bend_radius,
    pipe_radius,
    *,
    tangent_length,
    levels,
    workdir,
    **deck,
) -> ElbowStudy:
    """Run three meshes to past the peak; return each peak and the GCI.

    Every input is checked, and all three decks are written, before ccx runs.
    """
    if isinstance(levels, (str, bytes)) or len(levels) != 3:
        raise ValueError("levels must hold exactly three meshes")
    work = Path(workdir)
    jobs = []
    for level in levels:
        nc, nb, nt = _divisions(level)
        mesh = elbow_mesh(bend_radius, pipe_radius, circumferential=nc,
                          along_bend=nb, tangent_length=tangent_length,
                          along_tangent=nt)
        h = element_size(bend_radius, pipe_radius, tangent_length, (nc, nb, nt))
        jobs.append(((nc, nb, nt), h, mesh, elbow_bending_deck(mesh, **deck)))
    if len({job[1] for job in jobs}) != 3:
        raise ValueError("levels must give three distinct element sizes")
    if shutil.which("ccx") is None:
        raise RuntimeError("CalculiX (ccx) not found on PATH")
    runs = []
    for divisions, h, mesh, text in jobs:
        name = "elbow_{}_{}_{}".format(*divisions)
        (work / f"{name}.inp").write_text(text)
        out = subprocess.run(["ccx", "-i", name], cwd=work, capture_output=True,
                             text=True, timeout=3600)
        if "*ERROR" in out.stdout or out.returncode != 0:
            raise RuntimeError(f"ccx failed on mesh {name}: {out.stdout[-500:]}")
        peak = peak_moment(*moment_rotation(work / f"{name}.dat", mesh))
        if not peak.passed:
            raise ValueError(f"mesh {name} stopped before its peak moment; "
                             "raise end_rotation")
        runs.append(ElbowLevel(divisions, h, peak))
    runs.sort(key=lambda run: run.element_size)
    gci = grid_convergence([run.element_size for run in runs],
                           [run.peak.moment for run in runs])
    return ElbowStudy(tuple(runs), gci)
