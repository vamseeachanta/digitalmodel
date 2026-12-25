"""Three-mesh convergence of the elbow peak moment (#6444).

Runs :func:`~.elbow_deck.elbow_bending_deck` with CalculiX on three S8R shell
meshes of the same elbow, reads each moment against end-rotation curve with
:func:`~.elbow_deck.moment_rotation`, takes its peak with
:func:`~.elbow_response.peak_moment` and passes the three peaks to
:func:`digitalmodel.verification.grid_convergence` (Richardson extrapolation
and grid convergence index, safety factor 1.25).

The representative element size is h = sqrt(A / n), with A the analytic
mid-surface area 2 pi r (pi R / 2 + 2 L) and n the element count
nc (nb + 2 nt). Doubling every division count halves h (ratio 2). The GCI
assumes one refinement ratio in every direction (NASA GRC, "Examining
Spatial (Grid) Convergence"); h does not check that, so refine nc, nb and
nt by the same factor. The two ratios
of h, medium/fine and coarse/medium, must each be at least 1.1; this is
checked from ``levels`` before ccx runs.

Positive ``end_rotation`` closes the bend, negative opens it. The study
takes the peak of the moment and rotation multiplied by the sign of
``end_rotation``, so both modes give a positive peak moment (a magnitude).

A run that stops before its peak gives a lower bound only, so the study
refuses it (raise ``end_rotation``). Each level's ``passed`` flag and drop
are kept in the result. The peak is the largest printed increment, so its
resolution is one rotation increment (``end_rotation / increments``); keep
that fixed across the three meshes.

Accepted input: bend radius, pipe radius, tangent length and division
counts as for
:func:`~digitalmodel.fea.mesh_machine.components.elbow.elbow_mesh` (pipe
radius below bend radius, even circumferential and along_bend counts,
along_tangent zero exactly when tangent length is zero), also in
:func:`element_size`; ``levels`` exactly three (circumferential,
along_bend, along_tangent) triples of plain or NumPy integers (not
booleans), giving element sizes whose ratios are at least 1.1; deck keywords as for ``elbow_bending_deck``. NaN, infinity,
None, booleans, complex, text and time values are refused for every input.
"""

from __future__ import annotations

import math
import shutil
import subprocess
from dataclasses import dataclass
from pathlib import Path

from digitalmodel.fea.mesh_machine.components.elbow import elbow_inputs, elbow_mesh
from digitalmodel.verification import GridConvergence, grid_convergence

from .elbow_deck import elbow_bending_deck, moment_rotation
from .elbow_response import PeakMoment, peak_moment


MIN_RATIO = 1.1  # smallest refinement ratio grid_convergence accepts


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
    """Return sqrt(mid-surface area / element count) of the elbow shell mesh.

    Refuses every input that :func:`elbow_mesh` refuses.
    """
    big_r, r, length, nc, nb, nt = elbow_inputs(
        bend_radius, pipe_radius, tangent_length, *_divisions(divisions))
    area = 2 * math.pi * r * (math.pi * big_r / 2 + 2 * length)
    return math.sqrt(area / (nc * (nb + 2 * nt)))


def _divisions(level) -> tuple:
    if isinstance(level, (str, bytes)) or len(level) != 3:
        raise ValueError("each level is (circumferential, along_bend, along_tangent)")
    return level[0], level[1], level[2]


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
        h = element_size(bend_radius, pipe_radius, tangent_length, level)
        _, _, _, nc, nb, nt = elbow_inputs(bend_radius, pipe_radius,
                                           tangent_length, *level)
        mesh = elbow_mesh(bend_radius, pipe_radius, circumferential=nc,
                          along_bend=nb, tangent_length=tangent_length,
                          along_tangent=nt)
        jobs.append(((nc, nb, nt), h, mesh, elbow_bending_deck(mesh, **deck)))
    h1, h2, h3 = sorted(job[1] for job in jobs)
    if min(h2 / h1, h3 / h2) < MIN_RATIO:
        raise ValueError("levels must give element-size ratios of at least "
                         f"{MIN_RATIO}: r21={h2 / h1:.3f}, r32={h3 / h2:.3f}")
    # elbow_bending_deck has checked end_rotation: finite, non-zero, real.
    sign = math.copysign(1.0, float(deck["end_rotation"]))
    if shutil.which("ccx") is None:
        raise RuntimeError("CalculiX (ccx) not found on PATH")
    names = []
    for divisions, _, _, text in jobs:
        name = "elbow_{}_{}_{}".format(*divisions)
        (work / f"{name}.inp").write_text(text)
        names.append(name)
    runs = []
    for name, (divisions, h, mesh, _) in zip(names, jobs):
        out = subprocess.run(["ccx", "-i", name], cwd=work, capture_output=True,
                             text=True, timeout=3600)
        if "*ERROR" in out.stdout or out.returncode != 0:
            raise RuntimeError(f"ccx failed on mesh {name}: {out.stdout[-500:]}")
        rotation, moment = moment_rotation(work / f"{name}.dat", mesh)
        peak = peak_moment(sign * rotation, sign * moment)
        if not peak.passed:
            raise ValueError(f"mesh {name} stopped before its peak moment; "
                             "raise end_rotation")
        runs.append(ElbowLevel(divisions, h, peak))
    runs.sort(key=lambda run: run.element_size)
    gci = grid_convergence([run.element_size for run in runs],
                           [run.peak.moment for run in runs])
    return ElbowStudy(tuple(runs), gci)
