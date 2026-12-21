"""Numerical screens for the closed, pressure-only quarter vessel in PR #5585."""

from dataclasses import dataclass
from math import pi
from pathlib import Path
from typing import NamedTuple

import numpy as np

from digitalmodel.common.limits import within_limit, within_limit_each
from digitalmodel.solvers.calculix import nozzle as ccx
from digitalmodel.solvers.calculix.stress_linearization import equivalent
from digitalmodel.verification import grid_convergence

from .components.nozzle import QuarterNozzle, Vessel
from .convergence import ConvergenceResult, MeshLevel, Tolerance, assess_convergence
from .interpret import Recovery, SCLEvidence, interpret_scl
from .schema import EvidenceStatus, Pressure


class RemoteStress(NamedTuple):
    hoop_mpa: float
    axial_mpa: float
    von_mises_mpa: float


def thin_cylinder(
    pressure_mpa: float, mean_radius_mm: float, thickness_mm: float
) -> RemoteStress:
    """Closed-end thin-wall membrane approximation, away from the junction."""
    if not all(
        np.isfinite(x) and x > 0 for x in (pressure_mpa, mean_radius_mm, thickness_mm)
    ):
        raise ValueError("Require positive finite pressure, mean radius and thickness")
    hoop = pressure_mpa * mean_radius_mm / thickness_mm
    axial = hoop / 2
    vm, _ = equivalent([axial, hoop, 0, 0, 0, 0])
    return RemoteStress(hoop, axial, float(vm))


@dataclass(frozen=True)
class Balance:
    force_n: np.ndarray
    moment_n_mm: np.ndarray
    force_scale_n: float
    moment_scale_n_mm: float

    @property
    def balanced(self):
        return within_limit(
            np.linalg.norm(self.force_n), 0.01 * self.force_scale_n
        ) and within_limit(
            np.linalg.norm(self.moment_n_mm), 0.01 * self.moment_scale_n_mm
        )


def reaction_balance(model: QuarterNozzle, rf: np.ndarray) -> Balance:
    """RF includes distributed loads as well as reactions. Sum ALL nodes once."""
    if rf.shape != model.nodes_mm.shape or not np.isfinite(rf).all():
        raise ValueError("Require one finite force vector per node")
    v = model.vessel
    scale = model.pressure.mpa * pi * v.a**2 / 2  # thrust on half the shell end
    if not (np.where(model.fixed, rf, 0).sum(axis=0)[:2] < 0).all():
        raise ValueError("Missing opposing symmetry reactions")
    return Balance(
        rf.sum(axis=0),
        np.cross(model.nodes_mm, rf).sum(axis=0),
        scale,
        scale * v.half_length,
    )


@dataclass(frozen=True)
class PressureLevel:
    layers: int
    splits: int
    elements: int
    far: SCLEvidence
    crown: SCLEvidence
    junction: SCLEvidence
    edge_max_mpa: float
    balance: Balance

    @property
    def remote(self):
        tensor = self.far.line.membrane
        return RemoteStress(tensor[1], tensor[0], float(equivalent(tensor)[0]))


def _solve(directory, model):
    result = ccx.run_deck(directory, model.deck(balance=True))
    rf = ccx.nodal_forces(directory, len(model.nodes_mm))

    def sample(name):
        path, ids, points = model.station(name)
        return interpret_scl(
            path,
            points,
            ccx.stress_tensors(result, ids),
            recovery=Recovery.NODAL_AVERAGED,
            source="vessel.frd, static step 1 at full pressure",
        )

    edge = ccx.stress_tensors(result, model.edge_nodes)
    return PressureLevel(
        model.layers,
        model.splits,
        len(model.elements),
        sample("far"),
        sample("crown"),
        sample("junction"),
        float(max(equivalent(edge)[0])),
        reaction_balance(model, rf),
    )


def corner_convergence(h, values):
    """Signed order on the last three halvings, with GCI only for decay."""
    sizes = np.asarray(h[-3:])
    if (
        len(h) != len(values)
        or len(sizes) != 3
        or not np.all(sizes > 0)
        or not np.allclose(sizes[:-1], 2 * sizes[1:])
    ):
        raise ValueError("Expected three successive mesh sizes with ratio two")
    coarse, fine = np.diff(values[-3:])
    if coarse * fine <= 0:
        return None, None, None
    p = np.log2(coarse / fine)
    if p <= 0:
        return p, None, None
    study = grid_convergence(sizes[::-1], values[-3:][::-1])
    return study.p, study.gci_fine_pct, study.f_ext


@dataclass(frozen=True)
class NozzleStudy:
    levels: tuple[PressureLevel, ...]
    reference: RemoteStress
    remote_error_pct: np.ndarray
    global_scl: ConvergenceResult
    local_scl: ConvergenceResult
    corner_order: float | None

    @property
    def status(self) -> EvidenceStatus:
        if (
            np.all(within_limit_each(self.remote_error_pct, 5))
            and all(row.balance.balanced for row in self.levels)
            and self.global_scl.status
            == self.local_scl.status
            == EvidenceStatus.NUMERICALLY_CONVERGED
        ):
            return EvidenceStatus.REFERENCE_MATCH
        return EvidenceStatus.NOT_ESTABLISHED


_LADDER = ((2, 0), (3, 0), (4, 0), (4, 1), (4, 2))


def run_pressure_study(
    directory: Path, vessel: Vessel, pressure: Pressure
) -> NozzleStudy:
    """Three global meshes and two local bisections sharing the four-layer mesh."""
    rows = []
    for n, splits in _LADDER:
        folder = directory / f"pressure-{n}-{splits}"
        model = QuarterNozzle.build(folder, vessel, pressure, n, splits=splits)
        rows.append(_solve(folder, model))

    return _assess_pressure(vessel, pressure, rows)


def _assess_pressure(vessel, pressure, rows):
    if tuple((row.layers, row.splits) for row in rows) != _LADDER:
        raise ValueError("Incomplete pressure ladder")
    p = pressure.mpa
    ref = thin_cylinder(p, vessel.a + vessel.t / 2, vessel.t)
    errors = 100 * np.abs(np.array([r.remote for r in rows]) - ref) / ref
    tolerance = Tolerance("MPa", scale=p, relative_pct=5, absolute=0.05 * p)
    global_levels = [
        MeshLevel(vessel.t / r.layers, {"crown_hoop": r.crown.line.membrane[1]})
        for r in rows[:3]
    ]
    local_levels = [
        MeshLevel(
            vessel.t / (r.layers * 2**r.splits),
            {
                "membrane": float(equivalent(r.junction.line.membrane)[0]),
                "combined": max(r.junction.linearized_faces.von_mises_mpa),
            },
        )
        for r in rows[2:]
    ]
    order, _, _ = corner_convergence(
        [m.h_mm for m in local_levels], [r.edge_max_mpa for r in rows[2:]]
    )
    return NozzleStudy(
        tuple(rows),
        ref,
        errors,
        assess_convergence(global_levels, {"crown_hoop": tolerance}),
        assess_convergence(
            local_levels, {"membrane": tolerance, "combined": tolerance}
        ),
        order,
    )
