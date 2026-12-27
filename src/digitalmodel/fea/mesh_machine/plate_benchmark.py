"""Square plate pressure benchmarks, PR #5585, sections 1 and 3, steps 5–6."""

from dataclasses import dataclass
from itertools import product
from math import sqrt
from pathlib import Path

import numpy as np

from digitalmodel.fea.mesh_machine.components.plate import (
    MESH_LADDER,
    SHELL,
    SquareMesh,
)
from digitalmodel.fea.mesh_machine.convergence import (
    ConvergenceResult,
    MeshLevel,
    Tolerance,
    assess_convergence,
)
from digitalmodel.fea.mesh_machine.schema import PlateCase
from digitalmodel.solvers.calculix import CalculiXResultParser
from digitalmodel.structural.plate_capacity.elastic_bending import (
    square_bending,
)

# CalculiX gauss.f, gauss3d2. S8R expands to one C3D20R, xi varies fastest.
_SIGNS = np.array(list(product((-1, 1), repeat=3)))[:, ::-1]
_XI, _ETA, _ZETA = _SIGNS.T / sqrt(3)


@dataclass(frozen=True)
class PlateResult:
    case: PlateCase
    divisions: int
    w_mm: float
    mx: float  # N mm/mm
    my: float
    reaction_n: float  # signed z
    reaction_mx_n_mm: float  # about the plate center
    reaction_my_n_mm: float
    strain_energy_n_mm: float
    load_work_n_mm: float
    edge_mx: float | None = None  # N mm/mm at (0, a/2) for the clamp


def _center_moments(mesh: SquareMesh, stress: np.ndarray) -> tuple[float, float]:
    return _node_moments(mesh, stress, mesh.center)


def _node_moments(
    mesh: SquareMesh, stress: np.ndarray, node: int
) -> tuple[float, float]:
    """Integrate z*sigma and extrapolate to a specified element corner.

    Both Gauss weights are one. Average signed estimates in the global
    frame from four adjacent cells at center or two at the edge midpoint.
    """
    t = mesh.case.design_thickness.mm
    ids = np.flatnonzero((mesh.elements[:, :4] == node).any(axis=1))
    origins = mesh.nodes[mesh.elements[ids, 0], :2]
    corner = np.sign(mesh.nodes[node, :2] - origins - mesh.h_mm / 2)
    weights = (
        (1 + corner[:, 0:1] * sqrt(3) * _SIGNS[:, 0])
        * (1 + corner[:, 1:2] * sqrt(3) * _SIGNS[:, 1])
        / 4
    )
    moments = np.einsum("ei,i,eij->ej", weights, _ZETA, stress[ids, :, :2]) * t**2 / 4
    mx, my = moments.mean(axis=0)
    return float(mx), float(my)


def _reactions(mesh: SquareMesh, stress: np.ndarray) -> tuple[float, float, float]:
    """Recover support resultants by virtual work, including pressure on the edge cells.

    Use virtual z displacements b, y*b and -x*b about the centroid. b is one
    on the supports and zero beyond the first row of elements. These fields
    are exactly representable by S8R. Internal work minus pressure work gives
    the reaction force and moments without treating nodal RF as pure reaction.
    """
    h, a = mesh.h_mm, mesh.case.length.mm
    t, q = mesh.case.design_thickness.mm, mesh.case.pressure.mpa
    origin = mesh.nodes[mesh.elements[:, 0]] - a / 2
    x = origin[:, 0:1] + h * (1 + _XI) / 2
    y = origin[:, 1:2] + h * (1 + _ETA) / 2

    def ramp(u):
        distance = a / 2 - np.abs(u)
        return np.minimum(distance / h, 1), np.where(distance < h, -np.sign(u) / h, 0)

    fx, dfx = ramp(x)
    fy, dfy = ramp(y)
    b = 1 - fx * fy
    sxz, syz = stress[:, :, 5], stress[:, :, 4]
    # Each in-plane Gauss point occurs twice in the expanded element.
    residual = -t * (sxz * dfx * fy + syz * fx * dfy) - q * b
    factor = h**2 / 8
    return (
        float(factor * residual.sum()),
        float(factor * (y * residual + t * syz * b).sum()),
        float(-factor * (x * residual + t * sxz * b).sum()),
    )


def read_plate_result(mesh: SquareMesh, deck: Path, solver_version: str) -> PlateResult:
    """Read one complete linear static run in a fresh directory."""
    parser = CalculiXResultParser(deck.stem, deck.parent)
    points = [(e, i) for e in range(1, len(mesh.elements) + 1) for i in range(1, 9)]
    frame = parser.parse_dat_stresses(
        solver_version=solver_version, expected_points=set(points)
    )
    sta = parser.parse_sta_file()
    if (
        (frame.element_set, frame.step, frame.increment, frame.total_time)
        != (SHELL, 1, 1, 1.0)
        or len(sta["increments"]) != 1
        or sta["has_unconverged_attempts"]
    ):
        raise ValueError("expected one completed static pressure increment")
    stress = np.array([frame.stresses[p] for p in points]).reshape(-1, 8, 6)
    disp = parser.parse_frd_file()["displacements"]
    if disp.keys() != set(range(1, len(mesh.nodes) + 1)):
        raise ValueError("incomplete shell displacement coverage")
    w = np.array([disp[i + 1]["dz"] for i in range(len(mesh.nodes))])
    if np.any(w[mesh.edge] != 0):
        raise ValueError("nonzero transverse support displacement")

    energy, work = _energies(mesh, stress, w)
    return PlateResult(
        mesh.case,
        mesh.divisions,
        float(w[mesh.center]),
        *_center_moments(mesh, stress),
        *_reactions(mesh, stress),
        energy,
        work,
        edge_mx=(
            _node_moments(mesh, stress, mesh.edge_midpoint)[0]
            if mesh.case.support == "clamped"
            else None
        ),
    )


def _energies(
    mesh: SquareMesh, stress: np.ndarray, w: np.ndarray
) -> tuple[float, float]:
    # Elastic energy from 3D compliance, and independent ramped pressure
    # work using integrated S8 shape functions (-1/12 corner, 1/3 midside).
    case = mesh.case
    nu, t = case.poissons_ratio, case.design_thickness.mm
    normal, shear = stress[:, :, :3], stress[:, :, 3:]
    double_dot = (normal**2).sum() + 2 * (shear**2).sum()
    trace_sq = (normal.sum(axis=2) ** 2).sum()
    energy = ((1 + nu) * double_dot - nu * trace_sq) * (
        mesh.h_mm**2 * t / (16 * case.youngs_modulus.mpa)
    )
    mean_w = w[mesh.elements] @ np.array([-1 / 12] * 4 + [1 / 3] * 4)
    work = case.resultant_n * mean_w.mean() / 2
    return float(energy), float(work)


def check_ladder(case: PlateCase, results: list[PlateResult]) -> ConvergenceResult:
    """Require balance at each mesh, finest-grid agreement and two successive changes."""
    ref = square_bending(case)
    force = case.resultant_n
    if not force or tuple(r.divisions for r in results) != MESH_LADDER:
        raise ValueError("requires nonzero pressure and the complete 8/16/32 ladder")
    levels = []
    for r in results:
        if r.case != case:
            raise ValueError("all levels require the same plate case")
        if not abs(r.reaction_n + force) <= 0.01 * abs(force):
            raise ValueError(f"force imbalance at {r.divisions}")
        moment_limit = 0.01 * abs(force) * case.length.mm
        if not all(
            abs(m) <= moment_limit for m in (r.reaction_mx_n_mm, r.reaction_my_n_mm)
        ):
            raise ValueError(f"moment imbalance at {r.divisions}")
        if not (0 < r.strain_energy_n_mm < np.inf and 0 < r.load_work_n_mm < np.inf):
            raise ValueError(f"invalid energy at {r.divisions}")
        # Apply the same 1% balance limit to U versus ramped external work.
        if abs(r.strain_energy_n_mm - r.load_work_n_mm) > 0.01 * r.load_work_n_mm:
            raise ValueError(f"energy imbalance at {r.divisions}")
        values = {"w": r.w_mm, "mx": r.mx, "my": r.my}
        if ref.edge_mx_n_mm_per_mm is not None:
            if r.edge_mx is None or not (r.mx * r.edge_mx < 0 and r.my * r.edge_mx < 0):
                raise ValueError(
                    f"expected opposite center and edge moments at {r.divisions}"
                )
            values["edge_mx"] = r.edge_mx
        levels.append(MeshLevel(case.length.mm / r.divisions, values))

    targets = {
        "w": (ref.w_mm, "mm", 2),
        "mx": (ref.mx_n_mm_per_mm, "N mm/mm", 5),
        "my": (ref.my_n_mm_per_mm, "N mm/mm", 5),
    }
    if ref.edge_mx_n_mm_per_mm is not None:
        targets["edge_mx"] = (ref.edge_mx_n_mm_per_mm, "N mm/mm", 5)
    tolerances = {}
    for key, (target, unit, pct) in targets.items():
        # Use the reference error allowance as the near-zero scale.
        scale = abs(target) * pct / 100
        tolerances[key] = Tolerance(unit, scale, pct, scale * pct / 100)
        if not abs(levels[-1].values[key] - target) <= scale:
            raise ValueError(f"{key} outside the {pct}% reference tolerance")
    return assess_convergence(levels, tolerances, max_levels=len(MESH_LADDER))
