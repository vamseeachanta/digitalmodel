"""Gross-section tension benchmark for the FEMChain quarter plate."""

from dataclasses import dataclass
from math import isclose, isfinite, ulp
from pathlib import Path

from digitalmodel.common.limits import within_limit
from digitalmodel.common.validate import positive
from digitalmodel.verification import GridConvergenceError, observed_order
from digitalmodel.solvers.calculix import FEMChain

from ..schema import EvidenceStatus

# Kirsch at the transverse hole rim: sigma_theta / sigma_inf = 1 - 2 cos(pi).
INFINITE_PLATE_KT = 3.0

# Screening limit chosen for this ladder (#1675), the same 2 % as the deck
# patch criterion of #6788: the change of Kt over the last two meshes.
MESH_CHANGE_LIMIT_PCT = 2


@dataclass(frozen=True)
class HoleStudy:
    """Successive square domains with the same 20 mm hole, load and local sizing."""

    sides_mm: tuple[float, ...]
    kt: tuple[float, ...]

    def __post_init__(self):
        object.__setattr__(self, "kt", tuple(positive("Kt", k) for k in self.kt))
        if (
            len(self.kt) != len(self.sides_mm)
            or any(not isfinite(w) or w <= 20 for w in self.sides_mm)
            or any(a >= b for a, b in zip(self.sides_mm, self.sides_mm[1:]))
        ):
            raise ValueError("Require one positive Kt for each increasing plate side")

    @property
    def changes_pct(self):
        return tuple(100 * abs(b - a) / b for a, b in zip(self.kt, self.kt[1:]))

    @property
    def reference_error_pct(self) -> float | None:
        changes = self.changes_pct
        if len(changes) < 2 or not within_limit(max(changes[-2:]), 5):
            return None
        return 100 * abs(self.kt[-1] - INFINITE_PLATE_KT) / INFINITE_PLATE_KT

    @property
    def status(self) -> EvidenceStatus:
        error = self.reference_error_pct
        if error is not None and within_limit(error, 5):
            return EvidenceStatus.REFERENCE_MATCH
        return EvidenceStatus.NOT_ESTABLISHED


def run_hole_study(
    directory: Path, *, rim_size_mm: float | None = None, element_order: int = 1,
) -> HoleStudy:
    """Double both boundary distances twice at fixed gross tension of 100 MPa.

    The hole-relative sizing field is the same on every side, so the mesh at
    the rim does not change. ``rim_size_mm`` and ``element_order`` pass to
    ``FEMChain.run_plate_validation`` (defaults: r/8 and C3D4).
    """
    sides = (200.0, 400.0, 800.0)
    factors = []
    for side in sides:
        chain = FEMChain(directory / f"side-{side:g}")
        result = chain.run_plate_validation(
            sigma_applied=100.0, side_mm=side, rim_size_mm=rim_size_mm,
            element_order=element_order,
        )
        status = result["status"]
        last = status and status.get("last_converged")
        if not last or last["step_time"] != 1:
            raise RuntimeError("Full-load plate result not established")
        factors.append(result["kt"])
    return HoleStudy(sides, tuple(factors))


@dataclass(frozen=True)
class MeshStudy:
    """Kt on one domain while the rim mesh size falls by a constant ratio.

    ``observed_order`` and ``extrapolated_kt`` follow the constant-ratio
    Richardson form of Celik et al. (2008), J. Fluids Eng. 130(7) 078001,
    Eqs. 3 and 4 with r21 = r32: p = ln(e32 / e21) / ln r (via
    ``digitalmodel.verification.observed_order``) and
    Kt_ext = (r^p Kt1 - Kt2) / (r^p - 1), with mesh 1 the finest. They are
    None for fewer than three meshes, for differences that change sign, and
    for differences that grow under refinement (p <= 0). Leaving out a
    sign change is this screen's reporting policy: Celik's Eqs. 3a-3c take
    |e32 / e21| and a sign term and do give an order for oscillatory
    convergence.
    """

    rim_sizes_mm: tuple[float, ...]
    kt: tuple[float, ...]

    def __post_init__(self):
        object.__setattr__(self, "kt", tuple(positive("Kt", k) for k in self.kt))
        sizes, kt = self.rim_sizes_mm, self.kt
        if (
            len(sizes) < 2
            or len(kt) != len(sizes)
            or any(not isfinite(h) or h <= 0 for h in sizes)
            or any(a <= b for a, b in zip(sizes, sizes[1:]))
        ):
            raise ValueError("Require one positive Kt for each falling rim size")
        ratios = [a / b for a, b in zip(sizes, sizes[1:])]
        if any(not isclose(r, ratios[0], rel_tol=1e-9) for r in ratios):
            raise ValueError("Require a constant refinement ratio")

    @property
    def refinement_ratio(self) -> float:
        return self.rim_sizes_mm[0] / self.rim_sizes_mm[1]

    @property
    def changes_pct(self):
        return tuple(100 * abs(b - a) / b for a, b in zip(self.kt, self.kt[1:]))

    @property
    def observed_order(self) -> float | None:
        if len(self.kt) < 3:
            return None
        kt3, kt2, kt1 = self.kt[-3:]
        e21, e32 = kt2 - kt1, kt3 - kt2
        # The middle Kt enters the second difference twice. Allow half
        # a unit in the last place for rounding each input.
        uncertainty = (ulp(kt3) + 2 * ulp(kt2) + ulp(kt1)) / 2
        if e21 == 0 or abs(e32 - e21) <= uncertainty:
            return None
        r = self.refinement_ratio
        try:
            return observed_order(e32 / e21, r, r)
        except GridConvergenceError:
            return None  # oscillating, divergent or zero-order triplet

    @property
    def extrapolated_kt(self) -> float | None:
        p = self.observed_order
        if p is None or p == 0:
            return None
        kt2, kt1 = self.kt[-2:]
        rp = self.refinement_ratio**p
        return (rp * kt1 - kt2) / (rp - 1)

    @property
    def status(self) -> EvidenceStatus:
        if within_limit(self.changes_pct[-1], MESH_CHANGE_LIMIT_PCT):
            return EvidenceStatus.NUMERICALLY_CONVERGED
        return EvidenceStatus.NOT_ESTABLISHED


def run_mesh_study(
    directory: Path, side_mm: float = 200.0, rim_sizes_mm=(2.5, 1.25, 0.625),
    *, element_order: int = 1,
) -> MeshStudy:
    """Halve the rim mesh size twice at fixed gross tension of 100 MPa.

    The middle size is the r/8 = 1.25 mm of ``run_plate_validation``.
    ``element_order`` 1 runs C3D4 tetrahedra and 2 runs C3D10.
    """
    factors = []
    for size in rim_sizes_mm:
        chain = FEMChain(directory / f"rim-{size:g}")
        result = chain.run_plate_validation(
            sigma_applied=100.0, side_mm=side_mm, rim_size_mm=size,
            element_order=element_order,
        )
        status = result["status"]
        last = status and status.get("last_converged")
        if not last or last["step_time"] != 1:
            raise RuntimeError("Full-load plate result not established")
        factors.append(result["kt"])
    return MeshStudy(tuple(float(h) for h in rim_sizes_mm), tuple(factors))
