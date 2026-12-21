"""Gross-section tension benchmark for the FEMChain quarter plate."""

from dataclasses import dataclass
from math import isfinite
from pathlib import Path

from digitalmodel.common.limits import within_limit
from digitalmodel.solvers.calculix import FEMChain

from ..schema import EvidenceStatus

# Kirsch at the transverse hole rim: sigma_theta / sigma_inf = 1 - 2 cos(pi).
INFINITE_PLATE_KT = 3.0


@dataclass(frozen=True)
class HoleStudy:
    """Successive square domains with the same 20 mm hole, load and local sizing."""

    sides_mm: tuple[float, ...]
    kt: tuple[float, ...]

    def __post_init__(self):
        if (
            len(self.kt) != len(self.sides_mm)
            or any(not isfinite(k) or k <= 0 for k in self.kt)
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


def run_hole_study(directory: Path) -> HoleStudy:
    """Double both boundary distances twice at fixed gross tension of 100 MPa."""
    sides = (200.0, 400.0, 800.0)
    factors = []
    for side in sides:
        chain = FEMChain(directory / f"side-{side:g}")
        result = chain.run_plate_validation(sigma_applied=100.0, side_mm=side)
        status = result["status"]
        last = status and status.get("last_converged")
        if not last or last["step_time"] != 1:
            raise RuntimeError("Full-load plate result not established")
        factors.append(result["kt"])
    return HoleStudy(sides, tuple(factors))
