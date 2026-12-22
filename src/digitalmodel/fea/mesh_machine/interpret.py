"""Mechanical evidence for one straight SCL. Code acceptance is not established."""

from dataclasses import dataclass
from enum import StrEnum

import numpy as np
from numpy.typing import ArrayLike

from digitalmodel.solvers.calculix.stress_linearization import (
    StressLine,
    equivalent,
    linearize,
)

from .paths import StraightSCL


class Recovery(StrEnum):
    """Origin of the supplied tensors. The wrapper performs no smoothing."""

    ANALYTICAL = "analytical"
    INTEGRATION_POINT = "integration_point"
    ELEMENT_NODAL_UNAVERAGED = "element_nodal_unaveraged"
    NODAL_AVERAGED = "nodal_averaged"


@dataclass(frozen=True)
class ReviewedCategory:
    """One supplied engineering judgment for a contribution to the load case."""

    contribution: str
    category: str
    load_origin: str
    rationale: str
    review_ref: str

    def __post_init__(self) -> None:
        if self.contribution not in ("membrane", "bending", "residual"):
            raise ValueError("Identify the membrane, bending or residual contribution")
        if self.category not in ("Pm", "PL", "Pb", "Q", "F"):
            raise ValueError("Unknown stress category")
        for name in ("load_origin", "rationale", "review_ref"):
            value = getattr(self, name)
            if not isinstance(value, str) or value.strip().lower() in (
                "",
                "not established",
            ):
                raise ValueError(f"Supply {name} for the reviewed category")


@dataclass(frozen=True)
class FaceInvariants:
    """Values in inner, outer face order."""

    von_mises_mpa: np.ndarray
    tresca_mpa: np.ndarray


@dataclass(frozen=True)
class SCLEvidence:
    """Local tensors in MPa. The line's peak field is the signed residual."""

    path: StraightSCL
    recovery: Recovery
    source: str
    categories: tuple[ReviewedCategory, ...]
    line: StressLine
    total_mpa: np.ndarray

    @property
    def coverage_fraction(self) -> float:
        """Geometric span only, assuming linear variation between samples."""
        return float(np.ptp(self.line.distance) / self.path.thickness_mm)

    @property
    def force_n_per_mm(self) -> np.ndarray:
        """Section force per unit width, N = t times membrane stress."""
        return self.line.membrane * self.path.thickness_mm

    @property
    def moment_n_mm_per_mm(self) -> np.ndarray:
        """First moment about midwall from the outer bending amplitude 6M/t²."""
        outer: np.ndarray = self.line.bending[-1]
        return outer * (self.path.thickness_mm**2 / 6)

    @property
    def total_faces(self) -> FaceInvariants:
        return FaceInvariants(*equivalent(self.total_mpa[[0, -1]]))

    @property
    def linearized_faces(self) -> FaceInvariants:
        return FaceInvariants(*equivalent(self.line.membrane_bending[[0, -1]]))

    @property
    def classification_status(self) -> str:
        if not self.categories:
            return "CLASSIFICATION_REVIEW_REQUIRED"
        return "REVIEWED_CATEGORIES_SUPPLIED"


def interpret_scl(
    path: StraightSCL,
    points_mm: ArrayLike,
    stress_mpa: ArrayLike,
    *,
    recovery: Recovery,
    source: str,
    categories: tuple[ReviewedCategory, ...] = (),
) -> SCLEvidence:
    """Linearize one ordered, piecewise linear field in a fixed local frame.

    Supply global xyz points and signed global xx, yy, zz, xy, yz, zx stresses.
    Identify the source field, including frame and element provenance where
    applicable. Split discontinuities before sampling. No endpoint extrapolation,
    category assignment or allowable checks are performed here.
    """
    if not isinstance(recovery, Recovery):
        raise ValueError("Supply a recovery label")
    if not isinstance(source, str) or not source.strip():
        raise ValueError("Identify the stress source")
    categories = tuple(categories)
    if not all(isinstance(item, ReviewedCategory) for item in categories):
        raise ValueError("Supply reviewed categories with load origin and rationale")

    distance = path.distances_mm(points_mm)
    stress = np.asarray(stress_mpa, dtype=float)
    if stress.shape != (len(distance), 6) or not np.isfinite(stress).all():
        raise ValueError("Supply six finite stress components at each station")
    tensors = stress[:, [[0, 3, 5], [3, 1, 4], [5, 4, 2]]]
    axes = np.asarray(path.axes)
    local = axes @ tensors @ axes.T
    total = local[:, [0, 1, 2, 0, 1, 2], [0, 1, 2, 1, 2, 0]]
    line = linearize(distance, total)
    return SCLEvidence(path, recovery, source, categories, line, total)
