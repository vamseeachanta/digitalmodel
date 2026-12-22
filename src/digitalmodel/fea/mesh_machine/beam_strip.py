"""Infinite-width strip benchmark under uniform pressure (PR #5585, step 7).

The strip represents cylindrical bending at zero Poisson ratio. Positive
pressure acts along +z. Positive moment puts the +z face in tension.
"""

from dataclasses import dataclass

import numpy as np

from digitalmodel.infrastructure.base_solvers.structural.elements import BeamElement

from .schema import PlateCase


@dataclass(frozen=True)
class StripBay:
    """End values run left to right. All moments are per unit width."""

    start_mm: float
    span_mm: float
    midspan_w_mm: float
    midspan_moment_n_mm_per_mm: float
    end_moments_n_mm_per_mm: tuple[float, float]
    end_rotations_rad: tuple[float, float]
    reactions_n: tuple[float, float]


@dataclass(frozen=True)
class StripResult:
    inertia_per_width_mm3: float
    rigidity_per_width_n_mm: float
    bays: tuple[StripBay, ...]
    finite_stiffener_validity: str = "not established"


def solve_strip(case: PlateCase, *, center_support: bool = False) -> StripResult:
    """Solve one span or two independent bays on a rigid center line.

    Width is the tributary strip width. Each bay has the declared support
    at both ends. Simple supports release both slopes at the center line.
    Clamped bays restrain each slope separately. There is no continuity
    across the support and no model of a finite stiffener.
    """
    if case.poissons_ratio != 0:
        raise ValueError("The beam-strip limit requires zero Poisson ratio")
    if type(center_support) is not bool:
        raise ValueError("Specify center_support as a boolean")
    count = 2 if center_support else 1
    span = case.length.mm / count
    inertia = case.design_thickness.mm**3 / 12
    return StripResult(
        inertia,
        case.youngs_modulus.mpa * inertia,
        tuple(_solve_bay(case, i * span, span, inertia) for i in range(count)),
    )


def _solve_bay(case: PlateCase, start: float, span: float, inertia: float) -> StripBay:
    # Two equal Euler-Bernoulli elements put a node at midspan. Integrate
    # the uniform line load against the four cubic Hermite shape functions.
    h = span / 2
    width = case.width.mm
    load = case.pressure.mpa * width * h * np.array([0.5, h / 12, 0.5, -h / 12])
    element = BeamElement(
        0,
        0,
        1,
        np.array([0, 0]),
        np.array([h, 0]),
        E=case.youngs_modulus.mpa,
        I=inertia * width,
        A=case.design_thickness.mm * width,
    )
    k = element.compute_local_stiffness_matrix()
    stiffness = np.zeros((6, 6))
    forces = np.zeros(6)
    for dofs in (slice(0, 4), slice(2, 6)):
        stiffness[dofs, dofs] += k
        forces[dofs] += load

    # [w0, slope0, w_mid, slope_mid, w1, slope1] in this bay only.
    free = [1, 2, 3, 5] if case.support == "simply_supported" else [2, 3]
    u = np.zeros(6)
    u[free] = np.linalg.solve(stiffness[np.ix_(free, free)], forces[free])
    left = k @ u[:4] - load
    right = k @ u[2:] - load
    return StripBay(
        start_mm=start,
        span_mm=span,
        midspan_w_mm=float(u[2]),
        midspan_moment_n_mm_per_mm=float(-left[3] / width),
        end_moments_n_mm_per_mm=(float(left[1] / width), float(-right[3] / width)),
        end_rotations_rad=(float(u[1]), float(u[5])),
        reactions_n=(float(left[0]), float(right[2])),
    )
