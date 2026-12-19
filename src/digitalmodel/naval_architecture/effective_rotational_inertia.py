"""Effective rotational inertia from rigid inertia and diagonal added moments.

For each uncoupled rotational mode about a centroidal axis, the inertia term of
the single-degree-of-freedom equation of motion is I_eff = I_rigid + A, where
I_rigid is the rigid-body inertia and A the added inertia at one frequency.
The effective radius is reported as k_eff = sqrt(I_eff / M) with M the rigid
mass, so the added inertia appears as a change of radius at constant mass.

Use supplied coefficients or the fully submerged elliptical cylinder model.
Coupling terms, signed coefficients, reference-point translation and
frequency-dependent natural-mode solution are excluded. Pass the effective
result explicitly as ``inertia`` to use it in a seakeeping period calculation.
"""

import math
from collections.abc import Iterable
from dataclasses import dataclass, replace

from digitalmodel.naval_architecture.gyradius import (
    CentroidalGyradiusResult,
    _point_mass_radius,
)

AXIS_CONVENTION = (
    "x longitudinal, y transverse, z up; axes parallel to the input "
    "coordinate axes through the rigid mass centroid"
)
INPUT_UNVERIFIED_LIMITATION = (
    "Added inertias are caller-supplied at one frequency; their source, "
    "frequency, reference point and axes are not verified by this calculation."
)


@dataclass(frozen=True)
class EffectiveRotationalInertiaResult:
    """Rigid, added and effective diagonal rotational inertia about the centroid.

    Mass is in kg, inertias in kg.m2, radii in m, frequency in rad/s and the
    origin in m.
    """

    rigid: CentroidalGyradiusResult
    added_ixx_kg_m2: float
    added_iyy_kg_m2: float
    added_izz_kg_m2: float
    effective_ixx_kg_m2: float
    effective_iyy_kg_m2: float
    effective_izz_kg_m2: float
    frequency_rad_s: float
    origin_m: tuple[float, float, float]
    source_id: str
    axis_convention: str = AXIS_CONVENTION
    limitation: str = INPUT_UNVERIFIED_LIMITATION

    @property
    def mass_kg(self) -> float:
        """Rigid mass in kg (added inertia does not change it)."""
        return self.rigid.mass_kg

    @property
    def rigid_ixx_kg_m2(self) -> float:
        return self.rigid.ixx

    @property
    def rigid_iyy_kg_m2(self) -> float:
        return self.rigid.iyy

    @property
    def rigid_izz_kg_m2(self) -> float:
        return self.rigid.izz

    @property
    def effective_roll_m(self) -> float:
        """Return sqrt(Ixx_eff/M)."""
        return _point_mass_radius(self.effective_ixx_kg_m2, self.mass_kg)

    @property
    def effective_pitch_m(self) -> float:
        """Return sqrt(Iyy_eff/M)."""
        return _point_mass_radius(self.effective_iyy_kg_m2, self.mass_kg)

    @property
    def effective_yaw_m(self) -> float:
        """Return sqrt(Izz_eff/M)."""
        return _point_mass_radius(self.effective_izz_kg_m2, self.mass_kg)


def _finite_real(value: object, name: str) -> float:
    if isinstance(value, bool) or not isinstance(value, (int, float)):
        raise ValueError(f"{name} must be a finite real number")
    result = float(value)
    if not math.isfinite(result):
        raise ValueError(f"{name} must be a finite real number")
    return result


def _nonnegative(value: object, name: str) -> float:
    result = _finite_real(value, name)
    if result < 0:
        raise ValueError(f"{name} must be non-negative")
    return result


def effective_rotational_inertia(
    rigid: CentroidalGyradiusResult,
    *,
    added_ixx_kg_m2: float,
    added_iyy_kg_m2: float,
    added_izz_kg_m2: float,
    frequency_rad_s: float,
    origin_m: Iterable[float],
    source_id: str,
) -> EffectiveRotationalInertiaResult:
    """Add supplied diagonal rotational added inertia to rigid inertia.

    Args:
        rigid: Result of ``gyradius_from_point_masses`` or
            ``gyradius_from_mass_distribution``.
        added_ixx_kg_m2, added_iyy_kg_m2, added_izz_kg_m2: Finite non-negative
            added inertias about the rigid centroidal x, y and z axes, kg.m2.
        frequency_rad_s: Finite non-negative angular frequency at which the
            added inertias apply, rad/s. Retained as metadata only.
        origin_m: Reference point of the added inertias, m. Must equal
            ``rigid.centroid_m`` exactly; no translation is performed.
        source_id: Nonempty identifier of the coefficient source. Retained as
            provenance; it does not establish verification.

    Raises:
        TypeError: ``rigid`` is not a ``CentroidalGyradiusResult``.
        ValueError: Invalid inertia, frequency, origin or source identifier,
            origin not equal to the rigid centroid, or a nonfinite sum.
    """
    if not isinstance(rigid, CentroidalGyradiusResult):
        raise TypeError(
            "rigid must be a CentroidalGyradiusResult or PointMassGyradiusResult"
        )

    added = (
        _nonnegative(added_ixx_kg_m2, "added_ixx_kg_m2"),
        _nonnegative(added_iyy_kg_m2, "added_iyy_kg_m2"),
        _nonnegative(added_izz_kg_m2, "added_izz_kg_m2"),
    )
    frequency = _nonnegative(frequency_rad_s, "frequency_rad_s")

    try:
        origin = tuple(_finite_real(v, "origin_m") for v in origin_m)
    except TypeError as exc:
        raise ValueError("origin_m must be three finite real numbers") from exc
    if len(origin) != 3:
        raise ValueError("origin_m must be three finite real numbers")
    if origin != tuple(rigid.centroid_m):
        raise ValueError(
            f"origin_m {origin} must equal the rigid centroid {rigid.centroid_m}; "
            "reference-point translation is not supported"
        )

    if not isinstance(source_id, str) or not source_id.strip():
        raise ValueError("source_id must be a nonempty string")

    effective = tuple(i + a for i, a in zip((rigid.ixx, rigid.iyy, rigid.izz), added))
    if not all(math.isfinite(value) for value in effective):
        raise ValueError("effective inertia must be finite")

    return EffectiveRotationalInertiaResult(
        rigid,
        *added,
        *effective,
        frequency_rad_s=frequency,
        origin_m=origin,
        source_id=source_id.strip(),
    )


def submerged_cylinder_inertia(
    rigid: CentroidalGyradiusResult,
    *,
    length_m: float,
    breadth_m: float,
    height_m: float,
    density_kg_m3: float,
    centre_m: Iterable[float],
    frequency_rad_s: float,
) -> EffectiveRotationalInertiaResult:
    """Strip estimate for a long, fully submerged elliptical cylinder along x.

    The cylinder centre must coincide with the rigid CG. Supply full outside
    dimensions and fluid density. DNV-RP-C205 (Oct 2010), Table D-1 gives
    sectional roll inertia and heave/sway added masses per unit length
    for an ellipse in unbounded ideal fluid. Integrating the latter against
    x² from -L/2 to L/2 gives the pitch/yaw moments. A circle adds no roll
    inertia. Frequency labels the evaluation and does not affect this model.
    """
    for name, value in (
        ("length_m", length_m),
        ("breadth_m", breadth_m),
        ("height_m", height_m),
        ("density_kg_m3", density_kg_m3),
    ):
        if _finite_real(value, name) <= 0:
            raise ValueError(f"{name} must be positive")
    a, b = breadth_m / 2, height_m / 2
    scale = density_kg_m3 * math.pi * length_m
    try:
        roll = scale * (a**2 - b**2) ** 2 / 8
        pitch = scale * a**2 * length_m**2 / 12
        yaw = scale * b**2 * length_m**2 / 12
    except OverflowError as exc:
        raise ValueError("added inertia must be finite") from exc
    result = effective_rotational_inertia(
        rigid,
        added_ixx_kg_m2=roll,
        added_iyy_kg_m2=pitch,
        added_izz_kg_m2=yaw,
        frequency_rad_s=frequency_rad_s,
        origin_m=centre_m,
        source_id="DNV-RP-C205 (2010) Table D-1, elliptical cylinder strips",
    )
    return replace(
        result,
        limitation="Long submerged cylinder in unbounded fluid. End effects, "
        "free surface, boundaries and frequency dependence are excluded.",
    )
