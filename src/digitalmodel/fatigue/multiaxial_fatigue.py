"""
Multiaxial Fatigue Criteria
============================

Methods for evaluating fatigue under combined loading (tension, bending,
torsion, shear), where the principal stress directions may rotate.

Implemented approaches:

1. **Von Mises equivalent stress range** — DNV-RP-C203 (2021) Section 4.5.1.
   Suitable when principal stress directions are fixed.
2. **Principal stress range method** — maximum principal stress range,
   suitable for proportional loading.
3. **Critical plane approach** — Findley (1959), Matake (1977).
   Searches for the plane with maximum fatigue damage.
4. **Shear stress correction** — IIW recommendation for weld roots
   under combined normal + shear.

References
----------
- DNV-RP-C203 (2021), Section 4.5 — Simplified fatigue analysis for combined loading
- IIW-2259-15, Section 3.4 — Multiaxial fatigue
- Findley, W.N. (1959), J. Eng. for Industry, Trans. ASME, 81, pp. 301-306
- Socie, D.F. & Marquis, G.B. (2000), Multiaxial Fatigue, SAE International
"""

import math
from typing import List, Optional, Tuple, Union

import numpy as np
from pydantic import BaseModel, Field, field_validator
from digitalmodel.common.inputs import require_inputs
from digitalmodel.common.validate import finite, finite_values, non_negative, positive


# ---------------------------------------------------------------------------
# Pydantic models
# ---------------------------------------------------------------------------

class StressState(BaseModel):
    """Cyclic stress state at a point.

    All values are stress **ranges** (peak-to-peak) in MPa, each a finite
    real number; NaN, infinity, booleans, text and None are refused.

    Attributes
    ----------
    sigma_x : float — normal stress range in x-direction
    sigma_y : float — normal stress range in y-direction
    sigma_z : float — normal stress range in z-direction (default 0, plane stress)
    tau_xy : float  — shear stress range in xy-plane
    tau_xz : float  — shear stress range in xz-plane (default 0)
    tau_yz : float  — shear stress range in yz-plane (default 0)
    """
    sigma_x: float = 0.0
    sigma_y: float = 0.0
    sigma_z: float = 0.0
    tau_xy: float = 0.0
    tau_xz: float = 0.0
    tau_yz: float = 0.0

    @field_validator("*", mode="before")
    @classmethod
    def _finite_real(cls, value, info):
        """Refuse NaN, infinity, booleans, text, None, complex and time values."""
        return finite(info.field_name, value)


class MultiaxialResult(BaseModel):
    """Result of a multiaxial fatigue evaluation.

    Attributes
    ----------
    equivalent_stress_range : float
        Equivalent uniaxial stress range (MPa).
    method : str
        Name of the method used.
    principal_1 : float
        Maximum principal stress range.
    principal_2 : float
        Minimum principal stress range.
    biaxiality_ratio : float
        σ₂/σ₁ — indicates degree of biaxiality.
    critical_plane_angle : Optional[float]
        Angle (degrees) of the critical plane, if applicable.
    """
    equivalent_stress_range: float
    method: str = ""
    principal_1: float = 0.0
    principal_2: float = 0.0
    biaxiality_ratio: float = 0.0
    critical_plane_angle: Optional[float] = None


# ---------------------------------------------------------------------------
# Principal stress computation (2D)
# ---------------------------------------------------------------------------

def _principal_stresses_2d(
    sx: float, sy: float, txy: float
) -> Tuple[float, float, float]:
    """Return (σ₁, σ₂, θ_principal in degrees) for 2D stress state."""
    avg = (sx + sy) / 2.0
    R = math.sqrt(((sx - sy) / 2.0) ** 2 + txy ** 2)
    s1 = avg + R
    s2 = avg - R
    if abs(sx - sy) < 1e-12:
        theta = 45.0 if txy > 0 else -45.0 if txy < 0 else 0.0
    else:
        theta = math.degrees(0.5 * math.atan2(2.0 * txy, sx - sy))
    return s1, s2, theta


def _is_plane_stress(state: "StressState") -> bool:
    return state.sigma_z == state.tau_xz == state.tau_yz == 0.0


def _principal_stresses(
    state: "StressState",
) -> Tuple[float, float, Optional[float]]:
    """Return (maximum, minimum, in-plane angle) of the principal stress ranges.

    Plane stress gives the two in-plane values. With an out-of-plane component
    they are the largest and smallest eigenvalue of the stress tensor, and no
    in-plane angle is given.
    """
    if _is_plane_stress(state):
        return _principal_stresses_2d(state.sigma_x, state.sigma_y, state.tau_xy)
    values = np.linalg.eigvalsh(
        [
            [state.sigma_x, state.tau_xy, state.tau_xz],
            [state.tau_xy, state.sigma_y, state.tau_yz],
            [state.tau_xz, state.tau_yz, state.sigma_z],
        ]
    )
    return float(values[-1]), float(values[0]), None


# ---------------------------------------------------------------------------
# Von Mises equivalent stress range
# ---------------------------------------------------------------------------

def von_mises_equivalent(state: StressState) -> MultiaxialResult:
    """Von Mises equivalent stress range.

    DNV-RP-C203 (2021) Section 4.5.1, Eq. 4.8::

        Δσ_eq = √(Δσ_x² + Δσ_y² − Δσ_x·Δσ_y + 3·Δτ_xy²)

    For 3D::

        Δσ_eq = √(0.5·[(σx-σy)² + (σy-σz)² + (σz-σx)²
                      + 6·(τxy² + τyz² + τxz²)])

    Parameters
    ----------
    state : StressState

    Returns
    -------
    MultiaxialResult
    """
    sx, sy, sz = state.sigma_x, state.sigma_y, state.sigma_z
    txy, txz, tyz = state.tau_xy, state.tau_xz, state.tau_yz

    vm = math.sqrt(
        0.5 * ((sx - sy) ** 2 + (sy - sz) ** 2 + (sz - sx) ** 2)
        + 3.0 * (txy ** 2 + txz ** 2 + tyz ** 2)
    )

    s1, s2, _ = _principal_stresses(state)
    br = s2 / s1 if abs(s1) > 1e-12 else 0.0

    return MultiaxialResult(
        equivalent_stress_range=round(vm, 3),
        method="Von Mises equivalent (DNV-RP-C203 Eq. 4.8)",
        principal_1=round(s1, 3),
        principal_2=round(s2, 3),
        biaxiality_ratio=round(br, 4),
    )


def principal_stress_range(state: StressState) -> MultiaxialResult:
    """Maximum principal stress range method.

    Returns the largest principal stress range as the equivalent value. All six
    stress components are used; ``critical_plane_angle`` is None when an
    out-of-plane component is present.
    Suitable for proportional loading where principal directions are fixed.

    Per IIW-2259-15 Section 3.4.1.

    Parameters
    ----------
    state : StressState

    Returns
    -------
    MultiaxialResult
    """
    s1, s2, theta = _principal_stresses(state)

    # The maximum principal stress range
    eq = max(abs(s1), abs(s2))
    br = s2 / s1 if abs(s1) > 1e-12 else 0.0

    return MultiaxialResult(
        equivalent_stress_range=round(eq, 3),
        method="Maximum principal stress range (IIW-2259-15 Sec 3.4.1)",
        principal_1=round(s1, 3),
        principal_2=round(s2, 3),
        biaxiality_ratio=round(br, 4),
        critical_plane_angle=None if theta is None else round(theta, 2),
    )


# ---------------------------------------------------------------------------
# Critical plane approach — Findley criterion
# ---------------------------------------------------------------------------

def findley_history_range(
    history: np.ndarray, k_findley: float, n_angles: int = 180
) -> Tuple[float, float]:
    """Findley parameter of an in-plane stress history, as a range.

    ``history`` has rows (sigma_x, sigma_y, tau_xy) in MPa, one per time step,
    with at least one row of finite real values. The coefficient must be
    finite and non-negative and the angle count a positive integer.
    Planes normal to the xy-plane at
    ``180 i / n_angles`` degrees are searched for the largest
    ``tau_a + k sigma_n,max``, with tau_a half the shear range on the plane and
    sigma_n,max the largest normal stress on it (Findley 1959). Returns
    (2 x that maximum, plane angle in degrees); the first angle wins a tie.
    """
    history = finite_values("history", history)
    if history.ndim != 2 or history.shape[1] != 3 or not len(history):
        raise ValueError("history must have shape (n_steps >= 1, 3)")
    k_findley = non_negative("k_findley", k_findley)
    if isinstance(n_angles, (bool, np.bool_)) or not isinstance(n_angles, (int, np.integer)):
        raise TypeError(f"n_angles must be an integer, got {n_angles!r}")
    positive("n_angles", n_angles)
    n_angles = int(n_angles)
    theta = np.pi * np.arange(n_angles) / n_angles
    cos2, sin2 = np.cos(2.0 * theta), np.sin(2.0 * theta)

    # Keep only per-plane extrema between blocks. The two shear peaks and
    # the normal maximum need not occur in the same block.
    normal_max = np.full(n_angles, -np.inf)
    shear_max = np.full(n_angles, -np.inf)
    shear_min = np.full(n_angles, np.inf)
    block_size = 1024
    with np.errstate(over="ignore", invalid="ignore"):
        for start in range(0, len(history), block_size):
            block = history[start:start + block_size]
            sx, sy, txy = (block[:, j:j + 1] for j in range(3))
            mean = sx / 2.0 + sy / 2.0
            half_diff = sx / 2.0 - sy / 2.0
            normal = mean + half_diff * cos2 + txy * sin2
            shear = -half_diff * sin2 + txy * cos2
            normal_max = np.maximum(normal_max, normal.max(axis=0))
            shear_max = np.maximum(shear_max, shear.max(axis=0))
            shear_min = np.minimum(shear_min, shear.min(axis=0))
        param = shear_max / 2.0 - shear_min / 2.0 + k_findley * normal_max
    best = int(np.argmax(param))
    return finite("Findley range", 2.0 * float(param[best])), math.degrees(theta[best])


def findley_critical_plane(
    state: StressState,
    k_findley: float = 0.3,
    n_angles: int = 180,
    normalise_uniaxial: bool = False,
) -> MultiaxialResult:
    """Findley critical plane criterion.

    Searches for the plane where the combination
    ``τ_a + k · σ_n,max`` is maximised, where:
    - τ_a = shear stress amplitude on the plane
    - σ_n,max = maximum normal stress on the plane
    - k = Findley material constant (typically 0.2–0.4 for steel)

    Reference: Findley (1959).

    Parameters
    ----------
    state : StressState
        Stress ranges of fully reversed (R = -1), proportional loading.
    k_findley : float
        Material constant. Default 0.3 (typical for structural steel).
    n_angles : int
        Number of candidate plane angles to evaluate. Default 180.
    normalise_uniaxial : bool
        If True, divide by the uniaxial value of the parameter,
        ``(k + sqrt(1 + k^2)) / 2``, so that uniaxial loading returns its own
        stress range. Required before the result is used with a uniaxial S-N
        curve: for k = 0.3 the raw parameter is 0.672 of the stress range.
        Default False (raw Findley parameter as a range).

    Notes
    -----
    The maximum normal stress on a plane is the absolute value of its
    amplitude (R = -1), so reversing every component changes nothing.
    ``k_findley`` must be finite and non-negative, ``n_angles`` a positive
    integer and ``normalise_uniaxial`` a boolean. The plane search is
    ``findley_history_range``, shared with
    ``structural.fatigue.damage_accumulation.CriticalPlaneAnalysis``.
    Only planes normal to the xy-plane are searched, so an out-of-plane stress
    component is refused. For same-sign in-plane principal stresses the
    search can underestimate the maximum over all plane orientations.

    Returns
    -------
    MultiaxialResult
    """
    if not isinstance(state, StressState):
        raise TypeError("state must be a StressState")
    k_findley = non_negative("k_findley", k_findley)
    if not isinstance(normalise_uniaxial, (bool, np.bool_)):
        raise TypeError(f"normalise_uniaxial must be a boolean, got {normalise_uniaxial!r}")
    if not _is_plane_stress(state):
        raise ValueError(
            "findley_critical_plane searches in-plane angles only; sigma_z, "
            "tau_xz and tau_yz must be zero"
        )
    # R = -1: the history runs between +range/2 and -range/2.
    peak = np.array([[state.sigma_x, state.sigma_y, state.tau_xy]]) / 2.0
    eq, best_angle = findley_history_range(np.vstack([peak, -peak]), k_findley, n_angles)
    if normalise_uniaxial:
        eq /= 0.5 * k_findley + 0.5 * math.hypot(1.0, k_findley)

    s1, s2, _ = _principal_stresses_2d(state.sigma_x, state.sigma_y, state.tau_xy)
    br = s2 / s1 if abs(s1) > 1e-12 else 0.0

    return MultiaxialResult(
        equivalent_stress_range=round(eq, 3),
        method=f"Findley critical plane (k={k_findley})",
        principal_1=round(s1, 3),
        principal_2=round(s2, 3),
        biaxiality_ratio=round(br, 4),
        critical_plane_angle=round(best_angle, 2),
    )


# ---------------------------------------------------------------------------
# Shear stress correction factor — IIW
# ---------------------------------------------------------------------------

def shear_stress_correction(
    delta_sigma: float,
    delta_tau: float,
) -> float:
    """IIW combined normal + shear interaction check.

    IIW-2259-15 Eq. (3.4-1)::

        (Δσ / Δσ_R)^2 + (Δτ / Δτ_R)^2 ≤ 1

    This function returns the equivalent stress range assuming the
    shear S-N curve has the same exponent as the normal stress curve::

        Δσ_eq = √(Δσ² + 3·Δτ²)

    (This is the von Mises simplification for uniaxial + shear.)

    Parameters
    ----------
    delta_sigma : float
        Normal stress range (MPa).
    delta_tau : float
        Shear stress range (MPa).

    Returns
    -------
    float
        Equivalent stress range (MPa).
    """
    require_inputs(  # #5364
        delta_sigma=(delta_sigma, 'nonnegative'),
        delta_tau=(delta_tau, 'nonnegative'),
    )
    return round(math.sqrt(delta_sigma ** 2 + 3.0 * delta_tau ** 2), 3)


def multiaxial_damage_interaction(
    damage_normal: float,
    damage_shear: float,
    exponent: float = 2.0,
) -> float:
    """Multiaxial interaction damage check.

    IIW-2259-15 Eq. (3.4-2)::

        D_v = (D_σ)^e + (D_τ)^e

    where e = 2 for Miner's superposition (typical).

    Parameters
    ----------
    damage_normal : float
        Cumulative damage from normal stress.
    damage_shear : float
        Cumulative damage from shear stress.
    exponent : float
        Interaction exponent (default 2.0 per IIW).

    Returns
    -------
    float
        Combined interaction damage parameter.
        Must be ≤ 1.0 to pass.
    """
    require_inputs(  # #5364
        damage_normal=(damage_normal, 'nonnegative'),
        damage_shear=(damage_shear, 'nonnegative'),
        exponent=(exponent, 'positive'),
    )
    return round(damage_normal ** exponent + damage_shear ** exponent, 6)
