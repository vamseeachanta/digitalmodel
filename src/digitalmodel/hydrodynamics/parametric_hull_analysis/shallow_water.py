"""
ABOUTME: Shallow water corrections and PIANC 121 bank effects.

Finite-depth BEM is handled natively by Capytaine (Delhommeau Green function);
this module provides:
  1. DNV-RP-C205 Table 7-1 analytical correction factors for validation
  2. Comparison of Capytaine finite-depth results against analytical factors
  3. Bank suction force per unit length (uncited screening formula)
  4. PIANC 121 minimum bank clearance widths
"""

from __future__ import annotations

import math
import numbers
from typing import Optional

import numpy as np

from .models import (
    BankEffectResult,
    BankSlopeType,
    DepthClassification,
    classify_depth,
)

# ---------------------------------------------------------------------------
# DNV-RP-C205 shallow water validation factors
# ---------------------------------------------------------------------------


_MIN_FITTED_H_OVER_T = 1.05


def dnv_shallow_water_factor(
    h_over_T: float,
    dof: str = "heave",
) -> float:
    """DNV-RP-C205 shallow water correction factor for added mass.

    Returns the amplification factor to multiply deep-water added mass.
    Used for validation against Capytaine finite-depth BEM results.

    The empirical curve fits approximate DNV-RP-C205 Table 7-1 for
    a circular cylinder (canonical case).

    Parameters
    ----------
    h_over_T : float
        Water depth to draft ratio.
    dof : str
        Degree of freedom: 'heave', 'surge', 'sway', 'roll', 'pitch'.

    Returns
    -------
    float
        Correction factor >= 1.0.  Returns 1.0 for deep water (h/T > 5).

    Raises
    ------
    ValueError
        If h/T is NaN or below 1.05 (the lower end of the fit; h/T <= 1 is a
        grounded hull), or if *dof* has no fitted coefficients (HL-09).

    References
    ----------
    DNV-RP-C205 (2021), Table 7-1, Shallow water added mass correction.
    """
    # Empirical curve fits to DNV-RP-C205 Table 7-1
    # Form: factor = 1 + a / (h/T - 1)^b   (asymptotic amplification)
    _coefficients = {
        "heave":  (0.40, 0.80),  # Strongest amplification for vertical
        "surge":  (0.15, 0.60),
        "sway":   (0.30, 0.75),
        "roll":   (0.20, 0.70),
        "pitch":  (0.35, 0.80),
    }

    dof_lower = dof.lower()
    if dof_lower not in _coefficients:
        raise ValueError(
            f"dof must be one of {sorted(_coefficients)}, got {dof!r}"
        )
    if not h_over_T >= _MIN_FITTED_H_OVER_T:
        raise ValueError(
            f"h_over_T must be >= {_MIN_FITTED_H_OVER_T} (the fitted range; "
            f"h/T <= 1 is a grounded hull), got {h_over_T!r}"
        )
    if h_over_T > 5.0:
        return 1.0

    a, b = _coefficients[dof_lower]
    factor = 1.0 + a / (h_over_T - 1.0) ** b

    return factor


def validate_shallow_water_results(
    bem_result_deep: object,
    bem_result_shallow: object,
    draft: float,
    water_depth: float,
) -> dict[str, float]:
    """Compare Capytaine finite-depth BEM against DNV analytical factors.

    Computes the ratio of mean heave added mass between shallow and deep
    water Capytaine results, and compares against the DNV-RP-C205
    analytical correction factor.

    Parameters
    ----------
    bem_result_deep : BEMResult
        Capytaine result at infinite depth.
    bem_result_shallow : BEMResult
        Capytaine result at finite depth.
    draft : float
        Vessel draft [m].
    water_depth : float
        Water depth [m].

    Returns
    -------
    dict with keys:
        capytaine_ratio : float
            Mean ratio of shallow/deep heave added mass across frequencies.
        dnv_factor : float
            Analytical correction from dnv_shallow_water_factor().
        relative_error : float
            |capytaine_ratio - dnv_factor| / dnv_factor.
        depth_class : str
            Depth classification string.
    """
    depth_class = classify_depth(water_depth, draft).value  # checks both inputs
    h_over_T = water_depth / draft

    # Extract heave added mass (index 2 for heave in standard 6-DOF)
    A_deep = bem_result_deep.added_mass
    A_shallow = bem_result_shallow.added_mass

    if A_deep is None or A_shallow is None:
        return {
            "capytaine_ratio": float("nan"),
            "dnv_factor": dnv_shallow_water_factor(h_over_T, "heave"),
            "relative_error": float("nan"),
            "depth_class": depth_class,
        }

    # Heave-heave diagonal: index (2, 2) in the DOF matrix
    heave_idx = 2
    A33_deep = A_deep[:, heave_idx, heave_idx]
    A33_shallow = A_shallow[:, heave_idx, heave_idx]

    # Avoid division by zero
    mask = np.abs(A33_deep) > 1e-10
    if not np.any(mask):
        return {
            "capytaine_ratio": float("nan"),
            "dnv_factor": dnv_shallow_water_factor(h_over_T, "heave"),
            "relative_error": float("nan"),
            "depth_class": depth_class,
        }

    ratios = A33_shallow[mask] / A33_deep[mask]
    capytaine_ratio = float(np.mean(ratios))
    dnv_factor = dnv_shallow_water_factor(h_over_T, "heave")
    relative_error = abs(capytaine_ratio - dnv_factor) / dnv_factor

    return {
        "capytaine_ratio": capytaine_ratio,
        "dnv_factor": dnv_factor,
        "relative_error": relative_error,
        "depth_class": depth_class,
    }


# ---------------------------------------------------------------------------
# Bank effects
# ---------------------------------------------------------------------------

# Bank suction coefficients: uncited screening assumption. They were labelled
# "PIANC 121 Table 5.2" earlier; that attribution is not confirmed (#6681).
# slope_type → (a, b) where f(y_bank) = a * exp(-b * y_bank / B)
# a = non-dimensional force coefficient at zero clearance
# b = decay rate with lateral distance
_BANK_FORCE_COEFFICIENTS: dict[BankSlopeType, tuple[float, float]] = {
    BankSlopeType.GENTLE: (0.25, 1.8),
    BankSlopeType.MODERATE: (0.40, 1.5),
    BankSlopeType.STEEP: (0.60, 1.2),
}

# PIANC 121 Table 5.4: bank clearance width as fraction of beam.
# (slope_type, speed_category) → width / B
# Speed categories: "slow" (<8 kn), "moderate" (8-12 kn), "fast" (>12 kn)
_BANK_CLEARANCE_TABLE: dict[tuple[BankSlopeType, str], float] = {
    (BankSlopeType.GENTLE, "slow"): 0.0,
    (BankSlopeType.GENTLE, "moderate"): 0.1,
    (BankSlopeType.GENTLE, "fast"): 0.2,
    (BankSlopeType.MODERATE, "slow"): 0.3,
    (BankSlopeType.MODERATE, "moderate"): 0.5,
    (BankSlopeType.MODERATE, "fast"): 0.7,
    (BankSlopeType.STEEP, "slow"): 0.5,
    (BankSlopeType.STEEP, "moderate"): 1.0,
    (BankSlopeType.STEEP, "fast"): 1.3,
}


def pianc_bank_suction_force(
    speed_ms: float,
    water_depth: float,
    midship_area: float,
    bank_clearance: float,
    slope: BankSlopeType,
    beam: float,
    vessel_length: float,
    rho: float = 1025.0,
) -> BankEffectResult:
    """Bank suction force per unit hull length (uncited screening formula).

    Computes the lateral suction load per unit hull length on a vessel
    transiting near a bank. The formula and its (a, b) coefficients are an
    uncited screening assumption: no clause of a published source has been
    confirmed for them (an earlier attribution to PIANC Report 121 §5.2 and
    Table 5.2 could not be checked; see #6681).

    Force model::

        q = rho * V^2 * (Am / h) * f(y_bank, slope)   [N/m]
        f = a * exp(-b * y_bank / B)

    ``q`` has units kg/m³ · m²/s² · m = N/m, a force per unit hull length.
    The formula gives no total force in N and no yaw moment: turning ``q``
    into a force needs a length and a load distribution, and turning that
    into a moment needs a lever arm, and no source for either is available.
    ``lateral_force_N`` and ``yaw_moment_Nm`` are therefore NaN.

    Parameters
    ----------
    speed_ms : float
        Vessel speed [m/s].
    water_depth : float
        Water depth [m].
    midship_area : float
        Midship section area B*T*C_M [m²] (C_M = midship section
        coefficient).
    bank_clearance : float
        Lateral distance from vessel centreline to bank [m].
    slope : BankSlopeType
        Bank slope category.
    beam : float
        Vessel beam [m], for non-dimensionalisation.  Required.
    vessel_length : float
        Vessel length [m]. Required and checked, but not used in ``q``.
    rho : float
        Water density [kg/m³].

    Accepted input domain: every numeric input is a real number (Python or
    NumPy int/float, or another ``numbers.Real`` that converts to a float),
    not a bool, None, text, array or NumPy datetime/timedelta, and finite
    after conversion to float. ``q`` itself must come out finite.

    Returns
    -------
    BankEffectResult
        ``lateral_force_per_length_N_per_m`` = q [N/m];
        ``lateral_force_N`` = NaN and ``yaw_moment_Nm`` = NaN (no source).

    Raises
    ------
    TypeError
        If a numeric input is a bool, None, text or another non-real type.
    ValueError
        If any numeric input is non-finite or too large for a float; if
        water depth, midship area, beam, vessel length or density is not
        > 0; if speed is negative; if the bank clearance is less than
        beam / 2 (the vessel side would lie inside the bank); or if q
        overflows.

    References
    ----------
    None confirmed. Uncited screening assumption.
    """
    # HL-01: invalid geometry raises instead of returning a vanishing
    # ("no bank effect") or amplified force.
    inputs = {
        "speed_ms": speed_ms,
        "water_depth": water_depth,
        "midship_area": midship_area,
        "bank_clearance": bank_clearance,
        "beam": beam,
        "vessel_length": vessel_length,
        "rho": rho,
    }
    for name, value in inputs.items():
        if isinstance(value, (bool, np.bool_)) or not isinstance(
            value, numbers.Real
        ):
            raise TypeError(
                f"pianc_bank_suction_force: {name} must be a real number, "
                f"got {value!r}"
            )
        if isinstance(value, (np.datetime64, np.timedelta64)):
            raise TypeError(
                f"pianc_bank_suction_force: {name} must be a real number, "
                f"got {value!r}"
            )
        try:
            as_float = float(value)
        except OverflowError:
            as_float = math.inf
        if not math.isfinite(as_float):
            raise ValueError(
                f"pianc_bank_suction_force: {name} must be finite, got {value!r}"
            )
        inputs[name] = as_float
    speed_ms = inputs["speed_ms"]
    water_depth = inputs["water_depth"]
    midship_area = inputs["midship_area"]
    bank_clearance = inputs["bank_clearance"]
    beam = inputs["beam"]
    vessel_length = inputs["vessel_length"]
    rho = inputs["rho"]
    for name in ("water_depth", "midship_area", "beam", "vessel_length", "rho"):
        if inputs[name] <= 0:
            raise ValueError(
                f"pianc_bank_suction_force: {name} must be > 0, got {inputs[name]!r}"
            )
    if speed_ms < 0:
        raise ValueError(
            f"pianc_bank_suction_force: speed_ms must be >= 0, got {speed_ms!r}"
        )
    if bank_clearance < beam / 2.0:
        raise ValueError(
            "pianc_bank_suction_force: bank_clearance "
            f"({bank_clearance!r} m) is less than beam / 2 ({beam / 2.0!r} m)"
        )

    a, b = _BANK_FORCE_COEFFICIENTS[slope]

    # Non-dimensional bank proximity function
    f_bank = a * math.exp(-b * bank_clearance / beam)

    # Lateral force per unit hull length [N/m]. Products of floats overflow
    # to inf instead of raising, so the finiteness check below catches it.
    q_y = rho * (speed_ms * speed_ms) * (midship_area / water_depth) * f_bank
    if not math.isfinite(q_y):
        raise ValueError(
            "pianc_bank_suction_force: force per unit length overflows "
            f"({q_y!r} N/m); inputs are outside the float range"
        )

    # No sourced length distribution or lever arm: total force and moment
    # are reported as missing, not invented (#6681).
    return BankEffectResult(
        lateral_force_N=math.nan,
        yaw_moment_Nm=math.nan,
        bank_clearance_m=bank_clearance,
        slope_type=slope,
        speed_ms=speed_ms,
        water_depth_m=water_depth,
        lateral_force_per_length_N_per_m=q_y,
    )


def pianc_bank_clearance_width(
    beam: float,
    draft: float,
    water_depth: float,
    speed_knots: float,
    slope: BankSlopeType,
    *,
    return_metadata: bool = False,
) -> float | dict:
    """Bank clearance screening width with uncited depth multipliers.

    Returns the additional channel width required for bank effects,
    as a function of vessel beam, speed, and bank slope type.
    The depth multipliers x1.2 (shallow) and x1.5 (very shallow) are uncited
    engineering assumptions retained for screening, not PIANC requirements.
    Pass return_metadata=True to obtain width_m, depth_class, multiplier,
    multiplier_source, fraction and fraction_source; the default preserves
    the scalar width API.

    Parameters
    ----------
    beam : float
        Vessel beam [m].
    draft : float
        Vessel draft [m] (for depth classification only).
    water_depth : float
        Water depth [m].
    speed_knots : float
        Vessel speed [knots].
    slope : BankSlopeType
        Bank slope category.

    Returns
    -------
    float or dict
        Screening bank clearance width [m], or width and assumption metadata.

    References
    ----------
    PIANC Report 121 (2014), Table 5.4.

    Raises
    ------
    ValueError
        If the beam is not finite and > 0, the speed is not finite and >= 0,
        or the depth or draft is invalid (HL-10).
    """
    if not (np.isfinite(beam) and beam > 0):
        raise ValueError(f"beam must be finite and > 0, got {beam!r}")
    if not (np.isfinite(speed_knots) and speed_knots >= 0):
        raise ValueError(f"speed_knots must be finite and >= 0, got {speed_knots!r}")
    # Determine speed category
    if speed_knots < 8.0:
        speed_cat = "slow"
    elif speed_knots <= 12.0:
        speed_cat = "moderate"
    else:
        speed_cat = "fast"

    fraction_key = (slope, speed_cat)
    fraction = _BANK_CLEARANCE_TABLE.get(fraction_key, 0.5)

    # Uncited engineering assumptions; these are not PIANC table factors.
    depth_class = classify_depth(water_depth, draft)
    if depth_class == DepthClassification.VERY_SHALLOW:
        multiplier = 1.5
    elif depth_class == DepthClassification.SHALLOW:
        multiplier = 1.2
    else:
        multiplier = 1.0

    width = fraction * multiplier * beam
    if return_metadata:
        return {
            "width_m": width,
            "fraction": fraction,
            "fraction_source": "table" if fraction_key in _BANK_CLEARANCE_TABLE else "default 0.5",
            "depth_class": depth_class.value,
            "multiplier": multiplier,
            "multiplier_source": "uncited engineering assumption",
        }
    return width


__all__ = [
    "dnv_shallow_water_factor",
    "validate_shallow_water_results",
    "pianc_bank_suction_force",
    "pianc_bank_clearance_width",
]
