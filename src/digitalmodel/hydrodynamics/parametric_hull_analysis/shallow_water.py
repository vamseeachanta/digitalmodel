"""
ABOUTME: Shallow water corrections and PIANC 121 bank effects.

Finite-depth BEM is handled natively by Capytaine (Delhommeau Green function);
this module provides:
  1. DNV-RP-C205 Table 7-1 analytical correction factors for validation
  2. Comparison of Capytaine finite-depth results against analytical factors
  3. PIANC 121 bank suction force model
  4. PIANC 121 minimum bank clearance widths
"""

from __future__ import annotations

import math
from decimal import Decimal
from typing import Optional

import numpy as np

from digitalmodel.common import validate
from digitalmodel.common.validate import finite_values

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
# Upper end of the fit. Above it the factor is 1.0, so the factor steps down
# at this limit (#6743); the source table that would set the limit is not
# checked here.
_MAX_FITTED_H_OVER_T = 5.0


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

    Accepted input: *h_over_T* is a real scalar (Python or NumPy, including
    integer types) of at least 1.05, or +inf for infinite depth; *dof* is a
    str.  A ratio within a relative 1e-9 of 1.05 or 5 counts as on that
    limit, so decimal inputs such as 0.21 / 0.2 are accepted.

    The fit is not 1 at its upper limit h/T = 5, so the factor steps down
    just above it: heave 1 + 0.4/4**0.8 = 1.131951 to 1.0 (-11.7 %), sway
    1 + 0.3/4**0.75 = 1.106066 to 1.0 (-9.6 %).  Whether the source table
    ends at h/T = 5 is not established; the licensed DNV-RP-C205 text is
    needed to choose the limit or the fit (#6743).

    Returns
    -------
    float
        Correction factor >= 1.0.  Returns 1.0 for deep water (h/T > 5).

    Raises
    ------
    TypeError
        If h/T is not a real scalar (bool, None, complex, text, masked,
        datetime or timedelta), or if *dof* is not a str.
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

    if not isinstance(dof, str):
        raise TypeError(f"dof must be a str, got {dof!r}")
    dof_lower = dof.lower()
    if dof_lower not in _coefficients:
        raise ValueError(
            f"dof must be one of {sorted(_coefficients)}, got {dof!r}"
        )
    ratio = validate.real("h_over_T", h_over_T)
    if math.isclose(ratio, _MIN_FITTED_H_OVER_T, rel_tol=1e-9):
        ratio = _MIN_FITTED_H_OVER_T
    elif math.isclose(ratio, _MAX_FITTED_H_OVER_T, rel_tol=1e-9):
        ratio = _MAX_FITTED_H_OVER_T
    if not ratio >= _MIN_FITTED_H_OVER_T:
        raise ValueError(
            f"h_over_T must be >= {_MIN_FITTED_H_OVER_T} (the fitted range; "
            f"h/T <= 1 is a grounded hull), got {h_over_T!r}"
        )
    if ratio > _MAX_FITTED_H_OVER_T:
        return 1.0

    a, b = _coefficients[dof_lower]
    factor = 1.0 + a / (ratio - 1.0) ** b

    return factor


def validate_shallow_water_results(
    bem_result_deep: object,
    bem_result_shallow: object,
    draft: float,
    water_depth: float,
) -> dict[str, float]:
    """Compare Capytaine finite-depth BEM against DNV analytical factors.

    Computes the mean of the matched shallow-to-deep heave added-mass ratios for
    Capytaine results, and compares against the DNV-RP-C205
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

    Accepted domain: positive finite draft and water depth with depth at
    least the draft; heave added mass diagonals that are finite at every
    frequency (NaN, infinity, Boolean, masked, time and complex entries raise
    ValueError or TypeError); optional ``omegas`` finite, distinct and one per
    sample, matching between the two results. A deep-water heave magnitude
    at or below 1e-10 makes the comparison unavailable (NaN ratio and error).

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
    # Divide the original decimal dimensions before rounding to a float at the fit limits.
    h_over_T = float(Decimal(str(water_depth)) / Decimal(str(draft)))

    A_deep = bem_result_deep.added_mass
    A_shallow = bem_result_shallow.added_mass

    if A_deep is None or A_shallow is None:
        return {
            "capytaine_ratio": float("nan"),
            "dnv_factor": dnv_shallow_water_factor(h_over_T, "heave"),
            "relative_error": float("nan"),
            "depth_class": depth_class,
        }

    def heave(result, mass):
        names = getattr(result, "dof_names", None)
        if names is None and mass.shape[1:] == (6, 6):
            index = 2  # Legacy standard six-mode order.
        else:
            labels = [name.lower() for name in names] if names is not None else []
            if labels.count("heave") != 1 or mass.shape[1:] != (len(labels), len(labels)):
                raise ValueError("Expected a single heave DOF matching the added mass matrix")
            index = labels.index("heave")
        # Every selected sample must be present before any denominator test,
        # so a NaN, masked or Boolean heave entry cannot drop out of the mean.
        values = finite_values("heave added mass", mass[:, index, index])
        frequencies = getattr(result, "omegas", None)
        if frequencies is None:
            return None, values
        try:
            omega = finite_values("omegas", frequencies)
        except (TypeError, ValueError) as exc:
            raise ValueError("Invalid added mass frequencies") from exc
        if omega.shape != values.shape or len(np.unique(omega)) != len(values):
            raise ValueError("Invalid added mass frequencies")
        order = np.argsort(omega)
        return omega[order], values[order]

    deep_grid, A33_deep = heave(bem_result_deep, A_deep)
    shallow_grid, A33_shallow = heave(bem_result_shallow, A_shallow)
    if A33_deep.shape != A33_shallow.shape or not np.array_equal(deep_grid, shallow_grid):
        raise ValueError("Added mass frequency grids differ")

    # A zero deep-water sample leaves its ratio undefined; the comparison is
    # unavailable rather than averaged over the remaining samples.
    mask = np.abs(A33_deep) > 1e-10
    if A33_deep.size == 0 or not np.all(mask):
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
# PIANC 121 bank effects
# ---------------------------------------------------------------------------

# PIANC 121 Table 5.2 empirical coefficients for bank suction.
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
    """PIANC 121 bank suction force model.

    Computes lateral suction force and yaw moment on a vessel
    transiting near a bank, per PIANC Report 121 §5.2.

    Force model::

        F_y = rho * V^2 * (Am / h) * f(y_bank, slope)
        f   = a * exp(-b * y_bank / B)

    Yaw moment is estimated as F_y * L/4 (quarter-length lever arm).

    Parameters
    ----------
    speed_ms : float
        Vessel speed [m/s].
    water_depth : float
        Water depth [m].
    midship_area : float
        Midship cross-sectional area B*T*Cb [m²].
    bank_clearance : float
        Lateral distance from vessel centreline to bank [m].
    slope : BankSlopeType
        Bank slope category.
    beam : float
        Vessel beam [m], for non-dimensionalisation.  Required.
    vessel_length : float
        Vessel length [m], for yaw moment lever arm.  Required.
    rho : float
        Water density [kg/m³].

    Returns
    -------
    BankEffectResult

    Raises
    ------
    ValueError
        If any numeric input is non-finite; if water depth, midship
        area, beam, vessel length or density is not > 0; if speed is
        negative; or if the bank clearance is less than beam / 2 (the
        vessel side would lie inside the bank).

    References
    ----------
    PIANC Report 121 (2014), §5.2, Harbour Approach Channels.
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
        if value is None or not np.isfinite(value):
            raise ValueError(
                f"pianc_bank_suction_force: {name} must be finite, got {value!r}"
            )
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
    f_bank = a * np.exp(-b * bank_clearance / beam)

    # Lateral force
    F_y = rho * speed_ms**2 * (midship_area / water_depth) * f_bank

    # Yaw moment (approximate quarter-length lever arm)
    M_z = F_y * vessel_length / 4.0

    return BankEffectResult(
        lateral_force_N=F_y,
        yaw_moment_Nm=M_z,
        bank_clearance_m=bank_clearance,
        slope_type=slope,
        speed_ms=speed_ms,
        water_depth_m=water_depth,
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

    try:
        slope = BankSlopeType(slope.strip().lower() if isinstance(slope, str) else slope)
    except ValueError as exc:
        raise ValueError(f"Unknown bank slope {slope!r}") from exc
    fraction = _BANK_CLEARANCE_TABLE[slope, speed_cat]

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
            "fraction_source": "table",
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
