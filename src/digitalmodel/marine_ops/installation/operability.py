"""Installation operability calculator.

Determines Hs/Tp operational limits for a vessel from allowable crane-tip
heave and crane-tip velocity. By default ``compute_operability`` does not
apply the hook-load or tilt criteria and does not use the structure, so its
boundary is motion-only and not structure-specific (#2131). Given
``added_mass_kg`` it also applies the hook-load factor of a fully submerged
lift (``submerged_hook_load_factor``), which depends on the structure.

Given a wave scatter diagram, computes percentage operability (weather
window availability) for each vessel.

References:
    DNV-ST-N001 (2021) -- Marine Operations and Marine Warranty
    DNV-RP-H103 (2011) §4, §5 -- Splash Zone and Lowering
"""
from __future__ import annotations

import numpy as np
from collections.abc import Mapping
from typing import Callable
from digitalmodel.common.limits import within_limit
from digitalmodel.common.validate import non_negative, positive
from .models import (
    Vessel,
    Structure,
    InstallationCriteria,
    OperabilityResult,
)
from .crane_tip_motion import (
    crane_tip_raos,
    crane_tip_significant_motion,
    crane_tip_significant_velocity,
    crane_tip_significant_acceleration,
)
from .splash_zone import (
    _CHARACTERISTIC_PER_SIGNIFICANT,
    splash_zone_assessment,
    InstallationCase,
)


def submerged_hook_load_factor(
    structure: Structure,
    acceleration: float,
    velocity: float,
    added_mass_kg: float,
    rho_w_kg_m3: float = 1025.0,
) -> float:
    """Hook-load factor of a fully submerged structure on a rigid wire.

    DAF = 1 + F_hyd / W_sub, relative to the static submerged hook load
    W_sub = ``structure.submerged_weight_N(rho)``, with
    F_hyd = hypot((M + A33) a_c, 0.5 rho C_D A_p v_c^2). The mass and drag
    peaks are a quarter period apart, so they are combined by root sum of
    squares, in the form of the DNV-RP-H103 (2011) simplified method (clause
    not re-checked here; assumed). a_c and v_c are 1.8 x
    the significant (2 sigma) crane-tip vertical acceleration and velocity
    (characteristic 3.6 sigma, as in ``splash_zone_assessment``). The
    structure follows the crane tip: wire stretch and resonance, wave
    kinematics at depth, rigging weight and snap loads are not included,
    so the factor is a screening estimate and establishes no limit.

    Accepted domain: ``acceleration``, ``velocity`` [m/s2, m/s, 2 sigma],
    ``added_mass_kg`` (heave added mass A33) and ``structure.C_D`` are
    finite real scalars >= 0; ``rho_w_kg_m3`` and
    ``structure.A_projected_m2`` are finite and > 0; the structure fields
    checked by ``Structure.submerged_weight_N`` as documented there.
    Booleans, NaN, infinity, None, text, complex, datetime, timedelta and
    masked values raise TypeError or ValueError.

    Raises
    ------
    ValueError
        If the submerged weight is not above zero: the structure floats and
        has no static hook load.
    """
    a_c = _CHARACTERISTIC_PER_SIGNIFICANT * non_negative("acceleration", acceleration)
    v_c = _CHARACTERISTIC_PER_SIGNIFICANT * non_negative("velocity", velocity)
    a33 = non_negative("added_mass_kg", added_mass_kg)
    rho = positive("rho_w_kg_m3", rho_w_kg_m3)
    c_d = non_negative("C_D", structure.C_D)
    area = positive("A_projected_m2", structure.A_projected_m2)
    w_sub = structure.submerged_weight_N(rho)
    if not w_sub > 0.0:
        raise ValueError(
            f"submerged weight {w_sub!r} N is not above zero: no static hook load"
        )
    mass = float(structure.mass_air_kg)
    f_mass = (mass + a33) * a_c
    f_drag = 0.5 * rho * c_d * area * v_c**2
    return 1.0 + float(np.hypot(f_mass, f_drag)) / w_sub


def hs_limit_for_criterion(
    vessel: Vessel,
    heading_deg: float,
    criterion_fn: Callable[[float], float],
    allowable: float,
    hs_range: np.ndarray | None = None,
    tp_s: float = 8.0,
) -> float:
    """Find the maximum Hs where a criterion stays within allowable.

    Performs a linear search over Hs values and returns the maximum Hs
    where criterion_fn(Hs) <= allowable.

    Parameters
    ----------
    vessel : Vessel
        Installation vessel.
    heading_deg : float
        Wave heading [deg].
    criterion_fn : callable
        Function mapping Hs -> response value.
    allowable : float
        Maximum allowable response.
    hs_range : np.ndarray, optional
        Hs values to search [m]. Default 0.1 to 5.0 in 0.1 steps.
    tp_s : float
        Peak period for assessment [s].

    Returns
    -------
    float
        Maximum allowable Hs [m]. Returns 0.0 if not feasible.
    """
    if hs_range is None:
        hs_range = np.arange(0.1, 5.05, 0.1)

    hs_limit = 0.0
    for hs in hs_range:
        response = criterion_fn(hs)
        if within_limit(response, allowable):
            hs_limit = float(hs)
        else:
            break

    return hs_limit


def compute_operability(
    vessel: Vessel,
    structure: Structure,
    criteria: InstallationCriteria,
    tp_range_s: np.ndarray,
    heading_deg: float = 0.0,
    *,
    added_mass_kg: float | None = None,
    rho_w_kg_m3: float = 1025.0,
) -> OperabilityResult:
    """Compute Hs limits per Tp and the governing criterion.

    For each Tp in the range, finds the maximum Hs at which crane-tip heave
    and crane-tip velocity are within ``criteria``. The governing criterion
    is whichever gives the lower mean limit.

    By default the boundary is not structure-specific. ``structure`` is
    accepted for the call signature but not used, and
    ``criteria.max_hook_load_factor`` and ``criteria.max_tilt_deg`` are not
    applied, so structures of different mass, size or buoyancy give the same
    limits (#2131). ``details`` records this in ``criteria_applied``,
    ``criteria_not_applied`` and ``structure_dependent`` (False).

    With ``added_mass_kg`` (heave added mass A33 of ``structure``, finite
    and >= 0) the Hs limit also keeps ``submerged_hook_load_factor`` within
    ``criteria.max_hook_load_factor`` for the fully submerged phase, with
    ``rho_w_kg_m3`` (finite, > 0). ``details`` then holds
    ``hs_limits_hook_load`` and ``structure_dependent`` is True; the tilt
    criterion is still not applied. Splash-zone loads are not covered.

    Parameters
    ----------
    vessel : Vessel
        Installation vessel with RAOs and crane configuration.
    structure : Structure
        Subsea structure being installed.
    criteria : InstallationCriteria
        Allowable limits for the operation.
    tp_range_s : np.ndarray
        Peak periods [s] to evaluate.
    heading_deg : float
        Wave heading [deg] relative to vessel.

    Returns
    -------
    OperabilityResult
        Hs limits, governing criterion, and details.
    """
    rho_w_kg_m3 = positive("rho_w_kg_m3", rho_w_kg_m3)
    hook_load = added_mass_kg is not None
    if hook_load:
        added_mass_kg = non_negative("added_mass_kg", added_mass_kg)
    frequencies = _finite_real_1d(vessel.rao_frequencies, "rao_frequencies")
    if frequencies.size < 2 or np.any(np.diff(frequencies) <= 0):
        raise ValueError("rao_frequencies needs at least two strictly increasing values")
    headings = _finite_real_1d(vessel.rao_headings, "rao_headings")
    if not headings.size or not np.isfinite(heading_deg):
        raise ValueError("finite heading and RAO headings required")

    # Get crane tip RAOs for this vessel
    tip_raos = crane_tip_raos(vessel)

    # Find heading index (nearest neighbour)
    hdg_idx = int(np.argmin(np.abs((headings - heading_deg + 180) % 360 - 180)))

    # Crane tip heave RAO for this heading
    heave_rao = tip_raos["heave"]["amplitude"][:, hdg_idx]

    # Evaluate Hs limits for each criterion across Tp range
    hs_limits_heave = np.zeros(len(tp_range_s))
    hs_limits_velocity = np.zeros(len(tp_range_s))
    hs_limits_hook = np.zeros(len(tp_range_s))

    for i, tp in enumerate(tp_range_s):
        # Criterion 1: Crane tip heave
        def heave_fn(hs: float, _tp=tp) -> float:
            """Compute significant crane tip heave for a given Hs.

            Args:
                hs: Significant wave height [m].

            Returns:
                Significant crane tip heave amplitude [m].
            """
            return crane_tip_significant_motion(
                heave_rao, hs, _tp, vessel.rao_frequencies
            )

        hs_limits_heave[i] = hs_limit_for_criterion(
            vessel, heading_deg, heave_fn, criteria.max_crane_tip_heave_m, tp_s=tp
        )

        # Criterion 2: Crane tip velocity
        def velocity_fn(hs: float, _tp=tp) -> float:
            """Compute significant crane tip velocity for a given Hs.

            Args:
                hs: Significant wave height [m].

            Returns:
                Significant crane tip velocity [m/s].
            """
            return crane_tip_significant_velocity(
                heave_rao, hs, _tp, vessel.rao_frequencies
            )

        hs_limits_velocity[i] = hs_limit_for_criterion(
            vessel, heading_deg, velocity_fn, criteria.max_crane_tip_velocity_m_s, tp_s=tp
        )

        if hook_load:
            # Criterion 3 (opt-in): submerged hook-load factor
            def hook_fn(hs: float, _tp=tp) -> float:
                """Submerged hook-load factor for a given Hs."""
                acc = crane_tip_significant_acceleration(
                    heave_rao, hs, _tp, vessel.rao_frequencies
                )
                vel = crane_tip_significant_velocity(
                    heave_rao, hs, _tp, vessel.rao_frequencies
                )
                return submerged_hook_load_factor(
                    structure, acc, vel, added_mass_kg, rho_w_kg_m3
                )

            hs_limits_hook[i] = hs_limit_for_criterion(
                vessel, heading_deg, hook_fn, criteria.max_hook_load_factor, tp_s=tp
            )

    limits = {
        "crane_tip_heave": hs_limits_heave,
        "crane_tip_velocity": hs_limits_velocity,
    }
    if hook_load:
        limits["hook_load_factor"] = hs_limits_hook

    # Governing = minimum of all criteria
    hs_combined = np.minimum.reduce(list(limits.values()))

    # Governing criterion: lowest mean limit; a tie keeps the earlier one
    governing = min(limits, key=lambda k: float(np.mean(limits[k])))

    # DNV-ST-N001 alpha factor, in (0, 1] (checked by InstallationCriteria):
    # the forecast Hs limit is alpha x the operational limit.
    hs_combined *= criteria.alpha_operational

    hs_limit = float(np.min(hs_combined))

    applied = ("max_crane_tip_heave_m", "max_crane_tip_velocity_m_s")
    not_applied = ("max_hook_load_factor", "max_tilt_deg")
    details = {
        "hs_limits_heave": hs_limits_heave,
        "hs_limits_velocity": hs_limits_velocity,
    }
    if hook_load:
        applied += ("max_hook_load_factor",)
        not_applied = ("max_tilt_deg",)
        details["hs_limits_hook_load"] = hs_limits_hook
        details["added_mass_kg"] = added_mass_kg
        details["rho_w_kg_m3"] = rho_w_kg_m3

    return OperabilityResult(
        hs_limit_m=hs_limit,
        tp_limits_s=hs_combined,
        governing_criterion=governing,
        operability_pct=0.0,  # Set by weather_window_operability()
        details={
            **details,
            "hs_combined": hs_combined,
            "heading_deg": heading_deg,
            "tp_range_s": tp_range_s,
            "criteria_applied": applied,
            "criteria_not_applied": not_applied,
            "structure_dependent": hook_load,
        },
    )


def _finite_real_1d(values, name: str) -> np.ndarray:
    """Return ``values`` as a 1-D float array, or raise for NaN, inf, bool,
    None, text or complex entries (#6412), or masked (missing) entries.

    ``np.asarray`` drops a mask and keeps the placeholder under it, so a
    masked entry is refused before the cast, as for the counts (#6013).
    """
    if np.ma.isMaskedArray(values):
        if np.any(np.ma.getmaskarray(values)):
            raise ValueError(f"{name} must not hold masked (missing) entries")
        values = np.ma.getdata(values)
    arr = np.asarray(values)
    if arr.dtype.kind not in "iuf":
        raise ValueError(f"{name} must be real numbers, not dtype {arr.dtype}")
    if arr.ndim != 1:
        raise ValueError(f"{name} must be 1-D, not shape {arr.shape}")
    arr = arr.astype(float)
    if not np.all(np.isfinite(arr)):
        raise ValueError(f"{name} must be finite (no NaN or inf)")
    return arr


def weather_window_operability(
    operability: OperabilityResult,
    scatter_hs: np.ndarray,
    scatter_tp: np.ndarray,
    scatter_counts: np.ndarray,
) -> float:
    """Compute % operability from a wave scatter diagram.

    Sums occurrences where Hs <= Hs_limit for each Tp bin.

    Parameters
    ----------
    operability : OperabilityResult
        Result from compute_operability() with Hs limits per Tp.
    scatter_hs : np.ndarray
        Scatter diagram Hs bin centres [m], shape (n_hs,).
    scatter_tp : np.ndarray
        Scatter diagram Tp bin centres [s], shape (n_tp,).
    scatter_counts : np.ndarray
        Occurrence counts, shape (n_hs, n_tp).

    Returns
    -------
    float
        Operability percentage, within [0, 100]. Exactly 100.0 when no
        weight lies outside the Hs limit, whatever the rounding of
        fractional weights (#6409).

    Raises
    ------
    ValueError
        If ``scatter_counts`` does not have shape (n_hs, n_tp), holds a
        non-finite or negative occurrence count, has masked entries, or is
        not a real integer or float array (complex, bool, string or object
        with None) (#6013).
    ValueError
        If ``scatter_hs`` or ``scatter_tp`` is not a 1-D array of finite real
        numbers, or the Hs limit used is not finite: ``hs_limit_m`` when
        ``details["tp_range_s"]`` is empty or absent, otherwise the
        ``tp_limits_s`` curve over ``tp_range_s``. Booleans, None, text,
        complex, masked (missing) and NaN or inf values are refused; NumPy
        integer and float scalars are accepted (#6412). An all-bool array is
        refused; a bool inside a mixed list is read as 0 or 1.
    ValueError
        If the Tp curve is not strictly ascending or a populated bin
        lies outside its assessed period range.
    """
    scatter_hs = _finite_real_1d(scatter_hs, "scatter_hs")
    scatter_tp = _finite_real_1d(scatter_tp, "scatter_tp")
    details = operability.details
    if not isinstance(details, Mapping):
        raise ValueError(f"operability.details must be a dict, not {details!r}")
    tp_limits = details.get("tp_range_s", np.array([]))
    if tp_limits is None:
        raise ValueError("details['tp_range_s'] is None: give a Tp curve or leave it out")
    if len(tp_limits) > 0:
        tp_limits = _finite_real_1d(tp_limits, "details['tp_range_s']")
        hs_limits = _finite_real_1d(operability.tp_limits_s, "tp_limits_s")
        # np.interp needs strictly ascending Tp nodes and does not check:
        # a descending curve returns the wrong end value at every bin.
        if np.any(np.diff(tp_limits) <= 0):
            raise ValueError(
                "details['tp_range_s'] must be in strictly ascending order"
            )
    else:
        hs_lim = operability.hs_limit_m
        # np.timedelta64 subclasses np.signedinteger but is a duration.
        if isinstance(hs_lim, (bool, np.bool_, np.timedelta64)) or not isinstance(
            hs_lim, (int, float, np.integer, np.floating)
        ) or not np.isfinite(hs_lim):
            raise ValueError(f"hs_limit_m must be a finite real number, not {hs_lim!r}")
        hs_lim = float(hs_lim)

    # Check the mask and dtype before any cast: np.asarray drops a mask
    # (hidden placeholders would count as observations) and a complex-to-real
    # cast drops the imaginary part, NaN included (#6013).
    if np.ma.isMaskedArray(scatter_counts):
        if np.any(np.ma.getmaskarray(scatter_counts)):
            raise ValueError("scatter_counts must not hold masked (missing) counts")
        scatter_counts = np.ma.getdata(scatter_counts)
    raw_counts = np.asarray(scatter_counts)
    if raw_counts.dtype.kind not in "iuf":
        raise ValueError(
            "scatter_counts must be real numbers (integer or float), "
            f"not dtype {raw_counts.dtype}"
        )
    scatter_counts = raw_counts.astype(float)
    expected_shape = (len(scatter_hs), len(scatter_tp))
    if scatter_counts.shape != expected_shape:
        raise ValueError(
            f"scatter_counts shape {scatter_counts.shape} does not match the "
            f"(n_hs, n_tp) bins {expected_shape}"
        )
    if not np.all(np.isfinite(scatter_counts)):
        raise ValueError("scatter_counts must be finite (no NaN or inf)")
    if np.any(scatter_counts < 0):
        raise ValueError("scatter_counts must be non-negative occurrence counts")

    if len(tp_limits):
        outside = (scatter_tp < tp_limits[0]) | (scatter_tp > tp_limits[-1])
        if np.any(scatter_counts[:, outside] > 0):
            raise ValueError("populated Tp bin outside assessed period range")

    if scatter_counts.size == 0 or np.max(scatter_counts) == 0:
        return 0.0
    # Scale by a power of two so the largest weight lies in [0.5, 1): sums of
    # very large weights (above ~1e306) then cannot overflow to inf or NaN,
    # which min(100.0, ...) below would hide as 100 %. A power of two scales
    # exactly, so ordinary scatters give the same bits as before.
    _, exponent = np.frexp(np.max(scatter_counts))
    scatter_counts = np.ldexp(scatter_counts, -int(exponent))
    total = np.sum(scatter_counts)

    operable = 0.0
    inoperable = 0.0
    for j, tp_bin in enumerate(scatter_tp):
        # Interpolate Hs limit at this Tp
        if len(tp_limits) > 0:
            hs_lim = float(np.interp(tp_bin, tp_limits, hs_limits))

        for i, hs_bin in enumerate(scatter_hs):
            if within_limit(hs_bin, hs_lim):
                operable += scatter_counts[i, j]
            else:
                inoperable += scatter_counts[i, j]

    # Fractional weights summed in a different order from np.sum can round
    # the ratio past 100 %: keep the all-operable endpoint exact and never
    # report more than 100 % (#6409).
    if inoperable == 0.0:
        return 100.0
    pct = 100.0 * operable / total
    if not np.isfinite(pct):  # cannot happen after scaling; never hide it
        raise ArithmeticError(f"operability ratio is not finite: {pct!r}")
    return min(100.0, pct)
