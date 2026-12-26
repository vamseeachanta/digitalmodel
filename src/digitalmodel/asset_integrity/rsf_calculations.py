"""Fitness-for-Service (FFS) standalone calculation helpers.

Implements API 579-1 / ASME FFS-1 core formulas:
  - Remaining Strength Factor (RSF) for general metal loss
  - MAWP re-rating from measured thickness
  - Remaining life projection (linear and power-law models)
  - UT grid ingestion and Critical Thickness Profile (CTP) summary
"""
from __future__ import annotations

import csv
import math
from datetime import date, timedelta
from decimal import Context, Decimal, Overflow, localcontext
from numbers import Integral
from pathlib import Path
from typing import Literal

import numpy as np

from digitalmodel.common.limits import within_limit

# API 579-1 Table 4-4: default RSF_allowable for Level 1/2
RSF_ALLOWABLE = 0.90


def calculate_rsf(
    t_measured: float,
    t_required: float,
    t_nominal: float,
) -> dict:
    """Remaining Strength Factor per API 579-1 Part 4 (General Metal Loss).

    RSF = (t_measured - t_future_corrosion_allowance) / t_required
    Simplified Level 1: RSF = t_measured / t_nominal (conservative)
    More refined: RSF = actual_t / required_t_for_full_pressure

    Args:
        t_measured: Current measured wall thickness (same units as others).
        t_required: Minimum required wall thickness from design code.
        t_nominal: Original nominal wall thickness.

    Returns:
        dict with rsf, ffs_acceptable, mawp_ratio, metal_loss_fraction.
        ``ffs_acceptable`` requires both ``rsf >= RSF_ALLOWABLE`` and
        ``t_measured >= t_required`` (issue #3279, A52).

    Raises:
        ValueError: A thickness is non-finite, ``t_nominal`` or
            ``t_required`` is not positive, or ``t_measured`` is negative.
    """
    for name, value in (("t_measured", t_measured), ("t_required", t_required),
                        ("t_nominal", t_nominal)):
        if not _is_finite(value):
            raise ValueError(f"{name} must be a finite number")
    if t_nominal <= 0:
        raise ValueError("t_nominal must be positive")
    if t_required <= 0:
        raise ValueError("t_required must be positive")
    if t_measured < 0:
        raise ValueError("t_measured must be non-negative")

    # RSF: ratio of actual to nominal thickness (Level 1 conservative)
    rsf = t_measured / t_nominal
    # Refined RSF for MAWP comparison
    rsf_refined = t_measured / t_required
    # The nominal-wall ratio alone cannot establish acceptance: a measured
    # wall below the required wall fails irrespective of rsf (#3279, A52).
    ffs_acceptable = within_limit(RSF_ALLOWABLE, rsf) and within_limit(t_required, t_measured)
    # MAWP scales linearly with remaining thickness
    mawp_ratio = t_measured / t_required
    metal_loss_fraction = (t_nominal - t_measured) / t_nominal

    return {
        "rsf": rsf,
        "rsf_refined": rsf_refined,
        "ffs_acceptable": ffs_acceptable,
        "mawp_ratio": mawp_ratio,
        "metal_loss_fraction": metal_loss_fraction,
        "rsf_allowable": RSF_ALLOWABLE,
    }


def check_ffs_level1(
    t_measured: float,
    t_required: float,
    t_nominal: float,
    design_pressure_psi: float,
    smys_psi: float,
    outer_diameter_in: float,
    weld_efficiency: float = 1.0,
    *,
    design_factor: float,
) -> dict:
    """Level 1 FFS acceptability check per API 579-1 Part 4.

    Combines RSF check with MAWP re-rating for pipe/vessel under internal pressure.
    MAWP = (2 * SMYS * F * E * t_measured) / OD is a screening pressure
    adapted from the steel-pipe design pressure of 49 CFR 192.105(a),
    P = (2 S t / D) x F x E x T with T = 1. That rule uses nominal wall; this
    helper substitutes the measured wall. It is not a code MAWP for corroded
    pipe or vessels: for covered transmission lines 49 CFR 192.485(c) points
    to the remaining-strength methods of 192.712(b). Without F and with
    E = 1 the result is the pressure that takes the hoop stress to SMYS
    (issue #6032).

    Args:
        t_measured: Measured remaining wall thickness (inches).
        t_required: Code-minimum required wall thickness (inches).
        t_nominal: Original design wall thickness (inches).
        design_pressure_psi: Positive, finite design/operating pressure (psi).
        smys_psi: Specified minimum yield strength (psi).
        outer_diameter_in: Pipe outer diameter (inches).
        weld_efficiency: Weld joint efficiency (1.0 for seamless).
        design_factor: Required keyword, no default. Design (location class)
            factor F of the original design code, in (0, 1]; for example
            49 CFR 192.111(a) gives 0.72 / 0.60 / 0.50 / 0.40 for class 1-4,
            subject to 192.111(b)-(d). Booleans (NumPy ones and 0-d
            Boolean arrays included) and arrays with any dimension are
            rejected; 0-d numeric arrays are accepted as scalars.

    Returns:
        dict with acceptable, rsf, mawp_psi, mawp_reduced,
        remaining_pressure_fraction. ``acceptable`` requires the RSF
        criterion, ``t_measured >= t_required`` and ``mawp_psi >=
        design_pressure_psi``; a pressure-capacity shortfall is never
        acceptable (issue #3279, A53).

    Raises:
        ValueError: Design pressure, SMYS or diameter is non-positive or
            non-finite, a thickness is non-finite, or weld efficiency or
            design factor is outside (0, 1].
    """
    # API domain requirement, not a standard acceptance limit: issue 2598.
    # https://github.com/vamseeachanta/digitalmodel/issues/2598
    if not _is_finite(design_pressure_psi) or design_pressure_psi <= 0.0:
        raise ValueError("design_pressure_psi must be positive and finite")
    for name, value in (("t_measured", t_measured), ("t_required", t_required),
                        ("t_nominal", t_nominal)):
        if not _is_finite(value):
            raise ValueError(f"{name} must be a finite number")
    if not _is_finite(smys_psi) or smys_psi <= 0.0:
        raise ValueError("smys_psi must be positive and finite")
    if not _is_finite(weld_efficiency) or not 0.0 < weld_efficiency <= 1.0:
        raise ValueError("weld_efficiency must be finite and in (0, 1]")
    if not _is_finite(design_factor) or not 0.0 < design_factor <= 1.0:
        raise ValueError("design_factor must be finite and in (0, 1]")

    rsf_result = calculate_rsf(t_measured, t_required, t_nominal)

    if not _is_finite(outer_diameter_in) or outer_diameter_in <= 0:
        raise ValueError("outer_diameter_in must be positive and finite")

    # Screening pressure, not a code MAWP: 49 CFR 192.105(a) form with
    # measured wall in place of nominal, P = 2 S F E t / D, T = 1 (#6032)
    mawp_psi = (
        2.0 * smys_psi * design_factor * weld_efficiency * t_measured
    ) / outer_diameter_in

    pressure_capacity_ok = within_limit(design_pressure_psi, mawp_psi)
    acceptable = (
        within_limit(RSF_ALLOWABLE, rsf_result["rsf"])
        and within_limit(t_required, t_measured)
        and pressure_capacity_ok
    )
    remaining_pressure_fraction = mawp_psi / design_pressure_psi

    return {
        "acceptable": acceptable,
        "rsf": rsf_result["rsf"],
        "mawp_psi": mawp_psi,
        "mawp_reduced": not within_limit(design_pressure_psi, mawp_psi),
        "remaining_pressure_fraction": remaining_pressure_fraction,
        "metal_loss_fraction": rsf_result["metal_loss_fraction"],
    }


def _is_finite(value: object) -> bool:
    # Inputs are scalars. A 0-d array is unwrapped first, so np.array(True)
    # meets the Boolean check below; arrays with any dimension are rejected.
    if isinstance(value, np.ndarray):
        if value.ndim != 0:
            return False
        value = value[()]
    # Booleans are not numbers here: True would pass as 1.0 (#6032, NumPy too).
    if isinstance(value, (bool, np.bool_)):
        return False
    try:
        return math.isfinite(value)
    except (TypeError, OverflowError):
        return False


def _as_decimal(value: float) -> Decimal:
    """Convert numeric scalars without rounding integer inputs through a float."""
    if isinstance(value, Integral):
        return Decimal(int(value))
    return Decimal.from_float(float(value))


def remaining_life(
    t_current: float,
    t_minimum: float,
    corrosion_rate_in_per_yr: float,
    model: Literal["linear", "power_law"] = "linear",
    power_law_exponent: float = 1.0,
    reference_date: date | None = None,
) -> dict:
    """Remaining life projection to minimum allowable thickness.

    Args:
        t_current: Current measured wall thickness (inches).
        t_minimum: Minimum allowable wall thickness, code limit (inches).
        corrosion_rate_in_per_yr: Metal loss rate, positive = thinning
            (inches/year). For ``power_law``, k is the rate one year after
            inspection, in inches/year.
        model: "linear" (constant rate) or "power_law".
        power_law_exponent: n > 0 in the power-law loss history. Time t is
            measured from the inspection. The loss rate is
            k * (t / (1 year))^(n-1), and cumulative loss is
            (k * (1 year) / n) * (t / (1 year))^n. With numerical t in
            years and margin in inches, t = (n * margin / k)^(1/n).
            Thus n = 1 is linear, n > 1 accelerates and 0 < n < 1
            decelerates. Coefficients fitted from installation require
            elapsed exposure age and cannot be restarted at inspection.
        reference_date: Inspection date; defaults to today.

    Returns:
        dict with remaining_years, inspection_date (ISO str), half_life_date
        and already_below_minimum. A date beyond the calendar range is None.
        Dates truncate the full and half remaining times to whole days
        using 365 days/year.

    Raises:
        ValueError: Numeric inputs are empty, non-finite or outside their
            domain, the model is unknown, or positive life is outside the
            positive finite float range.
    """
    if model not in ("linear", "power_law"):
        raise ValueError(f"Unknown model: {model!r}. Use 'linear' or 'power_law'.")
    values = {
        "t_current": t_current,
        "t_minimum": t_minimum,
        "corrosion_rate_in_per_yr": corrosion_rate_in_per_yr,
    }
    if model == "power_law":
        values["power_law_exponent"] = power_law_exponent
    for name, value in values.items():
        try:
            finite = math.isfinite(value)
        except (TypeError, OverflowError):
            finite = False
        if not finite:
            raise ValueError(f"{name} must be a finite number")
    if t_current < 0 or t_minimum < 0:
        raise ValueError("t_current and t_minimum must be non-negative")
    if model == "power_law" and power_law_exponent <= 0:
        raise ValueError("power_law_exponent must be positive")
    if corrosion_rate_in_per_yr <= 0:
        raise ValueError("corrosion_rate_in_per_yr must be positive")
    if t_current < t_minimum:
        return {
            "remaining_years": 0.0,
            "inspection_date": None,
            "half_life_date": None,
            "already_below_minimum": True,
        }

    thickness_margin = t_current - t_minimum

    life_error = "remaining_years is outside the positive finite float range"
    if thickness_margin == 0:
        remaining_years = 0.0
    elif model == "linear" or power_law_exponent == 1.0:
        remaining_years = thickness_margin / corrosion_rate_in_per_yr
    else:
        n = _as_decimal(power_law_exponent)
        margin = _as_decimal(thickness_margin)
        rate = _as_decimal(corrosion_rate_in_per_yr)
        # Raising the loss ratio to 1/n amplifies its relative error by 1/n.
        # Retain 34 significant digits plus the digits lost when n is small.
        with localcontext(Context(prec=34 + max(0, -n.adjusted()))):
            loss_ratio = n * margin / rate
            try:
                remaining_years = float(loss_ratio ** (1 / n))
            except Overflow as error:
                raise ValueError(life_error) from error
    if not math.isfinite(remaining_years) or (thickness_margin > 0 and remaining_years == 0):
        raise ValueError(life_error)

    ref = reference_date or date.today()

    def projected(years: float) -> str | None:
        try:
            return (ref + timedelta(days=int(years * 365))).isoformat()
        except OverflowError:
            return None

    return {
        "remaining_years": remaining_years,
        "inspection_date": projected(remaining_years),
        "half_life_date": projected(remaining_years / 2),
        "already_below_minimum": False,
    }


def process_ut_grid(
    csv_path: str | Path,
    t_nominal: float,
    t_required: float,
) -> dict:
    """Ingest UT thickness measurement grid CSV and compute CTP summary.

    CSV format: rows = axial stations, columns = circumferential stations.
    All values are wall thickness measurements in the same units as t_nominal.

    Args:
        csv_path: Path to CSV file with thickness measurements.
        t_nominal: Original nominal wall thickness.
        t_required: Code-minimum required wall thickness.

    Returns:
        dict with t_min, t_avg, t_max, metal_loss_pct, critical_points,
        grid_shape, below_required.

    Raises:
        ValueError: The reference walls are not positive and finite, or the
            grid is empty, ragged, or contains blank, non-numeric or
            non-finite readings (issue #3279, A55); a partial grid is not
            summarised.
    """
    for name, value in (("t_nominal", t_nominal), ("t_required", t_required)):
        if not _is_finite(value) or value <= 0:
            raise ValueError(f"{name} must be positive and finite")
    path = Path(csv_path)
    if not path.exists():
        raise FileNotFoundError(f"UT grid CSV not found: {path}")

    measurements: list[list[float]] = []
    missing: list[tuple[int, int]] = []
    invalid: list[tuple[int, int]] = []
    with open(path, newline="") as f:
        reader = csv.reader(f)
        for row_no, row in enumerate(reader, start=1):
            if not row:
                continue  # blank line between/after grid rows
            parsed = []
            for col_no, cell in enumerate(row, start=1):
                cell = cell.strip()
                if not cell:
                    missing.append((row_no, col_no))
                    continue
                try:
                    value = float(cell)
                except ValueError:
                    invalid.append((row_no, col_no))
                    continue
                if not math.isfinite(value):
                    invalid.append((row_no, col_no))
                    continue
                parsed.append(value)
            measurements.append(parsed)

    if missing or invalid:
        raise ValueError(
            "UT grid not evaluated: "
            f"{len(missing)} blank and {len(invalid)} non-numeric/non-finite "
            f"reading(s) (row, column): missing={missing[:10]}, "
            f"invalid={invalid[:10]}"
        )
    if not measurements:
        raise ValueError("UT grid CSV contains no valid data")
    widths = {len(row) for row in measurements}
    if len(widths) != 1:
        raise ValueError(
            f"UT grid not evaluated: ragged rows with widths {sorted(widths)}"
        )

    flat = [v for row in measurements for v in row]
    t_min = min(flat)
    t_max = max(flat)
    t_avg = sum(flat) / len(flat)
    critical_points = sum(1 for v in flat if not within_limit(t_required, v))
    metal_loss_pct = (t_nominal - t_avg) / t_nominal * 100

    return {
        "t_min": t_min,
        "t_avg": t_avg,
        "t_max": t_max,
        "metal_loss_pct": metal_loss_pct,
        "critical_points": critical_points,
        "total_points": len(flat),
        "below_required": critical_points > 0,
        "grid_shape": (len(measurements), len(measurements[0]) if measurements else 0),
    }
