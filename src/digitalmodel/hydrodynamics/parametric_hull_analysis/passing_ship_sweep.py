"""
ABOUTME: Parametric passing ship force sweep across hull library variants.

Uses the existing passing_ship.PassingShipCalculator (Wang 1975 slender-body
theory) rather than Capytaine multi-body, which cannot handle forward speed.
Sweeps hull variants x separation x speed x water depth.
"""

from __future__ import annotations

import itertools
import logging
from numbers import Real
from typing import Optional

import numpy as np
import pandas as pd

from digitalmodel.common.limits import within_limit_each

from .models import (
    PassingShipSweepConfig,
    PassingShipSweepEntry,
    DepthClassification,
    classify_depth,
)

logger = logging.getLogger(__name__)


# ---------------------------------------------------------------------------
# Hull profile conversion
# ---------------------------------------------------------------------------


def hull_profile_to_vessel_config(profile: object) -> object:
    """Convert a hull_library HullProfile to a passing_ship VesselConfig.

    Parameters
    ----------
    profile : HullProfile
        Hull library hull profile.

    Returns
    -------
    VesselConfig
        Passing ship vessel configuration.

    Raises
    ------
    ValueError
        If the profile has no block coefficient. The force model needs
        midship area and uses Cb to infer it only for a parabolic hull (HL-20).
    """
    if profile.block_coefficient is None:
        raise ValueError(
            f"hull profile {profile.name!r} has no block_coefficient; "
            "the passing-ship forces depend on it"
        )
    from digitalmodel.hydrodynamics.passing_ship.configuration import VesselConfig

    return VesselConfig(
        length=profile.length_bp,
        beam=profile.beam,
        draft=profile.draft,
        block_coefficient=profile.block_coefficient,
        midship_coefficient=getattr(profile, "midship_coefficient", None),
        name=profile.name,
    )


# ---------------------------------------------------------------------------
# Parametric sweep
# ---------------------------------------------------------------------------


def run_passing_ship_sweep(
    hull_variants: list[tuple[str, object]],
    passing_vessel: object,
    config: PassingShipSweepConfig,
) -> list[PassingShipSweepEntry]:
    """Run passing ship force calculations across hull variants x scenarios.

    For each hull variant and each (separation, speed, water_depth) triple,
    computes peak surge, sway, and yaw forces from a time history sweep.
    ``config.stagger_n_points``, when set, is the number of samples in each
    time history; otherwise the time history steps at 1 s.
    A finite water depth is not evaluated and gives NaN peaks, with the reason
    logged, unless ``config.accept_placeholder_depth_factor`` is set (PS-04).

    Parameters
    ----------
    hull_variants : list of (variation_id, HullProfile) tuples
        Hull library variants (from HullParametricSpace.generate_profiles).
    passing_vessel : VesselConfig
        The passing vessel configuration.
    config : PassingShipSweepConfig
        Sweep configuration (separations, speeds, depths).

    Returns
    -------
    list[PassingShipSweepEntry]
        Flat list of all results.
    """
    from digitalmodel.hydrodynamics.passing_ship.calculator import (
        PassingShipCalculator,
    )
    from digitalmodel.hydrodynamics.passing_ship.configuration import (
        CalculationConfig,
        EnvironmentalConfig,
    )
    from digitalmodel.hydrodynamics.passing_ship.force_time_history import (
        generate_time_history,
    )

    results: list[PassingShipSweepEntry] = []
    scenarios = list(itertools.product(
        config.separations_m,
        config.speeds_ms,
        config.water_depths_m,
    ))

    for variation_id, profile in hull_variants:
        moored = hull_profile_to_vessel_config(profile)

        # Extract hull params from variation_id
        hull_params = _parse_variation_id(variation_id)

        logger.info(
            "Passing ship sweep: %s (%d scenarios)",
            variation_id, len(scenarios),
        )

        for separation, speed, depth in scenarios:
            env = EnvironmentalConfig(
                water_depth=depth if np.isfinite(depth) else None,
            )
            calc = PassingShipCalculator(
                moored_vessel=moored,
                passing_vessel=passing_vessel,
                environment=env,
                calculation_config=CalculationConfig(
                    accept_placeholder_depth_factor=config.accept_placeholder_depth_factor,
                ),
            )

            # Generate time history for peak extraction
            try:
                fth = generate_time_history(
                    calc,
                    speed_ms=speed,
                    separation_m=separation,
                    n_points=config.stagger_n_points,
                )
                peak_surge = float(fth.peak_surge)
                peak_sway = float(fth.peak_sway)
                peak_yaw = float(fth.peak_yaw)
            except Exception:
                logger.warning(
                    "  Failed: sep=%.0fm speed=%.1fm/s depth=%.0fm",
                    separation, speed, depth,
                    exc_info=True,
                )
                peak_surge = peak_sway = peak_yaw = float("nan")

            # PIANC bands and equality convention are centralized in classify_depth.
            depth_class = classify_depth(depth, profile.draft)

            results.append(PassingShipSweepEntry(
                variation_id=variation_id,
                hull_params=hull_params,
                separation_m=separation,
                speed_ms=speed,
                water_depth_m=depth,
                peak_surge_N=peak_surge,
                peak_sway_N=peak_sway,
                peak_yaw_Nm=peak_yaw,
                depth_class=depth_class,
            ))

    logger.info("Passing ship sweep complete: %d results", len(results))
    return results


# ---------------------------------------------------------------------------
# Result processing
# ---------------------------------------------------------------------------


def passing_ship_to_dataframe(
    results: list[PassingShipSweepEntry],
) -> pd.DataFrame:
    """Convert passing ship sweep results to a DataFrame.

    Columns: variation_id, hull params, separation_m, speed_ms,
    water_depth_m, peak_surge_N, peak_sway_N, peak_yaw_Nm, depth_class.
    """
    rows = []
    for entry in results:
        row = {
            "variation_id": entry.variation_id,
            "separation_m": entry.separation_m,
            "speed_ms": entry.speed_ms,
            "water_depth_m": entry.water_depth_m,
            "peak_surge_N": entry.peak_surge_N,
            "peak_sway_N": entry.peak_sway_N,
            "peak_yaw_Nm": entry.peak_yaw_Nm,
            "depth_class": entry.depth_class.value,
        }
        for k, v in entry.hull_params.items():
            row[f"param_{k}"] = v
        rows.append(row)

    return pd.DataFrame(rows)


def peak_force_envelope(
    results: list[PassingShipSweepEntry],
    variation_id: str,
) -> dict[str, pd.DataFrame]:
    """Extract peak force envelopes for a single hull variant.

    Returns dict with keys 'surge', 'sway', 'yaw', each a DataFrame
    pivoted on (separation, speed) with peak force values.
    Suitable for contour plotting.
    """
    filtered = [r for r in results if r.variation_id == variation_id]

    if not filtered:
        return {
            "surge": pd.DataFrame(),
            "sway": pd.DataFrame(),
            "yaw": pd.DataFrame(),
        }

    df = passing_ship_to_dataframe(filtered)

    envelopes = {}
    for component, col in [
        ("surge", "peak_surge_N"),
        ("sway", "peak_sway_N"),
        ("yaw", "peak_yaw_Nm"),
    ]:
        pivot = df.pivot_table(
            values=col,
            index="separation_m",
            columns="speed_ms",
            aggfunc="max",
        )
        envelopes[component] = pivot

    return envelopes


def pianc_operability_check(
    results: list[PassingShipSweepEntry],
    max_sway_N: float,
    max_yaw_Nm: float,
) -> pd.DataFrame:
    """Flag scenarios exceeding operability thresholds.

    Parameters
    ----------
    results : list[PassingShipSweepEntry]
        Passing ship sweep results.
    max_sway_N : float
        Maximum acceptable lateral force [N].
    max_yaw_Nm : float
        Maximum acceptable yaw moment [N·m].

    Returns
    -------
    DataFrame with all result columns plus a boolean 'acceptable' column.
    """
    for entry in results:
        for name in ("peak_sway_N", "peak_yaw_Nm"):
            value = getattr(entry, name)
            if isinstance(value, (bool, np.bool_)) or not isinstance(value, Real):
                raise ValueError(f"{name} must be a numeric load")
    df = passing_ship_to_dataframe(results)
    df["acceptable"] = (
        within_limit_each(df["peak_sway_N"].abs(), max_sway_N)
        & within_limit_each(df["peak_yaw_Nm"].abs(), max_yaw_Nm)
    )
    return df


# ---------------------------------------------------------------------------
# Private helpers
# ---------------------------------------------------------------------------


def _parse_variation_id(variation_id: str) -> dict[str, float]:
    """Parse hull parameters from a variation_id string.

    ``HullParametricSpace`` builds ``<base>__<k1>=<v1>_<k2>=<v2>``; keys such
    as ``length_scale`` contain ``_``, values do not. Each value therefore ends
    at its first ``_`` and the rest up to the next ``=`` is the next key.
    Ignore malformed pairs, non-finite values and non-positive hull scales.
    """
    if not isinstance(variation_id, str):
        raise ValueError("variation_id must be a string")

    params: dict[str, float] = {}
    # A base hull can itself have a variation label.
    _, separator, suffix = variation_id.rpartition("__")
    if not separator:
        return params

    key_parts = []
    for part in suffix.split("_"):
        name, equals, raw = part.partition("=")
        key_parts.append(name)
        if not equals:
            continue
        key = "_".join(key_parts)
        key_parts.clear()
        try:
            value = float(raw)
        except ValueError:
            continue
        if not key or not np.isfinite(value):
            continue
        if key.endswith("_scale") and value <= 0:
            continue
        params[key] = value
    return params


__all__ = [
    "hull_profile_to_vessel_config",
    "run_passing_ship_sweep",
    "passing_ship_to_dataframe",
    "peak_force_envelope",
    "pianc_operability_check",
]
