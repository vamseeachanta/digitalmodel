# ABOUTME: W7 intervention frequency — NHPP age-banded demand/realized/deferred events.
# ABOUTME: Demand calibrated from dry-tree analogs; access multiplier applied separately.
"""
digitalmodel.well_access.intervention_rates
===========================================

Expected intervention events per type via a **non-homogeneous Poisson process
(NHPP)** with an age-banded rate :math:`\\lambda_t(a)`. For a single well over
field life L the expected demand count is the integral of the rate over age:

    demand_t = N_wells * \\sum_bands rate_band * years_in_band

The **realized** count applies the access multiplier ``m_access`` for the
architecture/type; the **deferred-access backlog** is ``demand - realized``.

Circularity rule (load-bearing honesty)
---------------------------------------
Subsea-calibrated rates are already access-suppressed (you only see the
interventions access permitted). So the base demand rate must be calibrated from
**dry-tree-capable analogs**, and subsea is modelled only via the ``m_access``
multiplier. For the FrPS dry-tree unit there is **no operating analog**, so its
multiplier is an ENGINEERING ASSUMPTION supplied as input, never a result.
"""

from __future__ import annotations

import math
from collections.abc import Mapping
from dataclasses import replace
from numbers import Real

from digitalmodel.common.validate import finite, in_range, non_negative, positive

from .demand_projection import _checked_curve
from .models import (
    AccessClass,
    AgeBandRate,
    EventExpectation,
    InterventionType,
    WellProgram,
)


def expected_demand_per_well(itype: InterventionType, life_years: float) -> float:
    """NHPP integral: expected demand events for ONE well over field life.

    :math:`\\int_0^L \\lambda(a)\\,da` evaluated as a sum over age bands.

    Life and rates must be nonnegative. Supply at least one age band with
    0 <= lower < upper. Bands may touch but may not overlap. Non-real inputs
    raise ``TypeError``. Invalid ranges, non-finite values and demand overflow
    raise ``ValueError``.

    Finite band bounds and rates are an input requirement (#6020). A finite
    life clips a +inf upper bound, so a band starting at zero with rate 0.1
    over 10 years used to give 10 * 0.1 = 1.0 event. A NaN life used to give
    0 events because ``min(nan, x)`` keeps the NaN and ``max(0.0, nan)`` is
    0.0. A -inf life also gave 0 and a +inf life summed every finite band.
    """
    life = non_negative("life_years", life_years)
    try:
        bands = _checked_curve(itype.age_curve)
    except ValueError as exc:
        raise ValueError(f"{itype.name!r} age band error: {exc}") from exc

    demand = sum(rate * max(0.0, min(life, hi) - lo) for lo, hi, rate in bands)
    return round(finite("demand", demand), 6)


def expected_events(
    well_program: WellProgram,
    base_rates: list[InterventionType],
    access_multiplier: dict[str, float],
) -> list[EventExpectation]:
    """Compute demand / realized / deferred event counts per intervention type.

    Parameters
    ----------
    well_program : WellProgram
        Field well program (n_wells, life, access class).
    base_rates : list[InterventionType]
        Age-banded DEMAND rates (calibrated from dry-tree-capable analogs).
    access_multiplier : dict[str, float]
        Per intervention-type access multiplier ``m_access`` for this
        architecture (1.0 dry-tree; < 1 subsea). Missing types default to 1.0.
        Each value must be a finite real number in [0, 1] and each key the name
        of a type in ``base_rates``; otherwise ``ValueError`` is raised, so a NaN,
        out-of-range value or misspelt key never reads as full access (#7860 F1).

    Returns
    -------
    list[EventExpectation]
        One per intervention type, sorted by name for deterministic output.
    """
    names = {itype.name for itype in base_rates}
    unknown = sorted(str(key) for key in access_multiplier if key not in names)
    if unknown:
        raise ValueError(
            f"access_multiplier has unknown intervention types {unknown}; "
            f"known types are {sorted(names)}"
        )
    for name, value in access_multiplier.items():
        if (
            isinstance(value, bool)
            or not isinstance(value, Real)
            or not math.isfinite(value)
            or not 0.0 <= value <= 1.0
        ):
            raise ValueError(
                f"access_multiplier[{name!r}] must be a finite number in [0, 1], got {value!r}"
            )
    results: list[EventExpectation] = []
    for itype in sorted(base_rates, key=lambda t: t.name):
        per_well = expected_demand_per_well(itype, well_program.field_life_years)
        demand = round(per_well * well_program.n_wells, 4)
        m = float(access_multiplier.get(itype.name, 1.0))
        realized = round(demand * m, 4)
        deferred = round(demand - realized, 4)
        results.append(
            EventExpectation(
                intervention_type=itype.name,
                demand=demand,
                realized=realized,
                deferred=deferred,
                low_confidence=itype.low_confidence,
            )
        )
    return results


def unrounded_realized_events(
    well_program: WellProgram,
    base_rates: list[InterventionType],
    access_multiplier: dict[str, float],
) -> list[EventExpectation]:
    """Demand / realized / deferred counts without the display rounding.

    ``expected_events`` rounds per-well demand to 6 places and counts to 4
    places for reporting. The resource queue uses these unrounded counts so
    that rounding cannot hide an overload: one well, 3 years at 0.027 per
    well-year and m = 0.84 realize 0.06804 events, which ``expected_events``
    reports as 0.068 (#8669 after-merge read, point 2).

    Accepted domain: that of ``expected_events``, which this function calls
    first, and in addition ``n_wells`` > 0, ``field_life_years`` > 0 and each
    multiplier in [0, 1], all checked with ``digitalmodel.common.validate``.
    So NumPy timedelta and boolean values, which pass the ``numbers`` checks of
    ``WellProgram`` and ``expected_events``, raise ``TypeError`` here.
    """
    positive("n_wells", well_program.n_wells)
    life = positive("field_life_years", well_program.field_life_years)
    multipliers = {
        name: in_range(f"access_multiplier[{name!r}]", value, 0.0, 1.0)
        for name, value in access_multiplier.items()
    }
    reported = expected_events(well_program, base_rates, access_multiplier)
    by_name = {itype.name: itype for itype in base_rates}
    results: list[EventExpectation] = []
    for event in reported:
        itype = by_name[event.intervention_type]
        bands = _checked_curve(itype.age_curve)
        per_well = sum(rate * max(0.0, min(life, hi) - lo) for lo, hi, rate in bands)
        demand = finite("demand", per_well * well_program.n_wells)
        realized = demand * multipliers.get(itype.name, 1.0)
        results.append(
            replace(event, demand=demand, realized=realized, deferred=demand - realized)
        )
    return results


def resolve_access_multiplier(
    access_class: AccessClass,
    multiplier_table: dict[str, dict[str, float]],
) -> tuple[dict[str, float], str]:
    """Resolve the per-type access multiplier dict for an architecture.

    ``multiplier_table`` is keyed by AccessClass value -> {intervention_type: m}.
    Returns the dict plus a basis string flagging assumption status for FrPS.
    """
    key = access_class.value
    if access_class is AccessClass.SUBSEA_HUB_SPOKE and key not in multiplier_table:
        raise ValueError(f"Missing access multipliers for {key}")
    table = multiplier_table.get(key, {})
    if access_class is AccessClass.DRY_TREE_FRPS:
        basis = (
            "FrPS dry-tree-unit access multiplier is an ENGINEERING ASSUMPTION "
            "(no operating analog) — supplied as input, not a calibrated result."
        )
    elif access_class in (AccessClass.DRY_TREE_SPAR, AccessClass.DRY_TREE_TLP):
        basis = "Dry-tree continuous access; multiplier ~1.0 (calibration anchor)."
    else:
        basis = (
            "Subsea access multiplier < 1.0 applied to dry-tree-calibrated demand "
            "(circularity guard: demand is NOT calibrated from subsea history)."
        )
    return table, basis


def build_intervention_types(calibration: dict) -> list[InterventionType]:
    """Build InterventionType objects from a calibration dict (calibration.yml).

    Expected shape::

        base_rates:
          <type_name>:
            duration_days: <float>
            resource_class: <str>
            low_confidence: <bool>            # optional
            age_curve:
              - {age_min_yr: 0, age_max_yr: 5, rate_per_well_year: 0.04}
              - ...

    Accepted domain. ``calibration`` is a mapping whose ``base_rates`` is a
    nonempty mapping of nonempty text names to mappings. Each type has
    ``duration_days`` > 0 and a nonempty ``age_curve`` of bands with
    0 <= age_min_yr < age_max_yr, both finite, and a finite rate >= 0. Bands
    may touch but not overlap. ``resource_class`` is nonempty text (default
    ``modu``) and ``low_confidence`` is a Python bool (default False). Numbers
    are checked with ``digitalmodel.common.validate``, so booleans, None, NaN,
    text, complex, datetime and timedelta values raise ``TypeError`` or
    ``ValueError``. A missing or empty calibration raises ``ValueError``:
    without base rates the demand is not established, so a zero-demand
    capacity verdict would be unfounded (#8669 after-merge read, point 1).
    """
    if not isinstance(calibration, Mapping):
        raise ValueError(f"calibration must be a mapping, got {calibration!r}")
    base_rates = calibration.get("base_rates")
    if not isinstance(base_rates, Mapping) or not base_rates:
        raise ValueError(
            "calibration base_rates must be a nonempty mapping of intervention "
            "types; demand is not established without them"
        )
    types: list[InterventionType] = []
    for name, spec in base_rates.items():
        if not isinstance(name, str) or not name.strip():
            raise ValueError(f"intervention type name must be nonempty text, got {name!r}")
        if not isinstance(spec, Mapping):
            raise ValueError(f"base_rates[{name!r}] must be a mapping, got {spec!r}")
        bands = spec.get("age_curve")
        if not isinstance(bands, list) or not bands:
            raise ValueError(f"{name!r} age_curve must be a nonempty list of age bands")
        curve = []
        for i, b in enumerate(bands):
            if not isinstance(b, Mapping):
                raise ValueError(f"{name!r} age_curve[{i}] must be a mapping, got {b!r}")
            field = f"{name!r} age_curve[{i}]"
            curve.append(
                AgeBandRate(
                    age_min_yr=non_negative(f"{field}.age_min_yr", b.get("age_min_yr")),
                    age_max_yr=finite(f"{field}.age_max_yr", b.get("age_max_yr")),
                    rate_per_well_year=non_negative(
                        f"{field}.rate_per_well_year", b.get("rate_per_well_year")
                    ),
                )
            )
        try:
            _checked_curve(curve)
        except ValueError as exc:
            raise ValueError(f"{name!r} age band error: {exc}") from exc
        resource_class = spec.get("resource_class", "modu")
        if not isinstance(resource_class, str) or not resource_class.strip():
            raise ValueError(
                f"resource_class of {name!r} must be nonempty text, got {resource_class!r}"
            )
        low_confidence = spec.get("low_confidence", False)
        if not isinstance(low_confidence, bool):
            raise ValueError(f"low_confidence of {name!r} must be boolean, got {low_confidence!r}")
        types.append(
            InterventionType(
                name=name,
                age_curve=curve,
                duration_days=positive(f"duration_days of {name}", spec.get("duration_days")),
                resource_class=resource_class,
                low_confidence=low_confidence,
            )
        )
    return types
