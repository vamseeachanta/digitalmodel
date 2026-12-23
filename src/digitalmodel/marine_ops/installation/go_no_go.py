"""Go/No-Go decision logic for subsea jumper installation.

Pass/fail criteria for a jumper lift:
  - Crane utilisation, static (project limit) and dynamic (factor on the load)
  - Sling safety factor on the static sling load
  - Dynamic factor, at least that of DNVGL-ST-N001 Table 16-1 or the project's own minimum
  - Minimum bend radius (project jumper specification)
  - Splash-zone Hs (project weather limit)
  - Vessel deck payload, spreader bar and sling stiffness (project limits)

Code references (each criterion names its clause, or says it is a project
limit with no code clause behind it):
    API Spec 2C, 5th edition (1995), Sec. 3.1.2(a) and 3.2: the dynamic
        rated load is the design load divided by the dynamic coefficient.
    API RP 2A-WSD, 21st edition (2007 errata), Sec. 2.4.2.c: lift factors
        multiply the static load. Sec. 2.4.2.f: sling safety factor 4 on
        the static load in the most loaded sling (3 in carefully controlled
        conditions).
    DNVGL-ST-N001 (2016) Table 16-1: dynamic factor of a lift in air by static
        hook load and location, the least factor unless the project states one.

The DNV-RP-H103 (April 2011) section numbers formerly quoted here did not
match that text (Sec. 5.4 is heave compensation, 5.5 fibre rope properties,
5.1 an introduction, 4.2 static weight) and were removed (#5143).
"""
from __future__ import annotations

import enum
import math
from dataclasses import dataclass, field
from typing import Dict, List, Optional

from digitalmodel.lifting_lug.code_checks import n001_dynamic_factor
from digitalmodel.common.limits import display_round, within_limit


class DecisionState(enum.Enum):
    """Overall Go/No-Go decision state."""
    GO = "GO"
    MARGINAL = "MARGINAL"
    NO_GO = "NO_GO"


class CriterionState(enum.Enum):
    """Individual criterion pass/fail state."""
    PASS = "PASS"  # nosec B105 # Public criterion outcome label, not a credential.
    FAIL = "FAIL"
    WARNING = "WARNING"


@dataclass
class CriterionResult:
    """Result for a single Go/No-Go criterion."""
    name: str
    state: CriterionState
    value: float
    limit: float
    unit: str
    margin: float = 0.0
    description: str = ""
    reference: str = ""


@dataclass
class GoNoGoDecision:
    """Overall Go/No-Go decision for a jumper lift operation."""
    jumper_name: str = ""
    overall_state: DecisionState = DecisionState.NO_GO
    criteria: List[CriterionResult] = field(default_factory=list)
    summary: str = ""


def _v(value, places, limit):
    """``value`` to ``places`` decimals for a description or summary (#5438).

    A NaN reads "not evaluated"; a value that would round onto ``limit``
    without being equal to it gains digits until it no longer reads as it.
    """
    if value != value:
        return "not evaluated"
    shown = display_round(value, places, limit)
    while places < 12 and round(value, places) != shown:
        places += 1
    return f"{shown:.{places}f}"


def _check_criterion(name, value, limit, unit, *,
                     above_is_safe=True, description="", reference="",
                     warning_factor=0.9):
    """Check a single Go/No-Go criterion."""
    if above_is_safe:
        margin = value - limit
        if within_limit(limit, value):
            state = CriterionState.PASS
        elif margin >= -(limit * (1 - warning_factor)):
            state = CriterionState.WARNING
        else:
            state = CriterionState.FAIL
    else:
        margin = limit - value
        if within_limit(value, limit):
            if within_limit(value, warning_factor * limit):
                state = CriterionState.PASS
            else:
                state = CriterionState.WARNING
        else:
            state = CriterionState.FAIL
        margin = limit - value

    return CriterionResult(
        name=name, state=state, value=value, limit=limit, unit=unit,
        margin=round(margin, 6), description=description, reference=reference,
    )


PROJECT_LIMIT = "Project limit (no code clause)"

_DYNAMIC_REF = (
    "API Spec 2C 5th ed. (1995) Sec. 3.1.2(a), 3.2; "
    "API RP 2A-WSD 21st ed. Sec. 2.4.2.c (factor on the static load)"
)
_SLING_REF = (
    "API RP 2A-WSD 21st ed. Sec. 2.4.2.f (4 on the static load in the most "
    "loaded sling; 3 in carefully controlled conditions)"
)


def _lookup(source, *names):
    """Return the first attribute or key of ``source`` found in ``names``."""
    if source is None:
        return None
    for name in names:
        if isinstance(source, dict):
            if source.get(name) is not None:
                return source[name]
        elif getattr(source, name, None) is not None:
            return getattr(source, name)
    return None


def _total_weight_te(results: Dict) -> float:
    """Total static lift weight (t) from the analysis results, or refuse."""
    wc = results.get("weight_check_insulated", results.get("weight_check"))
    weight_kg = _lookup(
        wc, "grand_total_kg", "grand_total", "grand_total_wi_insul_kg"
    )
    if weight_kg is None:
        raise ValueError(
            "Go/No-Go refused: the results carry no total lift weight "
            "(weight_check grand_total_kg); a lift cannot be cleared without it"
        )
    weight_te = float(weight_kg) / 1000.0
    if not weight_te > 0.0:
        raise ValueError(
            f"Go/No-Go refused: total lift weight must be positive, got "
            f"{weight_te} t"
        )
    return weight_te


def _job_value(name, given, results, config_keys, crane=None, crane_keys=()):
    """Resolve a job input: explicit argument, job config, crane data, else refuse."""
    if given is not None:
        value = given
    else:
        value = _lookup(results.get("config"), *config_keys)
        if value is None and crane is not None:
            value = _lookup(crane, *crane_keys)
    if value is None:
        raise ValueError(
            f"Go/No-Go refused: {name} is not given and the results carry no "
            f"job value for it"
        )
    if isinstance(value, bool):
        raise ValueError(f"Go/No-Go refused: {name} must be a number, got {value!r}")
    value = float(value)
    if not (value > 0.0 and math.isfinite(value)):
        raise ValueError(f"Go/No-Go refused: {name} must be finite and positive, got {value}")
    return value


def _dynamic_factor_criterion(
    daf: float,
    static_hook_load_te: float,
    daf_min: Optional[float],
    lift_location: Optional[str],
) -> CriterionResult:
    """The factor of the job is at least ``daf_min``, else that of Table 16-1."""
    name = "DAF minimum"
    if daf_min is not None:
        limit, basis, reference = float(daf_min), "project minimum", PROJECT_LIMIT
    elif lift_location is not None:
        limit = n001_dynamic_factor(static_hook_load_te, lift_location)
        basis = f"Table 16-1, {lift_location}, {static_hook_load_te:.1f} Te"
        reference = "DNVGL-ST-N001 (2016) Table 16-1 (lift in air)"
    else:
        return CriterionResult(
            name=name, state=CriterionState.FAIL, value=daf,
            limit=float("nan"), unit="ratio", margin=float("nan"),
            description=(
                f"DAF = {daf:.3f}; no lift_location and no daf_min given, so the least "
                "factor is not established"
            ),
            reference="DNVGL-ST-N001 (2016) Table 16-1 (lift in air)",
        )
    margin = daf - limit
    return CriterionResult(
        name=name,
        # No warning band: a factor below the least one is not a marginal lift.
        state=CriterionState.PASS if margin >= -1e-9 else CriterionState.FAIL,
        value=daf, limit=limit, unit="ratio", margin=round(margin, 6),
        description=f"DAF = {_v(daf, 3, limit)} (must be >= {limit:.3f}, {basis})",
        reference=reference,
    )


def evaluate_go_no_go(
    jumper_name: str,
    results: Dict,
    *,
    conditions: Optional[Dict] = None,
    crane_swl_uc_limit: float = 0.70,
    sling_wll_margin_limit: float = 4.0,
    daf_min: Optional[float] = None,
    daf_max: Optional[float] = None,
    min_bend_radius_factor: float = 4.0,
    splash_zone_hs_limit_m: float = 1.0,
    total_lift_capacity_margin: float = 0.0,
    sz_crane_swl_te: Optional[float] = None,
    dz_crane_swl_te: Optional[float] = None,
    dynamic_factor: Optional[float] = None,
    sling_mbl_te: Optional[float] = None,
    sling_static_load_te: Optional[float] = None,
    lift_location: Optional[str] = None,
) -> GoNoGoDecision:
    """Evaluate Go/No-Go decision for a jumper installation.

    Dynamic crane utilisation is ``static load x dynamic factor / SWL``: the
    factor multiplies the load (API RP 2A-WSD Sec. 2.4.2.c), equivalent to
    dividing the crane rating by the dynamic coefficient (API Spec 2C
    Sec. 3.1.2(a)). Before #5143 the factor raised the crane capacity, which
    understated the dynamic utilisation by the factor squared (1.69 at 1.3).

    Job inputs (crane SWLs, dynamic factor, sling breaking load) come from the
    explicit argument when given, else from ``results["config"]`` (the
    JumperConfig of the analysed job), else from ``results["cranes"]``. When
    none of these carries a value the evaluation refuses with ``ValueError``.
    The dynamic factor is read from ``cranes`` only when there is no job config.
    A missing or non-positive total lift weight also refuses. A missing
    splash-zone Hs gives a FAIL on that criterion (overall NO_GO), not a pass.

    Args:
        jumper_name: Name of jumper for the decision report.
        results: Output dict from run_jumper_analysis().
        conditions: Operational/metocean conditions for the planned weather
            window. Recognised keys: ``hs_m`` (float), splash-zone significant
            wave height (m). Without it the splash-zone criterion FAILs.
        crane_swl_uc_limit: Max static crane utilisation (lift/SWL). Project
            limit; no code clause.
        sling_wll_margin_limit: Min sling safety factor, MBL / static load in
            the most loaded sling. Default 4.0 per API RP 2A-WSD Sec. 2.4.2.f;
            pass 3.0 only for carefully controlled conditions (same clause).
        daf_min: Least dynamic factor allowed, a project limit such as the result of
            a lift analysis. Without it the limit is DNVGL-ST-N001 (2016) Table 16-1
            at the total lift weight and ``lift_location``.
        daf_max: Largest dynamic factor allowed, a project limit. No limit by default:
            a higher factor raises the crane utilisation, where it is checked.
        min_bend_radius_factor: Minimum bend radius as multiplier of pipe OD.
            Issue #472 tabulates ``>= 50 x OD`` (the flexible-pipe / umbilical
            marine-warranty convention). That rule does NOT apply to rigid
            steel jumpers, whose MBR is governed by an absolute spec radius
            (see the separate "Minimum bend radius compliance" criterion).
            The default here (4.0 x OD) reflects rigid-pipe practice so the
            check is not spuriously failed for a rigid jumper; pass
            ``min_bend_radius_factor=50.0`` for flexible product.
        splash_zone_hs_limit_m: Max splash-zone Hs (m). Project weather limit
            from issue #472 (``< 1.0 m``).
        total_lift_capacity_margin: Extra margin on total lift vs vessel capacity.
        sz_crane_swl_te: SZ crane SWL at the lift radius (t).
        dz_crane_swl_te: DZ crane SWL at the lift radius (t).
        dynamic_factor: Dynamic factor applied to the static load, both cranes.
        sling_mbl_te: Minimum breaking load of the most loaded sling (t).
        sling_static_load_te: Static load in the most loaded sling (t).
            Defaults to the total lift weight, the upper bound with the whole
            load on one sling.
        lift_location: "onshore", "inshore" or "offshore", for Table 16-1. Defaults to
            ``lift_location`` of the job config. Without it and without ``daf_min``
            the dynamic factor criterion FAILs (#5243).

    Returns:
        GoNoGoDecision with all criteria evaluated.

    Raises:
        ValueError: missing or non-positive lift weight, crane SWL, dynamic
            factor or sling breaking load.
    """
    criteria: List[CriterionResult] = []
    conditions = conditions or {}

    ga = results.get("pipe_geometry", results.get("ga", {}))
    pipe = results.get("pipe_properties", results.get("pipe", {}))
    cranes = results.get("cranes") or results.get("crane") or {}
    sz_crane = _lookup(cranes, "SZ")
    dz_crane = _lookup(cranes, "DZ")

    total_weight_te = _total_weight_te(results)

    sz_swl = _job_value("SZ crane SWL", sz_crane_swl_te, results,
                        ("crane_sz_swl_te",), sz_crane, ("swl_te",))
    dz_swl = _job_value("DZ crane SWL", dz_crane_swl_te, results,
                        ("crane_dz_swl_te",), dz_crane, ("swl_te",))
    # The crane table holds the workbook's factor whatever the job is, so it only
    # serves results that carry no job config.
    daf = _job_value("dynamic factor", dynamic_factor, results, ("ddf",),
                     sz_crane if results.get("config") is None else None, ("ddf",))
    if daf < 1.0:
        raise ValueError(
            f"Go/No-Go refused: dynamic factor {daf} is below 1.0; a dynamic factor "
            "cannot reduce the static hook load"
        )
    if daf_min is not None and not (math.isfinite(float(daf_min)) and float(daf_min) >= 1.0):
        raise ValueError(f"Go/No-Go refused: daf_min must be finite and at least 1.0, got {daf_min}")
    sling_mbl = _job_value("sling breaking load", sling_mbl_te, results,
                           ("sling_mbl_te",))
    config = results.get("config")
    sling_elongation = float(_lookup(config, "sling_elongation") or 0.045)
    spreader_ft = _lookup(config, "spreader_bar_length_ft")
    spreader_bar_length_m = (
        float(spreader_ft) * 0.3048 if spreader_ft is not None else 33.528
    )

    # Pipe properties (BarePipeProperties dataclass exposes lowercase od_m /
    # bend_radius_m — checking uppercase "OD_m" here previously made the
    # dataclass branch dead and the bend-radius criteria insensitive to the
    # actual analysed pipe).
    if isinstance(pipe, dict):
        pipe_od_m = pipe.get("od_m", pipe.get("OD_m", 0.27305))
        bend_radius_m = pipe.get("bend_radius_m", 1.27)
    elif hasattr(pipe, "od_m") and hasattr(pipe, "bend_radius_m"):
        pipe_od_m = pipe.od_m
        bend_radius_m = pipe.bend_radius_m
    else:
        pipe_od_m = 0.27305
        bend_radius_m = 1.27

    # Geometry
    if isinstance(ga, dict):
        total_length_m = ga.get("total_length_m", 71.64)
    else:
        total_length_m = 71.64

    dynamic_load_te = total_weight_te * daf

    # 1. Crane SWL utilisation, static (project limit)
    sz_uc = total_weight_te / sz_swl
    criteria.append(_check_criterion(
        name="Crane SWL utilisation (SZ)",
        value=sz_uc, limit=crane_swl_uc_limit, unit="ratio",
        above_is_safe=False,
        description=f"Total lift {total_weight_te:.1f} Te / SZ SWL {sz_swl:.1f} Te = {_v(sz_uc, 3, crane_swl_uc_limit)}",
        reference=PROJECT_LIMIT,
    ))

    # 2. Crane dynamic utilisation: factor on the load, not on the capacity
    sz_dyn_uc = dynamic_load_te / sz_swl
    criteria.append(_check_criterion(
        name="Crane dynamic capacity utilisation (SZ)",
        value=sz_dyn_uc, limit=1.0, unit="ratio",
        above_is_safe=False,
        description=(
            f"Total lift {total_weight_te:.1f} Te x dynamic factor {daf:.2f} = "
            f"{dynamic_load_te:.2f} Te / SZ SWL {sz_swl:.1f} Te = {_v(sz_dyn_uc, 3, 1.0)}"
        ),
        reference=_DYNAMIC_REF,
    ))

    # 3. DZ crane utilisation, static and dynamic
    dz_uc = total_weight_te / dz_swl
    dz_dyn_uc = dynamic_load_te / dz_swl
    criteria.append(_check_criterion(
        name="Crane SWL utilisation (DZ)",
        value=dz_uc, limit=crane_swl_uc_limit, unit="ratio",
        above_is_safe=False,
        description=f"Total lift {total_weight_te:.1f} Te / DZ SWL {dz_swl:.1f} Te = {_v(dz_uc, 3, crane_swl_uc_limit)}",
        reference=PROJECT_LIMIT,
    ))

    criteria.append(_check_criterion(
        name="Crane dynamic capacity utilisation (DZ)",
        value=dz_dyn_uc, limit=1.0, unit="ratio",
        above_is_safe=False,
        description=(
            f"Total lift {total_weight_te:.1f} Te x dynamic factor {daf:.2f} = "
            f"{dynamic_load_te:.2f} Te / DZ SWL {dz_swl:.1f} Te = {_v(dz_dyn_uc, 3, 1.0)}"
        ),
        reference=_DYNAMIC_REF,
    ))

    # 4. Sling safety factor on the static load in the most loaded sling
    sling_load_te = (
        float(sling_static_load_te) if sling_static_load_te is not None
        else total_weight_te
    )
    if not sling_load_te > 0.0:
        raise ValueError(
            f"Go/No-Go refused: static sling load must be positive, got {sling_load_te} t"
        )
    sling_safety = sling_mbl / sling_load_te
    load_basis = (
        "most loaded sling" if sling_static_load_te is not None
        else "total lift, all on one sling"
    )
    criteria.append(_check_criterion(
        name="Sling safety factor (MBL / static sling load)",
        value=sling_safety, limit=sling_wll_margin_limit, unit="ratio",
        above_is_safe=True,
        description=(
            f"Sling MBL {sling_mbl:.0f} Te / static load {sling_load_te:.1f} Te "
            f"({load_basis}) = {_v(sling_safety, 2, sling_wll_margin_limit)}"
        ),
        reference=_SLING_REF,
    ))

    # 5. Sling stiffness adequacy (EA >> load as force)
    sling_ea_kn = sling_mbl / sling_elongation * 9.81  # kN
    sling_load_kn = total_weight_te * 9.81  # Total load as force in kN
    sling_ea_adequacy = sling_ea_kn / sling_load_kn

    criteria.append(_check_criterion(
        name="Sling stiffness adequacy (EA/Load)",
        value=sling_ea_adequacy, limit=100, unit="ratio",
        above_is_safe=True,
        description=f"Sling EA {sling_ea_kn:.0f} kN / load {sling_load_kn:.1f} kN = {sling_ea_adequacy:.1f}",
        reference=PROJECT_LIMIT,
    ))

    # 6. Dynamic factor against the least factor of the standard or the project (#5243)
    criteria.append(_dynamic_factor_criterion(
        daf, total_weight_te, daf_min, lift_location or _lookup(config, "lift_location")))
    if daf_max is not None:
        criteria.append(_check_criterion(
            name="DAF maximum",
            value=daf, limit=daf_max, unit="ratio",
            above_is_safe=False, warning_factor=1.0,
            description=f"DAF = {_v(daf, 3, daf_max)} (must be <= {daf_max})",
            reference=PROJECT_LIMIT,
        ))

    # 7. Minimum Bend Radius
    # Jumper specification minimum bend radius: 50 inch = 1.270 m
    min_bend_radius_m = 1.270  # 50 inch converted

    criteria.append(_check_criterion(
        name="Minimum bend radius compliance",
        value=bend_radius_m, limit=min_bend_radius_m, unit="m",
        above_is_safe=True,
        description=f"Bend radius {_v(bend_radius_m, 4, min_bend_radius_m)} m vs minimum 1.270 m (50 in)",
        reference="Project limit: GoM tieback jumper specification (50 in)",
    ))

    # 7b. Minimum Bend Radius as multiple of OD (issue #472: >= 50 x OD)
    # Marine-warranty / jumper-spec convention: the routed bend radius must be
    # at least min_bend_radius_factor times the pipe outside diameter.
    mbr_factor_actual = bend_radius_m / pipe_od_m if pipe_od_m > 0 else 0.0
    criteria.append(_check_criterion(
        name="Minimum bend radius factor (R/OD)",
        value=mbr_factor_actual, limit=min_bend_radius_factor, unit="x OD",
        above_is_safe=True,
        description=(
            f"Bend radius {bend_radius_m:.4f} m / OD {pipe_od_m:.5f} m = "
            f"{_v(mbr_factor_actual, 2, min_bend_radius_factor)}x OD (min {min_bend_radius_factor:.1f}x OD; "
            f"issue #472 cites 50x OD for flexible product)"
        ),
        reference="Project limit: jumper spec (issue #472: >= 50 x OD flexible)",
    ))

    # 7c. Splash-zone significant wave height (project limit; issue #472)
    hs_ref = "Project weather limit (issue #472: < 1.0 m)"
    if conditions.get("hs_m") is None:
        criteria.append(CriterionResult(
            name="Splash zone Hs",
            state=CriterionState.FAIL,
            value=float("nan"), limit=splash_zone_hs_limit_m, unit="m",
            margin=float("nan"),
            description=(
                "No splash-zone Hs given (conditions['hs_m']); the lift "
                "cannot be cleared without the weather window"
            ),
            reference=hs_ref,
        ))
        splash_zone_hs_m = float("nan")
    else:
        splash_zone_hs_m = float(conditions["hs_m"])
        if splash_zone_hs_m < 0.0:
            raise ValueError(
                f"Go/No-Go refused: splash-zone Hs must be non-negative, got {splash_zone_hs_m} m"
            )
        criteria.append(_check_criterion(
            name="Splash zone Hs",
            value=splash_zone_hs_m, limit=splash_zone_hs_limit_m, unit="m",
            above_is_safe=False, warning_factor=0.9,
            description=(
                f"Planned splash-zone Hs {_v(splash_zone_hs_m, 2, splash_zone_hs_limit_m)} m vs limit "
                f"{splash_zone_hs_limit_m:.2f} m"
            ),
            reference=hs_ref,
        ))

    # 8. Vessel Deck Payload Utilisation
    vessel_deck_capacity_te = 14_000.0  # SSCV-A deck capacity
    deck_utilisation = total_weight_te / vessel_deck_capacity_te

    criteria.append(_check_criterion(
        name="Vessel deck payload utilisation",
        value=deck_utilisation, limit=0.20, unit="ratio",
        above_is_safe=False,
        description=f"Total lift {total_weight_te:.1f} Te / vessel deck cap {vessel_deck_capacity_te:.0f} Te = {_v(deck_utilisation, 4, 0.20)}",
        reference=PROJECT_LIMIT,
    ))

    # 9. Total Lift Weight Positive
    criteria.append(_check_criterion(
        name="Total lift weight positive",
        value=total_weight_te, limit=0.0, unit="Te",
        above_is_safe=True,
        description=f"Total lift weight: {total_weight_te:.2f} Te",
        reference="Mass balance check",
    ))

    # 10. Spreader Bar Adequacy
    spreader_ratio = spreader_bar_length_m / total_length_m if total_length_m > 0 else 0

    criteria.append(_check_criterion(
        name="Spreader bar adequacy",
        value=spreader_ratio, limit=0.30, unit="ratio",
        above_is_safe=True,
        description=f"Spreader bar {spreader_bar_length_m:.1f} m / jumper length {total_length_m:.2f} m = {_v(spreader_ratio, 3, 0.30)}",
        reference=PROJECT_LIMIT,
    ))

    # Determine overall state
    states = [c.state for c in criteria]

    if CriterionState.FAIL in states:
        overall_state = DecisionState.NO_GO
    elif CriterionState.WARNING in states:
        overall_state = DecisionState.MARGINAL
    else:
        overall_state = DecisionState.GO

    # Generate summary
    pass_count = sum(1 for c in criteria if c.state == CriterionState.PASS)
    warn_count = sum(1 for c in criteria if c.state == CriterionState.WARNING)
    fail_count = sum(1 for c in criteria if c.state == CriterionState.FAIL)

    summary = (
        f"Jumper installation Go/No-Go for '{jumper_name}': {overall_state.value}\n"
        f"  {pass_count}/{len(criteria)} criteria PASS"
    )
    if warn_count > 0:
        summary += f", {warn_count} WARNING"
    if fail_count > 0:
        summary += f", {fail_count} FAIL"
    summary += f"\n  Total lift weight: {total_weight_te:.2f} Te"
    summary += (f"\n  SZ crane UC: {_v(sz_uc, 3, crane_swl_uc_limit)} static, "
                f"{_v(sz_dyn_uc, 3, 1.0)} dynamic (limits: {crane_swl_uc_limit}, 1.0)")
    summary += (f"\n  DZ crane UC: {_v(dz_uc, 3, crane_swl_uc_limit)} static, "
                f"{_v(dz_dyn_uc, 3, 1.0)} dynamic (limits: {crane_swl_uc_limit}, 1.0)")
    summary += f"\n  Bend radius: {_v(bend_radius_m, 4, min_bend_radius_m)} m (required: 1.270 m)"
    summary += (f"\n  Sling safety factor: {_v(sling_safety, 2, sling_wll_margin_limit)}x "
                f"(min: {sling_wll_margin_limit}x)")
    hs_text = _v(splash_zone_hs_m, 2, splash_zone_hs_limit_m)
    hs_text += "" if hs_text == "not evaluated" else " m"
    summary += f"\n  Splash-zone Hs: {hs_text} (limit: {splash_zone_hs_limit_m} m)"
    summary += f"\n  Spreader bar ratio: {_v(spreader_ratio, 3, 0.30)} (min: 0.30)"

    return GoNoGoDecision(
        jumper_name=jumper_name,
        overall_state=overall_state,
        criteria=criteria,
        summary=summary,
    )


def print_decision(decision: GoNoGoDecision) -> str:
    """Format Go/No-Go decision for console/report output."""
    state_icon = {
        DecisionState.GO: "[GO]",
        DecisionState.MARGINAL: "[MARGINAL]",
        DecisionState.NO_GO: "[NO_GO]",
    }
    criterion_icon = {
        CriterionState.PASS: "  PASS",
        CriterionState.WARNING: "  WARN",
        CriterionState.FAIL: "  FAIL",
    }

    lines = [
        "=" * 70,
        "JUMPER INSTALLATION GO/NO-GO DECISION",
        "=" * 70,
        f"Jumper: {decision.jumper_name}",
        f"Decision: {state_icon.get(decision.overall_state, '')} {decision.overall_state.value}",
        "",
        "CRITERIA:",
    ]

    for c in decision.criteria:
        lines.append(
            f"  {criterion_icon.get(c.state, '    ')} {c.name}: "
            f"{c.value:.6f} {c.unit} "
            f"(limit: {c.limit:.6f}, margin: {c.margin:+.6f})"
        )
        if c.description:
            lines.append(f"         {c.description}")

    lines.extend(["", "-" * 70, decision.summary, "-" * 70])

    return "\n".join(lines)
