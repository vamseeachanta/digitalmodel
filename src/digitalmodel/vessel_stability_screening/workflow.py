"""Durable workflow: vessel stability screening (intact + damage).

Wires :mod:`digitalmodel.naval_architecture.vessel_stability_screening`
and :mod:`digitalmodel.naval_architecture.damage_stability_screening`
into a registry workflow: hydrostatic-table lookup (draft-indexed, CSV or
inline YAML) -> loading condition with per-tank free-surface correction ->
draft/trim/GM equilibrium -> GZ curve from a GZ table or KN cross-curves ->
IMO IS Code 2008 Part A intact criteria + 46 CFR 170.170 weather criterion
-> optional lifting/crane-heel load case (cosine heeling arm, 46 CFR 173.025(c)) ->
optional max-KG (KG-limit) screening -> optional damage-case screening
(added-weight flooded-compartment groups or directly supplied damaged
hydrostatics/KN, cited survival criteria — 46 CFR Part 174 per applicable
class / IMO MODU Code 2009).

SCREENING TIER ONLY: the PE-stamped stability booklet / class or USCG
submittal governs. GHS remains the licensed cross-check; criteria
thresholds are cited config inputs (foam_system Citation pattern), with
the IMO IS Code 2008 defaults baked in and overridable.

Config schema (YAML basename ``vessel_stability_screening``)::

    basename: vessel_stability_screening
    vessel_stability_screening:
      vessel:
        name: synthetic box barge        # public/synthetic label only
        lbp_m: 100.0
        deck_edge_immersion_deg: 30.96   # or deck_edge_not_limiting: reason
        half_freeboard_immersion_deg: 16.70  # 170.170 T; or
                                         #   half_freeboard_not_limiting: reason
        downflooding_angle_deg: 35.0     # or downflooding_not_limiting: reason
      hydrostatics:
        table:                           # draft-indexed rows, or csv: path
          - {draft_m: 2.0, displacement_t: 4100.0, km_m: 17.67,
             lcb_m: 50.0, lcf_m: 50.0, mct_t_m_per_cm: 170.83,
             tpc_t_per_cm: 20.5}
        # csv: hydrostatics.csv          # same column names as above
      loading_condition:
        name: departure
        items:
          - {name: lightship, weight_t: 4000.0, vcg_m: 5.0, lcg_m: 50.0,
             contents: solid}            # solid | pressed_full | slack
          - {name: fuel, weight_t: 1000.0, vcg_m: 2.0, lcg_m: 40.0,
             fsm_t_m: 410.0}             # or free_surface: {length_m,
                                         #   breadth_m, density_t_m3}
          # every item states its free surface: contents, fsm_t_m or free_surface
      gz:                                # optional; enables GZ criteria
        heel_deg: [0, 10, 20, 30, 40]
        kn_m: [0.0, 1.87, 3.72, 5.51, 7.18]        # at the condition
        # or gz_m: [...]                 # pre-corrected righting arms
        # or cross_curves:               # KN grid, interpolated in W
        #   displacements_t: [4100.0, 8200.0]
        #   kn_m: [[...], [...]]
      criteria:
        imo_intact:                      # optional value/citation overrides
          enabled: true                  # false needs reason: "..."
          # area_0_30_min_m_rad: 0.055 ... gm0_min_m: 0.15
          # citation: {standard: ..., edition: ..., clause: ...}
          # (a changed value needs its own citation)
        weather_cfr_170_170:             # optional; ALL cited
          wind_pressure_t_m2: 0.060836  # ocean service, LBP 100 m
          windage_area_m2: 600.0
          windage_lever_m: 5.0
          max_heel_deg: 14.0             # rule value; half-freeboard angle caps it
          citation: {standard: "46 CFR 170.170", edition: "2024",
                     clause: "170.170(a)"}
      lifting:                           # optional crane-heel load case
        name: main crane lift
        hook_load_t: 100.0
        transverse_outreach_m: 15.0
        # or heeling_moment_t_m: 1500.0  (one form only)
        criteria:                        # thresholds cited (job criteria)
          max_equilibrium_heel_deg: 5.0  # example values: Subpart B
          residual_area_ratio_min: 1.4   #   states no 5 deg heel limit
          residual_range_limit_deg: 40.0 #   and no 1.4 ratio; its 40 deg
          #   is the area cap in 173.020(b); cite the job's source
          citation: {standard: "Project lifting criteria (example)",
                     edition: "job-specific", clause: "owner specification"}
          # 46 CFR 173.020(b): area to min(max-GZ angle, downflooding, 40 deg)
          #   >= 3.05 m-deg (protected/partially protected) / 4.57 m-deg
          #   (exposed waters); 173.020(d): geometric heel limits for the
          #   173.020(c) route; 173.025: Area II > Area I + K, K = 0 or
          #   2.13 m-deg (none of these checked here)
      max_kg:                            # optional KG-limit screening
        enabled: true
        tolerance_m: 0.0001
      damage_cases:                      # optional damage screening (slice 2)
        water_density_t_m3: 1.025        # floodwater density (added weight)
        criteria:                        # ALL config-supplied + cited;
          max_equilibrium_heel_deg: 15.0 #   illustrative values only: MODU
          min_gm_m: 0.05                 #   Code 2009 damage criteria (3.4)
          min_downflooding_margin_deg: 7.0        # are unit-type specific
          min_range_beyond_equilibrium_deg: 7.0   # needs damaged gz
          min_residual_area_m_rad: 0.05            # needs damaged gz
          # min_area_ratio: 1.0          # needs gz + heeling arm
          citation: {standard: "Project damage criteria (example)",
                     edition: "job-specific", clause: "owner specification"}
        cases:
          - name: side compartment       # added-weight path
            compartments:
              - {name: wing tank, volume_m3: 500.0, permeability: 0.8,
                 vcg_m: 2.0, lcg_m: 30.0, tcg_m: 4.0, fsm_t_m: 451.0,
                 free_communication: true, waterplane_area_m2: 100}
                 # or free_surface: {length_m, breadth_m}  (floodwater rho)
                 # surface_permeability: 1.0 (default; gross open surface)
            downflooding_angle_deg: 30.0 # per-case; else vessel-level value
            margin_line_immersion_deg: 32.0          # optional
            gz:                          # optional damaged GZ/KN at W'
              heel_deg: [0, 5, 10, ...]
              kn_m: [...]                # GZ = KN - KG'_fluid*sin(phi)
              # or gz_m: [...]           # pre-computed damaged GZ
            # wind_heeling_moment_t_m: 8000.0        # optional, needs gz
            # criteria: {...}            # cited; replaces the shared limits it
                                         #   names, the others still apply
          - name: ghs supplied case      # direct path (practical route:
            condition:                   #   licensed tool per job)
              displacement_t: 8610.0
              gm_fluid_m: 5.2358
              heel_deg: 2.08
              trim_m: 0.714              # optional
              kg_fluid_m: 4.8642         # required only with kn_m input
            gz: {heel_deg: [...], gz_m: [...]}       # optional
            downflooding_angle_deg: 30.0
      output_dir: results

Outputs: loading-condition, equilibrium, GZ-curve, criteria (with citation
column), optional lifting, KG-limit, damage-case and damage-criteria CSVs
plus a one-row summary CSV — all report_pack-ready — and the same content
in the returned config under ``vessel_stability_screening``;
``screening_status`` is ``pass``, ``fail`` or ``not_evaluated`` across the
intact criteria, the max-KG limit when requested and every damage case, with
the grounds in ``status_reasons``. Any failure gives ``fail``; so do a fluid GM
or an initial righting arm that is not positive, whichever criteria are set.
Otherwise a missing input gives ``not_evaluated``: an undeclared free surface,
intact criteria that were not run and not excluded with a reason, or a
downflooding, deck-edge or half-freeboard angle that a check needs (the
170.170 weather check takes ``half_freeboard_immersion_deg`` or
``half_freeboard_not_limiting``; without either, a deck-edge angle below
``max_heel_deg`` is used as an upper bound on T, so its failure still gives
``fail``; a half-freeboard input that contradicts a supplied deck-edge angle
raises ValueError). Exclusions made with a
reason are listed in ``excluded_checks``. Missing trim data does not change the
status; ``trim_status`` says what was not evaluated.

Units: SI marine practice — m, t, deg, m*rad; MTC in t*m/cm; longitudinal
positions from the aft perpendicular; trim positive by the stern.
"""

from __future__ import annotations

import csv
import math
from dataclasses import asdict, replace
from pathlib import Path
from typing import Any

from digitalmodel.naval_architecture.damage_stability_screening import (
    DamageCaseResult,
    DamageCriteria,
    DirectDamageCondition,
    FloodedCompartment,
    added_weight_equilibrium,
    damage_gz_analysis,
    evaluate_damage_case,
)
from digitalmodel.naval_architecture.vessel_stability_screening import (
    ITEM_CONTENTS,
    RHO_SEAWATER_T_M3,
    Citation,
    CraneHeelingCase,
    CriterionResult,
    Equilibrium,
    GZCurve,
    HydroRow,
    HydrostaticTable,
    ImoIntactCriteria,
    KgLimit,
    LiftingCriteria,
    LiftingResult,
    LoadingCondition,
    WeatherCriterion,
    WeightItem,
    build_loading_condition,
    check_half_freeboard_against_deck_edge,
    governing_kg_limit,
    gz_from_kn,
    imo_intact_criteria,
    kn_at_displacement,
    lifting_check,
    max_kg_screening,
    rectangular_fsm_t_m,
    solve_equilibrium,
    weather_criterion_cfr_170_170,
)

REPO_ROOT = Path(__file__).resolve().parents[3]

GOVERNANCE_NOTE = (
    "Screening tier only: ranks and gates intact loading conditions. The "
    "PE-stamped stability booklet / class or USCG submittal governs; "
    "criteria thresholds are cited config inputs and GHS remains the "
    "licensed cross-check."
)

_HYDRO_FIELDS = (
    "draft_m",
    "displacement_t",
    "km_m",
    "lcb_m",
    "lcf_m",
    "mct_t_m_per_cm",
    "tpc_t_per_cm",
)


def router(cfg: dict) -> dict:
    settings = cfg.get("vessel_stability_screening") or {}
    vessel = settings.get("vessel") or {}
    lbp_m = _opt_float(vessel, "lbp_m")
    downflooding = _opt_float(vessel, "downflooding_angle_deg")
    deck_edge = _opt_float(vessel, "deck_edge_immersion_deg")
    half_freeboard = _opt_float(vessel, "half_freeboard_immersion_deg")

    failures: list[str] = []
    open_items: list[str] = []
    excluded: dict[str, str] = {}

    table = _hydrostatics(cfg, settings)
    condition, free_surface_basis = _loading_condition(settings, open_items)
    equilibrium = solve_equilibrium(condition, table, lbp_m)
    if equilibrium.gm_fluid_m <= 0.0:
        failures.append(f"fluid GM is {equilibrium.gm_fluid_m:.3f} m, not positive")

    curve, kn_pairs = _gz_curve(settings, condition)
    if curve is not None and curve.gz_m[1] <= 0.0:
        failures.append(
            f"righting arm at {curve.heel_deg[1]:g} deg is {curve.gz_m[1]:.3f} m, "
            "not positive"
        )

    imo_cfg = (settings.get("criteria") or {}).get("imo_intact") or {}
    imo_enabled = _enabled(imo_cfg, "criteria.imo_intact")
    imo = _imo_criteria(imo_cfg)
    if not imo_enabled:
        reason = _text(imo_cfg, "reason")
        if reason:
            excluded["criteria.imo_intact"] = reason
        else:
            open_items.append("criteria.imo_intact is disabled without a reason")
    elif curve is None:
        open_items.append("criteria.imo_intact was not evaluated: gz input is missing")
    weather = _weather(settings)
    lifting_case, lifting_criteria = _lifting(settings)

    criteria_results = []
    lifting_result: LiftingResult | None = None
    if curve is not None and imo_enabled:
        criteria_results.extend(
            imo_intact_criteria(curve, equilibrium.gm_fluid_m, imo, downflooding)
        )
    if weather is not None:
        half_reason = _not_limiting(vessel, "half_freeboard", half_freeboard, "vessel")
        check_half_freeboard_against_deck_edge(
            weather.max_heel_deg, deck_edge, half_freeboard, bool(half_reason)
        )
        # Without the half-freeboard angle or a reason, a deck edge below
        # max_heel_deg still bounds T from above (half the freeboard immerses
        # first): a fail there is a real fail; a pass stays an open item.
        bound = (
            half_freeboard is None
            and not half_reason
            and deck_edge is not None
            and deck_edge < weather.max_heel_deg
        )
        weather_row = weather_criterion_cfr_170_170(
            weather,
            condition.displacement_t,
            equilibrium.gm_fluid_m,
            half_freeboard_immersion_deg=deck_edge if bound else half_freeboard,
        )
        if bound:
            weather_row = replace(
                weather_row,
                description=weather_row.description
                + " (deck-edge angle: upper bound on T, half-freeboard angle "
                "not supplied)",
            )
        criteria_results.append(weather_row)
    if lifting_case is not None:
        if curve is None:
            raise ValueError(
                "vessel_stability_screening lifting requires gz input "
                "(gz table or KN cross-curves)"
            )
        lifting_result = lifting_check(
            curve,
            lifting_case,
            condition.displacement_t,
            lifting_criteria,
            downflooding,
            deck_edge,
        )
        criteria_results.extend(lifting_result.criteria)

    for limit, angle, needed in (
        ("downflooding", downflooding,
         (curve is not None and imo_enabled) or lifting_case is not None),
        ("deck_edge", deck_edge, lifting_case is not None),
        ("half_freeboard", half_freeboard, weather is not None),
    ):
        evidence = _not_limiting(vessel, limit, angle, "vessel")
        if evidence:
            excluded[f"vessel.{limit}"] = evidence
        elif angle is None and needed:
            open_items.append(_missing_angle("vessel", limit))

    damage_results, damage_case_rows = _damage_cases(
        settings, condition, table, vessel, lbp_m
    )

    if not criteria_results and not damage_results:
        raise ValueError(
            "vessel_stability_screening evaluated no criteria — supply gz "
            "input and/or criteria.weather_cfr_170_170 and/or lifting "
            "and/or damage_cases"
        )

    kg_limits, governing = _max_kg(
        settings,
        condition,
        equilibrium,
        kn_pairs,
        imo,
        weather,
        lifting_case,
        lifting_criteria,
        downflooding,
        deck_edge,
        imo_enabled,
        half_freeboard,
    )
    failures += _kg_failures(settings, condition, kg_limits)

    failures = [
        *failures,
        *(_criterion_failure(c) for c in criteria_results if not c.passed),
        *(
            f"damage case '{case.case_name}': {reason}"
            for case in damage_results
            for reason in (
                *case.failures,
                *(_criterion_failure(c) for c in case.criteria if not c.passed),
            )
        ),
    ]
    open_items += [
        f"damage case '{case.case_name}': {reason}"
        for case in damage_results
        for reason in case.open_items
    ]
    status = "fail" if failures else "not_evaluated" if open_items else "pass"
    reasons = failures + open_items

    # -- rows / CSVs ---------------------------------------------------------
    condition_rows = _condition_rows(condition, free_surface_basis)
    equilibrium_row = _equilibrium_row(condition, equilibrium)
    criteria_rows = [_criterion_row(c) for c in criteria_results]
    gz_rows = _gz_rows(curve, lifting_case, condition.displacement_t)
    kg_rows = [asdict(limit) for limit in kg_limits]
    damage_criteria_rows = [
        {"case": case.case_name, **_criterion_row(c)}
        for case in damage_results
        for c in case.criteria
    ]

    summary = {
        "method": (
            "vessel_stability_screening_v2"
            if damage_results
            else "vessel_stability_screening_intact_v1"
        ),
        "vessel": str(vessel.get("name", "unnamed")),
        "condition": condition.name,
        "displacement_t": condition.displacement_t,
        "draft_m": equilibrium.draft_m,
        "trim_m": equilibrium.trim_m,
        "trim_status": equilibrium_row["trim_status"],
        "kg_m": condition.kg_m,
        "fsc_m": condition.fsc_m,
        "kg_fluid_m": condition.kg_fluid_m,
        "km_m": equilibrium.km_m,
        "gm_solid_m": equilibrium.gm_solid_m,
        "gm_fluid_m": equilibrium.gm_fluid_m,
        "criteria_evaluated": len(criteria_results),
        "criteria_failed": sum(1 for c in criteria_results if not c.passed),
        "damage_cases_evaluated": len(damage_results),
        "damage_cases_failed": sum(
            1 for case in damage_results if case.status == "fail"
        ),
        "damage_cases_not_evaluated": sum(
            1 for case in damage_results if case.status == "not_evaluated"
        ),
        "lifting_equilibrium_heel_deg": (
            None if lifting_result is None else lifting_result.equilibrium_heel_deg
        ),
        "governing_kg_limit_m": (
            None if governing is None else governing.kg_limit_m
        ),
        "governing_kg_criterion": (None if governing is None else governing.key),
        "excluded_checks": "; ".join(f"{k}: {v}" for k, v in excluded.items()),
        "status_reasons": "; ".join(reasons),
        "screening_status": status,
    }
    tables = {
        "loading_condition": condition_rows, "equilibrium": [equilibrium_row],
        "criteria": criteria_rows, "gz_curve": gz_rows, "kg_limits": kg_rows,
        "damage_cases": damage_case_rows, "damage_criteria": damage_criteria_rows,
        "summary": [summary],
    }
    paths = {key: _output_path(cfg, settings, key + ".csv") for key, rows in tables.items() if rows}
    source = settings["hydrostatics"].get("csv")
    if source:
        hydro = _config_dir(cfg) / source
        if any(path.resolve() == hydro.resolve() or (path.exists() and path.samefile(hydro))
               for path in paths.values()):
            raise ValueError("output would overwrite the hydrostatics CSV")
    outputs = {}
    for key, path in paths.items():
        _write_csv(path, tables[key])
        outputs[key + "_csv"] = _display_path(path)

    cfg["vessel_stability_screening"] = {
        **settings,
        **summary,
        "excluded_checks": excluded,
        "status_reasons": reasons,
        "loading_condition_result": condition_rows,
        "equilibrium_result": equilibrium_row,
        "criteria_results": criteria_rows,
        "gz_curve_result": gz_rows,
        "lifting_result": None if lifting_result is None else _lifting_row(lifting_result),
        "kg_limits": kg_rows,
        "damage_case_results": damage_case_rows,
        "damage_criteria_results": damage_criteria_rows,
        **outputs,
        "governance": GOVERNANCE_NOTE,
    }
    cfg["screening_status"] = status
    return cfg


# --------------------------------------------------------------------------- #
# Input parsing
# --------------------------------------------------------------------------- #
def _hydrostatics(cfg: dict, settings: dict) -> HydrostaticTable:
    raw = settings.get("hydrostatics")
    if not isinstance(raw, dict):
        raise ValueError("vessel_stability_screening hydrostatics mapping is required")
    rows_raw: list[dict[str, Any]]
    if raw.get("csv"):
        csv_path = Path(str(raw["csv"]))
        if not csv_path.is_absolute():
            csv_path = _config_dir(cfg) / csv_path
        with csv_path.open(newline="") as stream:
            rows_raw = list(csv.DictReader(stream))
        if not rows_raw:
            raise ValueError(f"hydrostatics csv {csv_path} is empty")
    else:
        rows_raw = raw.get("table") or []
        if not isinstance(rows_raw, list) or not rows_raw:
            raise ValueError(
                "vessel_stability_screening hydrostatics needs table rows or csv"
            )
    rows = []
    for i, item in enumerate(rows_raw):
        unknown = set(item) - set(_HYDRO_FIELDS)
        if unknown and not raw.get("csv"):
            raise ValueError(
                f"hydrostatics.table[{i}] unknown fields: {sorted(unknown)}"
            )
        kwargs: dict[str, float] = {}
        for name in _HYDRO_FIELDS:
            value = item.get(name)
            if value is None or value == "":
                continue
            kwargs[name] = _number(value)
        for name in ("draft_m", "displacement_t", "km_m"):
            if name not in kwargs:
                raise ValueError(f"hydrostatics row {i}: {name} is required")
        rows.append(HydroRow(**kwargs))
    return HydrostaticTable(rows=tuple(rows))


def _loading_condition(
    settings: dict, open_items: list[str]
) -> tuple[LoadingCondition, list[str]]:
    """The condition and the free-surface basis of each item.

    Items that do not state their free surface are added to ``open_items``.
    """
    raw = settings.get("loading_condition")
    if not isinstance(raw, dict):
        raise ValueError(
            "vessel_stability_screening loading_condition mapping is required"
        )
    items_raw = raw.get("items")
    if not isinstance(items_raw, list) or not items_raw:
        raise ValueError(
            "vessel_stability_screening loading_condition.items must be a "
            "non-empty list"
        )
    items = []
    for i, item in enumerate(items_raw):
        label = f"loading_condition.items[{i}]"
        if _opt_float(item, "tcg_m") not in (None, 0.0):
            raise ValueError(f"{label}.tcg_m must be zero for centreline loading")
        fsm = 0.0 if item.get("fsm_t_m") is None else _number(item["fsm_t_m"])
        fs = item.get("free_surface")
        if fs is not None:
            if fsm:
                raise ValueError(f"{label}: give fsm_t_m or free_surface, not both")
            fsm = rectangular_fsm_t_m(
                length_m=_req_float(fs, "length_m", f"{label}.free_surface.length_m"),
                breadth_m=_req_float(
                    fs, "breadth_m", f"{label}.free_surface.breadth_m"
                ),
                density_t_m3=_req_float(
                    fs, "density_t_m3", f"{label}.free_surface.density_t_m3"
                ),
            )
        items.append(
            WeightItem(
                name=str(item.get("name", f"item_{i + 1}")),
                weight_t=_req_float(item, "weight_t", f"{label}.weight_t"),
                vcg_m=_req_float(item, "vcg_m", f"{label}.vcg_m"),
                lcg_m=_req_float(item, "lcg_m", f"{label}.lcg_m"),
                fsm_t_m=fsm,
                contents=item.get("contents"),
            )
        )
    bases = [_free_surface_basis(item) for item in items_raw]
    undeclared = [i.name for i, basis in zip(items, bases) if basis == _UNDECLARED]
    if undeclared:
        open_items.append(
            f"free surface is not declared for {', '.join(undeclared)}; give "
            f"contents ({', '.join(ITEM_CONTENTS)}), fsm_t_m or free_surface"
        )
    return build_loading_condition(str(raw.get("name", "condition")), items), bases


_UNDECLARED = "not declared"


def _free_surface_basis(item: dict) -> str:
    """How the free-surface moment of a loading item was established."""
    if item.get("free_surface") is not None:
        return "rectangular tank"
    if item.get("contents") in ("solid", "pressed_full"):
        return item["contents"]
    return _UNDECLARED if item.get("fsm_t_m") is None else "supplied fsm_t_m"


def _gz_curve(
    settings: dict, condition: LoadingCondition
) -> tuple[GZCurve | None, tuple[list[float], list[float]] | None]:
    """Returns (curve, (heel_deg, kn_m)) — KN pairs only when KN was input
    (max-KG screening needs KN, not a pre-corrected GZ table)."""
    raw = settings.get("gz")
    if raw is None:
        return None, None
    if not isinstance(raw, dict):
        raise ValueError("vessel_stability_screening gz must be a mapping")
    heels = [_number(v) for v in raw.get("heel_deg") or []]
    if not heels:
        raise ValueError("vessel_stability_screening gz.heel_deg is required")
    sources = [k for k in ("kn_m", "gz_m", "cross_curves") if raw.get(k) is not None]
    if len(sources) != 1:
        raise ValueError(
            "vessel_stability_screening gz needs exactly one of kn_m, gz_m "
            "or cross_curves"
        )
    if raw.get("gz_m") is not None:
        gz = [_number(v) for v in raw["gz_m"]]
        return GZCurve(heel_deg=tuple(heels), gz_m=tuple(gz)), None
    if raw.get("kn_m") is not None:
        kn = [_number(v) for v in raw["kn_m"]]
    else:
        grid = raw["cross_curves"]
        kn = kn_at_displacement(
            heels,
            [_number(v) for v in grid.get("displacements_t") or []],
            [[_number(v) for v in row] for row in grid.get("kn_m") or []],
            condition.displacement_t,
        )
    return gz_from_kn(heels, kn, condition.kg_fluid_m), (heels, kn)


def _enabled(raw: Any, label: str) -> bool:
    """The ``enabled`` flag of a block: on unless it is stated as ``false``."""
    if not isinstance(raw, dict):
        raise ValueError(f"vessel_stability_screening {label} must be a mapping")
    value = raw.get("enabled", True)
    if type(value) is not bool:
        raise ValueError(
            f"vessel_stability_screening {label}.enabled must be true or false"
        )
    return value


def _text(raw: dict, name: str) -> str:
    """A written reason; anything but non-blank text counts as none."""
    value = raw.get(name)
    return value.strip() if isinstance(value, str) else ""


def _not_limiting(raw: dict, limit: str, angle: float | None, label: str) -> str:
    """The stated reason why ``limit`` does not govern, or an empty string."""
    evidence = _text(raw, f"{limit}_not_limiting")
    if evidence and angle is not None:
        raise ValueError(
            f"vessel_stability_screening {label}: give the {limit} angle or "
            f"{limit}_not_limiting, not both"
        )
    return evidence


_ANGLE_KEYS = {
    "downflooding": "downflooding_angle_deg",
    "deck_edge": "deck_edge_immersion_deg",
    "half_freeboard": "half_freeboard_immersion_deg",
}


def _missing_angle(label: str, limit: str) -> str:
    return (
        f"{label}.{_ANGLE_KEYS[limit]} is not supplied; give it, or the reason in "
        f"{limit}_not_limiting"
    )


def _imo_criteria(raw: dict) -> ImoIntactCriteria:
    kwargs: dict[str, Any] = {}
    for name in (
        "area_0_30_min_m_rad",
        "area_0_40_min_m_rad",
        "area_30_40_min_m_rad",
        "gz_30_min_m",
        "angle_max_gz_min_deg",
        "gm0_min_m",
    ):
        if raw.get(name) is not None:
            kwargs[name] = _number(raw[name])
    if raw.get("citation") is not None:
        kwargs["citation"] = _citation(raw.get("citation"), "criteria.imo_intact")
    return ImoIntactCriteria(**kwargs)


def _weather(settings: dict) -> WeatherCriterion | None:
    raw = (settings.get("criteria") or {}).get("weather_cfr_170_170")
    if raw is None:
        return None
    if not isinstance(raw, dict):
        raise ValueError(
            "vessel_stability_screening criteria.weather_cfr_170_170 must be "
            "a mapping"
        )
    label = "criteria.weather_cfr_170_170"
    return WeatherCriterion(
        wind_pressure_t_m2=_req_float(
            raw, "wind_pressure_t_m2", f"{label}.wind_pressure_t_m2"
        ),
        windage_area_m2=_req_float(raw, "windage_area_m2", f"{label}.windage_area_m2"),
        windage_lever_m=_req_float(
            raw, "windage_lever_m", f"{label}.windage_lever_m"
        ),
        max_heel_deg=_number(raw.get("max_heel_deg", 14.0)),
        citation=_citation(raw.get("citation"), label),
    )


def _lifting(settings: dict) -> tuple[CraneHeelingCase | None, LiftingCriteria | None]:
    raw = settings.get("lifting")
    if raw is None:
        return None, None
    if not isinstance(raw, dict):
        raise ValueError("vessel_stability_screening lifting must be a mapping")
    name = str(raw.get("name", "lift"))
    if raw.get("heeling_moment_t_m") is not None:
        if any(
            raw.get(key) is not None
            for key in ("hook_load_t", "transverse_outreach_m")
        ):
            raise ValueError(
                "vessel_stability_screening lifting: give heeling_moment_t_m or "
                "hook_load_t with transverse_outreach_m, not both"
            )
        case = CraneHeelingCase(
            name=name, heeling_moment_t_m=_number(raw["heeling_moment_t_m"])
        )
    else:
        case = CraneHeelingCase.from_hook_load(
            name,
            _req_float(raw, "hook_load_t", "lifting.hook_load_t"),
            _req_float(
                raw, "transverse_outreach_m", "lifting.transverse_outreach_m"
            ),
        )
    crit_raw = raw.get("criteria")
    if not isinstance(crit_raw, dict):
        raise ValueError(
            "vessel_stability_screening lifting.criteria mapping is required "
            "(cited thresholds)"
        )
    ratio = crit_raw.get("residual_area_ratio_min")
    criteria = LiftingCriteria(
        max_equilibrium_heel_deg=_req_float(
            crit_raw,
            "max_equilibrium_heel_deg",
            "lifting.criteria.max_equilibrium_heel_deg",
        ),
        residual_area_ratio_min=None if ratio is None else _number(ratio),
        residual_range_limit_deg=_number(
            crit_raw.get("residual_range_limit_deg", 40.0)
        ),
        citation=_citation(crit_raw.get("citation"), "lifting.criteria"),
    )
    return case, criteria


def _max_kg(
    settings: dict,
    condition: LoadingCondition,
    equilibrium: Equilibrium,
    kn_pairs: tuple[list[float], list[float]] | None,
    imo: ImoIntactCriteria,
    weather: WeatherCriterion | None,
    lifting_case: CraneHeelingCase | None,
    lifting_criteria: LiftingCriteria | None,
    downflooding: float | None,
    deck_edge: float | None,
    imo_enabled: bool,
    half_freeboard: float | None = None,
):
    raw = settings.get("max_kg")
    if raw is None or not _enabled(raw, "max_kg"):
        return [], None
    if kn_pairs is None:
        raise ValueError(
            "vessel_stability_screening max_kg requires KN input (gz.kn_m or "
            "gz.cross_curves) — a pre-corrected gz_m table cannot be re-based"
        )
    heels, kn = kn_pairs
    half_freeboard_reason = _not_limiting(
        settings.get("vessel") or {}, "half_freeboard", half_freeboard, "vessel"
    )
    if weather is not None and half_freeboard is None and not half_freeboard_reason:
        raise ValueError(
            "vessel_stability_screening max_kg with criteria.weather_cfr_170_170 "
            "requires vessel.half_freeboard_immersion_deg or "
            "vessel.half_freeboard_not_limiting (the deck-edge angle is not the "
            "170.170 T)"
        )
    limits = max_kg_screening(
        heels,
        kn,
        equilibrium.km_m,
        condition.displacement_t,
        imo=imo,
        weather=weather,
        lifting_case=lifting_case,
        lifting=lifting_criteria,
        downflooding_angle_deg=downflooding,
        deck_edge_immersion_deg=deck_edge,
        half_freeboard_immersion_deg=half_freeboard,
        half_freeboard_not_limiting=half_freeboard_reason or None,
        tolerance_m=_kg_tolerance(settings),
        include_imo=imo_enabled,
    )
    return limits, governing_kg_limit(limits)


def _kg_tolerance(settings: dict) -> float:
    return _number(settings["max_kg"].get("tolerance_m", 1e-4))


def _kg_failures(
    settings: dict, condition: LoadingCondition, limits: list[KgLimit]
) -> list[str]:
    """Requested KG limits that do not exist or that the condition exceeds."""
    failures = []
    for limit in limits:
        if limit.kg_limit_m is None:
            failures.append(f"max KG: {limit.key} fails at any KG")
        elif condition.kg_fluid_m > limit.kg_limit_m + _kg_tolerance(settings):
            failures.append(
                f"max KG: fluid KG {condition.kg_fluid_m:.3f} m exceeds the "
                f"{limit.key} limit {limit.kg_limit_m:.3f} m"
            )
    return failures


def _criterion_failure(criterion: CriterionResult) -> str:
    value = "undefined" if criterion.value is None else f"{criterion.value:.4g}"
    return (
        f"{criterion.key} is {value}, required {criterion.comparison} "
        f"{criterion.required:.4g} {criterion.unit}"
    )


def _damage_cases(
    settings: dict,
    condition: LoadingCondition,
    table: HydrostaticTable,
    vessel: dict,
    lbp_m: float | None,
) -> tuple[list[DamageCaseResult], list[dict[str, Any]]]:
    """Parse and evaluate the ``damage_cases`` section.

    Returns the evaluated :class:`DamageCaseResult` list and the
    report-ready per-case summary rows.
    """
    raw = settings.get("damage_cases")
    if raw is None:
        return [], []
    if not isinstance(raw, dict):
        raise ValueError("vessel_stability_screening damage_cases must be a mapping")
    cases_raw = raw.get("cases")
    if not isinstance(cases_raw, list) or not cases_raw:
        raise ValueError(
            "vessel_stability_screening damage_cases.cases must be a "
            "non-empty list"
        )
    shared_criteria = (
        None
        if raw.get("criteria") is None
        else _damage_criteria(raw["criteria"], "damage_cases.criteria")
    )
    rho = _number(raw.get("water_density_t_m3", RHO_SEAWATER_T_M3))

    results: list[DamageCaseResult] = []
    rows: list[dict[str, Any]] = []
    for i, case_raw in enumerate(cases_raw):
        label = f"damage_cases.cases[{i}]"
        if not isinstance(case_raw, dict):
            raise ValueError(f"vessel_stability_screening {label} must be a mapping")
        name = str(case_raw.get("name", f"damage_case_{i + 1}"))
        criteria_sets = _case_criteria(case_raw, shared_criteria, label)
        if not criteria_sets:
            raise ValueError(
                f"vessel_stability_screening {label}: cited criteria are "
                "required (damage_cases.criteria or a per-case criteria block)"
            )

        has_compartments = case_raw.get("compartments") is not None
        has_condition = case_raw.get("condition") is not None
        if has_compartments == has_condition:
            raise ValueError(
                f"vessel_stability_screening {label}: give exactly one of "
                "compartments (added-weight) or condition (direct damaged "
                "hydrostatics)"
            )

        vessel_opening = _opt_float(vessel, "downflooding_angle_deg")
        opening = _opening_angle(case_raw, vessel_opening)
        not_limiting = _not_limiting(
            case_raw, "downflooding", opening, label
        ) or (opening is None and _text(vessel, "downflooding_not_limiting"))
        limit_deg = _limit_angle(case_raw, vessel_opening)
        wind_moment = _opt_float(case_raw, "wind_heeling_moment_t_m")

        extra: dict[str, Any]
        if has_compartments:
            compartments_raw = case_raw["compartments"]
            if not isinstance(compartments_raw, list) or not compartments_raw:
                raise ValueError(
                    f"vessel_stability_screening {label}.compartments must "
                    "be a non-empty list"
                )
            compartments = [
                _compartment(item, f"{label}.compartments[{j}]", rho)
                for j, item in enumerate(compartments_raw)
            ]
            damaged = added_weight_equilibrium(
                condition, table, compartments, rho, lbp_m
            )
            method = "added_weight"
            displacement = damaged.displacement_t
            gm_fluid = damaged.gm_fluid_m
            heel = damaged.heel_deg
            kg_fluid: float | None = damaged.kg_fluid_m
            moment = damaged.transverse_moment_t_m
            extra = {
                "draft_m": damaged.draft_m,
                "trim_m": damaged.trim_m,
                "floodwater_t": damaged.floodwater_t,
                "kg_fluid_m": damaged.kg_fluid_m,
            }
        else:
            direct = _direct_condition(case_raw["condition"], f"{label}.condition")
            method = "direct"
            displacement = direct.displacement_t
            gm_fluid = direct.gm_fluid_m
            heel = direct.heel_deg
            kg_fluid = direct.kg_fluid_m
            moment = 0.0
            extra = {
                "draft_m": direct.draft_m,
                "trim_m": direct.trim_m,
                "floodwater_t": None,
                "kg_fluid_m": direct.kg_fluid_m,
            }

        curve = _damage_gz(case_raw.get("gz"), label, kg_fluid)
        analysis = None
        if curve is not None:
            analysis = damage_gz_analysis(
                curve,
                displacement,
                transverse_moment_t_m=moment,
                wind_heeling_arm_m=(
                    None if wind_moment is None else wind_moment / displacement
                ),
                limit_angle_deg=limit_deg,
                static_heel_deg=heel,
            )
        elif wind_moment is not None:
            raise ValueError(
                f"vessel_stability_screening {label}: "
                "wind_heeling_moment_t_m requires damaged gz input"
            )

        parts = [
            evaluate_damage_case(
                name, method, displacement, gm_fluid, criteria, heel, limit_deg,
                analysis,
            )
            for criteria in criteria_sets
        ]
        result = replace(
            parts[0], criteria=tuple(c for part in parts for c in part.criteria)
        )
        if opening is None and not not_limiting:
            result = replace(
                result,
                open_items=(*result.open_items, _missing_angle(label, "downflooding")),
            )
        results.append(result)
        rows.append(
            {
                "case": result.case_name,
                "method": result.method,
                "displacement_t": result.displacement_t,
                **extra,
                "gm_fluid_m": result.gm_fluid_m,
                "heel_deg": result.heel_deg,
                "limit_angle_deg": result.limit_angle_deg,
                "downflooding_margin_deg": result.downflooding_margin_deg,
                "range_beyond_equilibrium_deg": (
                    result.range_beyond_equilibrium_deg
                ),
                "residual_area_m_rad": result.residual_area_m_rad,
                "area_ratio": result.area_ratio,
                "downflooding_not_limiting": not_limiting or None,
                "reasons": "; ".join((*result.failures, *result.open_items)),
                "status": result.status,
            }
        )
    return results, rows


_DAMAGE_THRESHOLDS = (
    "max_equilibrium_heel_deg",
    "min_gm_m",
    "min_downflooding_margin_deg",
    "min_range_beyond_equilibrium_deg",
    "min_residual_area_m_rad",
    "min_area_ratio",
)


def _damage_criteria(raw: Any, label: str) -> DamageCriteria:
    if not isinstance(raw, dict):
        raise ValueError(f"vessel_stability_screening {label} must be a mapping")
    unknown = set(raw) - set(_DAMAGE_THRESHOLDS) - {"citation"}
    if unknown:
        raise ValueError(
            f"vessel_stability_screening {label} unknown fields: {sorted(unknown)}"
        )
    citation = _citation(raw.get("citation"), label)
    kwargs = {
        name: _number(raw[name])
        for name in _DAMAGE_THRESHOLDS
        if raw.get(name) is not None
    }
    try:
        return DamageCriteria(citation=citation, **kwargs)
    except ValueError as exc:
        raise ValueError(f"vessel_stability_screening {label}: {exc}") from exc


def _case_criteria(
    case_raw: dict, shared: DamageCriteria | None, label: str
) -> list[DamageCriteria]:
    """The case's own limits, then each shared limit it does not replace.

    Two sets keep each limit with the citation it came with.
    """
    own = (
        None
        if case_raw.get("criteria") is None
        else _damage_criteria(case_raw["criteria"], f"{label}.criteria")
    )
    sets = [] if own is None else [own]
    if shared is not None:
        kept = {
            name: getattr(shared, name)
            for name in _DAMAGE_THRESHOLDS
            if getattr(shared, name) is not None
            and (own is None or getattr(own, name) is None)
        }
        if kept:
            sets.append(DamageCriteria(citation=shared.citation, **kept))
    return sets


def _compartment(item: Any, label: str, rho: float) -> FloodedCompartment:
    if not isinstance(item, dict):
        raise ValueError(f"vessel_stability_screening {label} must be a mapping")
    given = _opt_float(item, "fsm_t_m")
    fsm = given or 0.0
    fs = item.get("free_surface")
    if given is None and fs is None:
        raise ValueError(
            f"vessel_stability_screening {label}: fsm_t_m or free_surface is "
            "required; fsm_t_m: 0 states a pressed-full compartment"
        )
    if item.get("free_communication") is None:
        raise ValueError(
            f"vessel_stability_screening {label}.free_communication is required "
            "(true or false)"
        )
    if fs is not None:
        if fsm:
            raise ValueError(
                f"vessel_stability_screening {label}: give fsm_t_m or "
                "free_surface, not both"
            )
        fsm = rectangular_fsm_t_m(
            length_m=_req_float(fs, "length_m", f"{label}.free_surface.length_m"),
            breadth_m=_req_float(fs, "breadth_m", f"{label}.free_surface.breadth_m"),
            density_t_m3=_number(fs.get("density_t_m3", rho)),
        )
    try:
        return FloodedCompartment(
            name=str(item.get("name", "compartment")),
            volume_m3=_req_float(item, "volume_m3", f"{label}.volume_m3"),
            permeability=_req_float(item, "permeability", f"{label}.permeability"),
            vcg_m=_req_float(item, "vcg_m", f"{label}.vcg_m"),
            lcg_m=_req_float(item, "lcg_m", f"{label}.lcg_m"),
            tcg_m=_req_float(item, "tcg_m", f"{label}.tcg_m"),
            fsm_t_m=fsm,
            free_communication=item["free_communication"],
            surface_tcg_m=item.get("surface_tcg_m"),
            surface_permeability=item.get("surface_permeability", 1.0),
            waterplane_area_m2=(
                float(fs["length_m"]) * float(fs["breadth_m"])
                if fs is not None else item.get("waterplane_area_m2")
            ),
        )
    except ValueError as exc:
        raise ValueError(f"vessel_stability_screening {label}: {exc}") from exc


def _direct_condition(raw: Any, label: str) -> DirectDamageCondition:
    if not isinstance(raw, dict):
        raise ValueError(f"vessel_stability_screening {label} must be a mapping")
    try:
        return DirectDamageCondition(
            displacement_t=_req_float(
                raw, "displacement_t", f"{label}.displacement_t"
            ),
            gm_fluid_m=_req_float(raw, "gm_fluid_m", f"{label}.gm_fluid_m"),
            heel_deg=_opt_float(raw, "heel_deg"),
            trim_m=_opt_float(raw, "trim_m"),
            kg_fluid_m=_opt_float(raw, "kg_fluid_m"),
            draft_m=_opt_float(raw, "draft_m"),
        )
    except ValueError as exc:
        if " is required" in str(exc):
            raise
        raise ValueError(f"vessel_stability_screening {label}: {exc}") from exc


def _damage_gz(raw: Any, label: str, kg_fluid_m: float | None) -> GZCurve | None:
    if raw is None:
        return None
    if not isinstance(raw, dict):
        raise ValueError(f"vessel_stability_screening {label}.gz must be a mapping")
    heels = [_number(v) for v in raw.get("heel_deg") or []]
    if not heels:
        raise ValueError(
            f"vessel_stability_screening {label}.gz.heel_deg is required"
        )
    sources = [k for k in ("kn_m", "gz_m") if raw.get(k) is not None]
    if len(sources) != 1:
        raise ValueError(
            f"vessel_stability_screening {label}.gz needs exactly one of "
            "kn_m or gz_m"
        )
    if raw.get("gz_m") is not None:
        gz = [_number(v) for v in raw["gz_m"]]
        return GZCurve(heel_deg=tuple(heels), gz_m=tuple(gz))
    if kg_fluid_m is None:
        raise ValueError(
            f"vessel_stability_screening {label}.gz.kn_m requires the "
            "damaged fluid KG (condition.kg_fluid_m for direct cases)"
        )
    return gz_from_kn(heels, [_number(v) for v in raw["kn_m"]], kg_fluid_m)


def _opening_angle(case_raw: dict, vessel_downflooding_deg: float | None) -> float | None:
    angle = _opt_float(case_raw, "downflooding_angle_deg")
    return vessel_downflooding_deg if angle is None else angle


def _limit_angle(case_raw: dict, vessel_downflooding_deg: float | None) -> float | None:
    """Least supplied immersion angle after checking opening evidence."""
    downflooding = _opening_angle(case_raw, vessel_downflooding_deg)
    margin_line = _opt_float(case_raw, "margin_line_immersion_deg")
    angles = [a for a in (downflooding, margin_line) if a is not None]
    return min(angles) if angles else None


def _citation(item: Any, label: str) -> Citation:
    if not isinstance(item, dict):
        raise ValueError(
            f"vessel_stability_screening {label}.citation is required "
            "(mapping with standard, edition, clause)"
        )
    try:
        return Citation(
            standard=_citation_text(item, "standard"),
            edition=_citation_text(item, "edition"),
            clause=_citation_text(item, "clause"),
            note=_citation_text(item, "note"),
        )
    except ValueError as exc:
        raise ValueError(f"vessel_stability_screening {label}.{exc}") from exc


def _citation_text(item: dict, name: str) -> str:
    """Text of a citation field; a null stays empty instead of becoming 'None'."""
    value = item.get(name)
    return "" if value is None else str(value)


# --------------------------------------------------------------------------- #
# Output rows
# --------------------------------------------------------------------------- #
def _condition_rows(
    condition: LoadingCondition, free_surface_basis: list[str]
) -> list[dict[str, Any]]:
    rows = [
        {
            "name": item.name,
            "weight_t": item.weight_t,
            "vcg_m": item.vcg_m,
            "lcg_m": item.lcg_m,
            "fsm_t_m": item.fsm_t_m,
            "free_surface_basis": basis,
        }
        for item, basis in zip(condition.items, free_surface_basis)
    ]
    rows.append(
        {
            "name": f"TOTAL ({condition.name})",
            "weight_t": condition.displacement_t,
            "vcg_m": condition.kg_m,
            "lcg_m": condition.lcg_m,
            "fsm_t_m": condition.fsm_total_t_m,
            "free_surface_basis": "",
        }
    )
    return rows


def _equilibrium_row(
    condition: LoadingCondition, equilibrium: Equilibrium
) -> dict[str, Any]:
    return {
        "condition": condition.name,
        "displacement_t": condition.displacement_t,
        "draft_m": equilibrium.draft_m,
        "km_m": equilibrium.km_m,
        "kg_m": condition.kg_m,
        "fsc_m": condition.fsc_m,
        "kg_fluid_m": condition.kg_fluid_m,
        "gm_solid_m": equilibrium.gm_solid_m,
        "gm_fluid_m": equilibrium.gm_fluid_m,
        "lcg_m": condition.lcg_m,
        "lcb_m": equilibrium.lcb_m,
        "lcf_m": equilibrium.lcf_m,
        "mct_t_m_per_cm": equilibrium.mct_t_m_per_cm,
        "trim_m": equilibrium.trim_m,
        "draft_aft_m": equilibrium.draft_aft_m,
        "draft_fwd_m": equilibrium.draft_fwd_m,
        "trim_status": _trim_status(equilibrium),
    }


def _trim_status(equilibrium: Equilibrium) -> str:
    """What was evaluated of the trim and end drafts, and what was missing."""
    missing = [
        name
        for name in ("lcb_m", "mct_t_m_per_cm")
        if getattr(equilibrium, name) is None
    ]
    if missing:
        return f"trim and end drafts not evaluated: {', '.join(missing)} missing"
    if equilibrium.draft_aft_m is None:
        name = "lcf_m" if equilibrium.lcf_m is None else "vessel.lbp_m"
        return f"end drafts not evaluated: {name} missing"
    return "evaluated"


def _criterion_row(criterion) -> dict[str, Any]:
    return {
        "key": criterion.key,
        "description": criterion.description,
        "value": criterion.value,
        "required": criterion.required,
        "unit": criterion.unit,
        "comparison": criterion.comparison,
        "margin": criterion.margin,
        "status": "pass" if criterion.passed else "fail",
        "citation": criterion.citation,
    }


def _gz_rows(
    curve: GZCurve | None,
    lifting_case: CraneHeelingCase | None,
    displacement_t: float,
) -> list[dict[str, Any]]:
    if curve is None:
        return []
    rows = []
    for phi, gz in zip(curve.heel_deg, curve.gz_m):
        row: dict[str, Any] = {"heel_deg": phi, "gz_m": gz}
        if lifting_case is not None:
            ha = lifting_case.heeling_arm_m(displacement_t, phi)
            row["heeling_arm_m"] = ha
            row["net_arm_m"] = gz - ha
        rows.append(row)
    return rows


def _lifting_row(result: LiftingResult) -> dict[str, Any]:
    return {
        "case_name": result.case_name,
        "heeling_moment_t_m": result.heeling_moment_t_m,
        "heeling_arm_0_m": result.heeling_arm_0_m,
        "equilibrium_heel_deg": result.equilibrium_heel_deg,
        "residual_range_to_deg": result.residual_range_to_deg,
        "residual_area_m_rad": result.residual_area_m_rad,
        "heeling_area_m_rad": result.heeling_area_m_rad,
        "residual_area_ratio": result.residual_area_ratio,
        "status": "pass" if result.passed else "fail",
    }


# --------------------------------------------------------------------------- #
# Shared plumbing (sibling-module pattern)
# --------------------------------------------------------------------------- #
def _number(value: Any, label: str = "measurement") -> float:
    if isinstance(value, bool) or getattr(getattr(value, "dtype", None), "kind", None) == "b":
        raise ValueError(f"vessel_stability_screening {label} cannot be boolean")
    return float(value)


def _req_float(source: dict, name: str, label: str) -> float:
    value = source.get(name)
    if value is None:
        raise ValueError(f"vessel_stability_screening {label} is required")
    return _number(value, label)


def _opt_float(source: dict, name: str) -> float | None:
    value = source.get(name)
    if value is None:
        return None
    value = _number(value, name)
    if name in ("downflooding_angle_deg", "margin_line_immersion_deg") and value <= 0:
        raise ValueError(f"{name} must be positive")
    if not math.isfinite(value):
        raise ValueError(f"vessel_stability_screening {name} must be finite")
    return value


def _output_path(cfg: dict, settings: dict, suffix: str) -> Path:
    output_dir = Path(settings.get("output_dir", "results"))
    if not output_dir.is_absolute():
        output_dir = _config_dir(cfg) / output_dir
    return output_dir / f"{_input_stem(cfg)}_{suffix}"


def _config_dir(cfg: dict) -> Path:
    if cfg.get("_config_dir_path"):
        return Path(cfg["_config_dir_path"])
    if cfg.get("_config_file_path"):
        return Path(cfg["_config_file_path"]).parent
    return Path.cwd()


def _input_stem(cfg: dict) -> str:
    if cfg.get("_config_file_path"):
        return Path(cfg["_config_file_path"]).stem
    return str(cfg.get("basename", "vessel_stability_screening"))


def _write_csv(path: Path, rows: list[dict[str, Any]]) -> None:
    if not rows:
        raise ValueError("vessel_stability_screening cannot write empty results")
    path.parent.mkdir(parents=True, exist_ok=True)
    with path.open("w", newline="") as stream:
        writer = csv.DictWriter(stream, fieldnames=list(rows[0].keys()))
        writer.writeheader()
        writer.writerows(rows)


def _display_path(path: Path) -> str:
    resolved = path.resolve()
    try:
        return str(resolved.relative_to(REPO_ROOT.resolve()))
    except ValueError:
        return str(resolved)
