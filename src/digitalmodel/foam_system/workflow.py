"""Durable workflow: foam/fire-suppression system sizing screening.

Wires ``digitalmodel.foam_system.sizing`` into a registry workflow:
protected-area foam demand (criteria table cited to standard/edition/
clause) -> concentrate quantity with reserve policy -> proportioner duty
check -> tree-network hydraulic screening (Hazen-Williams or
Darcy-Weisbach) with pump head margin.

SCREENING calc only — final designs are governed by the authority having
jurisdiction / classification society review (see the module docstring in
``sizing.py`` and ``docs/domains/fire_safety/foam-system-sizing.md``).

Config schema (YAML basename ``foam_system_sizing``)::

    basename: foam_system_sizing
    foam_system_sizing:
      criteria_library:              # optional: select cited entries by key
        - fss_deck_foam_largest_tank_section   # from the shipped library
      criteria:                      # inline application-rate table, all cited
        deck_foam_monitor:
          application_rate_lpm_per_m2: 6.5
          discharge_time_min: 15.0
          citation:                  # ALL of standard/edition/clause required
            standard: "NFPA 11"
            edition: "2021"
            clause: "example clause — verify against the purchased edition"
            note: "optional free text"
      protected_areas:
        - {name: helideck, area_m2: 300.0, criterion: deck_foam_monitor}
      demand_policy: max             # max (one fire at a time) | sum
      hose_streams:                  # optional supplementary allowance
        - {name: foam hose stations, flow_lpm: 400.0, count: 2,
           duration_min: 20.0,
           citation: {standard: ..., edition: ..., clause: ...}}
      concentrate:
        concentration_percent: 3.0
        reserve_percent: 100.0       # reserve policy from the governing code
      proportioner:                  # optional duty check (vendor data)
        min_solution_flow_lpm: 500.0       # optional; missing -> not evaluated
        max_solution_flow_lpm: 4000.0
        max_concentrate_flow_lpm: 150.0     # optional
        rated_concentration_percent: 3.0    # optional
      hydraulics:                    # optional tree-network screening
        method: hazen_williams       # hazen_williams | darcy_weisbach
        hazen_williams_c: 120.0
        roughness_mm: 0.045          # darcy_weisbach only
        kinematic_viscosity_m2_s: 1.0e-6
        density_kg_m3: 1000.0
        pump: {node: PUMP, rated_flow_lpm: 3600.0, rated_head_m: 120.0,
               elevation_m: 0.0}
        runs:
          - {from: PUMP, to: J1, length_m: 100.0, diameter_mm: 200.0,
             equivalent_length_m: 0.0}
          - {from: J1, to: HELIDECK, length_m: 50.0, diameter_mm: 150.0}
        terminals:                   # the discharge scenario to screen
          - {node: HELIDECK, flow_lpm: 1950.0, required_pressure_bar: 7.0,
             elevation_m: 25.0}
      output_dir: results

``criteria_library`` selects cited entries by key from the starter library
shipped with the module (``foam_system/data/foam_criteria_library.yml``,
see ``digitalmodel.foam_system.criteria_library``). Library keys and inline
``criteria`` keys share one namespace; a collision is an error so a library
value can never be silently overridden. At least one of ``criteria_library``
/ ``criteria`` is required.

Units: SI (m2, L/min, min, m, mm, bar).
"""

from __future__ import annotations

import csv
import math
from dataclasses import replace
from pathlib import Path
from typing import Any

import numpy as np

from digitalmodel.common import validate
from digitalmodel.common.limits import within_limit
from digitalmodel.foam_system.sizing import (
    Citation,
    FoamCriterion,
    HoseStream,
    HydraulicsResult,
    PipeRun,
    Proportioner,
    ProtectedArea,
    Pump,
    Terminal,
    concentrate_quantity,
    foam_demand,
    proportioner_check,
    solve_tree_network,
)

REPO_ROOT = Path(__file__).resolve().parents[3]

SCREENING_NOTICE = (
    "Screening result. Verify with a qualified engineer before use. Application rates, discharge times and "
    "reserve policy are config-supplied and cited to the standard edition "
    "selected by the user; final foam-system designs are governed by the "
    "authority having jurisdiction / classification society review."
)


def router(cfg: dict) -> dict:
    """Screen one config. Missing proportioner ratings give unevaluated (None) checks.

    Each of ``min_solution_flow_lpm``, ``max_concentrate_flow_lpm`` and
    ``rated_concentration_percent`` that is left out makes its check None with
    a NOT_EVALUATED message, so the proportioner ``ok`` cannot be True. A known
    failure takes precedence over missing ratings. Numeric fields
    accept finite YAML numbers only. Omit optional fields to use defaults.
    """
    try:
        return _screen(cfg)
    except (OverflowError, ZeroDivisionError) as exc:
        raise ValueError("foam_system_sizing inputs exceed the calculation range") from exc


def _screen(cfg: dict) -> dict:
    settings = _mapping(cfg, "foam_system_sizing")

    criteria = _criteria(settings)
    areas = [
        _protected_area(item, i, criteria)
        for i, item in enumerate(_req_list(settings, "protected_areas"))
    ]
    streams = settings.get("hose_streams", [])
    if not isinstance(streams, list) or not all(isinstance(item, dict) for item in streams):
        raise ValueError("foam_system_sizing hose_streams must be a list of mappings")
    hoses = [_hose_stream(item, i) for i, item in enumerate(streams)]
    policy = str(settings.get("demand_policy", "max")).strip().lower()

    demand = foam_demand(areas, hoses, policy)

    conc_cfg = _mapping(settings, "concentrate")
    concentrate = concentrate_quantity(
        demand,
        concentration_percent=_number(conc_cfg, "concentration_percent", "concentrate.concentration_percent"),
        reserve_percent=_number(conc_cfg, "reserve_percent", default=0.0),
        hose_streams=hoses,
    )

    prop_summary = None
    if "proportioner" in settings:
        prop_cfg = _mapping(settings, "proportioner")
        if prop_cfg.get("max_solution_flow_lpm") is None:
            raise ValueError("foam_system_sizing proportioner.max_solution_flow_lpm is required")
        proportioner = Proportioner(
            min_solution_flow_lpm=_number(prop_cfg, "min_solution_flow_lpm", default=0.0),
            max_solution_flow_lpm=_number(
                prop_cfg, "max_solution_flow_lpm", "proportioner.max_solution_flow_lpm"
            ),
            max_concentrate_flow_lpm=_opt_float(prop_cfg, "max_concentrate_flow_lpm"),
            rated_concentration_percent=_opt_float(prop_cfg, "rated_concentration_percent"),
        )
        prop_result = proportioner_check(
            proportioner,
            demand.design_solution_flow_lpm,
            concentrate.injection_rate_lpm,
            concentrate.concentration_percent,
        )
        # The design flow bounds the maximum, but the smallest fire governs the minimum.
        if policy == "max":
            smallest = min(areas, key=lambda area: area.solution_flow_lpm)
            flow = smallest.solution_flow_lpm + demand.hose_flow_lpm
            minimum = proportioner.min_solution_flow_lpm
            if flow < demand.design_solution_flow_lpm and not within_limit(minimum, flow):
                message = (
                    f"{smallest.name} solution flow {flow:g} L/min below "
                    f"proportioner minimum {minimum:g} L/min"
                )
                prop_result = replace(
                    prop_result, solution_flow_ok=False, ok=False,
                    messages=(*prop_result.messages, message),
                )

        messages = list(prop_result.messages)
        checks: dict[str, bool | None] = {
            "solution_flow_ok": prop_result.solution_flow_ok,
            "concentrate_flow_ok": prop_result.concentrate_flow_ok,
            "concentration_match_ok": prop_result.concentration_match_ok,
        }
        # A missing minimum is screened as 0 L/min, so only a failing maximum is known.
        for rating, check in (("min_solution_flow_lpm", "solution_flow_ok"),
                              ("max_concentrate_flow_lpm", "concentrate_flow_ok"),
                              ("rated_concentration_percent", "concentration_match_ok")):
            if rating not in prop_cfg and checks[check] is not False:
                checks[check] = None
                messages.append(f"{check} NOT_EVALUATED because {rating} is missing")
        prop_summary = {
            "design_solution_flow_lpm": prop_result.design_solution_flow_lpm,
            "injection_rate_lpm": prop_result.injection_rate_lpm,
            "utilization_percent": prop_result.utilization_percent,
            **checks,
            "concentration_percent": prop_result.concentration_percent,
            "concentration_established": prop_result.concentration_established,
            "ok": None if prop_result.ok and None in checks.values() else prop_result.ok,
            "messages": messages,
        }

    hyd_result: HydraulicsResult | None = None
    if "hydraulics" in settings:
        hyd_result = _hydraulics(_mapping(settings, "hydraulics"))

    # -- outputs -------------------------------------------------------------
    demand_rows = [
        {
            "name": area.name,
            "area_m2": area.area_m2,
            "criterion": area.criterion.key,
            "application_rate_lpm_per_m2": area.criterion.application_rate_lpm_per_m2,
            "discharge_time_min": area.criterion.discharge_time_min,
            "solution_flow_lpm": area.solution_flow_lpm,
            "solution_volume_l": area.solution_volume_l,
            "citation": area.criterion.citation.label(),
        }
        for area in areas
    ]
    for hose in hoses:
        demand_rows.append(
            {
                "name": hose.name,
                "area_m2": "",
                "criterion": "hose_stream",
                "application_rate_lpm_per_m2": "",
                "discharge_time_min": hose.duration_min,
                "solution_flow_lpm": hose.total_flow_lpm,
                "solution_volume_l": hose.total_flow_lpm * hose.duration_min,
                "citation": hose.citation.label() if hose.citation else "",
            }
        )

    tables = {"foam_demand_csv": ("foam_demand.csv", demand_rows)}

    hydraulics_summary: dict[str, Any] | None = None
    if hyd_result is not None:
        run_rows = [
            {
                "from_node": r.from_node,
                "to_node": r.to_node,
                "flow_lpm": r.flow_lpm,
                "velocity_m_s": r.velocity_m_s,
                "headloss_m": r.headloss_m,
            }
            for r in hyd_result.runs
        ]
        terminal_rows = [
            {
                "terminal": t.node,
                "flow_lpm": t.flow_lpm,
                "path": " -> ".join(t.path),
                "friction_headloss_m": t.friction_headloss_m,
                "static_head_m": t.static_head_m,
                "pressure_head_m": t.pressure_head_m,
                "required_pump_head_m": t.required_pump_head_m,
            }
            for t in hyd_result.terminals
        ]
        tables["hydraulic_runs_csv"] = ("foam_hydraulic_runs.csv", run_rows)
        tables["hydraulic_terminals_csv"] = ("foam_hydraulic_terminals.csv", terminal_rows)
        hydraulics_summary = {
            "method": hyd_result.method,
            "total_flow_lpm": hyd_result.total_flow_lpm,
            "governing_terminal": hyd_result.governing_terminal,
            "required_pump_head_m": hyd_result.required_pump_head_m,
            "pump_head_margin_m": hyd_result.pump_head_margin_m,
            "pump_head_margin_percent": hyd_result.pump_head_margin_percent,
            "pump_flow_margin_lpm": hyd_result.pump_flow_margin_lpm,
            "pump_head_ok": hyd_result.pump_head_ok,
            "pump_flow_ok": hyd_result.pump_flow_ok,
            "max_velocity_m_s": hyd_result.max_velocity_m_s,
            "warnings": list(hyd_result.warnings),
        }

        if not within_limit(demand.design_solution_flow_lpm, hyd_result.total_flow_lpm):
            # A smaller terminal scenario cannot establish full design duty.
            hydraulics_summary["warnings"].append(
                "Terminal flow below design demand. Margins apply only to the listed "
                "terminals. Full design duty NOT_EVALUATED."
            )
            if hyd_result.pump_head_ok:
                hydraulics_summary["pump_head_ok"] = None
            rated_flow = settings["hydraulics"]["pump"]["rated_flow_lpm"]
            if not within_limit(demand.design_solution_flow_lpm, rated_flow):
                hydraulics_summary["pump_flow_ok"] = False
                hydraulics_summary["warnings"].append("Pump flow rating below design demand.")
            elif hyd_result.pump_flow_ok:
                hydraulics_summary["pump_flow_ok"] = None

    results = {
        "method": "foam_system_sizing_screening_v1",
        "screening_notice": SCREENING_NOTICE,
        "demand": {
            "demand_policy": demand.demand_policy,
            "governing_area": demand.governing_area,
            "governing_area_flow_lpm": demand.governing_area_flow_lpm,
            "hose_flow_lpm": demand.hose_flow_lpm,
            "design_solution_flow_lpm": demand.design_solution_flow_lpm,
            "per_area": demand_rows,
        },
        "concentrate_result": {
            "concentration_percent": concentrate.concentration_percent,
            "reserve_percent": concentrate.reserve_percent,
            "area_concentrate_l": concentrate.area_concentrate_l,
            "hose_concentrate_l": concentrate.hose_concentrate_l,
            "base_concentrate_l": concentrate.base_concentrate_l,
            "reserve_concentrate_l": concentrate.reserve_concentrate_l,
            "total_concentrate_l": concentrate.total_concentrate_l,
            "injection_rate_lpm": concentrate.injection_rate_lpm,
            "concentrate_area": concentrate.concentrate_area,
            "warnings": list(concentrate.warnings),
        },
        "proportioner_result": prop_summary,
        "hydraulics_result": hydraulics_summary,
    }
    # Finite inputs can still overflow in a product or sum. Validate every
    # output before publishing the first file.
    _check_results(results)
    for _, rows in tables.values():
        _check_results(rows)
    for key, (suffix, rows) in tables.items():
        path = _output_path(cfg, settings, suffix)
        _write_csv(path, rows)
        results[key] = _display_path(path)
    cfg["foam_system_sizing"] = {**settings, **results}
    return cfg


def _check_results(value: Any, field: str = "result") -> None:
    if isinstance(value, dict):
        for key, item in value.items():
            _check_results(item, key)
    elif isinstance(value, list):
        for item in value:
            _check_results(item, field)
    elif isinstance(value, float) and not math.isfinite(value):
        raise ValueError(f"foam_system_sizing {field} exceeds the calculation range")


# -- config parsing ----------------------------------------------------------


def _criteria(settings: dict) -> dict[str, FoamCriterion]:
    table = settings.get("criteria")
    library_keys = settings.get("criteria_library")
    if table is None and library_keys is None:
        raise ValueError(
            "foam_system_sizing needs criteria (non-empty mapping of "
            "criterion key -> {application_rate_lpm_per_m2, discharge_time_min, "
            "citation}) and/or criteria_library (list of shipped library keys)"
        )
    criteria: dict[str, FoamCriterion] = {}
    if library_keys is not None:
        if not isinstance(library_keys, list) or not library_keys or not all(
            isinstance(key, str) and key.strip() for key in library_keys
        ):
            raise ValueError(
                "foam_system_sizing criteria_library must be a non-empty list "
                "of library keys (see digitalmodel.foam_system.criteria_library)"
            )
        from digitalmodel.foam_system.criteria_library import get_criterion

        for key in library_keys:
            if key in criteria:
                raise ValueError(
                    f"foam_system_sizing criteria_library key '{key}' listed twice"
                )
            criteria[key] = get_criterion(key)
    if table is None:
        return criteria
    if not isinstance(table, dict) or not table:
        raise ValueError(
            "foam_system_sizing criteria must be a non-empty mapping of "
            "criterion key -> {application_rate_lpm_per_m2, discharge_time_min, citation}"
        )
    # Accepted keys: text only, as in criteria_library. YAML reads 1 and "1"
    # as distinct keys; turning both into "1" would let a protected area that
    # names one select the other (FIX 081 round 3).
    for key, item in table.items():
        if not isinstance(key, str):
            raise ValueError(
                f"foam_system_sizing criteria key must be text, got {key!r} "
                f"({type(key).__name__}); quote it in YAML"
            )
        if not key.strip():
            raise ValueError("foam_system_sizing criteria keys must be non-empty strings")
        if key in criteria:
            raise ValueError(
                f"foam_system_sizing criteria['{key}'] collides with the "
                "criteria_library entry of the same key — rename the inline "
                "criterion (library values are never silently overridden)"
            )
        if not isinstance(item, dict):
            raise ValueError(f"foam_system_sizing criteria['{key}'] must be a mapping")
        criteria[key] = _inline_criterion(key, item)
    return criteria


_INLINE_FIELDS = frozenset({"application_rate_lpm_per_m2", "discharge_time_min", "citation",
                            "minimum_flow_lpm", "key"})


def _inline_criterion(key: Any, item: dict) -> FoamCriterion:
    """One inline criterion; a field the criterion cannot hold is refused, not dropped.

    ``minimum_flow_lpm`` (optional, default 0) carries a per-device minimum such
    as the FSS Code monitor minimum. ``key``, when present (as written by
    ``dataclasses.asdict``), must equal the mapping key. The numeric fields are
    checked by ``FoamCriterion`` with ``digitalmodel.common.validate``.
    """
    label = f"criteria['{key}']"
    unknown = sorted(str(name) for name in set(item) - _INLINE_FIELDS)
    if unknown:
        raise ValueError(f"foam_system_sizing {label} has unknown fields {unknown}")
    if "key" in item and item["key"] != str(key):
        raise ValueError(f"foam_system_sizing {label}.key {item['key']!r} differs from {str(key)!r}")
    for name in ("application_rate_lpm_per_m2", "discharge_time_min"):
        if item.get(name) is None:
            raise ValueError(f"foam_system_sizing {label}.{name} is required")
    minimum = item.get("minimum_flow_lpm", 0.0)
    if minimum is None:
        raise ValueError(f"foam_system_sizing {label}.minimum_flow_lpm must be a number, got None")
    try:
        return FoamCriterion(
            key=str(key),
            application_rate_lpm_per_m2=_number(item, "application_rate_lpm_per_m2", f"{label}.application_rate_lpm_per_m2"),
            discharge_time_min=_number(item, "discharge_time_min", f"{label}.discharge_time_min"),
            citation=_citation(item.get("citation"), label),
            minimum_flow_lpm=minimum,
        )
    except TypeError as exc:
        raise ValueError(f"foam_system_sizing {exc}") from exc


def _citation(item: Any, label: str) -> Citation:
    if not isinstance(item, dict):
        raise ValueError(
            f"foam_system_sizing {label}.citation is required "
            "(mapping with standard, edition, clause)"
        )
    for name in ("standard", "edition", "clause"):
        value = item.get(name)
        if not isinstance(value, str) or not value.strip():
            raise ValueError(f"foam_system_sizing {label}.citation.{name} must be non-empty text")
    note = item.get("note")
    if note is not None and not isinstance(note, str):
        raise ValueError(f"foam_system_sizing {label}.citation.note must be text")
    return Citation(item["standard"], item["edition"], item["clause"], note or "")


def _protected_area(
    item: dict[str, Any], index: int, criteria: dict[str, FoamCriterion]
) -> ProtectedArea:
    label = f"protected_areas[{index}]"
    key = item.get("criterion")
    if not isinstance(key, str):
        raise ValueError(
            f"foam_system_sizing {label}.criterion must be a text key, got {key!r}; "
            "quote it in YAML"
        )
    if key not in criteria:
        raise ValueError(
            f"foam_system_sizing {label}.criterion '{key}' not found in criteria table "
            f"(known: {sorted(criteria)})"
        )
    # Accepted domain: ``name`` omitted (then ``area_{index + 1}``) or
    # non-blank text; ``area_m2`` a finite real > 0 checked by ProtectedArea
    # with validate.positive. A null, blank or numeric name is refused, not
    # turned into "None" or "12"; names that coincide (also with a generated
    # one) are refused by foam_demand.
    name = item["name"] if "name" in item else f"area_{index + 1}"
    if not isinstance(name, str) or not name.strip():
        raise ValueError(
            f"foam_system_sizing {label}.name must be non-blank text, got {name!r}"
        )
    if item.get("area_m2") is None:
        raise ValueError(f"foam_system_sizing {label}.area_m2 is required")
    return ProtectedArea(name=name, area_m2=_number(item, "area_m2", f"{label}.area_m2"), criterion=criteria[key])


def _hose_stream(item: dict[str, Any], index: int) -> HoseStream:
    label = f"hose_streams[{index}]"
    citation = None
    if item.get("citation") is not None:
        citation = _citation(item.get("citation"), label)
    return HoseStream(
        name=str(item.get("name", f"hose_{index + 1}")),
        flow_lpm=_number(item, "flow_lpm", f"{label}.flow_lpm"),
        count=item.get("count", 1),
        duration_min=_number(item, "duration_min", default=0.0),
        citation=citation,
    )


def _node(item: dict, key: str, label: str, default: str | None = None) -> str:
    value = item.get(key, default)
    if value is None or isinstance(value, bool) or not str(value).strip():
        raise ValueError(f"foam_system_sizing hydraulics.{label}.{key} requires a nonblank node")
    return str(value)


def _hydraulics(hyd_cfg: dict[str, Any]) -> HydraulicsResult:
    pump_cfg = hyd_cfg.get("pump")
    if not isinstance(pump_cfg, dict):
        raise ValueError("foam_system_sizing hydraulics.pump is required")
    pump = Pump(
        node=_node(pump_cfg, "node", "pump", default="PUMP"),
        rated_flow_lpm=_number(pump_cfg, "rated_flow_lpm", "hydraulics.pump.rated_flow_lpm"),
        rated_head_m=_number(pump_cfg, "rated_head_m", "hydraulics.pump.rated_head_m"),
        elevation_m=_number(pump_cfg, "elevation_m", default=0.0),
    )
    runs = [
        PipeRun(
            from_node=_node(item, "from", f"runs[{i}]"),
            to_node=_node(item, "to", f"runs[{i}]"),
            length_m=_number(item, "length_m", f"hydraulics.runs[{i}].length_m"),
            diameter_mm=_number(item, "diameter_mm", f"hydraulics.runs[{i}].diameter_mm"),
            equivalent_length_m=_number(item, "equivalent_length_m", default=0.0),
        )
        for i, item in enumerate(_req_list(hyd_cfg, "runs", "hydraulics.runs"))
    ]
    terminals = [
        Terminal(
            node=_node(item, "node", f"terminals[{i}]"),
            flow_lpm=_number(item, "flow_lpm", f"hydraulics.terminals[{i}].flow_lpm"),
            required_pressure_bar=_number(
                item, "required_pressure_bar",
                f"hydraulics.terminals[{i}].required_pressure_bar",
            ),
            elevation_m=_number(item, "elevation_m", default=0.0),
        )
        for i, item in enumerate(_req_list(hyd_cfg, "terminals", "hydraulics.terminals"))
    ]
    c = _number(hyd_cfg, "hazen_williams_c", default=120.0)
    roughness = _number(hyd_cfg, "roughness_mm", default=0.045)
    viscosity = _number(hyd_cfg, "kinematic_viscosity_m2_s", default=1.0e-6)
    if c <= 0 or roughness < 0 or viscosity <= 0:
        raise ValueError("hydraulics requires hazen_williams_c > 0, roughness_mm >= 0 "
                         "and kinematic_viscosity_m2_s > 0")
    return solve_tree_network(
        pump=pump,
        runs=runs,
        terminals=terminals,
        method=str(hyd_cfg.get("method", "hazen_williams")).strip().lower(),
        hazen_williams_c=c,
        roughness_mm=roughness,
        kinematic_viscosity_m2_s=viscosity,
        density_kg_m3=_number(hyd_cfg, "density_kg_m3", default=1000.0),
    )


def _mapping(source: dict, name: str) -> dict:
    value = source.get(name) if isinstance(source, dict) else None
    if not isinstance(value, dict) or not value:
        raise ValueError(f"foam_system_sizing {name} must be a non-empty mapping")
    return value


def _req_list(settings: dict, name: str, label: str | None = None) -> list:
    value = settings.get(name)
    if not isinstance(value, list) or not value or not all(isinstance(v, dict) for v in value):
        raise ValueError(
            f"foam_system_sizing {label or name} must be a non-empty list"
        )
    return value


def _number(source: dict, name: str, label: str | None = None, *, default=None) -> float:
    """Return a finite real number (Python or NumPy int or float) from ``source``.

    Booleans, text, None, NaN, infinities, complex, date, time and timedelta
    values and integers beyond the float range are refused
    (``digitalmodel.common.validate.finite``).
    """
    value = source.get(name, default)
    if not isinstance(value, np.ma.MaskedArray):
        try:
            return validate.finite(name, value)
        except (TypeError, ValueError):
            pass
    raise ValueError(f"foam_system_sizing {label or name} must be a finite number")


def _opt_float(source: dict, name: str) -> float | None:
    return _number(source, name) if name in source else None


# -- output helpers (FATG workflow pattern) ----------------------------------


def _output_path(cfg: dict, settings: dict[str, Any], suffix: str) -> Path:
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
    return str(cfg.get("basename", "foam_system_sizing"))


def _write_csv(path: Path, rows: list[dict[str, Any]]) -> None:
    if not rows:
        raise ValueError("foam_system_sizing cannot write empty results")
    path.parent.mkdir(parents=True, exist_ok=True)
    # UTF-8 + LF so the CSVs are byte-identical across platforms (they are
    # consumed by report_pack, which reads UTF-8, and checked in as fixtures).
    with path.open("w", newline="", encoding="utf-8") as stream:
        writer = csv.DictWriter(
            stream, fieldnames=list(rows[0].keys()), lineterminator="\n"
        )
        writer.writeheader()
        writer.writerows(rows)


def _display_path(path: Path) -> str:
    resolved = path.resolve()
    try:
        return str(resolved.relative_to(REPO_ROOT.resolve()))
    except ValueError:
        return str(resolved)
