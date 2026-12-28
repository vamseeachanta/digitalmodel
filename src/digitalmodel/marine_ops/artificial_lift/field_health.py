"""Headless field-wide artificial-lift dynacard health workflow."""

from __future__ import annotations

import csv
import json
from collections import Counter
from copy import deepcopy
from pathlib import Path
from typing import Any

from digitalmodel.common import validate
from digitalmodel.common.workflow_inputs import refuse_unknown_keys
from digitalmodel.marine_ops.artificial_lift.dynacard.card_generators import (
    get_generator,
)
from digitalmodel.marine_ops.artificial_lift.dynacard.models import (
    CardData,
    DynacardAnalysisContext,
    PumpProperties,
    RodSection,
    SurfaceUnit,
)
from digitalmodel.marine_ops.artificial_lift.dynacard.solver import DynacardWorkflow


REPO_ROOT = Path(__file__).resolve().parents[4]
FAILURE_CLASSIFICATIONS = {"GAS_LOCK", "ROD_PARTING", "STUCK_PUMP"}
CRITICAL_CLASSIFICATIONS = {
    # Retired label. The retrained 20-class model no longer emits it, but
    # stored workflow configs and third-party callers still pass it in, and
    # it must not fall through to the "unknown -> warning" branch.
    "PUMP_TAGGING",
    "PUMP_TAGGING_UP",
    "PUMP_TAGGING_DOWN",
}
STATUS_RANK = {"normal": 0, "warning": 1, "critical": 2, "failure": 3}


def router(cfg: dict) -> dict:
    """Run the durable field-health workflow and update the engine config."""
    settings = cfg.get("artificial_lift_field_health") or {}
    refuse_unknown_keys("artificial_lift_field_health", settings, SETTINGS_KEYS)
    rows = run_field_troubleshooter(settings)
    output_dir = _output_dir(cfg, settings)
    file_base = _input_stem(cfg)
    wells_csv = output_dir / f"{file_base}_field_health_wells.csv"
    summary_json = output_dir / f"{file_base}_field_health_summary.json"
    summary = _field_summary(rows, wells_csv, summary_json, settings)

    _write_wells_csv(wells_csv, rows)
    _write_summary_json(summary_json, summary, rows)

    cfg["screening_status"] = summary["screening_status"]
    cfg["artificial_lift_field_health"] = {
        "screening_status": summary["screening_status"],
        "n_wells": summary["n_wells"],
        "field_status_counts": summary["field_status_counts"],
        "worst_wells": summary["worst_wells"],
        "wells": rows,
        "summary": summary,
        "inputs_not_used": _inputs_not_used(settings),
    }
    cfg.setdefault("outputs", {})["well_status_csv"] = _display_path(wells_csv)
    cfg["outputs"]["summary_json"] = _display_path(summary_json)
    _print_self_check(rows, summary)
    return cfg


def run_field_troubleshooter(settings: dict[str, Any]) -> list[dict[str, Any]]:
    """Run dynacard diagnosis across the configured field wells."""
    wells = settings.get("wells") or []
    if not wells:
        raise ValueError("artificial_lift_field_health requires at least one well")

    defaults = settings.get("well_defaults") or {}
    # Must match DynacardWorkflow's own default. 'gibbs' remains unqualified
    # for field diagnosis (#1857); the shipped
    # base config already sets everitt_jennings, so this fallback only reaches
    # callers that build settings by hand -- which is precisely who would not
    # know to override it.
    solver_method = str(settings.get("solver_method", "everitt_jennings"))
    rows = []
    for well in wells:
        ctx = load_and_map_well(well, defaults)
        result = DynacardWorkflow(ctx, solver_method=solver_method).run_full_analysis()
        rows.append(_well_row(result, solver_method))
    return rows


def load_and_map_well(
    well: dict[str, Any],
    defaults: dict[str, Any] | None = None,
) -> DynacardAnalysisContext:
    """Map an inline well and optional field defaults to a dynacard context.

    Speed is a positive finite number of strokes per minute. The two names
    must agree within a well. Either one overrides the field default.
    Use finite real measurements, positive pump diameter (in), nonnegative
    depth (ft), stroke length (in) and rates, runtime in [0, 24] h, water
    cut in [0, 100] % and pump efficiency as a fraction in [0, 1].
    A measured card has paired finite position and load samples.
    """
    if not isinstance(well, dict) or (defaults is not None and not isinstance(defaults, dict)):
        raise ValueError("well and well defaults must be dictionaries")
    well_cfg = _merge_well(defaults or {}, well)
    sections = ("pump", "input_params", "well_test", "surface_unit")
    for section in sections:
        if not isinstance(well_cfg.get(section, {}), dict):
            raise ValueError(f"{section} must be a dictionary")

    # Look up aliases at the same level before considering field defaults.
    try:
        for source in (well, defaults or {}):
            operating = source.get("input_params", {})
            speeds = {
                validate.positive(key, block[key])
                for block, key in ((source, "spm"), (operating, "strokes_per_minute"))
                if key in block
            }
            if len(speeds) > 1:
                raise ValueError("spm and input_params.strokes_per_minute must agree")
            if speeds:
                spm = speeds.pop()
                break
        else:
            spm = 10.0

        for section in sections:
            for key, value in well_cfg.get(section, {}).items():
                if key in ("strokes_per_minute", "test_date", "manufacturer", "unit_type", "geometry"):
                    continue
                if key == "runtime":
                    validate.in_range(key, value, 0, 24)
                elif key == "water_cut":
                    validate.in_range(key, value, 0, 100)
                elif key in ("efficiency", "assumed_pump_efficiency"):
                    validate.in_range(key, value, 0, 1)
                elif key == "diameter":
                    validate.positive(key, value)
                elif key in ("depth", "stroke_length", "oil_rate", "water_rate", "gas_rate"):
                    validate.non_negative(key, value)
                else:
                    validate.finite(key, value)
    except TypeError as exc:
        raise ValueError(str(exc)) from exc

    params = well_cfg.get("input_params")
    if params is not None:
        params = {**params, "strokes_per_minute": spm}
    card, is_synthetic = _surface_card(well_cfg)
    ctx = DynacardAnalysisContext(
        api14=str(well_cfg["api14"]),
        surface_card=card,
        rod_string=_rod_sections(well_cfg),
        pump=PumpProperties(**well_cfg["pump"]),
        surface_unit=SurfaceUnit(**well_cfg.get("surface_unit", {})),
        spm=spm,
        input_params=params,
        well_test=well_cfg.get("well_test"),
    )
    if is_synthetic:
        # The generators emit DOWNHOLE cards -- they are named for pump
        # conditions. Feeding one straight in as the surface card asks the
        # surface-to-downhole solver to transform something already downhole.
        # Forward-model it up the rod string first so the context holds a
        # physically consistent surface card. See issue #1862.
        from .dynacard.card_generators import surface_card_from_pump_card

        ctx.surface_card = surface_card_from_pump_card(ctx.surface_card, ctx)
    return ctx


def _surface_card(well_cfg: dict[str, Any]) -> tuple[CardData, bool]:
    """Return the well's card and whether it came from a synthetic generator.

    A supplied ``surface_card`` has paired finite position and load samples.
    A generated card takes a mode name and a nonnegative integer seed. It is a
    *downhole* card and the caller must forward-model it before use, so the
    flag is returned rather than inferred later.
    """
    if "surface_card" in well_cfg:
        raw = well_cfg["surface_card"]
        if not isinstance(raw, dict):
            raise ValueError("surface_card must be a dictionary")
        position = validate.finite_values("position", raw.get("position"))
        load = validate.finite_values("load", raw.get("load"))
        if position.ndim != 1 or not position.size or position.shape != load.shape:
            raise ValueError("surface_card requires paired position and load samples")
        return CardData(**{**raw, "position": position, "load": load}), False

    synthetic = well_cfg.get("synthetic_card")
    if not isinstance(synthetic, dict) or not synthetic:
        raise ValueError(f"{well_cfg['api14']} requires surface_card or synthetic_card")

    mode = str(synthetic["mode"])
    try:
        generator = get_generator(mode)
    except KeyError as exc:
        raise ValueError(f"Unsupported synthetic_card mode: {mode}") from exc
    seed = synthetic.get("seed", 0)
    if not validate.non_negative("seed", seed).is_integer():
        raise ValueError("seed must be an integer")
    return generator(seed=int(seed)), True


def _rod_sections(well_cfg: dict[str, Any]) -> list[RodSection]:
    """Map rod records with finite properties and positive diameter (in) and length (ft)."""
    if "rod_string" in well_cfg:
        rod_cfgs = well_cfg["rod_string"]
    elif "rods" in well_cfg:
        rod_cfgs = well_cfg["rods"]
    else:
        rod_cfgs = [well_cfg["rod"]]
    sections = []
    for rod in rod_cfgs:
        for key, value in rod.items():
            if key in ("grade", "manufacturer"):
                continue
            check = validate.positive if key in ("diameter", "length") else validate.finite
            try:
                check(key, value)
            except TypeError as exc:
                raise ValueError(str(exc)) from exc
        sections.append(RodSection(**rod))
    return sections


def _well_row(result: Any, solver_method: str) -> dict[str, Any]:
    classification = _classification(result.diagnostic_message)
    health_status = _health_status(classification)
    return {
        "api14": result.ctx.api14,
        "health_status": health_status,
        "diagnostic_classification": classification,
        "diagnostic_message": result.diagnostic_message,
        "pump_fillage": round(float(result.pump_fillage), 6),
        "inferred_production": round(float(result.inferred_production), 6),
        "buckling_detected": bool(result.buckling_detected),
        "solver_method": solver_method,
    }


def _field_summary(
    rows: list[dict[str, Any]],
    wells_csv: Path,
    summary_json: Path,
    settings: dict[str, Any],
) -> dict[str, Any]:
    status_counts = _status_counts(rows)
    states = settings.get("fail_health_states", ["critical", "failure"])
    if isinstance(states, str):
        states = [states]
    if not isinstance(states, (list, tuple, set)) or not states or any(
        not isinstance(s, str) or s not in STATUS_RANK for s in states
    ):
        raise ValueError("fail_health_states must contain known health states")
    fail_states = set(states)
    worst_limit = int(settings.get("worst_wells_limit", 5))
    worst_wells = sorted(
        rows,
        key=lambda row: (-STATUS_RANK[row["health_status"]], row["pump_fillage"]),
    )[:worst_limit]
    return {
        "screening_status": (
            "fail" if any(row["health_status"] in fail_states for row in rows) else "pass"
        ),
        "n_wells": len(rows),
        "field_status_counts": status_counts,
        "worst_wells": worst_wells,
        "well_status_csv": _display_path(wells_csv),
        "summary_json": _display_path(summary_json),
    }


def _classification(message: str) -> str:
    prefix = "Classification: "
    text = message.split(".", 1)[0]
    return text.removeprefix(prefix)


def _health_status(classification: str) -> str:
    if classification == "NORMAL":
        return "normal"
    if classification in FAILURE_CLASSIFICATIONS:
        return "failure"
    if classification in CRITICAL_CLASSIFICATIONS:
        return "critical"
    return "warning"


def _status_counts(rows: list[dict[str, Any]]) -> dict[str, int]:
    counts = Counter(row["health_status"] for row in rows)
    return {
        status: counts[status]
        for status in STATUS_RANK
        if counts[status] > 0
    }


def _write_wells_csv(path: Path, rows: list[dict[str, Any]]) -> None:
    path.parent.mkdir(parents=True, exist_ok=True)
    with path.open("w", newline="", encoding="utf-8") as stream:
        writer = csv.DictWriter(stream, fieldnames=list(rows[0].keys()))
        writer.writeheader()
        writer.writerows(rows)


def _write_summary_json(
    path: Path,
    summary: dict[str, Any],
    rows: list[dict[str, Any]],
) -> None:
    path.parent.mkdir(parents=True, exist_ok=True)
    payload = {
        "screening_status": summary["screening_status"],
        "summary": summary,
        "wells": rows,
    }
    path.write_text(json.dumps(payload, indent=2), encoding="utf-8")


def _print_self_check(
    rows: list[dict[str, Any]],
    summary: dict[str, Any],
) -> None:
    print("SELF-CHECK artificial-lift-field-health")
    print(f"  number_of_wells: {summary['n_wells']}")
    print("  per-well health status:")
    for row in rows:
        print(
            "    "
            f"{row['api14']}: "
            f"health_status={row['health_status']}, "
            f"diagnostic={row['diagnostic_classification']}, "
            f"pump_fillage={row['pump_fillage']:.6f}"
        )
    print(f"  field status counts: {summary['field_status_counts']}")
    print(f"  screening_status: {summary['screening_status']}")


SETTINGS_KEYS = (
    "solver_method", "output_dir", "worst_wells_limit", "fail_health_states",
    "well_defaults", "wells",
)
# The row holds the diagnosis, fillage and production from the card. The
# stroke comes from the card positions and gearbox loading is not reported.
# A synthetic downhole card is forward-modelled up the rod string and solved
# back down the same string, so the string and pump depth cancel (#5415).
_NOT_IN_ROW = (
    "not used by the field-health result: the stroke is taken from the card and "
    "gearbox loading is not reported"
)
_SYNTHETIC_ROUND_TRIP = (
    "no effect on a synthetic card: it is forward-modelled up the rod string and "
    "solved back down the same string; used for a supplied surface_card"
)


def _inputs_not_used(settings: dict[str, Any]) -> list[dict[str, str]]:
    defaults = settings.get("well_defaults") or {}
    not_used = []
    for well in settings.get("wells") or []:
        well_cfg = _merge_well(defaults, well)
        where = f"wells[{well_cfg.get('api14')}]"
        unit = well_cfg.get("surface_unit") or {}
        for key in ("stroke_length", "gear_box_rating"):
            if key in unit:
                not_used.append({"input": f"{where}.surface_unit.{key}", "reason": _NOT_IN_ROW})
        if "surface_card" in well_cfg:
            continue
        for key in ("diameter", "length"):
            if key in (well_cfg.get("rod") or {}):
                not_used.append({"input": f"{where}.rod.{key}", "reason": _SYNTHETIC_ROUND_TRIP})
        if "depth" in (well_cfg.get("pump") or {}):
            not_used.append({"input": f"{where}.pump.depth", "reason": _SYNTHETIC_ROUND_TRIP})
    return not_used


def _merge_well(
    defaults: dict[str, Any],
    well: dict[str, Any],
) -> dict[str, Any]:
    merged = deepcopy(defaults)
    aliases = {"rod", "rods", "rod_string"}
    if aliases.intersection(well):
        for key in aliases.difference(well):
            merged.pop(key, None)
    for key, value in well.items():
        if isinstance(value, dict) and isinstance(merged.get(key), dict):
            merged[key].update(value)
        else:
            merged[key] = value
    return merged


def _output_dir(cfg: dict, settings: dict[str, Any]) -> Path:
    output_dir = Path(str(settings.get("output_dir", "results")))
    if not output_dir.is_absolute():
        output_dir = _config_dir(cfg) / output_dir
    return output_dir


def _config_dir(cfg: dict) -> Path:
    if cfg.get("_config_dir_path"):
        return Path(cfg["_config_dir_path"])
    if cfg.get("_config_file_path"):
        return Path(cfg["_config_file_path"]).parent
    return Path.cwd()


def _input_stem(cfg: dict) -> str:
    if cfg.get("_config_file_path"):
        return Path(cfg["_config_file_path"]).stem
    return str(cfg.get("basename", "artificial_lift_field_health"))


def _display_path(path: Path) -> str:
    resolved = path.resolve()
    try:
        return str(resolved.relative_to(REPO_ROOT.resolve()))
    except ValueError:
        return str(resolved)
