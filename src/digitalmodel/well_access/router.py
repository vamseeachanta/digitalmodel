# ABOUTME: W7 engine router — basename 'well_access'; reads calibration.yml, writes JSON+MD.
# ABOUTME: Deterministic. Empirical BSEE rate extraction is the worldenergydata-side input.
"""
digitalmodel.well_access.router
===============================

Engine entry point for ``basename: well_access``. Reads the well program, an
access-multiplier table, resource pools, and a **calibration** block (inline or
referenced as a sibling ``calibration.yml``), runs the lifecycle chain, and writes
a JSON summary plus a markdown lifecycle note.

Data-dependency flag (cross-repo, load-bearing)
-----------------------------------------------
The empirical intervention rates / durations / uptime that populate the
calibration come from BSEE WAR history extracted on the **worldenergydata** side
(``bsee/analysis/well_access_calibration/`` -> ``calibration.yml``). This engine
is deterministic given that calibration; it never fabricates rates. The shipped
example calibration is a DOCUMENTED real-anchored profile, not the live extract.
"""

from __future__ import annotations

import json
from dataclasses import asdict, is_dataclass
from enum import Enum
from pathlib import Path
from typing import Any

import yaml

from digitalmodel.common.validate import non_negative, positive, real

from .lifecycle_summary import compare_architectures, run_lifecycle
from .models import AccessClass, WellProgram
from .wed_calibration import load_wed_calibration


def _jsonable(value: Any) -> Any:
    if isinstance(value, Enum):
        return value.value
    if is_dataclass(value):
        return _jsonable(asdict(value))
    if isinstance(value, dict):
        return {str(k): _jsonable(v) for k, v in value.items()}
    if isinstance(value, (list, tuple)):
        return [_jsonable(v) for v in value]
    return value


def _resolve(cfg: dict[str, Any], value: str | Path) -> Path:
    path = Path(value)
    if path.is_absolute():
        return path
    return Path(cfg.get("_config_dir_path", Path.cwd())) / path


def _load_calibration(cfg: dict[str, Any], params: dict[str, Any]) -> dict[str, Any]:
    """Calibration is inline under ``calibration:`` or referenced via ``calibration_path``."""
    if params.get("calibration_path"):
        path = _resolve(cfg, params["calibration_path"])
        with open(path, "r", encoding="utf-8") as fh:
            return yaml.safe_load(fh)
    return params.get("calibration", {})


def _render_note(summary_payload: dict[str, Any]) -> str:
    """Deterministic markdown lifecycle note."""
    lines: list[str] = []
    p = summary_payload
    lines.append(f"# Well-access lifecycle summary — {p['well_program']['access_class']}")
    lines.append("")
    lines.append(
        "> **Scope (screening-grade).** Statistical/parametric well-access model. "
        "NOT reservoir/flow/downhole simulation. Uptime is a time-availability "
        "fraction, not a rate. Queue is comparative, not commitment-grade. "
        "Intervention rates are calibration INPUTS (BSEE-anchored, worldenergydata-side)."
    )
    lines.append("")
    wp = p["well_program"]
    lines.append("## Well program (inputs)")
    lines.append("")
    lines.append("| Parameter | Value |")
    lines.append("|---|---|")
    lines.append(f"| Wells | {wp['n_wells']} |")
    lines.append(f"| Field life | {wp['field_life_years']} yr |")
    lines.append(f"| Access class | {wp['access_class']} |")
    lines.append(f"| Facility availability | {wp['facility_availability']:.3f} |")
    lines.append("")

    pr = p["primary"]
    lines.append("## Intervention frequency (demand / realized / deferred)")
    lines.append("")
    lines.append("| Type | Demand | Realized | Deferred | Low-conf |")
    lines.append("|---|---|---|---|---|")
    for e in pr["events"]:
        lines.append(
            f"| {e['intervention_type']} | {e['demand']:.2f} | {e['realized']:.2f} | "
            f"{e['deferred']:.2f} | {'yes' if e['low_confidence'] else 'no'} |"
        )
    lines.append(
        f"| **total** | **{pr['total_demand_events']:.2f}** | "
        f"**{pr['total_realized_events']:.2f}** | "
        f"**{pr['total_deferred_events']:.2f}** | |"
    )
    lines.append("")

    lines.append("## Resource demand")
    lines.append("")
    lines.append("| Pool | Demand-days | Available-days | rho | Wait-days | Mob-days |")
    lines.append("|---|---|---|---|---|---|")
    for r in pr["resources"]:
        status = "over capacity" if r["wait_days"] > 0 else "within capacity"
        lines.append(
            f"| {r['resource_class']} | {r['demand_days']:.0f} | "
            f"{r['available_days']:.0f} | {r['rho']:.4g} ({status}) | {r['wait_days']:.4g} | "
            f"{r['mobilisation_days']:.0f} |"
        )
    lines.append("")

    u = pr["uptime"]
    lines.append("## Lifecycle uptime")
    lines.append("")
    lines.append(
        f"U = A_facility ({u['facility_availability']:.3f}) x "
        f"(1 - f_intervention {u['f_intervention']:.4f} - "
        f"f_deferred {u['f_deferred']:.4f}) = **{u['field_uptime']:.4f}**"
    )
    lines.append("")

    if p.get("comparison"):
        c = p["comparison"]
        d = c["deltas"]
        lines.append("## Dry-tree vs subsea comparison")
        lines.append("")
        lines.append("| Metric | Delta | Reading |")
        lines.append("|---|---|---|")
        lines.append(
            f"| Uptime (dry-tree − subsea) | {d['uptime_delta']:+.4f} | "
            "positive = dry-tree higher uptime |"
        )
        lines.append(
            f"| Deferred backlog (subsea − dry-tree), events | "
            f"{d['deferred_backlog_delta_events']:+.2f} | positive = subsea defers more |"
        )
        mobilisation = d["mobilisation_delta_days"]
        value = "NOT_EVALUATED" if mobilisation is None else f"{mobilisation:+.0f}"
        lines.append(f"| Mobilisation (subsea − dry-tree), days | {value} | see note below |")
        lines.append("")
        lines.append(c["interpretation"])
        lines.append("")

    for note in pr.get("notes", []):
        lines.append(f"> _{note}_")
        lines.append("")

    lines.append("---")
    lines.append(
        "_Deterministic well-access model (digitalmodel well_access). Calibration is "
        "BSEE-anchored (worldenergydata-side input); FrPS multiplier is an "
        "engineering assumption, not a result._"
    )
    lines.append("")
    return "\n".join(lines)


def router(cfg: dict[str, Any]) -> dict[str, Any]:
    """Engine entry for basename == 'well_access'."""
    params = cfg["well_access"]
    wp_cfg = params["well_program"]
    life = positive("field_life_years", wp_cfg["field_life_years"])
    if not life.is_integer():
        raise ValueError("field_life_years must be a whole number of years")
    wells = positive("n_wells", wp_cfg["n_wells"])
    if not wells.is_integer():
        raise ValueError("n_wells must be a whole number of wells")
    # F9 (#7860): int() truncated a fractional year and read True as year 1.
    first_year = real("first_production_year", wp_cfg.get("first_production_year", 0))
    if not first_year.is_integer():
        raise ValueError("first_production_year must be a whole year, got "
                         f"{wp_cfg.get('first_production_year')!r}")
    well_program = WellProgram(
        n_wells=int(wells),
        field_life_years=int(life),
        access_class=AccessClass(str(wp_cfg["access_class"])),
        first_production_year=int(first_year),
        facility_availability=real(
            "facility_availability", wp_cfg.get("facility_availability", 0.95)
        ),
    )

    calibration = _load_calibration(cfg, params)
    access_table = params.get("access_multiplier", {})
    resources_cfg = params.get("resources", [])
    # F8 (#7860): float() read True as 1 day and "90" as 90 days; refuse both.
    deferred_loss = non_negative(
        "deferred_loss_per_event_days", params.get("deferred_loss_per_event_days", 30.0)
    )

    # Optional, additive: calibrate to the committed worldenergydata access-gap
    # snapshot (digitalmodel#890). Default OFF — only engages when a `wed_calibration`
    # block is present. When `use_wed_supply` is set and no resources are supplied,
    # the heavy pool uses the roster and assumed utilisation. A provenance/empirical
    # block is attached to the payload either way. FORWARD-LOOKING RISK, not measured.
    wed_cfg = params.get("wed_calibration")
    wed_block: dict[str, Any] | None = None
    if wed_cfg:
        if not isinstance(wed_cfg, dict):
            wed_cfg = {}
        wed = load_wed_calibration(wed_cfg.get("snapshot_path"))
        if wed_cfg.get("use_wed_supply") and not resources_cfg:
            resources_cfg = wed.calibrated_resource_pools(
                resource_class=str(wed_cfg.get("resource_class", "modu")),
                supply_scope=str(wed_cfg.get("supply_scope", "gom_resident")),
            )
        wed_block = {
            "provenance": wed.provenance,
            "empirical_demand": wed.empirical_demand_summary(),
            "caveats": wed.caveats,
        }

    primary = run_lifecycle(
        well_program, calibration, access_table, resources_cfg, deferred_loss
    )

    payload: dict[str, Any] = {
        "calculation": "well_access",
        "well_program": _jsonable(well_program),
        "deferred_loss_per_event_days": deferred_loss,
        "primary": _jsonable(primary),
    }
    if wed_block is not None:
        payload["wed_calibration"] = wed_block

    # Optional dry-tree vs subsea comparison block.
    cmp_cfg = params.get("comparison")
    if cmp_cfg:
        comparison = compare_architectures(
            well_program,
            AccessClass(str(cmp_cfg["dry_tree_class"])),
            AccessClass(str(cmp_cfg["subsea_class"])),
            calibration,
            access_table,
            cmp_cfg.get("resources", resources_cfg),
            deferred_loss,
        )
        payload["comparison"] = {
            "deltas": comparison["deltas"],
            "interpretation": comparison["interpretation"],
            "dry_tree": _jsonable(comparison["dry_tree"]),
            "subsea": _jsonable(comparison["subsea"]),
        }

    note_md = _render_note(payload)

    output_cfg = params.get("outputs", {})
    directory = _resolve(cfg, output_cfg.get("directory", "results"))
    directory.mkdir(parents=True, exist_ok=True)
    summary_path = directory / output_cfg.get("summary_json", "well_access_summary.json")
    note_path = directory / output_cfg.get("note_md", "well_access_lifecycle_note.md")
    inputs = []
    if params.get("calibration_path"):
        inputs.append(_resolve(cfg, params["calibration_path"]))
    if wed_block is not None:
        inputs.append(Path(wed.source_path))
    for output in (summary_path, note_path):
        for source in inputs:
            if output.resolve() == source.resolve() or (output.exists() and output.samefile(source)):
                raise ValueError("output would overwrite a calibration input")
    summary_path.write_text(json.dumps(payload, indent=2), encoding="utf-8")
    note_path.write_text(note_md, encoding="utf-8")

    payload["summary_json"] = str(summary_path)
    payload["note_md"] = str(note_path)
    cfg["well_access"] = {**params, **payload}
    return cfg
