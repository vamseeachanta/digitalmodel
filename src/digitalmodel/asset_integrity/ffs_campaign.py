"""Compose field readings, FFS decisions and inspection planning for one campaign."""

from __future__ import annotations

from collections.abc import Mapping
from dataclasses import asdict
from pathlib import Path

import numpy as np

from digitalmodel.common.workflow_inputs import inputs_not_used, refuse_unknown_keys

from .assessment import FFSComponent, FFSReport, GridParser, assess_component
from .assessment.screening_report import finite_number
from .rbi_screening import RBIParameters, screen_ffs_result


_CAMPAIGN_KEYS = ("campaign_id", "synthetic_data", "code_max_interval_yr", "components")
#: Repair-context fields read only on the repair route. ``active_leak`` and
#: ``through_wall_now`` are absent: every verdict reads them, because either one
#: turns an in-service verdict into REPAIR (#5470, PRO-143).
_REPAIR_ONLY_KEYS = (
    "pressure_psi", "defect_type", "service", "temperature_f", "repair_life_yr",
    "through_wall_within_repair_life", "axial_load",
)
_ROW_KEYS = (
    "component", "consequence_class", "row_spacing_in", "grid", "input_units",
    "repair_context",
)


def _read_grid(row: dict, nominal_wt_in: float):
    """Keep missing, nonphysical and mixed-unit readings out of the demo."""
    # Keep masks until validation, including a list of masked rows.
    grid = np.ma.asarray(row.get("grid"), dtype=object)
    if np.ma.is_masked(grid):
        raise ValueError("grid must not contain masked thickness readings")
    if (grid.ndim != 2 or not grid.size
            or any(isinstance(x, bool) or not isinstance(x, (int, float)) for x in grid.flat)):
        raise ValueError("grid must be a rectangular array of numeric thicknesses")
    units = row.get("input_units", "in")
    if not isinstance(units, str):
        raise ValueError("input_units must be text")
    df = GridParser.from_numpy(grid.data, input_units=units)
    values = df.to_numpy()
    if not np.isfinite(values).all() or (values <= 0).any() or (values > nominal_wt_in).any():
        raise ValueError("grid thicknesses must be finite, positive and at most nominal wall")
    return df


def _assess(row: dict, params: RBIParameters):
    """Only rank supported metal loss with explicit life and consequence inputs."""
    data = row["component"]
    for key in ("nominal_od_in", "nominal_wt_in", "design_pressure_psi", "smys_psi"):
        finite_number(data, key)
    rate = finite_number(data, "corrosion_rate_in_per_yr", positive=False)
    if not isinstance(data.get("design_code"), str):
        raise ValueError("design_code must be text")
    component = FFSComponent(**data)
    if component.nominal_od_in <= 2 * component.nominal_wt_in:
        raise ValueError("nominal_od_in must exceed twice nominal_wt_in")
    if finite_number(data, "rsf_a", default=component.rsf_a) > 1:
        raise ValueError("rsf_a must not exceed 1")
    if component.fca_in != 0:
        raise ValueError("Campaign screening supports zero fca_in only")

    consequence = row.get("consequence_class")
    if not isinstance(consequence, str):
        raise ValueError("consequence_class must be A-E")
    context = row.get("repair_context")
    if context is not None:
        if not isinstance(context, Mapping):
            raise ValueError("repair_context must be a mapping")
        refuse_unknown_keys("repair_context", context,
                            (*_REPAIR_ONLY_KEYS, "active_leak", "through_wall_now"))
        for key in ("active_leak", "through_wall_now", "through_wall_within_repair_life", "axial_load"):
            if key in context and not isinstance(context[key], bool):
                raise ValueError(f"{key} must be a boolean")
        for key in ("temperature_f", "repair_life_yr", "pressure_psi"):
            if key in context:
                finite_number(context, key, positive=key != "pressure_psi")
    result = assess_component(
        component, _read_grid(row, component.nominal_wt_in),
        row_spacing_in=finite_number(row, "row_spacing_in"),
        repair_context=context,
    )
    if result.assessment_type not in {"GML", "LML"} or result.verdict == "ESCALATE":
        raise ValueError(
            f"{component.component_id}: ESCALATE outside campaign scope. "
            f"{result.decision['governing_criterion']}"
        )
    if result.verdict == "REPAIR":
        required = {"service", "temperature_f", "repair_life_yr", "through_wall_within_repair_life"}
        if missing := required.difference(context or {}):
            raise ValueError(f"{component.component_id}: missing repair_context fields {sorted(missing)}")
    # Pass the measured rate even at zero remaining life. Back-calculation there
    # would lose the corrosion trend. This call also runs plan_inspection.
    risk = screen_ffs_result(
        result, consequence, corrosion_rate_in_per_yr=rate, params=params,
    )
    return result, risk


def _priority(row):
    # Same order as rbi_rank_register, retaining the coordinator's minimum wall
    # and RSF instead of re-screening an average-wall DataFrame.
    life = row["inputs"]["remaining_life_yr"]
    return -row["risk_score"], float("inf") if life is None else life, row["component_id"]


def run_campaign(campaign: dict) -> dict:
    """Return one report and its records, keyed or joined by unique component ID."""
    if not isinstance(campaign, Mapping):
        raise ValueError("campaign must be a mapping")
    name = campaign.get("campaign_id")
    if not isinstance(name, str) or not name.strip():
        raise ValueError("campaign_id must be a non-empty string")
    synthetic = campaign.get("synthetic_data", False)
    if not isinstance(synthetic, bool):
        raise ValueError("synthetic_data must be a boolean")
    components = campaign.get("components")
    if not isinstance(components, list) or not components:
        raise ValueError("components must be a non-empty list")
    refuse_unknown_keys("ffs_campaign", campaign, _CAMPAIGN_KEYS)
    params = RBIParameters(code_max_interval_yr=finite_number(campaign, "code_max_interval_yr"))
    seen = set()
    field, register, repairs, not_used = [], [], {}, []
    for row in components:
        if not isinstance(row, Mapping) or not isinstance(row.get("component"), Mapping):
            raise ValueError("Each campaign row requires a component mapping")
        refuse_unknown_keys(
            f"ffs_campaign.components[{row.get('component', {}).get('component_id')}]",
            row, _ROW_KEYS,
        )
        key = row["component"].get("component_id")
        if not isinstance(key, str) or not key.strip() or key.strip() in seen:
            raise ValueError(f"Expected a unique non-empty component_id, got {key!r}")
        seen.add(key.strip())
        result, risk = _assess(row, params)
        sufficiency = asdict(result.sufficiency)
        metrics = sufficiency["metrics"]
        metrics["min_location"] = list(metrics["min_location"])
        field.append({
            "component_id": key, "assessment_type": result.assessment_type,
            "verdict": result.verdict, **sufficiency,
        })
        if result.repair_recommendation is not None:
            repairs[key] = result.repair_recommendation
        elif row.get("repair_context"):
            reason = (f"not used: the verdict is {result.verdict}; the composite "
                      "repair screen that reads it runs only for a REPAIR verdict")
            not_used += inputs_not_used(
                f"ffs_campaign.components[{key}].repair_context", row["repair_context"],
                dict.fromkeys(_REPAIR_ONLY_KEYS, reason),
            )
        # A positive planning estimate cannot defer field work or a failed screen.
        interval, basis = risk.recommended_interval_yr, risk.governing
        # passes also withholds clearance on field status (#3279 A11), so the
        # verdict is checked first to keep the governing basis label.
        if result.verdict not in ("ACCEPT", "MONITOR"):
            interval, basis = 0.0, result.verdict
        elif result.sufficiency_status != "SUFFICIENT":
            interval, basis = 0.0, result.sufficiency_status
        elif not result.passes:
            interval, basis = 0.0, "CLEARANCE_WITHHELD"
        register.append({
            **risk.to_dict(), "verdict": result.verdict,
            "sufficiency_status": result.sufficiency_status,
            "next_inspection_interval_yr": interval, "next_inspection_basis": basis,
        })

    register.sort(key=_priority)
    for rank, entry in enumerate(register, start=1):
        entry["rank"] = rank
    payload = {
        "campaign_id": name,
        "synthetic_data": synthetic,
        "sufficiency": field,
        "rbi_rank_register": register,
        "repair_recommendations": repairs,
        "inputs_not_used": not_used,
    }
    payload["report_html"] = FFSReport.generate_campaign_html(payload)
    return payload


def router(cfg: dict) -> dict:
    """Write the same offline report returned by the in-memory workflow."""
    result = run_campaign(cfg["ffs_campaign"])
    folder = Path(cfg["Analysis"]["result_folder"])
    folder.mkdir(parents=True, exist_ok=True)
    (folder / "ffs-report.html").write_text(result["report_html"], encoding="utf-8", newline="\n")
    cfg["ffs_campaign"] = result
    return cfg
