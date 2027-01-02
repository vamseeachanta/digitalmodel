# ABOUTME: Thin engine-routed wrappers for geotechnical registry workflows.
# ABOUTME: Converts cfg blocks into existing pure geotechnical calculator calls.
"""Configuration-routed geotechnical workflows."""

from __future__ import annotations

import json
from dataclasses import asdict
from math import isfinite
from pathlib import Path
from typing import Any

from digitalmodel.common.limits import within_limit


def _resolve_dir(cfg: dict[str, Any], value: str | Path) -> Path:
    path = Path(value)
    if path.is_absolute():
        return path
    return Path(cfg.get("_config_dir_path", Path.cwd())) / path


def _write_summary(
    cfg: dict[str, Any],
    output_cfg: dict[str, Any],
    default_directory: str,
    default_filename: str,
    payload: dict[str, Any],
) -> Path:
    directory = _resolve_dir(cfg, output_cfg.get("directory", default_directory))
    directory.mkdir(parents=True, exist_ok=True)
    summary_path = directory / output_cfg.get("summary_json", default_filename)
    summary_path.write_text(json.dumps(payload, indent=2), encoding="utf-8")
    cfg.setdefault("outputs", {})["directory"] = str(directory)
    cfg["outputs"]["summary_json"] = str(summary_path)
    return summary_path


def _design_status(required: float | None, allowable: float) -> dict[str, Any]:
    design: dict[str, Any] = {"allowable_capacity_kn": allowable}
    if required is not None:
        design["required_capacity_kn"] = required
        design["utilization"] = required / allowable
        design["status"] = "PASS" if within_limit(required, allowable) else "FAIL"
    return design


class AnchorCapacityWorkflow:
    """Run drag-anchor and suction-caisson capacity calculators from cfg."""

    def router(self, cfg: dict[str, Any]) -> dict[str, Any]:
        from digitalmodel.geotechnical.anchors import (
            drag_anchor_capacity,
            suction_anchor_capacity,
        )

        workflow_cfg = cfg.get("anchor_capacity", {})
        results: dict[str, Any] = {}
        design: dict[str, Any] = {}

        if "drag_anchor" in workflow_cfg:
            drag = workflow_cfg["drag_anchor"]
            result = drag_anchor_capacity(
                anchor_weight_kn=float(drag["weight_kn"]),
                soil_type=str(drag["soil_type"]),
                anchor_type=str(drag["anchor_type"]),
            )
            fos = float(drag.get("design", {}).get("factor_of_safety", 1.5))
            required = drag.get("design", {}).get("required_holding_kn")
            results["drag_anchor"] = asdict(result)
            drag_design = _design_status(
                None if required is None else float(required),
                result.holding_capacity_kn / fos,
            )
            drag_design["factor_of_safety"] = fos
            design["drag_anchor"] = drag_design

        if "suction_anchor" in workflow_cfg:
            suction = workflow_cfg["suction_anchor"]
            caisson = suction["caisson"]
            soil = suction["soil"]
            result = suction_anchor_capacity(
                diameter_m=float(caisson["diameter_m"]),
                length_m=float(caisson["length_m"]),
                su_kpa=float(soil["Su_kpa"]),
                alpha=float(soil.get("alpha", 0.65)),
                nc=float(soil.get("Nc", 9.0)),
                wall_thickness_m=float(caisson.get("wall_thickness_m", 0.04)),
            )
            fos = float(suction.get("design", {}).get("factor_of_safety", 1.5))
            required = suction.get("design", {}).get("required_capacity_kn")
            results["suction_anchor"] = asdict(result)
            suction_design = _design_status(
                None if required is None else float(required),
                result.total_capacity_kn / fos,
            )
            suction_design["factor_of_safety"] = fos
            design["suction_anchor"] = suction_design

        if not design:
            # #2141: an empty set of checks is not a pass.
            raise ValueError(
                "anchor_capacity requires drag_anchor or suction_anchor input"
            )
        statuses = [item.get("status") for item in design.values()]
        if "FAIL" in statuses:
            design["status"] = "FAIL"
        elif all(status == "PASS" for status in statuses):
            design["status"] = "PASS"
        else:
            # A missing demand leaves that check unevaluated, not failed.
            design["status"] = "NOT_EVALUATED"
        payload = {**workflow_cfg, "results": results, "design": design}
        payload["summary_json"] = str(
            _write_summary(
                cfg,
                workflow_cfg.get("outputs", {}),
                "results/anchor_capacity",
                "anchor_capacity_summary.json",
                payload,
            )
        )
        cfg["anchor_capacity"] = payload
        return cfg


class PileCapacityWorkflow:
    """Run API RP 2GEO alpha-method pile capacity from cfg."""

    def router(self, cfg: dict[str, Any]) -> dict[str, Any]:
        from digitalmodel.geotechnical.pile_capacity import (
            alpha_method_capacity,
            alpha_method_capacity_multilayer,
        )

        workflow_cfg = cfg.get("pile_capacity", {})
        pile = workflow_cfg["pile"]
        nc = float(pile.get("Nc", 9.0))
        # one of the two is required; the capacity function refuses neither or both
        tip = {key: pile.get(key) for key in ("wall_thickness_m", "tip_condition")}
        if workflow_cfg.get("soil_layers"):
            layers = [
                (
                    float(layer["thickness_m"]),
                    float(layer["Su_kpa"]),
                    float(layer["sigma_v_kpa"]),
                )
                for layer in workflow_cfg["soil_layers"]
            ]
            result = alpha_method_capacity_multilayer(
                D=float(pile["diameter_m"]), layers=layers, Nc=nc, **tip
            )
        else:
            soil = workflow_cfg["soil"]
            result = alpha_method_capacity(
                D=float(pile["diameter_m"]),
                L=float(pile["embedded_length_m"]),
                Su=float(soil["Su_kpa"]),
                sigma_v=float(soil["sigma_v_kpa"]),
                Nc=nc,
                **tip,
            )

        design_cfg = workflow_cfg.get("design", {})
        fos = float(design_cfg.get("factor_of_safety", 2.0))
        applied = design_cfg.get("applied_load_kn")
        design = _design_status(
            None if applied is None else float(applied),
            result.total_capacity_kn / fos,
        )
        design["factor_of_safety"] = fos
        payload = {
            **workflow_cfg,
            "standard": result.standard,
            "result": asdict(result),
        }
        payload["design"] = design
        payload["summary_json"] = str(
            _write_summary(
                cfg,
                workflow_cfg.get("outputs", {}),
                "results/pile_capacity",
                "pile_capacity_summary.json",
                payload,
            )
        )
        cfg["pile_capacity"] = payload
        return cfg


class ScourWorkflow:
    """Run guarded scour screens; preserve missing basis and criterion status."""

    def router(self, cfg: dict[str, Any]) -> dict[str, Any]:
        from digitalmodel.geotechnical.scour import (
            monopile_scour_depth,
            pipeline_scour_depth,
            rock_armour_thickness,
        )

        workflow_cfg = cfg.get("scour", {})
        results: dict[str, Any] = {}
        if "pipeline" in workflow_cfg:
            pipeline = workflow_cfg["pipeline"]
            results["pipeline"] = asdict(pipeline_scour_depth(**pipeline))
        if "monopile" in workflow_cfg:
            monopile = workflow_cfg["monopile"]
            results["monopile"] = asdict(monopile_scour_depth(**monopile))
        if "rock_armour" in workflow_cfg:
            armour = workflow_cfg["rock_armour"]
            results["rock_armour"] = asdict(rock_armour_thickness(**armour))

        payload = {**workflow_cfg, "results": results}
        payload["summary_json"] = str(
            _write_summary(
                cfg,
                workflow_cfg.get("outputs", {}),
                "results/scour",
                "scour_summary.json",
                payload,
            )
        )
        cfg["scour"] = payload
        return cfg


class MudmatBearingCapacityWorkflow:
    """Run mudmat (shallow foundation) bearing-capacity screening from cfg."""

    def router(self, cfg: dict[str, Any]) -> dict[str, Any]:
        """Screen a mudmat configuration with the keys declared in cfg_inputs.

        Supply foundation, soil and loads as dictionaries. Numeric fields take
        finite real scalars or numeric strings within the calculator's domain.
        Omit unused soil fields. The design factor must be positive.
        """
        from digitalmodel.common.validate import finite
        from digitalmodel.geotechnical.cfg_inputs import refuse_unknown_geotechnical_keys
        from digitalmodel.geotechnical.mudmat import mudmat_bearing_capacity

        refuse_unknown_geotechnical_keys(cfg, "mudmat_bearing_capacity")
        workflow_cfg = cfg.get("mudmat_bearing_capacity", {})
        foundation = workflow_cfg["foundation"]
        soil = workflow_cfg["soil"]
        loads = workflow_cfg["loads"]

        # Preserve numeric configuration strings without coercing booleans
        # or other non-real values to apparently valid loads and strengths.
        def number(key: str, value: Any) -> float:
            try:
                return finite(key, float(value) if isinstance(value, str) else value)
            except (TypeError, ValueError) as exc:
                raise ValueError(f"{key} must be a finite number") from exc

        def optional_soil(key: str) -> float | None:
            return number(key, soil[key]) if key in soil else None

        applied_h = number("horizontal_kN", loads.get("horizontal_kN", 0.0))
        if applied_h < 0:
            raise ValueError("horizontal_kN must be nonnegative")
        applied_v = number("vertical_kN (vertical_load_kn)", loads["vertical_kN"])
        result = mudmat_bearing_capacity(
            width_b_m=number("width_B_m (width_b_m)", foundation["width_B_m"]),
            length_l_m=number("length_L_m (length_l_m)", foundation["length_L_m"]),
            embedment_depth_m=number("embedment_depth_m", foundation.get("embedment_depth_m", 0.0)),
            condition=soil["condition"],
            submerged_unit_weight_kn_m3=number(
                "submerged_unit_weight_kN_m3 (submerged_unit_weight_kn_m3)",
                soil["submerged_unit_weight_kN_m3"],
            ),
            vertical_load_kn=applied_v,
            moment_knm=number("moment_kNm (moment_knm)", loads.get("moment_kNm", 0.0)),
            moment_other_axis_knm=number(
                "moment_other_axis_kNm (moment_other_axis_knm)", loads.get("moment_other_axis_kNm", 0.0)
            ),
            eccentricity_axis=loads.get("eccentricity_axis", "B"),
            horizontal_load_kn=applied_h,
            undrained_shear_strength_kpa=optional_soil("undrained_shear_strength_kpa"),
            friction_angle_deg=optional_soil("friction_angle_deg"),
            effective_cohesion_kpa=number("effective_cohesion_kpa", soil.get("effective_cohesion_kpa", 0.0)),
            interface_friction_angle_deg=optional_soil("interface_friction_angle_deg"),
        )

        fos = number("factor_of_safety", workflow_cfg.get("design", {}).get("factor_of_safety", 2.0))
        if fos <= 0:
            raise ValueError("factor_of_safety must be positive")
        allowable_v = result.vertical_capacity_kn / fos
        allowable_h = result.sliding_capacity_kn / fos
        if not (isfinite(allowable_v) and isfinite(allowable_h)):
            raise ValueError(
                "allowable capacity is not finite: factor_of_safety is too small"
            )
        bearing_util = applied_v / allowable_v if allowable_v > 0 else float("inf")
        sliding_util = (
            applied_h / allowable_h
            if allowable_h > 0
            else (float("inf") if applied_h > 0 else 0.0)
        )
        # Above the sliding resistance the base slides and bearing is zero: name sliding.
        slides = not within_limit(applied_h, max(result.sliding_capacity_kn, 0.0))
        governing = (
            "sliding" if slides or sliding_util > bearing_util else "bearing"
        )
        passes = within_limit(bearing_util, 1.0) and within_limit(sliding_util, 1.0)

        design = {
            "factor_of_safety": fos,
            "allowable_vertical_capacity_kn": allowable_v,
            "allowable_sliding_capacity_kn": allowable_h,
            "bearing_utilization": bearing_util,
            "sliding_utilization": sliding_util,
            "governing_check": governing,
            "screening_status": "pass" if passes else "fail",
        }
        payload = {
            **workflow_cfg,
            "standard": result.standard,
            "result": asdict(result),
            "design": design,
        }
        # Echo validated NumPy scalars as JSON numbers without changing YAML strings.
        for section in ("foundation", "soil", "loads"):
            payload[section] = {
                key: value if isinstance(value, (str, int, float)) else finite(key, value)
                for key, value in workflow_cfg[section].items()
            }
        payload["summary_json"] = str(
            _write_summary(
                cfg,
                workflow_cfg.get("outputs", {}),
                "results/mudmat_bearing_capacity",
                "mudmat_bearing_capacity_summary.json",
                payload,
            )
        )
        cfg["mudmat_bearing_capacity"] = payload
        cfg["screening_status"] = design["screening_status"]
        return cfg


class LiquefactionWorkflow:
    """Run Seed-Idriss simplified liquefaction-triggering screening from cfg."""

    def router(self, cfg: dict[str, Any]) -> dict[str, Any]:
        from digitalmodel.geotechnical.liquefaction import assess_liquefaction

        workflow_cfg = cfg.get("liquefaction", {})
        seismic = workflow_cfg["seismic"]
        design = workflow_cfg.get("design", {})

        result = assess_liquefaction(
            pga_g=seismic["pga_g"],
            magnitude=seismic["magnitude"],
            layers=workflow_cfg["layers"],
            required_factor_of_safety=design.get("required_factor_of_safety", 1.2),
            k_sigma=design.get("k_sigma", 1.0),
        )

        payload = {
            **workflow_cfg,
            "standard": result.standard,
            "result": asdict(result),
            "screening_status": result.screening_status,
        }
        payload["summary_json"] = str(
            _write_summary(
                cfg,
                workflow_cfg.get("outputs", {}),
                "results/liquefaction",
                "liquefaction_summary.json",
                payload,
            )
        )
        cfg["liquefaction"] = payload
        cfg["screening_status"] = result.screening_status
        return cfg
