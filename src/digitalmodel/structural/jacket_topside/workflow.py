"""Engine-routed API RP 2A-WSD jacket/topside capacity workflow."""

from __future__ import annotations

import csv
import math
import json
from dataclasses import asdict
from pathlib import Path
from typing import Any

from digitalmodel._output_paths import validate_output_paths
from digitalmodel.common.workflow_inputs import refuse_unknown_keys

from .joint_checks import ChordLoads, JointGeometry, JointLoads, joint_strength_uc
from .member_checks import MemberLoads, TubularSection, member_checks


def _resolve_path(cfg: dict[str, Any], value: str | Path) -> Path:
    path = Path(value)
    if path.is_absolute():
        return path
    return Path(cfg.get("_config_dir_path", Path.cwd())) / path


def _member_row(item: dict[str, Any]) -> dict[str, Any]:
    refuse_unknown_keys(f"jacket_checks.members[{item.get('id')}]", item, ("id", "section", "loads"))
    section = TubularSection(**item["section"])
    loads = MemberLoads(**item["loads"])
    results = member_checks(section, loads)
    checks = {
        name: asdict(result)
        for name, result in results.items()
        if name != "governing"
    }
    governing = asdict(results["governing"])
    return {
        "member_id": item["id"],
        "status": governing["status"],
        "governing_check": governing["check_type"],
        "governing_uc": governing["unity_check"],
        "governing": governing,
        "checks": checks,
    }


_JOINT_OPTIONS = (
    "chord_fu",
    "brace_fy",
    "classification",
    "one_third_increase",
    "nominal_chord_wt",
    "can_length",
)


def _joint_row(item: dict[str, Any]) -> dict[str, Any]:
    refuse_unknown_keys(
        f"jacket_checks.joints[{item.get('id')}]",
        item,
        ("id", "geometry", "loads", "chord_loads", "chord_fy", "brace_index",
         "chord_utilization", *_JOINT_OPTIONS),
    )
    if "chord_utilization" in item:
        raise ValueError(
            f"joint {item['id']}: chord_utilization was replaced by chord_loads "
            "(axial_load, ipb_moment, opb_moment)"
        )
    if "chord_loads" not in item:
        raise ValueError(
            f"joint {item['id']}: chord_loads is required; state zeros if the chord carries no load"
        )
    result = joint_strength_uc(
        JointGeometry(**item["geometry"]),
        JointLoads(**item["loads"]),
        chord_fy=item["chord_fy"],
        chord_loads=ChordLoads(**item["chord_loads"]),
        brace_index=item.get("brace_index", 0),
        **{name: item[name] for name in _JOINT_OPTIONS if name in item},
    )
    return {
        "joint_id": item["id"],
        "status": "PASS" if result.passes else "FAIL",
        "joint_type": result.joint_type.value,
        "allowable_axial": result.allowable_axial,
        "allowable_ipb_moment": result.allowable_ipb_moment,
        "allowable_opb_moment": result.allowable_opb_moment,
        "unity_check": result.unity_check,
        "passes": result.passes,
        "details": dict(result.details),
        "inputs_not_used": _joint_inputs_not_used(item, result.details),
    }


# API RP 2A-WSD Sec. 4.3.1: the T/Y and X capacities depend on beta, gamma,
# theta and Fyc; the brace wall enters only through tau in the K-joint gap
# factor Qg, as does the gap (#5415).
_NOT_IN_TY_X = "not in the T/Y or X joint capacity; used only by the K-joint gap factor Qg"


def _joint_inputs_not_used(item: dict[str, Any], details: dict[str, Any]) -> list[dict[str, str]]:
    if details.get("Qg") is not None:
        return []
    geometry = item.get("geometry", {})
    where = f"joints[{item['id']}].geometry"
    unused = []
    if geometry.get("gap") is not None:
        unused.append({"input": f"{where}.gap", "reason": _NOT_IN_TY_X})
    if geometry.get("brace_wts"):
        index = item.get("brace_index", 0)
        unused.append({"input": f"{where}.brace_wts[{index}]", "reason": _NOT_IN_TY_X})
    return unused


def _write_csv(rows: list[dict[str, Any]], path: Path, fields: list[str]) -> None:
    path.parent.mkdir(parents=True, exist_ok=True)
    with path.open("w", newline="", encoding="utf-8") as stream:
        writer = csv.DictWriter(stream, fieldnames=fields)
        writer.writeheader()
        for row in rows:
            # A missing unity check reads "not evaluated", never an empty cell (#5438).
            writer.writerow({
                field: "not evaluated" if row[field] is None
                or (isinstance(row[field], float) and math.isnan(row[field]))
                else row[field]
                for field in fields
            })


class JacketChecksWorkflow:
    """Thin adapter over existing tubular member and joint check functions."""

    def router(self, cfg: dict[str, Any]) -> dict[str, Any]:
        workflow_cfg = cfg.get("jacket_checks", {})
        refuse_unknown_keys("jacket_checks", workflow_cfg, ("members", "joints", "output"))
        members = [_member_row(item) for item in workflow_cfg.get("members", [])]
        joints = [_joint_row(item) for item in workflow_cfg.get("joints", [])]
        statuses = {item["status"] for item in members + joints}
        if "FAIL" in statuses:
            overall = "FAIL"
        elif not statuses or statuses - {"PASS"}:
            # a member lacks an input, e.g. pressure; or nothing was checked:
            # an empty check list is not a PASS (#5438)
            overall = "NOT_EVALUATED"
        else:
            overall = "PASS"

        result = {
            "overall_status": overall,
            "members": members,
            "joints": joints,
        }
        cfg["jacket_checks"] = result
        self._write_outputs(cfg, workflow_cfg.get("output", {}), result)
        return cfg

    def _write_outputs(
        self,
        cfg: dict[str, Any],
        output_cfg: dict[str, str],
        result: dict[str, Any],
    ) -> None:
        # Same resolved path, case-only aliases and existing hard links are
        # all one file; refuse them before any output is opened.
        paths = [_resolve_path(cfg, output_cfg[key])
                 for key in ("summary_json", "members_csv", "joints_csv") if key in output_cfg]
        try:
            validate_output_paths(*paths)
        except ValueError as exc:
            raise ValueError("jacket output paths must be distinct") from exc
        outputs = cfg.setdefault("outputs", {})
        if "summary_json" in output_cfg:
            path = _resolve_path(cfg, output_cfg["summary_json"])
            path.parent.mkdir(parents=True, exist_ok=True)
            path.write_text(json.dumps(result, indent=2), encoding="utf-8")
            outputs["summary_json"] = str(path)
        if "members_csv" in output_cfg:
            path = _resolve_path(cfg, output_cfg["members_csv"])
            _write_csv(
                result["members"],
                path,
                ["member_id", "status", "governing_check", "governing_uc"],
            )
            outputs["members_csv"] = str(path)
        if "joints_csv" in output_cfg:
            path = _resolve_path(cfg, output_cfg["joints_csv"])
            _write_csv(
                result["joints"],
                path,
                ["joint_id", "status", "joint_type", "unity_check"],
            )
            outputs["joints_csv"] = str(path)
