# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Write a reference-data JSON for one B401 case from a config (issue #3274).

The output records a run id, the standard and edition, inputs and outputs with
units, each check status with its criterion, the source and its read date, and
the producing tool and commit. Engine results are read, never changed.
The producing commit is an explicit input; when it is not given, the current
``git rev-parse HEAD`` is used, else ``not established``.
"""

from __future__ import annotations

import argparse
from collections.abc import Mapping, Sequence
from copy import deepcopy
from decimal import Decimal
import json
from pathlib import Path
import subprocess
from typing import Any

import yaml

from digitalmodel.cathodic_protection.engine_adapter import (
    KEY_B401,
    run_cathodic_protection,
)
from digitalmodel.cathodic_protection.sensitivity import _number, _sweep_files

TOOL = "digitalmodel.cathodic_protection.reference_data"
DEMAND_KEYS = {
    "initial_demand": "initial_current_demand_A",
    "mean_demand": "mean_current_demand_A",
    "final_demand": "final_current_demand_A",
}


def _require(spec: Mapping[str, Any], key: str) -> Any:
    value = spec.get(key)
    if value in (None, "", [], {}):
        raise ValueError(f"reference config requires {key}")
    return value


def _commit() -> str:
    try:
        out = subprocess.run(
            ["git", "rev-parse", "HEAD"], capture_output=True, text=True, check=True,
            cwd=Path(__file__).resolve().parent,
        )
    except (OSError, subprocess.CalledProcessError):
        return "not established"
    return out.stdout.strip() or "not established"


class _ReferenceLoader(yaml.SafeLoader):
    """Keep the resolution of published YAML scalars, including trailing zeros."""

    def construct_mapping(self, node, deep=False):
        row = super().construct_mapping(node, deep=deep)
        if "printed" in row:
            _number(row["printed"], "printed", positive=True)
            token = next(value.value for key, value in node.value if key.value == "printed")
            row["half_digit"] = float(Decimal("0.5").scaleb(Decimal(token).as_tuple().exponent))
        return row


def _targets(evidence: Mapping[str, Any]) -> dict[str, Mapping[str, Any]]:
    targets = evidence.get("targets")
    if not isinstance(targets, list):
        raise ValueError("base input requires verification_evidence.targets")
    return {row["quantity"]: row for row in targets if isinstance(row, Mapping)}


def _target(targets: Mapping[str, Mapping[str, Any]], quantity: str) -> Mapping[str, Any]:
    if quantity not in targets:
        raise ValueError(f"published target {quantity} is not in the base input")
    return targets[quantity]


def _inputs(inputs: Mapping[str, Any], result: Mapping[str, Any]) -> list[dict[str, Any]]:
    env, anode = inputs["environment"], inputs["anode"]
    rows = [
        {"name": "design_life", "value": inputs["design_data"]["design_life"], "unit": "yr"},
        {"name": "seawater_temperature", "value": env["seawater_temperature_C"], "unit": "degC"},
        {"name": "seawater_resistivity", "value": env["seawater_resistivity_ohm_m"], "unit": "ohm.m"},
        {"name": "anode_material", "value": anode["material"], "unit": "-"},
        {"name": "anode_type", "value": anode["type"], "unit": "-"},
        {"name": "anode_net_mass", "value": anode["individual_anode_mass_kg"], "unit": "kg"},
        {"name": "anode_length", "value": anode["length_m"], "unit": "m"},
        {"name": "installed_anode_count", "value": anode["count"], "unit": "-"},
        {"name": "driving_voltage",
         "value": result["current_output_verification"]["driving_voltage_V"], "unit": "V"},
        {"name": "connected_current_allowance",
         "value": result["connected_current_allowance_A"], "unit": "A"},
    ]
    for zone in inputs["structure"]["zones"]:
        name = zone["zone"]
        rows.append({"name": f"area:{name}", "value": zone["area_m2"], "unit": "m2"})
        densities = zone.get("effective_current_density_A_m2")
        if isinstance(densities, Mapping):
            for phase in ("initial", "mean", "final"):
                rows.append({"name": f"current_density_{phase}:{name}",
                             "value": densities[phase], "unit": "A/m2"})
    return rows


def _compare(quantity: str, value: float, target: Mapping[str, Any]) -> dict[str, Any]:
    expected = "A" if quantity in DEMAND_KEYS else "-"
    if target.get("unit") != expected:
        raise ValueError(f"{quantity} requires unit {expected}")
    published = target["printed"]
    diff = value - published
    return {
        "quantity": quantity, "value": value, "unit": target["unit"],
        "published": published, "published_locator": target["locator"],
        "difference": round(diff, 3),
        "difference_percent": round(diff / published * 100, 3),
    }


def _potentials(geometry: Mapping[str, Any], monitoring: Mapping[str, Any]) -> list[dict[str, Any]]:
    days, deepest = monitoring.get("elapsed_days"), monitoring.get("deepest")
    if type(days) is not int or type(deepest) is not int or deepest < 1:
        raise ValueError("monitoring requires integer elapsed_days and deepest")
    criterion = _number(geometry.get("criterion_V"), "report_geometry.criterion_V")
    readings = [row for row in geometry.get("monitoring", []) if row.get("elapsed_days") == days]
    if len(readings) < deepest:
        raise ValueError(f"monitoring at {days} days has fewer than {deepest} levels")
    for row in readings:
        _number(row.get("elevation_m"), "elevation_m")
        _number(row.get("potential_V"), "potential_V")
    readings = sorted(readings, key=lambda row: row["elevation_m"])[:deepest]
    basis = geometry.get("criterion_source", "not established")
    rows = []
    for row in readings:
        margin = round(row["potential_V"] - criterion, 3)
        rows.append({
            "elevation_m": row["elevation_m"], "elapsed_days": days,
            "potential_V": row["potential_V"], "unit": "V vs Ag/AgCl",
            "approximate": bool(row.get("approximate", False)),
            "criterion_V": criterion,
            "criterion": (f"potential <= {criterion:.3f} V vs Ag/AgCl; {basis}"),
            "margin_V": margin,
            "check_status": "PASS" if row["potential_V"] <= criterion else "FAIL",
        })
    return rows


def build_reference(config: str | Path, *, commit: str | None = None) -> dict[str, Any]:
    """Return the reference-data mapping for the configured case."""
    spec, path = _sweep_files(config)
    with path.open(encoding="utf-8") as stream:
        base = yaml.load(stream, Loader=_ReferenceLoader)
    if not isinstance(base, dict):
        raise ValueError("base input must be a mapping")
    run_id = _require(spec, "run_id")
    demand_targets = _require(spec, "demand_targets")
    count_target = _require(spec, "count_target")
    monitoring = _require(spec, "monitoring")
    if not isinstance(demand_targets, list) or any(q not in DEMAND_KEYS for q in demand_targets):
        raise ValueError(f"demand_targets must be a list of {sorted(DEMAND_KEYS)}")
    if not isinstance(monitoring, Mapping):
        raise ValueError("monitoring must be a mapping")
    cfg = deepcopy(base)
    inputs = cfg.get("inputs", {})
    if inputs.get("calculation_type") != KEY_B401:
        raise ValueError("reference data requires DNV_RP_B401_offshore inputs")
    structure = inputs["structure"]
    evidence = structure.get("verification_evidence")
    geometry = structure.get("report_geometry")
    if not isinstance(evidence, Mapping) or not isinstance(geometry, Mapping):
        raise ValueError("base input requires verification_evidence and report_geometry")
    result = run_cathodic_protection(deepcopy(cfg))["results"]
    ver = result["current_output_verification"]
    targets = _targets(evidence)

    outputs = []
    for quantity in demand_targets:
        target = _target(targets, quantity)
        row = _compare(quantity, ver[DEMAND_KEYS[quantity]], target)
        tolerance = target["half_digit"]
        row["criterion"] = (f"|computed - published| <= {tolerance:g} A, half the printed "
                            "resolution; demand = sum(area x density) + connected allowance, "
                            "DNV-RP-B401 (2021) [4.4.1], Eq. (4.1)")
        row["check_status"] = "PASS" if abs(row["value"] - row["published"]) <= tolerance + 1e-9 else "FAIL"
        outputs.append(row)
    count = _compare("count_by_initial_current", ver["count_by_initial_current"],
                     _target(targets, count_target))
    count["difference"] = int(count["difference"])
    installed = inputs["anode"]["count"]
    count["criterion"] = (f"installed count {installed} >= count by initial current output, "
                          "DNV-RP-B401 (2021) [4.8.4], Eqs. (4.5)-(4.7)")
    count["check_status"] = "PASS" if ver["initial_meets_demand"] else "FAIL"
    outputs.append(count)
    outputs.append({"quantity": "required_net_mass", "unit": "kg",
                    "value": result["anode_requirements"]["total_mass_kg"]})
    outputs.append({"quantity": "anode_current_output_initial", "unit": "A",
                    "value": ver["anode_current_output_initial_A"]})

    status = result["status"]
    source = evidence["source"]
    return {
        "run_id": run_id,
        "case": spec.get("case", "not established"),
        "case_basis": spec.get("case_basis", "not established"),
        "standard": {"name": "DNV-RP-B401", "edition": result["edition"],
                     "label": result["standard"]},
        "base_input": Path(spec["base_input"]).name,
        "inputs": _inputs(inputs, result),
        "outputs": outputs,
        "potentials": _potentials(geometry, monitoring),
        "engine_status": {
            "result": status["result"], "governing_case": status["governing_case"],
            "checks": deepcopy(status["checks"]),
            "recommended_anode_count": ver["recommended_anode_count"],
        },
        "assumptions": evidence.get("assumptions", "not established"),
        "source": {key: source[key] for key in ("title", "url", "locator", "read_on")},
        "producing_tool": TOOL,
        "producing_commit": commit if commit is not None else _commit(),
    }


def main(argv: Sequence[str] | None = None) -> int:
    """Write the reference JSON to a file or standard output."""
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("config", type=Path)
    parser.add_argument("--output", type=Path)
    parser.add_argument("--commit", help="producing commit; default git HEAD")
    args = parser.parse_args(argv)
    if args.output:
        _, base = _sweep_files(args.config)
        for source in (args.config, base):
            if args.output.resolve() == source.resolve() or (
                args.output.exists() and args.output.samefile(source)
            ):
                raise ValueError("output must differ from config and base input")
    payload = json.dumps(build_reference(args.config, commit=args.commit),
                         indent=2, ensure_ascii=False, allow_nan=False) + "\n"
    if args.output:
        args.output.parent.mkdir(parents=True, exist_ok=True)
        args.output.write_text(payload, encoding="utf-8", newline="\n")
    else:
        print(payload, end="")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
