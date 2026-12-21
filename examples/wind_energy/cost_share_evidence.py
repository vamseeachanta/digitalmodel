"""Rerun the reference farm and record shares and evidence, without prices.

Run from the repository root:
    python examples/wind_energy/cost_share_evidence.py
"""

import json
from pathlib import Path

from digitalmodel.wind_energy.wake_validation import lillgrund_errors
from digitalmodel.wind_energy.workflow import load_config, run


def evidence_counts(rows):
    return {
        status: sum(row["status"] == status for row in rows)
        for status in ("public source cited", "not established")
    }


def report():
    cfg = load_config()
    original = run(cfg)["cost"]["bottom_up_share"]
    previous = run(cfg, cost_basis="quantities")["cost"]
    components = run(cfg, cost_basis="components")["cost"]
    expanded = components["bottom_up_share"]
    rows = components["input_evidence"]
    return {
        "cost_basis": "components",
        "reference_bottom_up_share": original,
        "quantities_bottom_up_share": previous["bottom_up_share"],
        "bottom_up_share": expanded,
        "increase_percentage_points": 100 * (expanded - original),
        "increase_over_quantities_percentage_points": 100 * (expanded - previous["bottom_up_share"]),
        "capital_change_from_quantities_pct": 100 * (components["total_usd"] / previous["total_usd"] - 1),
        "quantities_allowance_shares": {
            line["line"]: line["usd"] / previous["total_usd"]
            for line in sorted(previous["lines"], key=lambda x: -x["usd"])
            if line["basis"] == "allowance"
        },
        "component_quantities": components["component_quantities"],
        "criterion": "bottom_up_share > 0.29",
        "meets_share_criterion": expanded > 0.29,
        "qualification": components["bottom_up_share_note"],
        "scope": cfg["cost_bases"]["components"]["description"],
        "quantities_evidence_counts": evidence_counts(previous["input_evidence"]),
        "evidence_counts": evidence_counts(rows),
        "input_evidence": rows,
        "independent_wake_farm": "Lillgrund; constants retained from Horns Rev 1",
        "wake_error_basis": "RMS of normalized downstream turbine power error, 48 points",
        "wake_rms": {model: lillgrund_errors(model)["rms"] for model in ("gaussian", "jensen")},
    }


if __name__ == "__main__":
    target = Path(__file__).with_name("fixed_bottom_cost_share_evidence.json")
    target.write_text(json.dumps(report(), indent=2) + "\n", encoding="utf-8")
