"""Rerun the reference farm and publish shares and evidence, without prices.

Run from the repository root:
    python examples/wind_energy/cost_share_evidence.py
"""

import json
from pathlib import Path

from digitalmodel.wind_energy.wake_validation import lillgrund_errors
from digitalmodel.wind_energy.workflow import load_config, run


def report():
    cfg = load_config()
    reference = run(cfg)
    quantities = run(cfg, cost_basis="quantities")
    original = reference["cost"]["bottom_up_share"]
    expanded = quantities["cost"]["bottom_up_share"]
    rows = quantities["cost"]["input_evidence"]
    return {
        "cost_basis": "quantities",
        "reference_bottom_up_share": original,
        "bottom_up_share": expanded,
        "increase_percentage_points": 100 * (expanded - original),
        "criterion": "bottom_up_share > 0.29",
        "meets_share_criterion": expanded > 0.29,
        "qualification": quantities["cost"]["bottom_up_share_note"],
        "evidence_counts": {
            status: sum(row["status"] == status for row in rows)
            for status in ("public source cited", "not established")
        },
        "input_evidence": rows,
        "independent_wake_farm": "Lillgrund; constants retained from Horns Rev 1",
        "wake_error_basis": "RMS of normalized downstream turbine power error, 48 points",
        "wake_rms": {model: lillgrund_errors(model)["rms"] for model in ("gaussian", "jensen")},
    }


if __name__ == "__main__":
    target = Path(__file__).with_name("fixed_bottom_cost_share_evidence.json")
    target.write_text(json.dumps(report(), indent=2) + "\n", encoding="utf-8")
