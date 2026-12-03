# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Sweep the assumed three-leg reference rig through twelve storm headings.

With digitalmodel installed (or PYTHONPATH=src), run from the repository root:
    python -B examples/domains/geotechnical/jackup_storm_heading_sweep.py [OUTPUT.csv]

The CSV defaults to storm-heading-sweep.csv beside the reference inputs.
Factors are dimensionless. The console gives all intact thresholds for the
elevated storm acting toward the single leg at 0 degrees.
"""

import argparse
import csv
import json
from pathlib import Path

from digitalmodel.marine_ops.jackup_failure_sequence import JackupInputs
from jackup_what_breaks_first import CONDITIONAL, evaluate, intact_governing


DATA = Path(__file__).resolve().parents[2] / "data" / "jackup_failure_sequence"
# The reference chord reaches axial yield before its Euler buckling load.
LABELS = {"chord_buckling": "Chord yield", "spudcan_punch_through": "Punch-through",
          "overturning": "Overturning", "sliding": "Sliding"}


def print_elevated_thresholds(screen):
    limit = screen.sequence.load_factors[-1]
    print(f"Elevated storm at 0 deg, intact thresholds (load factor limit {limit:.3f})")
    for mode in screen.sequence.modes:
        if not mode.name.startswith(CONDITIONAL):
            factor = mode.first_failure_factor
            value = "Not reached" if factor is None else f"{factor:.3f}"
            print(f"{mode.name}: {value}")
    # Hull swell is evaluated only while the hull is in water.
    print("hull_swell: n/a")


def write_heading_sweep(output: Path) -> None:
    """Calculate both hull states from the saved reference-rig and soil inputs."""
    fixture = json.loads((DATA / "inputs.json").read_text(encoding="utf-8"))
    inputs = JackupInputs(**{name: item["value"] for name, item in fixture["inputs"].items()})
    soil = next(case for case in fixture["soil_cases"] if case["name"] == "stiff_over_soft/base")
    elevated_gap = fixture["air_gap_assumption"]["elevated_base_m"]
    rows = []
    for heading in range(0, 360, 30):
        row = {"heading_deg": heading}
        for state, gap in (("elevated", elevated_gap), ("in_water", 0.0)):
            screen = evaluate(soil, inputs, "storm", "all_legs", state, gap, heading_deg=heading)
            factors = {mode.name: mode.first_failure_factor for mode in screen.sequence.ordered}
            governing = intact_governing(screen)
            row[f"{state}_mode"] = " / ".join(LABELS[name] for name in governing)
            row[f"{state}_factor"] = f"{factors[governing[0]]:.3f}"
            if state == "elevated":
                row["elevated_punch_factor"] = f"{factors['spudcan_punch_through']:.3f}"
                row["elevated_chord_factor"] = f"{factors['chord_buckling']:.3f}"
                if heading == 0:
                    print_elevated_thresholds(screen)
        rows.append(row)

    with output.open("w", encoding="utf-8", newline="") as stream:
        writer = csv.DictWriter(stream, fieldnames=rows[0], lineterminator="\n")
        writer.writeheader()
        writer.writerows(rows)


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("output", type=Path, nargs="?", default=DATA / "storm-heading-sweep.csv")
    write_heading_sweep(parser.parse_args().output)
