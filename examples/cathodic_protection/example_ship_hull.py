# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Flush-mounted anodes on a synthetic hull for one drydock interval.

    python examples/cathodic_protection/example_ship_hull.py

The input is the repository's assumed rectangular hull (50 x 12 x 6 m, 1344 m2,
five years between drydockings). Every value in that file is marked ASSUMED. The
example sizes the anodes for the stated arrangement, then repeats the calculation
with the required number. Run it from a source checkout: the input file and the
citation records are under tests/.
"""

import copy
import json
from pathlib import Path

from digitalmodel.cathodic_protection.abs_ships import design_abs_ships

ROOT = Path(__file__).resolve().parents[2]
INPUT = ROOT / "tests/fixtures/cathodic_protection/workflow_inputs/synthetic_hull.json"
CITATIONS = ROOT / "tests/citations/fixtures"


def design():
    """Return the result for the stated count and for the required count."""
    inputs = json.loads(INPUT.read_text(encoding="utf-8"))["inputs"]
    stated = design_abs_ships(inputs, citation_repo_root=CITATIONS)
    layout = inputs["layout"]
    required = stated["anode_requirements"]["recommended_anode_count"]
    revised_inputs = copy.deepcopy(inputs)
    # Keep the same number per location and round the locations up.
    revised_inputs["layout"]["selected_locations"] = -(-required // layout["anodes_per_location"])
    return stated, design_abs_ships(revised_inputs, citation_repo_root=CITATIONS)


def main() -> None:
    print("Synthetic hull, 1344 m2 wetted area, five year drydock interval")
    for title, result in zip(("stated", "revised"), design()):
        need, demand = result["anode_requirements"], result["current_demand_A"]["totals"]
        output = result["anode_performance"]["current_output_A"]
        print(f"{title}: {need['selected_anode_count']} anodes of "
              f"{need['individual_mass_kg']:.1f} kg, {result['status']['result']}")
        print(f"  net mass needed {need['total_mass_kg']:.1f} kg ({need['mass_count']} anodes)")
        print(f"  final demand {demand['final']:.1f} A, final output {output['final_total']:.1f} A")
        print(f"  required count {need['recommended_anode_count']} "
              f"({result['status']['governing_case']} governs)")


if __name__ == "__main__":
    main()
