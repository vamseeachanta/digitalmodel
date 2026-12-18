# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Compare 10, 12 and 14 inch pipe on a synthetic 50 km route.

    python examples/field_development/pipeline_capex.py [--rates my_rates.yml]

The route, pipe sizes, lay rates and default unit rates are invented. The output
shows how the model works; it is not a cost estimate.
"""

import argparse
from pathlib import Path

from digitalmodel.economics.pipeline_capex import (
    CATEGORIES, PipeCandidate, PipelineRates, PipelineRoute, compare_candidates, sensitivity,
)

RATES = Path(__file__).with_name("pipeline_capex_rates_illustrative.yml")
ROUTE = PipelineRoute(length_m=50_000.0, joint_length_m=12.2, weather_downtime=0.2,
                      shore_approaches=("hdd",), tie_in_ends=2)


def pipe(name, diameter, wall, concrete, vessel, lay_rate):
    """Build one X65 candidate with a 3 mm corrosion coating."""
    return PipeCandidate(name=name, grade="X65", outer_diameter_m=diameter,
                         wall_thickness_m=wall, steel_density_kg_m3=7850.0,
                         corrosion_coating_thickness_m=0.003, concrete_thickness_m=concrete,
                         vessel=vessel, lay_rate_m_per_day=lay_rate)


CANDIDATES = [
    pipe("10 inch", 0.2731, 0.0127, 0.0, "small_spread", 3000.0),
    pipe("12 inch", 0.3239, 0.0143, 0.0, "small_spread", 2500.0),
    pipe("14 inch", 0.3556, 0.0159, 0.04, "large_spread", 2500.0),
]


def main(argv=None) -> None:
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("--rates", type=Path, default=RATES)
    rates = PipelineRates.from_yaml(parser.parse_args(argv).rates)
    results = compare_candidates(CANDIDATES, ROUTE, rates)
    print(f"Rates: {rates.basis}. {rates.provenance}")
    print(f"{'million ' + rates.currency:<20}" + "".join(f"{r.name:>10}" for r in results))
    for category in CATEGORIES:
        print(f"{category:<20}" + "".join(f"{r.costs[category] / 1e6:>10.2f}" for r in results))
    print(f"{'total':<20}" + "".join(f"{r.total / 1e6:>10.2f}" for r in results))
    print(f"{'total per km':<20}" + "".join(f"{r.cost_per_km / 1e6:>10.3f}" for r in results))
    print("\n12 inch, wall thickness against total")
    for wall, result in sensitivity(CANDIDATES[1], ROUTE, rates, "wall_thickness_m",
                                    [0.0111, 0.0143, 0.0175]):
        print(f"{wall * 1000:>8.1f} mm {result.total / 1e6:>10.2f}")


if __name__ == "__main__":
    main()
