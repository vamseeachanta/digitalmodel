# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Multi-zone sacrificial anode screening of a synthetic jacket in temperate water.

    python examples/cathodic_protection/example_offshore_jacket.py

The areas, depths, coating factor, anode size and resistivity below are invented
round numbers, not a real platform. Current densities and the driving voltage come
from the DNV-RP-B401 (2021) tables already held in the package; the citations are
printed with the result. The count covers mass, initial output and final output.
It is a screening result: it does not check anode spacing, shielding, drainage to
wells, or the end-of-life potential at any point of the structure.
"""

from digitalmodel.cathodic_protection.b401_tables import (
    AnodeEnvironment, AnodeMaterial, anode_capacity,
)
from digitalmodel.cathodic_protection.marine_structure_cp import (
    ClimateRegion, ExposureZone, StructuralZone,
    anode_distribution, marine_structure_current_demand,
)

EDITION = "2021"
CLIMATE = ClimateRegion.TEMPERATE
ZONES = [
    StructuralZone(zone_name="upper bracing, coated", exposure_zone=ExposureZone.SUBMERGED,
                   surface_area_m2=1500.0, depth_m=15.0, coating_breakdown_factor=0.2),
    StructuralZone(zone_name="lower bracing, bare", exposure_zone=ExposureZone.SUBMERGED,
                   surface_area_m2=3000.0, depth_m=60.0),
    StructuralZone(zone_name="piles below mudline, bare", exposure_zone=ExposureZone.BURIED_MUDLINE,
                   surface_area_m2=2500.0, depth_m=80.0),
]


def design():
    """Return the demand and count result, and the anodes per zone."""
    result = marine_structure_current_demand(
        ZONES, climate_region=CLIMATE, design_life_years=25.0,
        anode_net_mass_kg=200.0, anode_length_m=2.5, utilization_factor=0.90,
        anode_capacity_Ah_kg=anode_capacity(
            AnodeMaterial.ALUMINIUM, AnodeEnvironment.SEAWATER, EDITION).value,
        seawater_resistivity_ohm_m=0.30, edition=EDITION,
    )
    per_zone = anode_distribution(
        ZONES, result.number_of_anodes, climate_region=CLIMATE, edition=EDITION)
    return result, per_zone


def main() -> None:
    result, per_zone = design()
    print("Synthetic jacket, 25 year design life")
    print(f"{'zone':<28}{'area m2':>9}{'initial A':>11}{'mean A':>9}{'final A':>9}{'anodes':>8}")
    for zone in result.zone_details:
        print(f"{zone['zone_name']:<28}{zone['surface_area_m2']:>9.0f}"
              f"{zone['initial_current_A']:>11.1f}{zone['mean_current_A']:>9.1f}"
              f"{zone['final_current_A']:>9.1f}{per_zone[zone['zone_name']]:>8d}")
    print(f"Net anode mass required: {result.total_anode_mass_kg:.0f} kg")
    print(f"Anodes by mass / initial / final output: {result.number_of_anodes_mass} / "
          f"{result.number_of_anodes_initial} / {result.number_of_anodes_final}")
    print(f"Anodes required: {result.number_of_anodes} ({result.governing_case} governs)")
    print("Sources: " + "; ".join(result.citations))


if __name__ == "__main__":
    main()
