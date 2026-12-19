# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Current demand and anode spacing of a synthetic 50 km buried pipeline.

    python examples/cathodic_protection/example_pipeline_cp.py

The line is 0.508 m in diameter with 2 % coating breakdown; all inputs are invented.
Three soil resistivities show the package's correction factor, (50 / resistivity)^0.3.
That factor and the bare-steel density of 10 mA/m2 are package screening values; take
project values from the governing standard and the soil survey. The anode count meets
current output and spacing only. Anode mass for the design life is NOT_EVALUATED.
"""

from digitalmodel.cathodic_protection.pipeline_cp import (
    PipelineCPInput, PipelineEnvironment, design_pipeline_cp,
)

RESISTIVITIES_OHM_M = (10.0, 50.0, 200.0)
ANODE_OUTPUT_A = 0.1


def design(resistivity_ohm_m: float):
    """Return the screening result for one soil resistivity."""
    return design_pipeline_cp(
        PipelineCPInput(
            outer_diameter_m=0.508, wall_thickness_m=0.0127, length_m=50_000.0,
            environment=PipelineEnvironment.BURIED_SOIL, coating_breakdown_factor=0.02,
            soil_resistivity_ohm_m=resistivity_ohm_m, design_life_years=25.0,
        ),
        anode_output_A=ANODE_OUTPUT_A,
    )


def main() -> None:
    results = [(rho, design(rho)) for rho in RESISTIVITIES_OHM_M]
    print(f"Synthetic 50 km buried pipeline, anode output {ANODE_OUTPUT_A} A each")
    print(f"External area: {results[0][1].total_surface_area_m2:.0f} m2")
    print(f"{'soil ohm-m':>10}{'factor':>9}{'demand A':>10}{'anodes':>8}{'spacing m':>11}")
    for rho, result in results:
        print(f"{rho:>10.0f}{result.soil_resistivity_correction_factor:>9.3f}"
              f"{result.current_demand_A:>10.2f}{result.number_of_anodes:>8d}"
              f"{result.anode_spacing_m:>11.1f}")
    print(f"Design-life charge check: {results[0][1].design_life_charge_check}")


if __name__ == "__main__":
    main()
