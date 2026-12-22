"""Render the bracelet anode mass comparison of one coated pipeline; run from the repository root."""
from digitalmodel.code_sensitivity import code_sensitivity
from digitalmodel.code_sensitivity.report import write_report

# 12 in pipeline, 10 km, three-layer FBE/PP with 4 % field joints, non-buried, fluid 60 degC, 25 years;
# 100 kg aluminium bracelets, 180 kg net mass provided.
CASE = dict(outer_diameter_m=0.3239, wall_thickness_m=0.0159, length_m=10_000.0, field_joint_area_fraction=0.04,
            fluid_temperature_c=60.0, design_life_years=25.0, bracelet_net_mass_kg=100.0, bracelet_length_m=0.5,
            bracelet_thickness_m=0.05, provided_net_mass_kg=180.0)

if __name__ == "__main__":
    result = code_sensitivity("bracelet_anode_mass", CASE, "DNV-RP-F103 (2010)")
    write_report(result, "docs/domains/cathodic_protection/bracelet-anode-code-spread.html", revision="r1")
