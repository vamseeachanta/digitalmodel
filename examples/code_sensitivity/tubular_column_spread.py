"""Render the tubular column comparison of one jacket brace; run from the repository root."""
from digitalmodel.code_sensitivity import code_sensitivity
from digitalmodel.code_sensitivity.report import write_report

# 508 x 12.7 mm tube, KL = 15 m, fy = 345 MPa, 2500 kN unfactored axial force; EN 1993-1-1 curve a, 1.35, gamma_M1 1.0.
CASE = dict(outside_diameter_mm=508.0, wall_thickness_mm=12.7, effective_length_m=15.0, yield_strength_mpa=345.0,
            axial_force_kn=2500.0)

if __name__ == "__main__":
    result = code_sensitivity("tubular_column_compression", CASE, "API RP 2A-WSD (21st edition)")
    write_report(result, "docs/domains/structural/tubular-column-code-spread.html", revision="r1")
