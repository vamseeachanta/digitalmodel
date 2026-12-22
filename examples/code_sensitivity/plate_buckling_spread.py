"""Render the plate buckling comparison of one unstiffened plate; run from the repository root."""
from digitalmodel.code_sensitivity import code_sensitivity
from digitalmodel.code_sensitivity.report import write_report

# Simply supported plate 800 x 15 mm, yield 355 MPa, 200 MPa longitudinal compression, material factor 1.15.
CASE = dict(breadth_mm=800.0, thickness_mm=15.0, yield_strength_mpa=355.0, applied_stress_mpa=200.0)

if __name__ == "__main__":
    result = code_sensitivity("plate_longitudinal_buckling", CASE, "DNV-RP-C201")
    write_report(result, "docs/domains/plate-buckling/plate-longitudinal-code-spread.html", revision="r1")
