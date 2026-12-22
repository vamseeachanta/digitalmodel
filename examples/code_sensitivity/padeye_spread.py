"""Render the 40 t padeye calculation report (template r2); run from the repository root."""
from digitalmodel.code_sensitivity import code_sensitivity
from digitalmodel.code_sensitivity.report import write_report

CASE = dict(gross_mass_t=40.0, plate_thickness_mm=50.0, pin_diameter_mm=80.0,
            hole_diameter_mm=82.0, outer_radius_mm=100.0, yield_strength_mpa=355.0)

if __name__ == "__main__":
    result = code_sensitivity("lifting_padeye", CASE, "DNVGL-ST-N001 (2016-06)")
    write_report(result, "docs/domains/lifting/code-spread-40t.html", revision="r2")
