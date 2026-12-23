"""Render the lift-point tension comparison of one 40 t lift; run from the repository root."""
from digitalmodel.code_sensitivity import code_sensitivity
from digitalmodel.code_sensitivity.report import write_report

# 40 t offshore lift on one lift point, DNV 2.7-3 class R60; net section 4000 mm2, yield 355 MPa.
CASE = dict(gross_mass_t=40.0, net_area_mm2=4000.0, yield_strength_mpa=355.0)

if __name__ == "__main__":
    result = code_sensitivity("lift_point_tension", CASE, "DNVGL-ST-N001 (2016-06)")
    write_report(result, "docs/domains/lifting/lift-point-tension-code-spread.html", revision="r1")
