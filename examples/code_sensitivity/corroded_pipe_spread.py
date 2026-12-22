"""Render the corroded-pipe allowable-pressure comparison of one defect; run from the repository root."""
from digitalmodel.code_sensitivity import code_sensitivity
from digitalmodel.code_sensitivity.report import write_report

# 508 x 12.7 mm L360 (X52) pipe, defect 5.08 mm deep (d/t 0.40) and 254 mm long, F = 0.72, MAOP 11.45 MPa.
CASE = dict(outside_diameter_mm=508.0, wall_thickness_mm=12.7, defect_depth_mm=5.08, defect_length_mm=254.0,
            smys_mpa=360.0, smts_mpa=460.0, maop_mpa=11.45)

if __name__ == "__main__":
    result = code_sensitivity("corroded_pipe_pressure", CASE, "ASME B31G (2012), original")
    write_report(result, "docs/domains/asset-integrity/corroded-pipe-code-spread.html", revision="r1")
