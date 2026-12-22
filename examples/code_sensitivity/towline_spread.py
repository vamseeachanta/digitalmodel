"""Render the towline breaking-load comparison of one 60 t bollard pull; run from the repository root."""
from digitalmodel.code_sensitivity import code_sensitivity
from digitalmodel.code_sensitivity.report import write_report

# 60 t bollard pull, no dynamic amplification, candidate line of 140 t minimum breaking load.
CASE = dict(bollard_pull_t=60.0, selected_mbl_t=140.0)

if __name__ == "__main__":
    result = code_sensitivity("towline_mbl", CASE, "DNVGL-RU-SHIP Pt.5 Ch.10 (2020)")
    write_report(result, "docs/domains/marine_ops/towline-mbl-code-spread.html", revision="r1")
