"""Render the berth line working-limit comparison of one 80 t line; run from the repository root."""
from digitalmodel.code_sensitivity import code_sensitivity
from digitalmodel.code_sensitivity.report import write_report

# 80 t synthetic line, 300 kN steady tension, ship design MBL 640 kN, pretension 7.5 % of MBL.
CASE = dict(tension_kn=300.0, line_mbl_kn=784.5, ship_design_mbl_kn=640.0, pretension_percent_mbl=7.5)

if __name__ == "__main__":
    result = code_sensitivity("berth_line_limit", CASE, "OCIMF MEG4 (2018)")
    write_report(result, "docs/domains/mooring/line-limit-code-spread.html", revision="r2")
