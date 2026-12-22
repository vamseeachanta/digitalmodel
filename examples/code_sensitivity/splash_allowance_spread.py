"""Render the splash-zone corrosion allowance comparison of one 25-year structure; run from the repository root."""
from digitalmodel.code_sensitivity import code_sensitivity
from digitalmodel.code_sensitivity.report import write_report

# Carbon-steel structure in the splash zone, 25-year design life, thin coating, 10 mm allowance provided.
CASE = dict(design_life_yr=25.0, provided_allowance_mm=10.0)

if __name__ == "__main__":
    result = code_sensitivity("splash_corrosion_allowance", CASE, "NORSOK M-001 Rev. 4 (2004)")
    write_report(result, "docs/domains/corrosion/splash-allowance-code-spread.html", revision="r1")
