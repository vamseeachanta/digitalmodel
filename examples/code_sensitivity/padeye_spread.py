"""Render the 40 t padeye calculation report (template r5); run from the repository root.

r3 added the dimensioned sketch on page 1 and the linear FEA on page 2. r4 adds the elastic-plastic
limit load (the FEA capacity), the code-spread bar chart, the load-displacement curve and the
contour with the check lines. r5 prints every computed value to at most 4 significant figures
(the ecosystem number style) and never rounds a ratio onto 1. The FEA values come from ``docs/domains/lifting/padeye-fea/results.json``
and ``contour.png``, written by ``padeye_fea_run.py``.
"""
import json
from pathlib import Path

from digitalmodel.code_sensitivity import code_sensitivity
from digitalmodel.code_sensitivity.padeye_fea import IMPROVEMENTS, report_parts
from digitalmodel.code_sensitivity.report import write_report

FEA_DIR = Path(__file__).resolve().parents[2] / "docs/domains/lifting/padeye-fea"
CASE = dict(gross_mass_t=40.0, plate_thickness_mm=50.0, pin_diameter_mm=80.0,
            hole_diameter_mm=82.0, outer_radius_mm=100.0, yield_strength_mpa=355.0)
REVISION = "r5"

if __name__ == "__main__":
    result = code_sensitivity("lifting_padeye", CASE, "DNVGL-ST-N001 (2016-06)")
    results = json.loads((FEA_DIR / "results.json").read_text(encoding="utf-8"))
    parts = report_parts(results, result, (FEA_DIR / "contour.png").read_bytes())
    write_report(result, "docs/domains/lifting/code-spread-40t.html", revision=REVISION,
                 improvements=IMPROVEMENTS, **parts)
