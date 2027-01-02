"""Check the engineering claims and CLI behavior of the published reports."""
import json
import math
import re
import subprocess
import sys
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
REPORTS = ROOT / "docs/reports/modules"


def page(module):
    return (REPORTS / module / "index.html").read_text(encoding="utf-8")


def test_catenary_sources():
    from digitalmodel.marine_ops.marine_analysis.catenary.multi_segment import SOURCE

    for text in (SOURCE, page("marine_engineering")):
        assert "2-35" in text and "2-37" in text and "2-38" in text
        assert "Sec. 2.2 (assumed)" in text


def test_h3_tolerance_covers_delivered_l3():
    data = json.loads((REPORTS / "marine_engineering/results.json").read_text(encoding="utf-8"))
    row = next(r for r in data["intact"]["lines"] if r["line"] == "L3")
    tension = math.hypot(row["H"], 1500 * (1000 - row["grounded"]))
    assert math.isclose(tension, row["T"], rel_tol=1e-8)
    assert "H3 identities at 1e-6 and 1e-8" in page("marine_engineering")


def test_inline_svg_scope():
    text = page("process_diagrams")
    assert "inline SVG fragments" in text and "standalone SVG" not in text


def test_empty_output_dir_preserves_readme(tmp_path):
    readme = tmp_path / "README.md"
    readme.write_text("keep")
    script = ROOT / "scripts/reports/build_process_diagrams_module_report.py"
    proc = subprocess.run([sys.executable, str(script), "--scratch", str(tmp_path), "--output-dir", ""],
                          cwd=tmp_path, capture_output=True, text=True)
    assert readme.read_text() == "keep"
    assert proc.returncode == 2 and "--output-dir" in proc.stderr


def test_ovality_fraction_input_route():
    text = page("ovality")
    assert "selected route" in text and "max_OD: null" in text and "min_OD: null" in text


def test_harmonic_workbook_attribution():
    text = page("ovality")
    assert "workbook [P]" in text and "page 48 is unverified" in text


def test_density_applies_to_every_load():
    text = page("current_loads")
    assert "Profile and Cd clause status" in text
    assert "All calculated loads assume a sea water density of 1025 kg/m³ (to verify)" in text


def test_current_dnv_sources_and_applicability():
    text = page("current_loads")
    for locator in ("Table F-1", "6.7.1.5", "4.1.4.1"):
        assert re.search(re.escape(locator) + r"[^<]*confirmed</td>", text)
    assert "Re &gt; 1e6 for DNV-RP-C205 Sec. 6.7.1.5 (confirmed)" in text
    assert "assumed 1e6" not in text
    assert "assumed pending source verification" not in text
    assert "840336" in text and "Cd applicable at this Re" in text
    assert "sub-critical" not in text


def test_current_dnv_rows_match_register():
    from digitalmodel.current_loads import reference_bases

    rows = re.findall(r"<tr><td>DNV-RP-C205</td>(.*?)</tr>", page("current_loads"))
    bases = [b for b in reference_bases() if b.code == "DNV-RP-C205"]
    assert len(rows) == len(bases) == 4
    for row, basis in zip(rows, bases, strict=True):
        assert row.endswith(f"<td>{', '.join(basis.statuses())}</td>")


def test_current_no_load_row_aligns_status():
    row = page("current_loads").split("<tr><td>API RP 2SK</td>")[1].split("</tr>")[0]
    assert row.count("<td>") == 8 and row.endswith("<td>to verify</td>")


def test_power_curve_near_bed():
    points = re.findall(r'<polyline points="([^"]+)"', page("current_loads"))[1]
    xy = [tuple(map(float, pair.split(","))) for pair in points.split()]
    # The plot uses 400 px per m/s and 2 px per metre of depth.
    x = next(x for x, y in xy if y == 20 + 2 * 99)
    assert (x - 80) / 400 == pytest.approx(0.01 ** (1 / 7), abs=0.00013)


def test_current_domain_uses_register_locators():
    text = (ROOT / "docs/domains/current/README.md").read_text(encoding="utf-8")
    assert "Sec. 4.1.4 (profile, confirmed)" in text
    assert "confirmed, to verify" not in text
    assert "19901-1:2015 cl. 9.3 and 9.4" in text
    assert "Sec. 3.5 (to verify)" in text


def test_report_names_sum_precision():
    assert "tidal-plus-wind sum to 12 significant figures" in page("current_loads")
