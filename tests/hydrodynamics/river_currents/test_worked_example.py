# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Read the rendered example against an independent hand calculation.

Synthetic basis: H=4 m, surface speed=2 m/s, exponent_m=1. Substitution
gives u(z)=z/(2 s), hence speeds (0, 1, 2) m/s at heights (0, 2, 4) m.
The triangle integral is (4 m)*(2 m/s)/2 = 4 m^2/s; dividing by 4 m
gives 1 m/s. These expectations do not use either production helper.
"""

import os
from pathlib import Path
import subprocess
import sys
import xml.etree.ElementTree as ET


ROOT = Path(__file__).resolve().parents[3]
BUILDER = ROOT / "docs/reports/modules/river_currents/build_worked_example.py"


def _run_example(workdir, output):
    env = dict(os.environ, PYTHONPATH=str(ROOT / "src"),
               PYTHONDONTWRITEBYTECODE="1")
    subprocess.run(
        [sys.executable, str(BUILDER), "--output-dir", str(output)],
        cwd=workdir, env=env, check=True, capture_output=True, text=True,
    )
    return output / "worked_example.html"


def _text(page, element_id):
    element = page.find(f".//*[@id='{element_id}']")
    assert element is not None, element_id
    return "".join(element.itertext())


def test_river_example_matches_linear_profile_integral(tmp_path):
    """Compare subprocess HTML numbers and units with the triangle above."""
    output = tmp_path / "rendered"
    report = _run_example(tmp_path, output)
    page = ET.parse(report).getroot()
    assert _text(page, "total-depth") == "4.0 m"
    assert _text(page, "surface-speed") == "2.0 m/s"
    assert _text(page, "exponent-m") == "1.0 (dimensionless)"
    rows = page.findall(".//table[@id='profile']/tbody/tr")
    values = [tuple(cell.text for cell in row) for row in rows]
    assert values == [
        ("0.0", "m", "0.0", "m/s"),
        ("2.0", "m", "1.0", "m/s"),
        ("4.0", "m", "2.0", "m/s"),
    ]
    assert float(_text(page, "triangle-integral")) == 4.0
    assert _text(page, "triangle-integral-unit") == "m^2/s"
    assert float(_text(page, "hand-mean")) == 1.0
    assert _text(page, "hand-mean-unit") == "m/s"
    assert float(_text(page, "helper-mean")) == 1.0
    assert _text(page, "helper-mean-unit") == "m/s"
    text = " ".join(page.itertext())
    assert "mathematical demonstration" in text
    assert "not a measured river" in text
    assert "u(z) = z / (2 s)" in text
    for scope in ("Bank effects", "Force calibration", "Extreme-value fitting"):
        assert f"{scope}: NOT_EVALUATED" in text
    sections = [node.text for node in page.findall("./body/section/h2")]
    assert sections[:2] == ["Summary", "Revision history"]
    assert list(tmp_path.iterdir()) == [output]
    assert list(output.iterdir()) == [report]


def test_river_example_rebuild_is_deterministic(tmp_path):
    """Rebuild in place and elsewhere; importing must produce no output."""
    env = dict(os.environ, PYTHONPATH=str(ROOT / "src"),
               PYTHONDONTWRITEBYTECODE="1")
    subprocess.run(
        [sys.executable, "-c", "import runpy, sys; runpy.run_path(sys.argv[1])",
         str(BUILDER)],
        cwd=tmp_path, env=env, check=True, capture_output=True, text=True,
    )
    assert list(tmp_path.iterdir()) == []
    output = tmp_path / "rendered"
    expected = _run_example(tmp_path, output).read_bytes()
    assert _run_example(tmp_path, output).read_bytes() == expected
    alternate = tmp_path / "elsewhere"
    assert _run_example(tmp_path, alternate).read_bytes() == expected
    assert set(tmp_path.iterdir()) == {output, alternate}
    assert sorted(p.name for p in output.iterdir()) == ["worked_example.html"]
    assert sorted(p.name for p in alternate.iterdir()) == ["worked_example.html"]
