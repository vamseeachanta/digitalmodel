# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Check rendered arithmetic against the independent issue #3308 scenario."""

import os
from html.parser import HTMLParser
from pathlib import Path
import subprocess
import sys


ROOT = Path(__file__).resolve().parents[3]
BUILDER = (
    ROOT / "docs/reports/modules/offshore_resilience/build_worked_example.py"
)


class _Values(HTMLParser):
    """Read visible text from identified table cells."""

    def __init__(self):
        super().__init__()
        self.values = {}
        self.current = None

    def handle_starttag(self, tag, attrs):
        if tag == "td":
            self.current = dict(attrs).get("id")
            if self.current:
                self.values[self.current] = ""

    def handle_data(self, data):
        if self.current:
            self.values[self.current] += data

    def handle_endtag(self, tag):
        if tag == "td":
            self.current = None


def _build(output_dir, cwd):
    env = dict(os.environ, PYTHONPATH=str(ROOT / "src"))
    subprocess.run(
        [sys.executable, str(BUILDER), "--output-dir", str(output_dir)],
        cwd=cwd,
        env=env,
        check=True,
        capture_output=True,
        text=True,
    )
    return output_dir / "worked_example.html"


def test_cost_example_matches_hand_sum(tmp_path):
    """Issue #3308 inputs: (100 - 70) + 10 = 40; 40 / 100 = 0.4."""
    output_dir = tmp_path / "selected"
    page = _build(output_dir, tmp_path).read_text(encoding="utf-8")
    parsed = _Values()
    parsed.feed(page)

    # Independent hand calculation from the specified synthetic inputs;
    # no expected value is imported from the builder or production model.
    conventional, minimum, avoided = 100, 70, 10
    expected_net = (conventional - minimum) + avoided
    expected_fraction = expected_net / conventional
    assert expected_net == 40
    assert expected_fraction == 0.4
    assert parsed.values == {
        "conventional-cost": f"{conventional:.1f} currency units",
        "minimum-facility-cost": f"{minimum:.1f} currency units",
        "avoided-installation-cost": f"{avoided:.1f} currency units",
        "net-savings": f"{expected_net:.1f} currency units",
        "savings-fraction": f"{expected_fraction:.1f} dimensionless",
    }
    assert "(100.0 - 70.0) + 10.0 = 40.0 currency units" in page
    assert "40.0 / 100.0 = 0.4 dimensionless" in page
    assert "synthetic" in page.lower()
    assert "NOT_EVALUATED" in page
    assert "market estimates" in page
    assert "structural adequacy" in page
    assert page.index("Summary") < page.index("Revision history") < page.index("Inputs")
    assert sorted(path.relative_to(tmp_path).as_posix()
                  for path in tmp_path.rglob("*") if path.is_file()) == [
        "selected/worked_example.html"
    ]


def test_cost_example_rebuild_is_deterministic(tmp_path):
    """Both replacement and independent rebuilds retain identical HTML bytes."""
    first_dir = tmp_path / "first"
    second_dir = tmp_path / "second"
    first = _build(first_dir, tmp_path).read_bytes()
    assert _build(first_dir, tmp_path).read_bytes() == first
    assert _build(second_dir, tmp_path).read_bytes() == first
    assert sorted(path.relative_to(tmp_path).as_posix()
                  for path in tmp_path.rglob("*") if path.is_file()) == [
        "first/worked_example.html", "second/worked_example.html"
    ]
