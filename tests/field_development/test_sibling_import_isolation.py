# ABOUTME: Tests that borrow the neighbouring worldenergydata checkout leave no import behind.
# ABOUTME: PRO-163 (#5484): test_economics.py imported it at collection, and test_api failed after it.
"""Import isolation of the tests that use ``../worldenergydata``."""

from __future__ import annotations

import json
import os
import subprocess
import sys
from pathlib import Path

import pytest

from tests.field_development.sibling_repos import WORLDENERGYDATA_ROOT, sibling_on_path

REPO = Path(__file__).resolve().parents[2]

PROBE = '''
import json, os, sys

def pytest_sessionfinish(session):
    roots = ("worldenergydata", "subseaiq")
    modules = sorted(n for n in sys.modules
                     if any(n == r or n.startswith(r + ".") for r in roots))
    paths = [p for p in sys.path if "worldenergydata" in p]
    with open(os.environ["SIBLING_PROBE_OUT"], "w") as fh:
        json.dump({"modules": modules, "paths": paths}, fh)
'''


def test_sibling_on_path_restores_path_and_modules(tmp_path):
    package = tmp_path / "sibling_probe_pkg_5484"
    package.mkdir()
    (package / "__init__.py").write_text("VALUE = 1\n")
    path_before = list(sys.path)
    with sibling_on_path(tmp_path) as exists:
        assert exists
        import sibling_probe_pkg_5484

        assert sibling_probe_pkg_5484.VALUE == 1
    assert sys.path == path_before
    assert "sibling_probe_pkg_5484" not in sys.modules


def test_sibling_on_path_missing_checkout_changes_nothing(tmp_path):
    path_before = list(sys.path)
    with sibling_on_path(tmp_path / "absent") as exists:
        assert not exists
        assert sys.path == path_before
    assert sys.path == path_before


@pytest.mark.skipif(
    not WORLDENERGYDATA_ROOT.exists(),
    reason="no neighbouring worldenergydata checkout: nothing can leak",
)
def test_economics_and_benchmarks_leave_no_worldenergydata_import(tmp_path):
    (tmp_path / "sibling_leak_probe.py").write_text(PROBE)
    out = tmp_path / "probe.json"
    env = dict(os.environ, SIBLING_PROBE_OUT=str(out),
               PYTHONPATH=os.pathsep.join(filter(None, [str(tmp_path),
                                                         os.environ.get("PYTHONPATH")])))
    run = subprocess.run(
        [sys.executable, "-m", "pytest", "-q", "-p", "no:cacheprovider",
         "-p", "sibling_leak_probe",
         "tests/field_development/test_economics.py",
         "tests/field_development/test_benchmarks.py"],
        cwd=REPO, env=env, capture_output=True, text=True, timeout=600,
    )
    assert out.exists(), run.stdout[-3000:] + run.stderr[-3000:]
    probe = json.loads(out.read_text())
    assert probe == {"modules": [], "paths": []}, probe
