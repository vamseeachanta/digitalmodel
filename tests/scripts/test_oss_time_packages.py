"""Package timing script (scripts/oss_pilots/time_packages.py).

Timing values are machine-dependent and are not asserted. The tests assert that
each job reports agreement on the shared worked example and reports a missing
optional package as ``not installed`` instead of failing.
Fixture value: tests/fixtures/test_vectors/mooring_risers/mooring_catenary_solver.yaml
gives H = 671447.442408 N for the suspended line.
"""

import importlib.util
import sys
from pathlib import Path

import pytest

SCRIPT = Path(__file__).resolve().parents[2] / "scripts/oss_pilots/time_packages.py"


@pytest.fixture(scope="module")
def timing():
    spec = importlib.util.spec_from_file_location("_oss_time_packages", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    sys.modules[spec.name] = module
    spec.loader.exec_module(module)
    yield module
    sys.modules.pop(spec.name, None)


def _without(monkeypatch, timing, *names):
    real = timing._installed
    monkeypatch.setattr(timing, "_installed", lambda n: n not in names and real(n))


def test_catenary_repository_row_matches_fixture(timing, monkeypatch):
    _without(monkeypatch, timing, "moordyn", "moorpy")
    rows = [r for r in timing.job_catenary(1) if r["job"] == "catenary_suspended"]
    repo = next(r for r in rows if r["tool"] == "repository CatenarySolver")
    assert repo["H_N"] == pytest.approx(671447.442408, abs=5e-7)
    assert {r["status"] for r in rows if r is not repo} == {"not installed"}


def test_moorpy_matches_repository_catenary(timing, monkeypatch):
    pytest.importorskip("moorpy")
    _without(monkeypatch, timing, "moordyn")
    rows = timing.job_catenary(1)
    for job in ("catenary_suspended", "catenary_grounded"):
        by_tool = {r["tool"]: r for r in rows if r["job"] == job}
        ours = by_tool["repository CatenarySolver"]["H_N"]
        assert by_tool["MoorPy 1.3.0 catenary"]["H_N"] == pytest.approx(ours, rel=1e-6)


def test_missing_bem_packages_are_reported(timing, monkeypatch):
    _without(monkeypatch, timing, "capytaine")
    rows = timing.job_bem(1)
    assert rows[0]["status"].startswith("not installed")


def test_pnl_writer_keeps_panel_count(timing, tmp_path):
    pytest.importorskip("capytaine")
    mesh = timing._full_mesh()
    path = tmp_path / "HullMesh.pnl"
    timing._write_pnl(mesh, path)
    header = path.read_text(encoding="utf-8").splitlines()[3].split()
    assert [int(v) for v in header] == [1024, mesh.nb_vertices, 0, 0]
