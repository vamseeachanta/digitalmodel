"""OpenCFD selection and execution without a host solver installation."""
import json
import os
from pathlib import Path
import subprocess

import pytest

from digitalmodel.solvers.openfoam_runtime import mesh_cells, resolve_openfoam
from digitalmodel.solvers.openfoam.runner import OpenFOAMRunner, OpenFOAMRunStatus

LIB = Path(__file__).resolve().parents[3] / "scripts/cfd/lib/cfd_chain.sh"


def load_shell():
    return subprocess.run(
        ["bash", "-euc", 'source "$1"; cfd_load_openfoam; '
         '[[ $- == *e* && $- == *u* ]]; echo "$WM_PROJECT_VERSION $WM_PROJECT_DIR"',
         "bash", str(LIB)], capture_output=True, text=True
    )


@pytest.mark.parametrize("requested", [None, "2506", "v2506", "openfoam2506"])
def test_shell_and_python_select_same_release(foam_install, monkeypatch, requested):
    root = foam_install.parent
    for name in ("openfoam2506", "openfoam9", "openfoam99999", "openfoam3006-dev"):
        (root / name / "etc").mkdir(parents=True)
        (root / name / "etc/bashrc").write_text(
            'export WM_PROJECT_DIR="$OPENFOAM_ROOT/openfoam2506" WM_PROJECT_VERSION=v2506\n'
        )
    (root / "openfoam3006").mkdir()  # incomplete installation
    monkeypatch.setenv("WM_PROJECT_VERSION", "v0000")
    if requested:
        monkeypatch.setenv("OPENFOAM_VERSION", requested)
    foam = resolve_openfoam()
    assert foam.root == (root / "openfoam2506" if requested else foam_install)
    assert foam.environment()["WM_PROJECT_VERSION"] == foam.version
    proc = load_shell()
    assert proc.returncode == 0, proc.stderr
    assert proc.stdout.strip() == f"{foam.version} {foam.root}"


@pytest.mark.parametrize("requested", ["9999", "../2606", "latest", "2606;false", "26"])
def test_bad_override_does_not_fall_back(foam_install, monkeypatch, requested):
    monkeypatch.setenv("OPENFOAM_VERSION", requested)
    with pytest.raises((FileNotFoundError, ValueError)):
        resolve_openfoam()
    assert load_shell().returncode != 0


def test_missing_installation(foam_install):
    (foam_install / "etc/bashrc").unlink()
    with pytest.raises(FileNotFoundError, match="etc/bashrc"):
        resolve_openfoam()
    assert load_shell().returncode != 0


def test_wrong_environment_rejected(foam_install):
    (foam_install / "etc/bashrc").write_text("export WM_PROJECT_VERSION=v0000\n")
    with pytest.raises(RuntimeError, match="mismatch"):
        resolve_openfoam().environment()
    assert load_shell().returncode != 0


def test_mesh_count_prefers_actual_mesh_to_background_grid(tmp_path):
    (tmp_path / "log.blockMesh").write_text("   nCells: 100")
    assert mesh_cells(tmp_path) == 100
    (tmp_path / "log.checkMesh").write_text("   cells: 900")
    assert mesh_cells(tmp_path) == 900
    owner = tmp_path / "constant/polyMesh/owner"
    owner.parent.mkdir(parents=True)
    owner.write_bytes(b'note "nPoints:42 nCells:999 nFaces:123";\n\xff')
    assert mesh_cells(tmp_path) == 999


def test_runner_uses_recorded_installation(foam_install, tmp_path):
    (foam_install / "bin").mkdir()
    for command in ("blockMesh", "interFoam", "foamToVTK"):
        exe = foam_install / "bin" / command
        exe.write_text('#!/bin/sh\necho "$WM_PROJECT_DIR"\necho End\n')
        exe.chmod(0o755)
    case = tmp_path / "case"
    for name in ("0", "system", "constant"):
        (case / name).mkdir(parents=True)
    (case / "system/controlDict").write_text("application interFoam;\n")
    before = os.environ.get("WM_PROJECT_DIR")
    result = OpenFOAMRunner().run(case)
    assert result.status == OpenFOAMRunStatus.COMPLETED
    record = json.loads((case / "run_manifest.json").read_text())
    assert record["openfoam_version"] == "v2606"
    assert record["openfoam_path"] == str(foam_install)
    assert record["runtime_s"] >= 0
    assert record["logical_cpus"] == os.cpu_count()
    assert result.metadata["openfoam_path"] == (case / "log.interFoam").read_text().splitlines()[0]
    assert os.environ.get("WM_PROJECT_DIR") == before
