"""Offline #1173 checks. No OpenFOAM program or MPI process is launched."""

import hashlib
import json
import os
import re
import subprocess
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.solvers.openfoam.validation import resistance_chain as chain
from digitalmodel.solvers.openfoam_runtime import resolve_openfoam
from scripts.reusable import run_chain

ROOT = Path(__file__).resolve().parents[2]


def inventory(case):
    hashes = {
        path.relative_to(case).as_posix(): hashlib.sha256(path.read_bytes()).hexdigest()
        for path in case.rglob("*")
        if path.is_file() and path.name != "SHA256SUMS"
    }
    assert (case / "SHA256SUMS").read_text().splitlines() == [
        f"{hashes[name]}  {name}" for name in sorted(hashes)
    ]
    plan = json.loads((case / "plan.json").read_text())
    assert plan["ranks"] == 8 and 0 < plan["disk_gb"] <= 15
    assert 50000 <= plan["expected_cells"] <= 1000000
    control = (case / "system/controlDict").read_text()
    assert f"endTime         {plan['steps']};" in control
    assert "patches         (hull);" in control
    assert "writeInterval   2000;" in control
    assert "fields (p_rgh k omega);" in control
    decomp = (case / "system/decomposeParDict").read_text()
    assert "numberOfSubdomains 8;" in decomp and "(2 2 2)" in decomp
    hashes.pop("plan.json")
    return hashes


def test_public_case_chain(tmp_path, monkeypatch):
    monkeypatch.setenv("OPENFOAM_VERSION", "2606")
    try:
        tutorials = resolve_openfoam().root / "tutorials"
    except FileNotFoundError:
        pytest.skip("integration check uses installed public v2606 tutorial inputs")
    root = tmp_path / "cases"
    run_chain.build(root, tutorials)
    cases = ("V1", "V2", "V2D", "V3", "V4", "V5", "CONTROL")
    inputs = {name: inventory(root / name) for name in cases}
    expected = run_chain.dtc.ARCHIVE / "chain-inputs.sha256"
    assert expected.read_text().splitlines() == [
        line.replace("  ", f"  {name}/", 1)
        for name in sorted(cases)
        for line in (root / name / "SHA256SUMS").read_text().splitlines()
    ]

    def changes(left, right):
        a, b = inputs[left], inputs[right]
        return {path for path in a.keys() | b.keys() if a.get(path) != b.get(path)}

    assert changes("V1", "V2") == {"0.orig/U", "constant/transportProperties"}
    assert changes("V2", "V2D") == {chain.SURFACE}
    assert changes("V2D", "V3") == {
        "system/blockMeshDict",
        "system/snappyHexMeshDict",
        "system/refineMeshDict",
        *(f"system/topoSetDict.{i}" for i in range(1, 7)),
    }
    assert changes("V3", "V4") == {
        "system/blockMeshDict",
        "system/meshQualityDict",
        "system/snappyHexMeshDict",
        "system/surfaceFeatureExtractDict",
    }
    assert changes("V4", "V5") == {"system/controlDict", "constant/g", "0.orig/nut"}
    assert changes("V5", "CONTROL") == {chain.SURFACE}
    # #9294 retained the same STL digest for snappy L and fitted block L.
    assert (
        inputs["V5"][chain.SURFACE]
        == "8e3965081ceb38e80c7813f8275c49f2c6db9735831e5921ac734c4e0d3e2d41"
    )
    shallow, full, dtc = [
        chain.read_surface(root / name / chain.SURFACE)
        for name in ("V1", "V5", "CONTROL")
    ]
    assert len(dtc) == 116062 and len(full) == 47970
    assert np.ptp(dtc[:, :, 0]) == pytest.approx(7.69)
    assert np.ptp(full[:, :, 1]) == pytest.approx(1.01901856)
    np.testing.assert_array_equal(shallow[:, :, :2], full[:, :, :2])
    np.testing.assert_allclose(shallow[:, :, 2] - full[:, :, 2], 0.044603147396)
    assert 0.298993 - full[:, :, 2].min() == pytest.approx(0.341788288)
    with pytest.raises(FileExistsError):
        run_chain.build(root, tutorials)


def test_grid_and_operating_point(tmp_path):
    # Only the three tutorial overrides need stand-ins for a portable build.
    tutorial = tmp_path / "tutorial"
    for rel in ("system/meshQualityDict", "system/controlDict", "0.orig/nut"):
        path = tutorial / rel
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text("tutorial")
    for name in chain.CASES:
        chain.dictionaries(tmp_path / name, tutorial, "{}")

    def field(case, path):
        return (tmp_path / case / path).read_text()

    # el Moctar Table 1, Tokyo 2005 and the v2606 tutorial.
    scale = 7.2786 / 5.976
    for name, speed, nu in (
        ("V1", 1.668 * scale**0.5, 1.09e-6 * scale**1.5),
        ("V2", 2.1962, 1.141804e-6),
    ):
        u = field(name, "0.orig/U")
        assert f"Umean {speed:.12g};" in u and f"mUmean -{speed:.12g};" in u
        text = field(name, "constant/transportProperties")
        assert float(re.search(r"nu\s+(\S+);", text)[1]) == pytest.approx(nu)
    assert "0.227132658635" in field("V1", "system/blockMeshDict")
    for i, (low, high) in enumerate(chain.ship.DTC_DOMAIN["boxes"], 1):
        box = field("V1", f"system/topoSetDict.{i}")
        coords = re.search(r"box\s+\((.*?)\) \((.*?)\);", box)
        for token, corner in zip(coords.groups(), (low, high)):
            x, y, z = map(float, token.split())
            assert (x, y, z - 0.298993) == pytest.approx(
                (corner[0] * scale, corner[1] * scale, (corner[2] - 0.244) * scale)
            )
    for name in ("V3", "V4", "V5", "CONTROL"):
        block = field(name, "system/blockMeshDict")
        assert "(80 21 32)" in block and "(0.48 8 1) (0.18 3 1)" in block
        assert "scale 1.225382011647025;" in block
        assert ("hull { type wall;" in block) == (name != "V3")
    snappy = field("V3", "system/snappyHexMeshDict")
    assert "nSurfaceLayers 3;" in snappy
    # Desk fault 1: off the y = 0 symmetry plane, inside the graded block
    # (x -26..16, y -19..0, z -16..4 times the overall-length scale) and
    # beside and below the placed hull (half beam 0.51 m, keel z -0.0428 m).
    point = re.search(r"locationInMesh\s+\((.*?)\);", snappy)[1]
    x, y, z = map(float, point.split())
    hull_scale = 1.225382011647025
    assert (x, y, z) == (-0.857767, -2.1, -1.3)
    assert -19 * hull_scale < y < -0.51 and -16 * hull_scale < z < -0.0428
    assert -26 * hull_scale < x < 16 * hull_scale
    assert "nutkWallFunction;" in field("V5", "0.orig/nut")
    assert "rho             rho;" in field("V5", "system/controlDict")
    assert "-9.80665" in field("V5", "constant/g")


def test_one_line_readback(tmp_path):
    case = tmp_path / "V4"
    post = case / "postProcessing"
    for obj in ("forces", "residuals", "yPlus"):
        (post / obj / "0").mkdir(parents=True)
    (post / "forces/0/force.dat").write_text(
        "# "
        + run_chain.dtc.COLUMNS
        + "\n"
        + "".join(
            f"{i} -{v + 3} 0 0 -3 0 0 -{v} 0 0\n"
            for i in range(1, 4001)
            for v in [7 if i <= 1600 else 8 if i <= 2000 else 9]
        )
    )
    path = post / "residuals/0/solverInfo.dat"
    path.write_text(
        "# Time p_rgh_initial p_rgh_final omega_initial k_initial\n"
        + "".join(
            f"{i} {0.3 if i == 1901 else 0.1} 0 0.2 0.4\n" for i in range(1, 4001)
        )
    )
    yplus = post / "yPlus/0/yPlus.dat"
    yplus.write_text(
        "# Time patch min max average\n2000 hull 3 900 50\n4000 hull 1 34 22\n"
    )
    assert run_chain.summary(case, 4000) == (
        "V4 step=2000 R_N=22.000000 pressure_N=6.000000 viscous_N=16.000000 "
        "drift_pct=10.000000 p_rgh_peak=0.3 k_peak=0.4 omega_peak=0.2 yplus_mean=50 "
        "step=4000 R_N=24.000000 pressure_N=6.000000 viscous_N=18.000000 "
        "drift_pct=0.000000 p_rgh_peak=0.1 k_peak=0.4 omega_peak=0.2 yplus_mean=22"
    )
    with pytest.raises(ValueError, match="hull y"):
        run_chain.hull_yplus(yplus, 3999)
    path.write_text(path.read_text().replace("1901 0.3", "1901"))
    with pytest.raises(ValueError, match="row width"):
        run_chain.summary(case, 4000)


LIB = ROOT / "scripts/cfd/lib/cfd_chain.sh"
MESH_CHECK = run_chain.dtc.ARCHIVE / "mesh-check.txt"


def excerpt(name):
    """The lines under one '# name' heading of the retained baseline record."""
    lines, keep = [], False
    for line in MESH_CHECK.read_text().splitlines():
        if line.startswith("# "):
            keep = line == f"# {name}"
        elif keep:
            lines.append(line)
    return "\n".join(lines) + "\n"


def verdict(tmp_path, checkmesh, snappy=None):
    log = tmp_path / "log.checkMesh"
    log.write_text(checkmesh)
    args = [str(log)]
    if snappy is not None:
        (tmp_path / "log.snappyHexMesh").write_text(snappy)
        args.append(str(tmp_path / "log.snappyHexMesh"))
    result = subprocess.run(
        ["bash", "-c", '. "$0" && cfd_mesh_verdict "$@"', LIB, *args],
        capture_output=True,
        text=True,
    )
    return result.returncode, result.stdout.split()[0]


def test_one_mesh_rule_for_baseline_and_chain(tmp_path):
    # Second read, point 1. Both drivers call the shared rule, and neither
    # keeps a text rule of its own.
    for driver in ("stage1_dtchull.sh", "run_chain.sh"):
        text = (ROOT / "scripts/cfd" / driver).read_text()
        assert "cfd_mesh_verdict log" in text, driver
        assert "mesh checks" not in text.replace("Failed 1 mesh checks", ""), driver
    baseline, snappy = excerpt("log.checkMesh"), excerpt("log.snappyHexMesh")
    assert "Max skewness = 5.23784" in baseline and "Failed 1 mesh checks." in baseline
    # The unchanged v2606 DTC mesh: known one-face state, not a stop.
    assert verdict(tmp_path, baseline, snappy) == (0, "WAIVED")
    # Without snappy's own zero count (fitted route) the face is a failure.
    assert verdict(tmp_path, baseline) == (1, "FAIL")
    over = snappy.replace(": 0", ": 1")
    assert verdict(tmp_path, baseline, over) == (1, "FAIL")
    assert verdict(tmp_path, baseline.replace("5.23784", "20.5"), snappy) == (1, "FAIL")
    two = baseline.replace("Failed 1", "Failed 2") + " ***Open cells found\n"
    assert verdict(tmp_path, two, snappy) == (1, "FAIL")
    assert verdict(tmp_path, "Failed 1 mesh checks.\n", snappy) == (1, "FAIL")
    assert verdict(tmp_path, "cells: 9\n\nMesh OK.\n") == (0, "PASS")


def fake_openfoam(tmp_path, checkmesh, snappy="", fields=("alpha.water",)):
    """A dummy installation of shell functions only. Never invoke MPI."""
    fake = tmp_path / "openfoam2606/etc/bashrc"
    fake.parent.mkdir(parents=True)
    fake.write_text(f"""
WM_PROJECT_DIR="$OPENFOAM_ROOT/openfoam2606"
WM_PROJECT_VERSION=v2606
surfaceCheck() {{ echo 'Surface is closed'; }}
surfaceFeatureExtract() {{ :; }}
blockMesh() {{ :; }}
topoSet() {{ :; }}
refineMesh() {{ mkdir -p 0; }}
snappyHexMesh() {{ cat <<'LOG'
{snappy}LOG
}}
checkMesh() {{ cat <<'LOG'
{checkmesh}LOG
}}
setFields() {{ [ -f 0/alpha.water ] || echo 'Field alpha.water not found'; }}
decomposePar() {{ :; }}
mpirun() {{ return 81; }}
""")
    case = tmp_path / "case"
    (case / "0.orig").mkdir(parents=True)
    for name in fields:
        (case / "0.orig" / name).write_text("field")
    plan = case / "plan.json"
    plan.write_text('{"method":"snappy","refinement_passes":6,"disk_gb":1}')
    (case / "SHA256SUMS").write_text(f"{chain.sha256(plan)}  plan.json\n")
    result = subprocess.run(
        ["bash", ROOT / "scripts/cfd/run_chain.sh", case],
        env=dict(os.environ, OPENFOAM_ROOT=str(tmp_path)),
        capture_output=True,
        text=True,
    )
    return case, result


def test_runner_replaces_refine_mesh_zero_folder(tmp_path):
    # Desk fault 2: refineMesh -overwrite left 0, and cp -r nested 0.orig in it.
    mesh = excerpt("log.checkMesh").replace("hull    27438", "hull 27438")
    case, result = fake_openfoam(tmp_path, mesh, excerpt("log.snappyHexMesh"))
    assert result.returncode == 1 and "renumberMesh" in result.stderr
    assert (case / "logs/meshVerdict").read_text().startswith("WAIVED")
    assert (case / "0/alpha.water").is_file() and not (case / "0/0.orig").exists()
    assert "not found" not in (case / "logs/setFields").read_text()


def test_runner_stops_when_set_fields_misses_a_field(tmp_path):
    case, result = fake_openfoam(tmp_path, "hull 1148 1200 ok\nMesh OK.\n", fields=())
    assert result.returncode == 1 and "setFields field not found" in result.stderr
    assert not (case / "logs/decomposePar").exists()


def test_runner_stops_on_failed_mesh_even_with_zero_exit(tmp_path):
    # This dummy installation defines shell functions only. Never invoke MPI.
    fake = tmp_path / "openfoam2606/etc/bashrc"
    fake.parent.mkdir(parents=True)
    fake.write_text("""
WM_PROJECT_DIR="$OPENFOAM_ROOT/openfoam2606"
WM_PROJECT_VERSION=v2606
surfaceCheck() { echo 'Surface is closed'; }
surfaceFeatureExtract() { :; }
blockMesh() { :; }
topoSet() { :; }
refineMesh() { :; }
snappyHexMesh() { :; }
checkMesh() { echo 'hull 1148 1200 ok'; echo 'Failed 1 mesh checks.'; }
setFields() { exit 80; }
mpirun() { exit 81; }
""")
    plan = tmp_path / "plan.json"
    plan.write_text('{"method":"snappy","refinement_passes":6,"disk_gb":1}')
    (tmp_path / "SHA256SUMS").write_text(f"{chain.sha256(plan)}  plan.json\n")
    result = subprocess.run(
        ["bash", ROOT / "scripts/cfd/run_chain.sh", tmp_path],
        env=dict(os.environ, OPENFOAM_ROOT=str(tmp_path)),
        capture_output=True,
        text=True,
    )
    assert result.returncode == 1 and "mesh rejected" in result.stderr
    assert (tmp_path / "logs/refineMesh.6").exists()
    assert not (tmp_path / "logs/setFields").exists()
