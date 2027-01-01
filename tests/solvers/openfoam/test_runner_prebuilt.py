"""Attested prebuilt-mesh execution tests for the OpenFOAM runner."""

from __future__ import annotations

import hashlib
import json
import shutil
import subprocess
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.solvers.openfoam.gmsh_bridge import hash_tree
from digitalmodel.solvers.openfoam.runner import (
    OpenFOAMRunConfig,
    OpenFOAMRunner,
    OpenFOAMRunStatus,
)

pytestmark = pytest.mark.usefixtures("foam_install")


VALID_CHECK_MESH = """Mesh stats
    faces:            9
    internal faces:   3
    cells:            4
Failed 0 mesh checks.
Mesh OK.
"""
COMMANDS = (
    ("gmshToFoam", "source.msh"),
    ("changeDictionary", "-constant", "-subDict", "dictionaryReplacement"),
    ("checkMesh", "-allGeometry", "-allTopology"),
)
TOOLCHAIN = {
    "gmsh": "4.15.1",
    "openfoam_package": "2312.260127-2",
    "openmpi_package": "4.1.6-7ubuntu2",
}


def _write_poly_mesh(poly_mesh: Path) -> None:
    poly_mesh.mkdir(parents=True)
    (poly_mesh / "boundary").write_text(
        "FoamFile { object boundary; }\n2\n(\n"
        "walls { type wall; nFaces 4; startFace 3; }\n"
        "atmosphere { type patch; nFaces 2; startFace 7; }\n)\n",
        encoding="utf-8",
    )
    (poly_mesh / "cellZones").write_text(
        "FoamFile { object cellZones; }\n1\n(\nfluid\n{\ntype cellZone;\n"
        "cellLabels List<label> 4 (0 1 2 3);\n}\n)\n",
        encoding="utf-8",
    )
    (poly_mesh / "points").write_text("synthetic points\n", encoding="utf-8")


def _sha256(path: Path) -> str:
    return hashlib.sha256(path.read_bytes()).hexdigest()


def _case_input_files(case: Path) -> list[Path]:
    files = []
    for name in ("0", "system", "constant"):
        files.extend(path for path in (case / name).rglob("*") if path.is_file())
    excluded = {case / "constant" / "polyMesh.manifest.json"}
    files = [
        path
        for path in files
        if path not in excluded and (case / "constant" / "polyMesh") not in path.parents
    ]
    files.extend(path for path in (case / "source.msh", case / "input.yml") if path.is_file())
    return sorted(files, key=lambda path: path.relative_to(case).as_posix())


def _case_input_evidence(case: Path) -> dict[str, int | str]:
    digest = hashlib.sha256()
    files = _case_input_files(case)
    for path in files:
        relative = path.relative_to(case).as_posix()
        digest.update(relative.encode())
        digest.update(b"\0")
        digest.update(str(path.stat().st_size).encode())
        digest.update(b"\0")
        digest.update(_sha256(path).encode())
        digest.update(b"\n")
    return {
        "tree_sha256": digest.hexdigest(),
        "file_count": len(files),
        "total_bytes": sum(path.stat().st_size for path in files),
    }


def _command_evidence() -> list[dict]:
    return [
        {
            "argv": list(argv),
            "return_code": 0,
            "stdout_sha256": "1" * 64,
            "stderr_sha256": "2" * 64,
        }
        for argv in COMMANDS
    ]


def _manifest_payload(case: Path) -> dict:
    source = case / "source.msh"
    tree = hash_tree(case / "constant" / "polyMesh")
    return {
        "schema_version": 1,
        "status": "completed",
        "created_utc": "2026-07-10T00:00:00Z",
        "source_msh": {
            "path": "source.msh",
            "sha256": _sha256(source),
            "size": source.stat().st_size,
            "format": "2.2",
        },
        "case_inputs": _case_input_evidence(case),
        "poly_mesh": {
            "path": "constant/polyMesh",
            "tree_sha256": tree.sha256,
            "file_count": tree.file_count,
            "total_bytes": tree.total_bytes,
        },
        "contract": {
            "patches": ["walls", "atmosphere"],
            "wall_patches": ["walls"],
            "atmosphere_patch": "atmosphere",
            "fluid_zone": "fluid",
            "cells": 4,
            "faces": 9,
            "internal_faces": 3,
        },
        "commands": _command_evidence(),
        "toolchain": dict(TOOLCHAIN),
    }


def _make_attested_case(root: Path) -> tuple[Path, Path]:
    case = root / "case"
    for subdir in ("0", "constant", "system"):
        (case / subdir).mkdir(parents=True)
    (case / "system" / "controlDict").write_text(
        "FoamFile { object controlDict; }\napplication interFoam;\n", encoding="utf-8"
    )
    (case / "0" / "alpha.water").write_text("initial\n", encoding="utf-8")
    (case / "constant" / "g").write_text("gravity\n", encoding="utf-8")
    (case / "source.msh").write_text("synthetic source\n", encoding="utf-8")
    (case / "input.yml").write_text("fixture: synthetic\n", encoding="utf-8")
    _write_poly_mesh(case / "constant" / "polyMesh")
    manifest = case / "constant" / "polyMesh.manifest.json"
    manifest.write_text(
        json.dumps(_manifest_payload(case), indent=2, sort_keys=True) + "\n",
        encoding="utf-8",
    )
    return case, manifest


def _rewrite_manifest(manifest: Path, payload: dict) -> None:
    manifest.write_text(json.dumps(payload, sort_keys=True) + "\n", encoding="utf-8")


def _patch_execution(
    monkeypatch: pytest.MonkeyPatch,
    *,
    mutate_path: str | None = None,
    check_mesh_ok: bool = True,
) -> list[tuple[list[str], Path]]:
    calls: list[tuple[list[str], Path]] = []
    monkeypatch.setattr(
        "digitalmodel.solvers.openfoam.runner.shutil.which",
        lambda name, **kwargs: f"/usr/bin/{name}",
    )

    def fake_run(argv, **kwargs):
        cwd = Path(kwargs["cwd"])
        calls.append((list(argv), cwd))
        if argv[0] == "checkMesh":
            output = VALID_CHECK_MESH if check_mesh_ok else "Failed 1 mesh checks.\n"
            return subprocess.CompletedProcess(argv, 0, stdout=output, stderr="")
        if mutate_path and argv[0] == "interFoam":
            (cwd / mutate_path).write_text("mutated\n", encoding="utf-8")
        return subprocess.CompletedProcess(argv, 0, stdout="End\n", stderr="")

    monkeypatch.setattr("digitalmodel.solvers.openfoam.runner.subprocess.run", fake_run)
    return calls


def _run(case: Path, manifest: Path, config: OpenFOAMRunConfig | None = None):
    return OpenFOAMRunner(config or OpenFOAMRunConfig(to_vtk=False)).run(
        case, prebuilt_manifest=manifest
    )


def test_attested_prebuilt_mesh_runs_in_private_snapshot(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    case, manifest = _make_attested_case(tmp_path)
    source_digest = hash_tree(case / "constant" / "polyMesh").sha256
    calls = _patch_execution(monkeypatch)
    result = _run(case, manifest, OpenFOAMRunConfig(run_set_fields=True, to_vtk=False))
    assert result.status is OpenFOAMRunStatus.COMPLETED
    assert [argv for argv, _ in calls] == [
        ["checkMesh", "-allGeometry", "-allTopology"],
        ["setFields"],
        ["interFoam"],
    ]
    assert result.case_dir != case
    assert result.case_dir.parent == case.parent
    assert result.case_dir.name.startswith(f".{case.name}.run-")
    assert result.case_dir.stat().st_mode & 0o077 == 0
    assert all(cwd == result.case_dir for _, cwd in calls)
    assert hash_tree(case / "constant" / "polyMesh").sha256 == source_digest
    assert not list(case.parent.glob(f".{case.name}.digitalmodel-run.lock"))


def test_tampered_mesh_is_rejected_before_execution(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    case, manifest = _make_attested_case(tmp_path)
    (case / "constant" / "polyMesh" / "points").write_text("tampered\n")
    calls = _patch_execution(monkeypatch)
    result = _run(case, manifest)
    assert result.status is OpenFOAMRunStatus.FAILED
    assert "digest" in result.error_message.lower()
    assert calls == []


@pytest.mark.parametrize(
    "residue", ["0.5", "processor0", "VTK", "log.interFoam", "stray.txt"]
)
def test_stale_residue_in_prebuilt_case_is_rejected(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch, residue: str
) -> None:
    case, manifest = _make_attested_case(tmp_path)
    residue_path = case / residue
    if residue in {"0.5", "processor0", "VTK"}:
        residue_path.mkdir()
    else:
        residue_path.write_text("synthetic residue\n", encoding="utf-8")
    if residue == "0.5":
        # smoke._reconstructed_points_path selects the highest-numbered time for
        # the rigid-rotation proof, so stale 0.5/polyMesh/points copied into the
        # snapshot could be read as reconstructed mesh and produce a false motion PASS.
        points = residue_path / "polyMesh" / "points"
        points.parent.mkdir(parents=True)
        points.write_text("synthetic stale points\n", encoding="utf-8")

    calls = _patch_execution(monkeypatch)
    result = _run(case, manifest)

    assert result.status is OpenFOAMRunStatus.FAILED
    assert "residue" in result.error_message.lower()
    assert calls == []


def test_manifest_contract_must_match_structural_mesh(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    case, manifest = _make_attested_case(tmp_path)
    payload = json.loads(manifest.read_text(encoding="utf-8"))
    payload["contract"]["patches"] = ["atmosphere", "walls"]
    _rewrite_manifest(manifest, payload)
    calls = _patch_execution(monkeypatch)
    result = _run(case, manifest)
    assert result.status is OpenFOAMRunStatus.FAILED
    assert "patch" in result.error_message.lower()
    assert calls == []


def test_manifest_symlink_is_rejected(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    case, manifest = _make_attested_case(tmp_path)
    target = tmp_path / "manifest.json"
    manifest.replace(target)
    manifest.symlink_to(target)
    calls = _patch_execution(monkeypatch)
    result = _run(case, manifest)
    assert result.status is OpenFOAMRunStatus.FAILED
    assert "symlink" in result.error_message.lower()
    assert calls == []


def test_post_run_mesh_mutation_fails_attestation(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    case, manifest = _make_attested_case(tmp_path)
    calls = _patch_execution(monkeypatch, mutate_path="constant/polyMesh/points")
    result = _run(case, manifest)
    assert [argv[0] for argv, _ in calls] == ["checkMesh", "interFoam"]
    assert result.status is OpenFOAMRunStatus.FAILED
    assert "mutated" in result.error_message.lower()
    assert not list(case.parent.glob(f".{case.name}.digitalmodel-run.lock"))


def test_existing_execution_lock_fails_before_snapshot(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    case, manifest = _make_attested_case(tmp_path)
    lock = case.parent / f".{case.name}.digitalmodel-run.lock"
    lock.write_text("existing\n", encoding="utf-8")
    calls = _patch_execution(monkeypatch)
    result = _run(case, manifest)
    assert result.status is OpenFOAMRunStatus.FAILED
    assert "lock" in result.error_message.lower()
    assert calls == []


@pytest.mark.parametrize(
    "relative",
    ["system/controlDict", "constant/g", "source.msh", "input.yml"],
)
def test_post_run_protected_input_mutation_fails_attestation(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch, relative: str
) -> None:
    case, manifest = _make_attested_case(tmp_path)
    calls = _patch_execution(monkeypatch, mutate_path=relative)

    result = _run(case, manifest)

    assert [argv[0] for argv, _ in calls] == ["checkMesh", "interFoam"]
    assert result.status is OpenFOAMRunStatus.FAILED
    assert "protected" in result.error_message.lower()


def test_post_run_initial_field_mutation_is_allowed(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    case, manifest = _make_attested_case(tmp_path)
    calls = _patch_execution(monkeypatch, mutate_path="0/alpha.water")

    result = _run(case, manifest)

    assert [argv[0] for argv, _ in calls] == ["checkMesh", "interFoam"]
    assert result.status is OpenFOAMRunStatus.COMPLETED


@pytest.mark.parametrize(
    "defect",
    ["missing_source_msh", "missing_case_inputs", "missing_commands", "fabricated", "toolchain"],
)
def test_invalid_manifest_evidence_is_rejected(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch, defect: str
) -> None:
    case, manifest = _make_attested_case(tmp_path)
    payload = json.loads(manifest.read_text(encoding="utf-8"))
    if defect.startswith("missing_"):
        del payload[defect.removeprefix("missing_")]
    elif defect == "fabricated":
        payload["fabricated"] = True
        payload["commands"][0]["return_code"] = 7
    else:
        payload["toolchain"]["gmsh"] = "4.15.2"
    _rewrite_manifest(manifest, payload)
    calls = _patch_execution(monkeypatch)

    result = _run(case, manifest)

    assert result.status is OpenFOAMRunStatus.FAILED
    assert calls == []


@pytest.mark.parametrize("target", ["source", "snapshot"])
def test_case_input_mutation_during_snapshot_is_rejected(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch, target: str
) -> None:
    case, manifest = _make_attested_case(tmp_path)
    copytree = shutil.copytree

    def corrupt_copy(source, destination, *args, **kwargs):
        copied = copytree(source, destination, *args, **kwargs)
        if Path(source) == case:
            root = case if target == "source" else Path(destination)
            (root / "0" / "alpha.water").write_text("mutated\n", encoding="utf-8")
        return copied

    monkeypatch.setattr(
        "digitalmodel.solvers.openfoam.prebuilt_mesh.shutil.copytree", corrupt_copy
    )
    calls = _patch_execution(monkeypatch)
    result = _run(case, manifest)
    assert result.status is OpenFOAMRunStatus.FAILED
    assert "case input" in result.error_message.lower()
    assert calls == []


def test_real_check_mesh_failure_blocks_solver(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    case, manifest = _make_attested_case(tmp_path)
    calls = _patch_execution(monkeypatch, check_mesh_ok=False)
    result = _run(case, manifest)
    assert result.status is OpenFOAMRunStatus.FAILED
    assert "checkmesh" in result.error_message.lower()
    assert [argv[0] for argv, _ in calls] == ["checkMesh"]


@pytest.mark.parametrize("relative", ["system/controlDict", "0/alpha.water"])
def test_unattested_case_input_change_is_rejected(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch, relative: str
) -> None:
    case, manifest = _make_attested_case(tmp_path)
    content = (
        "application interFoam;\n// unattested\n"
        if relative.startswith("system/")
        else "unattested\n"
    )
    (case / relative).write_text(content, encoding="utf-8")
    calls = _patch_execution(monkeypatch)
    result = _run(case, manifest)
    assert result.status is OpenFOAMRunStatus.FAILED
    assert "case input" in result.error_message.lower()
    assert calls == []


def test_prebuilt_mode_rejects_arbitrary_solver(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    case, manifest = _make_attested_case(tmp_path)
    calls = _patch_execution(monkeypatch)
    config = OpenFOAMRunConfig(solver="simpleFoam", to_vtk=False)
    result = _run(case, manifest, config)
    assert result.status is OpenFOAMRunStatus.FAILED
    assert "interfoam" in result.error_message.lower()
    assert calls == []


# Issue 2128: a recording failure after the stages ran must not erase the result.
def _fail_release(monkeypatch: pytest.MonkeyPatch) -> None:
    def broken_release(self) -> None:
        raise OSError("synthetic lock release failure")

    monkeypatch.setattr(
        "digitalmodel.solvers.openfoam.prebuilt_mesh.PrebuiltExecution.release",
        broken_release,
    )


def _fail_manifest_write(monkeypatch: pytest.MonkeyPatch) -> None:
    write_text = Path.write_text

    def broken_write(self, *args, **kwargs):
        if self.name == "run_manifest.json":
            raise PermissionError("synthetic run manifest failure")
        return write_text(self, *args, **kwargs)

    monkeypatch.setattr(Path, "write_text", broken_write)


def test_release_failure_after_completed_run_returns_failed_result(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    case, manifest = _make_attested_case(tmp_path)
    calls = _patch_execution(monkeypatch)
    _fail_release(monkeypatch)

    result = _run(case, manifest)

    assert [argv[0] for argv, _ in calls] == ["checkMesh", "interFoam"]
    assert result.status is OpenFOAMRunStatus.FAILED
    assert result.error_message == "execution completed, lock release failed (OSError)"
    assert [stage.name for stage in result.stages] == ["interFoam"]
    record = json.loads((result.case_dir / "run_manifest.json").read_text())
    assert record["status"] == "failed"


def test_release_failure_keeps_original_attestation_error(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    case, manifest = _make_attested_case(tmp_path)
    _patch_execution(monkeypatch, mutate_path="constant/polyMesh/points")
    _fail_release(monkeypatch)

    result = _run(case, manifest)

    assert result.status is OpenFOAMRunStatus.FAILED
    assert result.error_message == (
        "prebuilt polyMesh was mutated during execution "
        "(execution failed, lock release failed (OSError))"
    )


def test_run_manifest_failure_returns_failed_result_and_releases_lock(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    case, manifest = _make_attested_case(tmp_path)
    _patch_execution(monkeypatch)
    _fail_manifest_write(monkeypatch)

    result = _run(case, manifest)

    assert result.status is OpenFOAMRunStatus.FAILED
    assert result.error_message == (
        "execution completed, run manifest failed (PermissionError)"
    )
    assert result.metadata["runtime_s"] >= 0
    assert not (result.case_dir / "run_manifest.json").exists()
    assert not list(case.parent.glob(f".{case.name}.digitalmodel-run.lock"))


def test_release_and_run_manifest_failures_are_both_reported(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    case, manifest = _make_attested_case(tmp_path)
    _patch_execution(monkeypatch)
    _fail_release(monkeypatch)
    _fail_manifest_write(monkeypatch)

    result = _run(case, manifest)

    assert result.status is OpenFOAMRunStatus.FAILED
    assert result.error_message == (
        "execution completed, lock release failed (OSError) "
        "(execution completed, run manifest failed (PermissionError))"
    )


# Follow-up to #7082: a detached solve outlives the attestation and the lock.
@pytest.mark.parametrize("dry_run", [False, True])
def test_detached_prebuilt_run_is_refused_before_any_stage(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch, dry_run: bool
) -> None:
    case, manifest = _make_attested_case(tmp_path)
    calls = _patch_execution(monkeypatch)
    launched: list[list[str]] = []
    monkeypatch.setattr(
        OpenFOAMRunner,
        "_launch_detached",
        lambda self, case_dir, argv: launched.append(list(argv)),
    )
    config = OpenFOAMRunConfig(
        to_vtk=False,
        detach=True,
        timeout_seconds=None,
        wallclock_budget_hours=1.0,
        dry_run=dry_run,
    )

    result = _run(case, manifest, config)

    assert result.status is OpenFOAMRunStatus.FAILED
    assert result.error_message == (
        "prebuilt mesh execution cannot be detached: the snapshot is "
        "attested and its lock released before a detached solver ends"
    )
    assert calls == [] and launched == []
    assert result.stages == []
    assert not list(case.parent.glob(f".{case.name}.run-*"))
    assert not list(case.parent.glob(f".{case.name}.digitalmodel-run.lock"))
    assert not list(tmp_path.rglob("run_manifest.json"))


def test_detached_run_without_prebuilt_manifest_is_not_refused(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    case, _ = _make_attested_case(tmp_path)
    config = OpenFOAMRunConfig(
        to_vtk=False,
        detach=True,
        timeout_seconds=None,
        wallclock_budget_hours=1.0,
        dry_run=True,
    )

    result = OpenFOAMRunner(config).run(case)

    assert result.status is OpenFOAMRunStatus.DRY_RUN


@pytest.mark.parametrize(
    "status",
    [None, "completed", True, np.bool_(True), np.int64(0), float("nan"),
     np.timedelta64(1, "s")],
)
def test_recording_failed_refuses_a_status_that_is_not_a_run_status(status) -> None:
    from digitalmodel.solvers.openfoam.runner import OpenFOAMRunResult

    result = OpenFOAMRunResult(status=OpenFOAMRunStatus.COMPLETED, case_dir=Path("."))
    with pytest.raises(TypeError, match="OpenFOAMRunStatus"):
        OpenFOAMRunner._recording_failed(result, "lock release", OSError(), status)
    assert result.status is OpenFOAMRunStatus.COMPLETED
    assert result.error_message is None


# Issue 2124: a failed prebuilt preparation keeps its snapshot as evidence.
def _failed_snapshots(case: Path) -> list[Path]:
    return sorted(case.parent.glob(f".{case.name}.failed-run-*"))


def test_check_mesh_failure_keeps_snapshot_and_releases_lock(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    case, manifest = _make_attested_case(tmp_path)
    _patch_execution(monkeypatch, check_mesh_ok=False)
    result = _run(case, manifest)
    assert result.status is OpenFOAMRunStatus.FAILED
    kept = _failed_snapshots(case)
    assert len(kept) == 1
    assert (kept[0] / "constant" / "polyMesh" / "points").is_file()
    assert (kept[0] / "system" / "controlDict").is_file()
    assert result.metadata["failed_snapshot"] == str(kept[0])
    assert not list(case.parent.glob(f".{case.name}.run-*"))
    assert not list(case.parent.glob(f".{case.name}.digitalmodel-run.lock"))


def test_snapshot_stat_error_preserves_check_mesh_failure_and_releases_lock(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    case, manifest = _make_attested_case(tmp_path)
    calls = _patch_execution(monkeypatch, check_mesh_ok=False)
    stat = Path.stat
    failed = []

    def fail_once(path, *args, **kwargs):
        if calls and path == calls[-1][1] and not failed:
            failed.append(path)
            raise OSError(5, "filesystem I/O error")
        return stat(path, *args, **kwargs)

    monkeypatch.setattr(Path, "stat", fail_once)
    result = _run(case, manifest)
    assert result.status is OpenFOAMRunStatus.FAILED
    assert "checkmesh" in result.error_message.lower()
    assert failed == list(case.parent.glob(f".{case.name}.run-*"))
    assert result.metadata["failed_snapshot"] == str(failed[0])
    assert not (case.parent / f".{case.name}.digitalmodel-run.lock").exists()


def test_unexpected_error_is_reraised_unchanged_with_snapshot_kept(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    from digitalmodel.solvers.openfoam import prebuilt_mesh

    case, manifest = _make_attested_case(tmp_path)
    _patch_execution(monkeypatch)
    original = RuntimeError("synthetic checkMesh crash")

    def boom(*args, **kwargs):
        raise original

    monkeypatch.setattr(prebuilt_mesh, "_run_check_mesh", boom)
    with pytest.raises(RuntimeError) as caught:
        prebuilt_mesh.prepare_prebuilt_execution(case, manifest)
    assert caught.value is original
    kept = _failed_snapshots(case)
    assert len(kept) == 1
    assert any(str(kept[0]) in note for note in caught.value.__notes__)
    assert not list(case.parent.glob(f".{case.name}.digitalmodel-run.lock"))


def test_snapshot_kept_under_run_name_when_rename_fails(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    from digitalmodel.solvers.openfoam import prebuilt_mesh

    case, manifest = _make_attested_case(tmp_path)
    _patch_execution(monkeypatch, check_mesh_ok=False)

    def no_rename(*args, **kwargs):
        raise OSError("synthetic rename failure")

    monkeypatch.setattr(prebuilt_mesh.os, "rename", no_rename)
    with pytest.raises(prebuilt_mesh.PrebuiltMeshError) as caught:
        prebuilt_mesh.prepare_prebuilt_execution(case, manifest)
    assert "checkmesh" in str(caught.value).lower()
    kept = sorted(case.parent.glob(f".{case.name}.run-*"))
    assert len(kept) == 1
    assert caught.value.retained_snapshot == kept[0]
    assert not list(case.parent.glob(f".{case.name}.digitalmodel-run.lock"))


def test_failure_before_snapshot_retains_nothing(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    case, manifest = _make_attested_case(tmp_path)
    (case / "stray.txt").write_text("synthetic residue\n", encoding="utf-8")
    _patch_execution(monkeypatch)
    result = _run(case, manifest)
    assert result.status is OpenFOAMRunStatus.FAILED
    assert "failed_snapshot" not in result.metadata
    assert _failed_snapshots(case) == []
    assert not list(case.parent.glob(f".{case.name}.run-*"))
    assert not list(case.parent.glob(f".{case.name}.digitalmodel-run.lock"))
