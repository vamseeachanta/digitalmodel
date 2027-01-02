"""Synthetic cases and hand calculations. No OpenFOAM installation required."""

import datetime
import gzip
import hashlib
import json
import subprocess
import sys
from pathlib import Path

import numpy as np
import pytest

from scripts.cfd.case_keep import WINDOW, compare, force_screen, keep

SCRIPTS = Path(__file__).resolve().parents[2] / "scripts"
HISTORY = "postProcessing/body/0/force.dat"


def put(root, name, data):
    path = root / name
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_bytes(data if isinstance(data, bytes) else data.encode())
    return path


def snapshot(root):
    return {
        p.relative_to(root).as_posix(): p.read_bytes()
        for p in root.rglob("*")
        if p.is_file()
    }


@pytest.fixture
def case(tmp_path):
    root = tmp_path / "toy case"
    put(root, "system/controlDict", "// application oldFoam;\napplication simpleFoam;")
    put(root, "system/include/schemes", "small input")
    put(root, "constant/fluid", "nu 1;")
    put(root, "constant/polyMesh/owner", "note nCells:12")
    put(root, "constant/triSurface/box.stl", "geometry")
    put(root, "0/U", "initial")
    put(root, "0.orig/U", "template")
    put(root, "1e-3/U", "abc")
    put(root, "processor0/1/p", "p" * 4096)
    put(
        root,
        "log.checkMesh",
        """points: 36
faces: 52
cells: 12
Max aspect ratio = 2.5 OK.
Mesh non-orthogonality Max: 8 average: 3.2
Max skewness = 0.4 OK.
Mesh OK.
""",
    )
    put(
        root,
        "log.simpleFoam",
        """| Version: 12 |
Exec   : simpleFoam -parallel
Time = 0
Solving for Ux, Initial residual = 1, Final residual = 0.5, No Iterations 2
Time = 1e-3
Solving for p, Initial residual = 0.4, Final residual = 0.3, No Iterations 1
Solving for p, Initial residual = 0.2, Final residual = 1e-6, No Iterations 2
""",
    )
    put(root, "driver.log.gz", gzip.compress(b"already compressed"))
    put(
        root,
        HISTORY,
        "# Time total_x total_y total_z\n0 999 0 0\n1 98 0 0\n2 102 0 0\n3 100 0 0\n4 102 0 0\n",
    )
    put(root, "postProcessing/body/0/moment.dat", "0 (1 2 3)")
    put(root, "postProcessing/probes/0/U", "other data")
    return root


def cli(script, *args):
    result = subprocess.run(
        [sys.executable, "-B", str(SCRIPTS / script), *map(str, args)],
        capture_output=True,
        text=True,
        check=True,
    )
    return result.stdout


def test_preview_matches_copy_and_leaves_source_intact(case, tmp_path):
    original = snapshot(case)
    dest = tmp_path / "new keep"
    args = ("cfd/case_keep.py", "keep", case, "--window", 2)
    preview = json.loads(cli(*args, "--dry-run"))
    assert list(tmp_path.iterdir()) == [case]
    copied = json.loads(cli(*args, "--output", dest))
    output = snapshot(dest)
    assert preview == copied == json.loads(output["summary.json"])
    assert copied["before_bytes"] == sum(map(len, original.values()))
    assert copied["after_bytes"] < copied["before_bytes"]
    assert copied["after_bytes"] == sum(map(len, output.values()))
    assert copied["could_go_bytes"] == {
        "1e-3": 3,
        "processor0": 4096,
        "constant/polyMesh": len(original["constant/polyMesh/owner"]),
    }
    unchanged = {
        "system/controlDict",
        "system/include/schemes",
        "constant/fluid",
        HISTORY,
        "postProcessing/body/0/moment.dat",
        "driver.log.gz",
    }
    assert set(output) == unchanged | {
        "summary.json",
        "log.simpleFoam.gz",
        "log.checkMesh.gz",
    }
    for name in unchanged:
        assert output[name] == original[name]
    for name in ("log.simpleFoam", "log.checkMesh"):
        assert gzip.decompress(output[name + ".gz"]) == original[name]
    assert snapshot(case) == original


def test_log_facts_are_from_the_last_time_only(case):
    row = keep(case)
    assert row["cells"] == 12
    assert row["checkMesh"] == dict(
        source="log.checkMesh",
        points=36,
        faces=52,
        cells=12,
        max_aspect_ratio=2.5,
        max_non_orthogonality=8,
        mean_non_orthogonality=3.2,
        max_skewness=0.4,
        failed_checks=0,
    )
    assert (row["solver"], row["version"], row["time_steps"], row["last_time"]) == (
        "simpleFoam",
        "12",
        2,
        0.001,
    )
    assert row["residuals"] == {"p": {"initial": 0.2, "final": 1e-6}}


def test_drift_uses_two_adjacent_final_windows_and_inclusive_limit(case):
    # By hand, (98+102)/2 = 100 N and (100+102)/2 = 101 N. Drift = 1%.
    result = keep(case, window=2)
    assert result["converged"] is True
    (history,) = result["histories"]
    assert history["previous_mean_N"] == [100, 0, 0]
    assert history["last_mean_N"] == [101, 0, 0]
    assert history["drift_pct"] == 1
    assert keep(case, window=2, limit_pct=0.99)["converged"] is False


def test_latest_restart_and_all_objects_govern(case):
    # Foundation v12 forcesBase.C, writeForces. Add the first two vectors,
    # ignoring moments. Means (3,4,0) and (3,5,0) differ by 1/5 = 20%.
    path = "postProcessing/foil/10/forces.dat.gz"
    put(case, "postProcessing/foil/2/force.dat", "invalid old restart")
    rows = "".join(
        f"{i} ((3 0 0) (0 {y} 0)) ((9 0 0) (0 0 0))\n"
        for i, y in enumerate([4, 4, 5, 5])
    )
    put(case, path, gzip.compress(rows.encode()))
    result = keep(case, window=2)
    assert result["converged"] is False
    assert [h["source"] for h in result["histories"]] == [HISTORY, path]
    assert result["histories"][1]["drift_pct"] == 20


def test_unusable_histories_never_pass(case):
    for text, reason in [
        ("0 1 0 0", "insufficient"),
        ("0 0 0 0\n1 0 0 0", "zero previous"),
        ("0 1 0 0\n1 nan 0 0", "non-finite"),
        ("0 1 0 0\n0 1 0 0", "non-increasing"),
        ("0 1 0 0\n1 1 0 0\nbad", "invalid history"),
        ("0 1 0 0 1 0 0 0 0 0\n1 1 0 0", "inconsistent"),
    ]:
        put(case, HISTORY, text)
        result = keep(case, window=1)
        assert result["converged"] is None
        assert reason in result["histories"][0]["reason"]


def test_missing_outputs_owner_fallback_and_last_empty_step(tmp_path):
    put(tmp_path, "system/controlDict", "application toyFoam;")
    put(tmp_path, "constant/polyMesh/owner.gz", gzip.compress(b"note nCells: 23"))
    put(
        tmp_path,
        "log.toyFoam.gz",
        gzip.compress(
            b"Build : OPENFOAM=42\nTime = 1\nSolving for p, Initial residual = 1, Final residual = 0.1\nTime = 2\n"
        ),
    )
    row = keep(tmp_path)
    assert row["cells"] == 23
    assert (row["solver"], row["version"]) == ("toyFoam", "42")
    assert row["residuals"] == {}
    assert row["converged"] is None
    assert row["histories"] == []


def test_guards_refuse_unsafe_or_invalid_requests(case, tmp_path):
    alias = tmp_path / "alias"
    alias.symlink_to(case, target_is_directory=True)
    with pytest.raises(ValueError, match="outside"):
        keep(case, alias / "nested")
    with pytest.raises(FileExistsError):
        keep(case, tmp_path)
    with pytest.raises(ValueError, match="window"):
        keep(case, window=0)
    with pytest.raises(ValueError, match="limit"):
        keep(case, limit_pct=float("nan"))
    assert not (case / "nested").exists()


def test_links_are_skipped_for_keep_and_compared_by_text(case, tmp_path):
    put(tmp_path, "outside/data", "never copy")
    (case / "system/linked").symlink_to(tmp_path / "outside")
    dest = tmp_path / "keep"
    assert keep(case, dest)["skipped_links"] == ["system/linked"]
    assert not (dest / "system/linked").exists()
    left, right = tmp_path / "a", tmp_path / "b"
    left.mkdir()
    right.mkdir()
    (left / "link").symlink_to("missingA")
    (right / "link").symlink_to("missingB")
    assert compare(left, right)["files"]["link"]["status"] == "different"


def test_comparison_by_relative_path_size_and_sha256(tmp_path):
    left, right = tmp_path / "a", tmp_path / "b"
    for root in (left, right):
        put(root, "nested/a", "same")
    assert compare(left, right)["status"] == "same"
    put(left, "x", "abc")
    put(right, "x", "xyz")
    put(left, "size", "a")
    put(right, "size", "aa")
    put(left, "left/a", "same")
    put(right, "right/a", "same")
    result = json.loads(cli("cfd/case_keep.py", "compare", left, right))
    assert result["counts"] == dict(same=1, different=2, only_left=1, only_right=1)
    assert result["status"] == "different"
    files = result["files"]
    assert files["nested/a"]["status"] == "same"
    assert files["x"]["status"] == files["size"]["status"] == "different"
    assert files["x"]["left_sha256"] == hashlib.sha256(b"abc").hexdigest()
    assert files["left/a"]["side"] == "left"
    assert files["right/a"]["status"] == "only-in-one"


def test_inventory_prints_all_cases_without_writing(case, tmp_path):
    other = tmp_path / "deep/toy"
    put(other, "system/controlDict", "application toyFoam;")
    put(other, "constant/material", "fluid")
    before = snapshot(tmp_path)
    text = cli("reusable/case_keep.py", tmp_path, case, other)
    assert "The 2 cases" in text
    assert "Copies are different" in text
    assert "`toy case`" in text
    assert "`deep/toy`" in text.replace("\\", "/")
    assert "## Continual improvement" in text
    assert snapshot(tmp_path) == before


def test_ambiguous_restart_and_failed_mesh_are_explicit(case):
    put(case, HISTORY + ".gz", gzip.compress((case / HISTORY).read_bytes()))
    put(case, "log.checkMesh", "cells: 15\nFailed 2 mesh checks.\n")
    row = keep(case, window=2)
    assert row["checkMesh"]["failed_checks"] == 2
    assert row["converged"] is None
    assert row["histories"][0]["reason"] == "ambiguous latest history"


@pytest.mark.parametrize("suffix", ["0.5", "5e-1"])
def test_restart_suffix_selects_latest_force(case, suffix):
    folder = "postProcessing/body/0.5"
    put(case, f"{folder}/force.dat", "0 100 0 0\n1 100 0 0")
    put(case, f"{folder}/force_{suffix}.dat", "0 100 0 0\n1 120 0 0")
    result = keep(case, window=1)
    assert result["histories"][0]["drift_pct"] == 20
    assert result["converged"] is False


@pytest.mark.parametrize("damage", ["header", "trailer", "deflate"])
def test_damaged_restart_keeps_healthy_sibling_in_inventory(tmp_path, damage):
    broken, healthy = tmp_path / "broken", tmp_path / "healthy"
    folder = "postProcessing/body/0.5"
    stable = "".join(f"{i} 100 0 0\n" for i in range(2 * WINDOW))
    for root in (broken, healthy):
        put(root, "system/controlDict", "application simpleFoam;")
        put(root, f"{folder}/force.dat", stable)

    source = f"{folder}/force_0.5.dat.gz"
    data = gzip.compress(b"0.5 100 0 0\n0.6 120 0 0\n")
    damaged = {
        "header": b"bad gzip",
        "trailer": data[:-4],
        "deflate": data[:10] + b"\x07" + data[11:],  # reserved block type
    }
    put(broken, source, damaged[damage])
    preview = json.loads(
        cli("cfd/case_keep.py", "keep", broken, "--dry-run", "--window", 1)
    )
    (history,) = preview["histories"]
    assert history["source"] == source
    assert history["reason"].startswith("invalid history")
    assert history["converged"] is preview["converged"] is None
    assert "drift_pct" not in history

    rows = cli("reusable/case_keep.py", tmp_path, broken, healthy).splitlines()
    assert any("| `broken` |" in row and "| not evaluated |" in row for row in rows)
    assert any("| `healthy` |" in row and "| 0 | yes |" in row for row in rows)


def test_force_screen_checks_each_argument(case):
    source, path = case / HISTORY, Path(HISTORY)
    for bad in (
        True, np.bool_(False), np.ma.masked, np.nan, None, np.timedelta64(1, "s"),
        np.datetime64("2026-01-01"), datetime.timedelta(days=1), 1j, "bad",
    ):
        for index in range(4):
            args = [source, path, 2, 1]
            args[index] = bad
            with pytest.raises((TypeError, ValueError)):
                force_screen(*args)
    for window, limit in ((0, 1), (1.5, 1), (1, -1)):
        with pytest.raises(ValueError):
            force_screen(source, path, window, limit)
    row = force_screen(source, path, np.int32(2), np.int32(1))
    assert row["converged"] is True


def test_separate_force_header_requires_total_columns(case):
    put(
        case,
        HISTORY,
        "# Time pressure_x pressure_y pressure_z viscous_x viscous_y viscous_z porous_x porous_y porous_z\n"
        "0 100 0 0 10 0 0 1 0 0\n1 100 0 0 30 0 0 1 0 0",
    )
    assert keep(case, window=1)["converged"] is None


@pytest.mark.parametrize("kind", ["link", "moment", "empty", "linked_folder"])
def test_unavailable_restart_supersedes_old_pass(case, tmp_path, kind):
    put(case, HISTORY, "0 100 0 0\n1 100 0 0")
    folder = case / "postProcessing/body/0.5"
    target = put(tmp_path, "outside/force.dat", "0 100 0 0\n1 120 0 0")
    if kind == "linked_folder":
        folder.symlink_to(target.parent, target_is_directory=True)
    else:
        folder.mkdir()
        if kind == "link":
            (folder / "force.dat").symlink_to(target)
        elif kind == "moment":
            put(folder, "moment.dat", "0 1 2 3")
    result = keep(case, window=1)
    assert result["converged"] is None
    assert "unavailable" in result["histories"][0]["reason"]


def test_foamrun_seconds_suffix(case):
    put(case, "system/controlDict", "application foamRun;")
    put(
        case,
        "log.foamRun",
        "Time = 0.1s\nTime = 0.2s\n"
        "Solving for p, Initial residual = 0.2, Final residual = 1e-6\n",
    )
    row = keep(case)
    assert (row["time_steps"], row["last_time"]) == (2, 0.2)
    assert row["residuals"] == {"p": {"initial": 0.2, "final": 1e-6}}


@pytest.mark.parametrize(
    "first,last,expected",
    [
        ("Mesh OK.", "", {}),
        ("Failed 2 mesh checks.", "Mesh OK.", {"failed_checks": 0}),
    ],
)
def test_mesh_time_blocks_do_not_share_results(case, first, last, expected):
    put(
        case,
        "log.checkMesh",
        f"Time = 0\npoints: 40\ncells: 32\n{first}\nTime = 1\ncells: 64\n{last}\n",
    )
    assert keep(case)["checkMesh"] == dict(source="log.checkMesh", cells=64, **expected)


def test_directory_junction_excludes_target(tmp_path, monkeypatch):
    left, right = tmp_path / "a", tmp_path / "b"
    for root in (left, right):
        put(root, "system/controlDict", "application toyFoam;")
    put(right, "system/link/data", "123456789")
    link = left / "system/link"
    if sys.platform == "win32":
        outside = put(tmp_path, "outside/data", "123456789").parent
        subprocess.run(["cmd", "/c", "mklink", "/J", link, outside], check=True)
    else:
        # Present a real directory as a junction on platforms without reparse points.
        put(link, "data", "123456789")
        monkeypatch.setattr(
            Path, "is_junction", lambda path: path == link, raising=False
        )
    from scripts.reusable.case_keep import cases

    dest = tmp_path / "copy"
    summary = keep(left, dest)
    assert summary["before_bytes"] == 20
    assert summary["skipped_links"] == ["system/link"]
    assert not (dest / "system/link").exists()
    assert compare(left, right)["status"] == "different"
    put(
        outside if sys.platform == "win32" else link,
        "system/controlDict",
        "application toyFoam;",
    )
    assert list(cases(left)) == [left]


def test_newer_suffixed_moment_without_force_is_unavailable(case):
    # Review round 2, point 1: force.dat is stable (0% drift), but the
    # restart at 0.5 wrote moment_0.5.dat with no force_0.5.dat.
    folder = "postProcessing/body/0.5"
    put(case, f"{folder}/force.dat", "0.5 100 0 0\n0.6 100 0 0")
    put(case, f"{folder}/moment.dat", "0.5 1 2 3\n0.6 1 2 3")
    put(case, f"{folder}/moment_0.5.dat", "0.5 1 2 3\n0.6 4 5 6")
    result = keep(case, window=1)
    assert result["converged"] is None
    assert result["histories"] == [
        {
            "source": f"{folder}/moment_0.5.dat",
            "reason": "latest force history unavailable",
            "converged": None,
        }
    ]


def test_moment_restart_does_not_hide_failing_force(case):
    # A failing unsuffixed force, a stable force_0.5.dat and a later
    # moment_0.75.dat without its force counterpart: never PASS.
    folder = "postProcessing/body/0.5"
    put(case, f"{folder}/force.dat", "0 100 0 0\n1 120 0 0")
    put(case, f"{folder}/force_0.5.dat", "0 100 0 0\n1 100 0 0")
    put(case, f"{folder}/moment_0.75.dat", "0 1 2 3\n1 1 2 3")
    assert keep(case, window=1)["converged"] is None
    # With the matching force file the stable history governs and passes.
    put(case, f"{folder}/force_0.75.dat", "0 100 0 0\n1 100 0 0")
    result = keep(case, window=1)
    assert result["histories"][0]["drift_pct"] == 0
    assert result["converged"] is True


@pytest.mark.parametrize(
    "window,limit",
    [
        (True, 1.0),
        (0, 1.0),
        (1.5, 1.0),
        (float("nan"), 1.0),
        (None, 1.0),
        (np.timedelta64(2, "s"), 1.0),
        (1, float("nan")),
        (1, -0.1),
        (1, np.bool_(True)),
        (1, 1 + 0j),
        (1, "1"),
        (1, None),
        (np.ma.masked, 1.0),
        (1, datetime.datetime(2026, 12, 30)),
    ],
)
def test_keep_refuses_out_of_domain_settings(case, window, limit):
    with pytest.raises((TypeError, ValueError)):
        keep(case, window=window, limit_pct=limit)


def test_keep_accepts_numpy_integer_settings(case):
    row = keep(case, window=np.int32(2), limit_pct=np.float32(5))
    assert row["window_samples"] == 2 and type(row["window_samples"]) is int
    # Means of (98, 102) and (100, 102) are 100 and 101 N: 1% drift.
    assert row["histories"][0]["drift_pct"] == pytest.approx(1.0)
    assert row["converged"] is True


def test_junction_system_keeps_case_in_inventory(tmp_path, monkeypatch, capsys):
    # Review round 2, point 2: B's system is a junction, constant is local.
    root = tmp_path / "cases"
    put(root, "a/system/controlDict", "x" * 20)
    put(root, "b/constant/fluid", "y" * 200)
    link = root / "b/system"
    if sys.platform == "win32":
        outside = put(tmp_path, "outside/controlDict", "application toyFoam;").parent
        subprocess.run(["cmd", "/c", "mklink", "/J", link, outside], check=True)
    else:
        put(link, "controlDict", "application toyFoam;")
        monkeypatch.setattr(
            Path, "is_junction", lambda path: path == link, raising=False
        )
    from scripts.reusable.case_keep import cases, report

    assert list(cases(root)) == [root / "a", root / "b"]
    assert keep(root / "b")["before_bytes"] == 200
    report(root, root / "a", root / "b")
    out = capsys.readouterr().out
    assert "The 2 cases under" in out and "total 220 bytes" in out


@pytest.mark.parametrize(
    "where,kind",
    [
        ("postProcessing/forcesB", "symlink"),
        ("postProcessing/forcesB", "junction"),
        ("postProcessing/region1/forcesB", "junction"),
        ("postProcessing/forcesB", "dangling"),
    ],
)
def test_linked_function_object_folder_blocks_pass(tmp_path, monkeypatch, where, kind):
    # Review round 6, point 2: forcesB holds a failing history the walk skips.
    root = tmp_path / "case"
    put(root, "system/controlDict", "application simpleFoam;")
    put(root, "postProcessing/forcesA/0/force.dat", "0 100 0 0\n1 100 0 0")
    outside = put(tmp_path, "outside/0/force.dat", "0 100 0 0\n1 200 0 0").parents[1]
    link = root / where
    link.parent.mkdir(parents=True, exist_ok=True)
    if kind == "symlink":
        link.symlink_to(outside, target_is_directory=True)
    elif kind == "dangling":
        link.symlink_to(tmp_path / "missing", target_is_directory=True)
    elif sys.platform == "win32":
        subprocess.run(["cmd", "/c", "mklink", "/J", link, outside], check=True)
    else:
        put(link, "0/force.dat", "0 100 0 0\n1 200 0 0")
        monkeypatch.setattr(
            Path, "is_junction", lambda path: path == link, raising=False
        )
    result = keep(root, window=1, limit_pct=1)
    assert result["skipped_links"] == [where]
    assert result["converged"] is None
    assert {"source": where, "converged": None}.items() <= result["histories"][0].items()
    assert result["histories"][1]["converged"] is True


def test_linked_file_beside_healthy_history_still_passes(tmp_path):
    root = tmp_path / "case"
    put(root, "system/controlDict", "application simpleFoam;")
    put(root, "postProcessing/forcesA/0/force.dat", "0 100 0 0\n1 100 0 0")
    notes = put(tmp_path, "notes.txt", "n")
    (root / "postProcessing/readme").symlink_to(notes)
    (root / "postProcessing/forcesA/notes").symlink_to(notes)
    result = keep(root, window=1, limit_pct=1)
    assert len(result["skipped_links"]) == 2
    assert result["converged"] is True
