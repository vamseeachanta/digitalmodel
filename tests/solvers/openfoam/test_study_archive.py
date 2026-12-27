# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""Archive index, retention rule and restore comparison (#4837).

The run folder is the committed DTCHull benchmark record
(``docs/domains/cfd/benchmarks/dtchull``: manifest, summary, force history,
template MD5 list) with two synthetic archive members added: a placeholder
``results.tar.zst`` and ``final.tar.zst``. Their bytes are made up; only their
checksums are used. The restored runs are synthetic copies of the record with
edited values; no solver ran.
"""

from __future__ import annotations

import copy
import hashlib
import json
import os
from pathlib import Path
import shutil
import subprocess
import sys
import tarfile

import pytest

from digitalmodel.solvers.openfoam.study_archive import (
    ArchiveError,
    append_row,
    archive_checksum,
    compare_restore,
    index_row,
    main,
    read_index,
    resolve_quantity,
    retention_plan,
    template_sha256,
    verify_archive,
)

REPO = Path(__file__).resolve().parents[3]
DTC = REPO / "docs" / "domains" / "cfd" / "benchmarks" / "dtchull"
RESTORE_SH = REPO / "scripts" / "cfd" / "restore_case.sh"
QTY = "forces.components.total_x.mean"
STAMP = "2026-12-20T00:00:00+00:00"


@pytest.fixture()
def store(tmp_path: Path) -> Path:
    run = tmp_path / "store" / "dtchull" / "dtchull-np16"
    run.mkdir(parents=True)
    for name in ("manifest.json", "summary.json", "forces.csv.gz", "template-md5.txt"):
        shutil.copy(DTC / name, run / name)
    (run / "results.tar.zst").write_bytes(b"synthetic results archive\n")
    (run / "final.tar.zst").write_bytes(b"synthetic final fields\n")
    return tmp_path / "store"


def _row(store: Path, **kw) -> dict:
    kw.setdefault("quoted", False)
    return index_row(store / "dtchull" / "dtchull-np16", study="dtchull", machine_class="C",
                     archive_root=store, indexed_utc=STAMP, **kw)


# ---------------------------------------------------------------- hashes


def test_template_hash_ignores_line_order() -> None:
    text = (DTC / "template-md5.txt").read_text(encoding="utf-8")
    h1, n1 = template_sha256(text)
    h2, n2 = template_sha256("\n".join(reversed(text.splitlines())) + "\n\n")
    assert (h1, n1) == (h2, n2)
    assert n1 == 28  # 28 lines in the DTCHull MD5 list
    canon = "\n".join(sorted((ln for ln in text.splitlines()), key=lambda s: s.split(None, 1)[1]))
    assert h1 == hashlib.sha256(canon.encode()).hexdigest()


def test_template_hash_refuses_bad_and_conflicting_lines() -> None:
    with pytest.raises(ArchiveError, match="line 1"):
        template_sha256("not an md5 line\n")
    with pytest.raises(ArchiveError, match="twice"):
        template_sha256(f"{'a' * 32}  Allrun\n{'b' * 32}  Allrun\n")
    with pytest.raises(ArchiveError, match="no file"):
        template_sha256("\n")


# ---------------------------------------------------------------- index


def test_index_row_of_the_dtchull_record(store: Path) -> None:
    row = _row(store)
    assert row["schema"] == "dm-cfd-study-index/1"
    assert (row["study"], row["run"], row["machine_class"]) == ("dtchull", "dtchull-np16", "C")
    assert row["openfoam"]["version"] == "v2606"
    assert row["openfoam"]["build"] == "_481094f-20260618 OPENFOAM=2606 version=2606"
    assert row["mesh_cells"] == 845539
    assert row["wall_s"] == 10512
    assert row["decomposition"]["ranks"] == 16
    assert row["decomposition"]["status"] == "not recorded"
    assert row["decomposition"]["partition_sha256"] is None
    assert row["template"]["files"] == 28
    assert row["case_yaml"] == {"status": "none: run from a case template"}
    total_x = row["result_summary"]["forces"]["components"]["total_x"]
    assert total_x["mean"] == pytest.approx(-15.87238135, rel=1e-12)
    assert total_x["half_range_pct"] == pytest.approx(2.428337572673046, rel=1e-12)
    assert row["result_summary"]["yPlus"]["hull"]["average"] == pytest.approx(66.31337)
    assert row["result_summary"]["residuals_final"]["p_rgh"] == pytest.approx(5.3313e-05)
    files = row["archive"]["files"]
    assert set(files) == {"manifest.json", "summary.json", "forces.csv.gz", "template-md5.txt",
                          "results.tar.zst", "final.tar.zst"}
    assert files["results.tar.zst"] == {
        "bytes": 26, "sha256": hashlib.sha256(b"synthetic results archive\n").hexdigest()}
    assert row["archive"]["path"] == "dtchull/dtchull-np16"
    assert row["archive"]["checksum"] == archive_checksum(files)
    assert "host" not in json.dumps(row)


def test_index_row_records_partition_and_case_yaml(store: Path, tmp_path: Path) -> None:
    run = store / "dtchull" / "dtchull-np16"
    (run / "decomposition-record.json").write_text(json.dumps(
        {"partition_sha256": "1" * 64, "mesh_sha256": "2" * 64, "method": "manual"}), encoding="utf-8")
    yaml = tmp_path / "case.yaml"
    yaml.write_text("speed: 1.668\n", encoding="utf-8")
    row = _row(store, case_yaml=yaml)
    assert row["decomposition"]["status"] == "recorded"
    assert row["decomposition"]["partition_sha256"] == "1" * 64
    assert row["case_yaml"] == {"name": "case.yaml", "sha256": hashlib.sha256(b"speed: 1.668\n").hexdigest()}


@pytest.mark.parametrize("edit, match", [
    (lambda run: (run / "results.tar.zst").unlink(), "lacks results.tar.zst"),
    (lambda run: _set(run, "allrun_rc", 1), "only finished runs"),
    (lambda run: _set(run, "schema", "other/1"), "manifest schema"),
])
def test_index_row_refuses_unfinished_or_incomplete_runs(store: Path, edit, match) -> None:
    edit(store / "dtchull" / "dtchull-np16")
    with pytest.raises(ArchiveError, match=match):
        _row(store)


def _set(run: Path, key: str, value) -> None:
    man = json.loads((run / "manifest.json").read_text(encoding="utf-8"))
    man[key] = value
    (run / "manifest.json").write_text(json.dumps(man), encoding="utf-8")


def test_index_row_refuses_bad_names_and_roots(store: Path, tmp_path: Path) -> None:
    run = store / "dtchull" / "dtchull-np16"
    with pytest.raises(ArchiveError, match="machine class"):
        index_row(run, study="dtchull", machine_class="E", archive_root=store)
    with pytest.raises(ArchiveError, match="study name"):
        index_row(run, study="../x", machine_class="C", archive_root=store)
    with pytest.raises(ArchiveError, match="not under"):
        index_row(run, study="dtchull", machine_class="C", archive_root=tmp_path / "elsewhere")
    (run / "final.tar.zst").unlink()
    with pytest.raises(ArchiveError, match="quoted run must keep"):
        _row(store, quoted=True)


def test_append_refuses_a_second_row_for_one_run(store: Path) -> None:
    index = store / "study-index.jsonl"
    append_row(index, _row(store))
    with pytest.raises(ArchiveError, match="never replaced"):
        append_row(index, _row(store, quoted=True))
    rows = read_index(index)
    assert len(rows) == 1 and rows[0]["quoted"] is False


def test_read_index_refuses_foreign_rows(tmp_path: Path) -> None:
    index = tmp_path / "i.jsonl"
    index.write_text('{"schema": "other"}\n', encoding="utf-8")
    with pytest.raises(ArchiveError, match="schema"):
        read_index(index)
    assert read_index(tmp_path / "absent.jsonl") == []


# ---------------------------------------------------------------- verify and retention


def test_verify_detects_a_changed_file(store: Path) -> None:
    row = _row(store)
    assert verify_archive(row, store) == []
    (store / "dtchull" / "dtchull-np16" / "summary.json").write_text("{}", encoding="utf-8")
    assert verify_archive(row, store) == ["summary.json: SHA-256 differs from the index"]
    tampered = copy.deepcopy(row)
    tampered["archive"]["files"]["summary.json"]["bytes"] = 1
    assert "archive checksum does not match the row's file list" in verify_archive(tampered, store)


def test_retention_deletes_final_fields_of_unquoted_runs_only(store: Path) -> None:
    run = store / "dtchull" / "dtchull-np16"
    (run / "notes.txt").write_text("kept\n", encoding="utf-8")
    row = _row(store)
    plan = {a.path.rsplit("/", 1)[1]: a.action for a in retention_plan([row], store)}
    assert plan == {"final.tar.zst": "delete", "forces.csv.gz": "keep", "manifest.json": "keep",
                    "notes.txt": "keep: unclassified", "results.tar.zst": "keep",
                    "summary.json": "keep", "template-md5.txt": "keep"}
    quoted = _row(store, quoted=True)
    assert all(a.action != "delete" for a in retention_plan([quoted], store))


def test_retention_keeps_final_fields_that_differ_from_the_index(store: Path) -> None:
    row = _row(store)
    (store / "dtchull" / "dtchull-np16" / "final.tar.zst").write_bytes(b"other\n")
    acts = [a for a in retention_plan([row], store) if a.path.endswith("final.tar.zst")]
    assert acts[0].action == "keep: unclassified"


def test_cli_index_verify_retention_apply(store: Path, capsys) -> None:
    index = store / "study-index.jsonl"
    run = store / "dtchull" / "dtchull-np16"
    assert main(["index", str(run), "--index", str(index), "--archive-root", str(store),
                 "--study", "dtchull", "--machine-class", "C"]) == 0
    assert main(["verify", "--index", str(index), "--archive-root", str(store)]) == 0
    assert main(["retention", "--index", str(index), "--archive-root", str(store)]) == 0
    assert (run / "final.tar.zst").exists()  # plan only
    assert main(["retention", "--index", str(index), "--archive-root", str(store), "--apply"]) == 0
    assert not (run / "final.tar.zst").exists()
    # The pruned final fields of an unquoted run are not a verification failure.
    assert main(["verify", "--index", str(index), "--archive-root", str(store)]) == 0
    assert main(["index", str(run), "--index", str(index), "--archive-root", str(store),
                 "--study", "dtchull", "--machine-class", "C"]) == 2
    assert "never replaced" in capsys.readouterr().err


# ---------------------------------------------------------------- restore comparison


def _restored(tmp_path: Path, *, total_x: float, cells: int = 845539, build: str | None = None,
              rc: int = 0) -> Path:
    out = tmp_path / "restored"
    out.mkdir(exist_ok=True)
    man = json.loads((DTC / "manifest.json").read_text(encoding="utf-8"))
    man.update(mesh_cells=cells, allrun_rc=rc)
    man["decomposition"]["ranks"] = 20
    if build is not None:
        man["openfoam"]["build"] = build
    summ = json.loads((DTC / "summary.json").read_text(encoding="utf-8"))
    summ["forces"]["components"]["total_x"]["mean"] = total_x
    (out / "manifest.json").write_text(json.dumps(man), encoding="utf-8")
    (out / "summary.json").write_text(json.dumps(summ), encoding="utf-8")
    return out


def test_restore_agrees_within_the_stated_spread(store: Path, tmp_path: Path) -> None:
    row = _row(store)
    # -16.0 N against -15.87238135 N: |0.12761865| / 15.87238135 = 0.80403 %.
    res = compare_restore(row, _restored(tmp_path, total_x=-16.0), quantity=QTY, spread_pct=2.5,
                          spread_source="programme section 1.2", machine_class="B")
    assert res.agrees, res.message()
    assert res.checks["difference_pct"] == pytest.approx(0.80403, abs=5e-5)
    assert res.checks["ranks"] == [16, 20]
    assert res.checks["machine_class"] == ["C", "B"]


def test_restore_outside_spread_or_other_mesh_or_build_fails(store: Path, tmp_path: Path) -> None:
    row = _row(store)
    kw = dict(quantity=QTY, spread_source="stated", machine_class="B")
    res = compare_restore(row, _restored(tmp_path, total_x=-16.0), spread_pct=0.5, **kw)
    assert not res.agrees and "0.804 % > spread 0.5 %" in res.message()
    res = compare_restore(row, _restored(tmp_path, total_x=-15.9, cells=845540), spread_pct=2.5, **kw)
    assert not res.agrees and "mesh_cells: archived 845539, restored 845540" in res.message()
    res = compare_restore(row, _restored(tmp_path, total_x=-15.9, build="other"), spread_pct=2.5, **kw)
    assert not res.agrees and "openfoam_build" in res.message()
    res = compare_restore(row, _restored(tmp_path, total_x=-15.9, rc=1), spread_pct=2.5, **kw)
    assert not res.agrees and "returned 1" in res.message()


def test_restore_on_the_same_machine_class_is_not_the_done_condition(store: Path, tmp_path: Path) -> None:
    row = _row(store)
    restored = _restored(tmp_path, total_x=-15.9)
    res = compare_restore(row, restored, quantity=QTY, spread_pct=2.5, spread_source="s", machine_class="C")
    assert not res.agrees and "another class is required" in res.message()
    res = compare_restore(row, restored, quantity=QTY, spread_pct=2.5, spread_source="s",
                          machine_class="C", require_other_class=False)
    assert res.agrees


@pytest.mark.parametrize("spread, source, quantity, match", [
    (0.0, "s", QTY, "positive percentage"),
    (float("nan"), "s", QTY, "positive percentage"),
    (2.5, "  ", QTY, "spread-source"),
    (2.5, "s", "forces.components.nope.mean", "not found"),
    (2.5, "s", "forces.components.total_x", "not a finite number"),
])
def test_restore_refuses_unstated_spread_and_bad_quantity(store, tmp_path, spread, source, quantity, match):
    with pytest.raises(ArchiveError, match=match):
        compare_restore(_row(store), _restored(tmp_path, total_x=-15.9), quantity=quantity,
                        spread_pct=spread, spread_source=source, machine_class="B")


def test_resolve_quantity_reads_nested_values() -> None:
    assert resolve_quantity({"a": {"b": 2}}, "a.b") == 2.0
    with pytest.raises(ArchiveError):
        resolve_quantity({"a": {"b": True}}, "a.b")


# ---------------------------------------------------------------- restore script


STUB = """#!/usr/bin/env bash
# Stub of rerun_case.sh: records its arguments and the template it was given,
# then writes a synthetic restored run (no solver).
set -e
while [ $# -gt 0 ]; do
  case "$1" in --case) C="$2";; --out) O="$2";; --name) N="$2";; esac; shift
done
mkdir -p "$O/$N"
cp "$C/system/controlDict" "$O/$N/controlDict.seen"
cp "$RESTORED_MANIFEST" "$O/$N/manifest.json"
cp "$RESTORED_SUMMARY" "$O/$N/summary.json"
"""


@pytest.mark.skipif(shutil.which("zstd") is None or shutil.which("bash") is None
                    or shutil.which("md5sum") is None, reason="needs bash, md5sum and zstd")
def test_restore_script_end_to_end_with_a_stub_run(tmp_path: Path) -> None:
    # Template: two files, MD5 list as rerun_case.sh writes it.
    tmpl = tmp_path / "template"
    (tmpl / "system").mkdir(parents=True)
    (tmpl / "constant").mkdir()
    (tmpl / "Allrun").write_text("#!/bin/sh\n", encoding="utf-8")
    (tmpl / "system" / "controlDict").write_text("endTime 10;\n", encoding="utf-8")
    md5 = "".join(f"{hashlib.md5((tmpl / p).read_bytes()).hexdigest()}  {p}\n"
                  for p in ("Allrun", "system/controlDict"))
    # Archived run: manifest and summary from the DTCHull record, real results.tar.zst.
    store = tmp_path / "store"
    run = store / "s1" / "run1"
    run.mkdir(parents=True)
    shutil.copy(DTC / "manifest.json", run)
    shutil.copy(DTC / "summary.json", run)
    (run / "template-md5.txt").write_text(md5, encoding="utf-8")
    src = tmp_path / "src"
    (src / "system").mkdir(parents=True)
    (src / "system" / "controlDict").write_text("endTime 4000; // archived\n", encoding="utf-8")
    with tarfile.open(tmp_path / "r.tar", "w") as tf:
        tf.add(src / "system", arcname="system")
    subprocess.run(["zstd", "-q", str(tmp_path / "r.tar"), "-o", str(run / "results.tar.zst")], check=True)
    index = store / "study-index.jsonl"
    append_row(index, index_row(run, study="s1", machine_class="C", archive_root=store / "s1"))
    restored = _restored(tmp_path, total_x=-16.0)
    stub = tmp_path / "stub.sh"
    stub.write_text(STUB, encoding="utf-8")
    stub.chmod(0o755)
    env = {**os.environ, "RERUN_CASE": str(stub), "PYTHON": sys.executable,
           "RESTORED_MANIFEST": str(restored / "manifest.json"),
           "RESTORED_SUMMARY": str(restored / "summary.json"),
           }
    args = ["bash", str(RESTORE_SH), "--archive", str(run), "--case", str(tmpl),
            "--out", str(tmp_path / "out"), "--index", str(index), "--study", "s1",
            "--machine-class", "B", "--quantity", QTY, "--spread-pct", "2.5",
            "--spread-source", "stated for the test", "--name", "r1"]
    done = subprocess.run(args, env=env, capture_output=True, text=True)
    assert done.returncode == 0, done.stdout + done.stderr
    assert "restore agrees" in done.stdout
    assert (tmp_path / "out" / "r1" / "controlDict.seen").read_text() == "endTime 4000; // archived\n"
    result = json.loads((tmp_path / "out" / "r1" / "restore-comparison.json").read_text())
    assert result["agrees"] is True and result["difference_pct"] == pytest.approx(0.80403, abs=5e-5)
    # A template that differs from the archived MD5 list is refused before any run.
    (tmpl / "system" / "controlDict").write_text("endTime 11;\n", encoding="utf-8")
    done = subprocess.run(args[:-1] + ["r2"], env=env, capture_output=True, text=True)
    assert done.returncode == 1 and "template differs" in done.stderr
    assert not (tmp_path / "out" / "r2").exists()


def test_restore_spread_uses_shared_relative_error_operator_9146(store: Path, tmp_path: Path) -> None:
    """#9146: the restore spread goes through the shared relative_error operator.

    The caller's 2.5 % becomes the fraction limit 2.5 / 100 = 1/40, inclusive.
    """
    row = _row(store)
    res = compare_restore(row, _restored(tmp_path, total_x=-16.0), quantity=QTY, spread_pct=2.5,
                          spread_source="programme section 1.2", machine_class="B")
    record = res.checks["criterion"]
    assert record["status"] == "PASS"
    assert record["unit"] == "1"
    assert record["criterion"]["operator"] == "relative_error"
    assert record["criterion"]["comparator"] == "<="
    assert record["criterion"]["limit"] == {"value": "1/40", "unit": "1"}
    assert record["criterion"]["source"] == "programme section 1.2"
    assert record["value"]["value"] == "-16.0"
    assert res.checks["difference_pct"] == pytest.approx(0.80403, abs=5e-5)


def test_restore_spread_equal_in_written_decimals_agrees_9146(store: Path, tmp_path: Path) -> None:
    """#9146: |10.3 - 10.0| / 10.0 = 3 % exactly as written, within an inclusive 3 %.

    Binary floats give 3.000000000000007 % > 3 %; the shared operator compares
    the written decimals, so the inclusive check passes.
    """
    row = copy.deepcopy(_row(store))
    row["result_summary"]["forces"]["components"]["total_x"]["mean"] = 10.0
    res = compare_restore(row, _restored(tmp_path, total_x=10.3), quantity=QTY, spread_pct=3,
                          spread_source="stated", machine_class="B")
    assert res.agrees, res.message()
    assert res.checks["difference_pct"] == 3.0
    assert res.checks["criterion"]["status"] == "PASS"


def test_cli_runs_standalone_without_the_installed_package_9146() -> None:
    """#9146 review: restore_case.sh runs this file with ``python -I``; with -S no
    site-packages are on the path, as on an OpenFOAM host without digitalmodel."""
    script = REPO / "src" / "digitalmodel" / "solvers" / "openfoam" / "study_archive.py"
    done = subprocess.run([sys.executable, "-I", "-S", str(script), "--help"],
                          capture_output=True, text=True)
    assert done.returncode == 0, done.stderr


def test_restore_spread_source_with_surrounding_whitespace_9146(store: Path, tmp_path: Path) -> None:
    """#9146 review: a source with a trailing newline passes the text check and is stored stripped."""
    row = _row(store)
    res = compare_restore(row, _restored(tmp_path, total_x=-16.0), quantity=QTY, spread_pct=2.5,
                          spread_source=" programme section 1.2\n", machine_class="B")
    assert res.agrees, res.message()
    assert res.checks["criterion"]["criterion"]["source"] == "programme section 1.2"
