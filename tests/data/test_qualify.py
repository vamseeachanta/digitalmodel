# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Content-trim qualification: code and configuration first, a disposition per candidate (#2554)."""
import importlib.util
import os
from pathlib import Path

import pytest


SCRIPT = Path(__file__).resolve().parents[2] / "scripts/data/qualify.py"


@pytest.fixture
def qualify():
    spec = importlib.util.spec_from_file_location("store_qualify", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def write(root, rel, text="x", mode=None):
    path = root / rel
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(text)
    if mode is not None:
        os.chmod(path, mode)
    return rel


@pytest.mark.parametrize(
    "rel, text, mode, kind",
    [
        ("docs/examples/run_model.py", "print(1)\n", None, "executable"),
        ("docs/examples/run", "#!/bin/sh\necho hi\n", None, "executable"),
        ("docs/examples/solve", "binary", 0o755, "executable"),
        ("docs/examples/case.yml", "a: 1\n", None, "configuration"),
        ("docs/examples/Makefile", "all:\n", None, "configuration"),
        ("docs/examples/figure.png", "png", None, "documentation"),
        ("data/table.csv", "a,b\n", None, "data"),
    ],
)
def test_code_and_configuration_win_over_documentation_directory(qualify, tmp_path, rel, text, mode, kind):
    write(tmp_path, rel, text, mode)
    assert qualify.classify(tmp_path, rel) == kind


def test_every_candidate_gets_one_disposition(qualify, tmp_path):
    figure = write(tmp_path, "docs/a/figure.png", "png")
    used = write(tmp_path, "docs/a/ship.igs", "igs")
    script = write(tmp_path, "docs/a/run.py", "print(1)\n")
    write(tmp_path, "src/model.py", "open('docs/a/ship.igs')\n")
    rows = qualify.qualify(tmp_path, [figure, used, script, "docs/a/missing.dat"])
    by_path = {row["path"]: row for row in rows}
    assert [row["path"] for row in rows] == [figure, used, script, "docs/a/missing.dat"]
    assert by_path[figure]["disposition"] == "REVIEW_REQUIRED"
    assert by_path[used]["disposition"] == "RETAIN_REQUIRED"
    assert by_path[used]["evidence"] == "consumer:src/model.py"
    assert by_path[script]["disposition"] == "RETAIN_REQUIRED"
    assert by_path[script]["evidence"] == "kind:executable"
    assert by_path["docs/a/missing.dat"]["disposition"] == "RETAIN_UNRESOLVED"


def test_a_candidate_does_not_count_as_its_own_or_another_candidates_consumer(qualify, tmp_path):
    first = write(tmp_path, "docs/a/one.txt", "see docs/a/two.bin\n")
    second = write(tmp_path, "docs/a/two.bin", "two")
    rows = qualify.qualify(tmp_path, [first, second])
    assert [row["disposition"] for row in rows] == ["REVIEW_REQUIRED", "REVIEW_REQUIRED"]


def test_an_unreadable_consumer_leaves_the_candidate_unresolved(qualify, tmp_path):
    figure = write(tmp_path, "docs/a/figure.png", "png")
    write(tmp_path, "src/locked.py", "x", 0o000)
    if os.access(tmp_path / "src/locked.py", os.R_OK):
        pytest.skip("running with permission to read a mode-000 file")
    rows = qualify.qualify(tmp_path, [figure])
    assert rows[0]["disposition"] == "RETAIN_UNRESOLVED"
    assert rows[0]["evidence"] == "unreadable:src/locked.py"


@pytest.mark.parametrize(
    "bad", [None, True, 3, b"docs/a.png", "", "/etc/passwd", "../outside.txt", "docs/../../x", "docs/a\x00.png", float("nan")]
)
def test_malformed_candidate_paths_are_refused(qualify, tmp_path, bad):
    with pytest.raises((TypeError, ValueError)):
        qualify.qualify(tmp_path, [bad])


def test_cli_writes_a_tsv_row_per_candidate(qualify, tmp_path, capsys):
    figure = write(tmp_path, "docs/a/figure.png", "png")
    script = write(tmp_path, "docs/a/run.py", "print(1)\n")
    assert qualify.main(["--root", str(tmp_path), figure, script]) == 0
    lines = capsys.readouterr().out.splitlines()
    assert lines == [
        "path\tkind\tdisposition\tevidence",
        f"{figure}\tdocumentation\tREVIEW_REQUIRED\t",
        f"{script}\texecutable\tRETAIN_REQUIRED\tkind:executable",
    ]
