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


@pytest.mark.parametrize(
    "consumer",
    [
        "aqwa run docs/a/vessel\n",  # solver argument without the extension
        "run('vessel')\n",  # quoted bare stem
        "vessel",  # the stem is the whole file: first and last byte
        "see vessel.\n",  # sentence full stop, not another extension
    ],
)
def test_an_extensionless_argument_retains_the_candidate(qualify, tmp_path, consumer):
    model = write(tmp_path, "docs/a/vessel.owd", "owd")
    write(tmp_path, "src/run.sh", consumer)
    rows = qualify.qualify(tmp_path, [model])
    assert rows[0]["disposition"] == "RETAIN_REQUIRED"
    assert rows[0]["evidence"] == "argument:src/run.sh"


@pytest.mark.parametrize(
    "consumer",
    [
        "aqwa run docs/a/vessel.lis\n",  # another file with the same stem
        "run('vessel_2')\n",  # a longer identifier
        "run('myvessel')\n",
        "run('vessel-b')\n",
        "Vessel\n",  # names match case-sensitively, as for full names
    ],
)
def test_a_longer_token_or_another_extension_is_not_an_argument(qualify, tmp_path, consumer):
    model = write(tmp_path, "docs/a/vessel.owd", "owd")
    write(tmp_path, "src/run.sh", consumer)
    assert qualify.qualify(tmp_path, [model])[0]["disposition"] == "REVIEW_REQUIRED"


def test_a_full_name_reference_wins_over_an_argument(qualify, tmp_path):
    model = write(tmp_path, "docs/a/vessel.owd", "owd")
    write(tmp_path, "src/a.sh", "run vessel\n")
    write(tmp_path, "src/b.py", "open('vessel.owd')\n")
    assert qualify.qualify(tmp_path, [model])[0]["evidence"] == "consumer:src/b.py"


def test_a_name_without_extension_and_a_regex_stem_are_handled(qualify, tmp_path):
    bare = write(tmp_path, "docs/a/README", "doc")
    odd = write(tmp_path, "docs/a/a+b(1).png", "png")
    write(tmp_path, "src/x.txt", "aab1 and README.md\n")
    rows = qualify.qualify(tmp_path, [bare, odd])
    assert rows[0]["evidence"] == "consumer:src/x.txt"  # full-name substring, unchanged
    assert rows[1]["disposition"] == "REVIEW_REQUIRED"  # '+' and '(' are literal


@pytest.mark.parametrize("suffix", [".lsp", ".cpp", ".geo"])
def test_retain_non_executable_sources_under_docs(qualify, tmp_path, suffix):
    rel = write(tmp_path, "docs/model" + suffix, mode=0o644)
    assert qualify.qualify(tmp_path, [rel])[0]["disposition"] == "RETAIN_REQUIRED"


def test_unreadable_candidate_keeps_all_rows(qualify, tmp_path, monkeypatch):
    paths = [write(tmp_path, "docs/" + name) for name in ("a.png", "locked.png", "b.png", "c.png")]

    def guarded_open(path, mode):
        if path == tmp_path / paths[1]:
            raise PermissionError
        return open(path, mode)

    monkeypatch.setattr(qualify, "open", guarded_open, raising=False)
    rows = qualify.qualify(tmp_path, paths)
    assert [r["path"] for r in rows] == paths
    assert rows[1]["disposition"] == "RETAIN_UNRESOLVED"
    assert rows[1]["evidence"] == "unreadable:docs/locked.png"
    assert rows[-1]["disposition"] == "REVIEW_REQUIRED"


def test_unscanned_directory_keeps_possible_dependencies(qualify, tmp_path, monkeypatch):
    rel = write(tmp_path, "docs/anchor.png")
    write(tmp_path, "src/model.py", "anchor.png")
    scandir = os.scandir

    def guarded_scandir(path):
        if Path(path) == tmp_path / "src":
            raise PermissionError(13, "denied", str(path))
        return scandir(path)

    monkeypatch.setattr(os, "scandir", guarded_scandir)
    row, = qualify.qualify(tmp_path, [rel])
    assert row["disposition"] == "RETAIN_UNRESOLVED"
    assert row["evidence"] == "unreadable:src"
