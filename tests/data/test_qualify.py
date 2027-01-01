# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Content-trim qualification: code and configuration first, a disposition per candidate (#2554)."""
import datetime
import importlib.util
import os
from pathlib import Path

import numpy as np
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


# Follow-up to #7776 (after-merge read).

ROLL = {  # the docs/domains/hydrodynamics/roll-damping case in miniature
    "fig-schematic.svg": "<svg/>",
    "README.md": "roll damping\n",
    "build_report.py": "(HERE / 'fig-schematic.svg').read_text()\n",
}


@pytest.mark.parametrize("others", [[], ["README.md"], ["build_report.py"], ["README.md", "build_report.py"]])
def test_an_input_is_retained_alone_and_beside_its_retained_consumer(qualify, tmp_path, others):
    for rel, text in ROLL.items():
        write(tmp_path, rel, text)
    rows = qualify.qualify(tmp_path, ["fig-schematic.svg", *others])
    assert rows[0]["disposition"] == "RETAIN_REQUIRED"
    assert rows[0]["evidence"] == "consumer:build_report.py"


def test_retention_through_retained_candidates_is_transitive(qualify, tmp_path):
    build = write(tmp_path, "docs/build.py", "open('page.md')\n")
    page = write(tmp_path, "docs/page.md", "![](fig.png) and run vessel\n")
    figure = write(tmp_path, "docs/fig.png", "png")
    model = write(tmp_path, "docs/vessel.owd", "owd")
    rows = qualify.qualify(tmp_path, [figure, model, page, build])
    assert [(r["disposition"], r["evidence"]) for r in rows] == [
        ("RETAIN_REQUIRED", "consumer:docs/page.md"),
        ("RETAIN_REQUIRED", "argument:docs/page.md"),
        ("RETAIN_REQUIRED", "consumer:docs/build.py"),
        ("RETAIN_REQUIRED", "kind:executable"),
    ]


def test_a_retained_candidate_naming_itself_is_not_its_own_consumer(qualify, tmp_path):
    page = write(tmp_path, "docs/page.md", "this is page.md\n")
    note = write(tmp_path, "docs/note.md", "page.md\n")  # a review candidate does not protect
    rows = qualify.qualify(tmp_path, [page, note])
    assert [r["disposition"] for r in rows] == ["REVIEW_REQUIRED", "REVIEW_REQUIRED"]
    script = write(tmp_path, "docs/run.py", "# run.py\n")
    assert qualify.qualify(tmp_path, [script])[0]["evidence"] == "kind:executable"


@pytest.mark.parametrize(
    "rel, text",
    [
        ("docs/api/onelab_run_auto.c", "#include <stdio.h>\nint main(void) { return 0; }\n"),
        ("docs/api/gmsh.h", "void f(void);\n"),
        ("docs/api/julia_exception.jl", "import gmsh\ngmsh.initialize()\n"),
        ("docs/api/model.f90", "program p\nend program p\n"),
    ],
)
def test_c_julia_and_fortran_sources_under_docs_are_code(qualify, tmp_path, rel, text):
    write(tmp_path, rel, text, 0o644)
    assert qualify.classify(tmp_path, rel) == "executable"
    assert qualify.qualify(tmp_path, [rel])[0]["disposition"] == "RETAIN_REQUIRED"


BANNER = "/*--------------------------------*- C++ -*----------------------------------*\\\n  =========\n\\*---------------------------------------------------------------------------*/\n"


@pytest.mark.parametrize(
    "text",
    [
        "FoamFile { version 2.0; format ascii; class dictionary; object controlDict; }\napplication pimpleFoam;\n",
        BANNER + "FoamFile\n{\n    version 2.0;\n}\n",
        "// comment\n\n  FoamFile\n{\n}\n",
    ],
)
def test_an_openfoam_dictionary_under_docs_is_configuration(qualify, tmp_path, text):
    rel = write(tmp_path, "docs/api/cfd/cases/cylinder_re100/system/controlDict", text, 0o644)
    assert qualify.classify(tmp_path, rel) == "configuration"
    assert qualify.qualify(tmp_path, [rel])[0]["evidence"] == "kind:configuration"


@pytest.mark.parametrize("text", ["The FoamFile header comes first.\n", "", "/* unterminated FoamFile", "foamfile {}\n"])
def test_text_that_only_mentions_foamfile_stays_documentation(qualify, tmp_path, text):
    rel = write(tmp_path, "docs/api/notes", text, 0o644)
    assert qualify.classify(tmp_path, rel) == "documentation"


def test_a_symlinked_consumer_outside_the_root_does_not_decide(qualify, tmp_path):
    root = tmp_path / "root"
    figure = write(root, "a.png", "png")
    outside = write(tmp_path, "sibling.txt", "a.png\n")
    os.symlink(tmp_path / outside, root / "reference")
    row, = qualify.qualify(root, [figure])
    assert (row["disposition"], row["evidence"]) == ("RETAIN_UNRESOLVED", "outside:reference")


def test_a_candidate_beneath_a_symlinked_directory_is_not_read(qualify, tmp_path):
    root = tmp_path / "root"
    root.mkdir()
    write(tmp_path, "elsewhere/b.png", "png", 0o755)
    os.symlink(tmp_path / "elsewhere", root / "linked")
    os.symlink(tmp_path / "elsewhere/b.png", root / "direct.png")
    rows = qualify.qualify(root, ["linked/b.png", "direct.png"])
    assert [(r["kind"], r["disposition"], r["evidence"]) for r in rows] == [
        ("", "RETAIN_UNRESOLVED", "outside:linked/b.png"),
        ("", "RETAIN_UNRESOLVED", "outside:direct.png"),
    ]


def test_symlinks_inside_the_root_are_followed(qualify, tmp_path):
    real = tmp_path / "real"
    figure = write(real, "docs/a.png", "png")
    write(real, "src/model.txt", "a.png\n")
    os.symlink(real / "src/model.txt", real / "alias.txt")
    os.symlink(real, tmp_path / "root")  # the root itself may be a link
    row, = qualify.qualify(tmp_path / "root", [figure])
    assert (row["disposition"], row["evidence"]) == ("RETAIN_REQUIRED", "consumer:alias.txt")


@pytest.mark.parametrize("name", ["x\ty.png", "x\ny.png", "x\ry.png", "x\u2028y.png", "x\x0cy.png", "x\udcffy.png"])
def test_cli_escapes_separators_in_paths(qualify, tmp_path, capsys, name):
    assert qualify.main(["--root", str(tmp_path), name]) == 0
    lines = capsys.readouterr().out.split("\n")
    assert lines[-1] == "" and len(lines) == 3
    fields = lines[1].split("\t")
    assert len(fields) == 4 and fields[1:] == ["", "RETAIN_UNRESOLVED", "missing"]
    assert all(ch.isprintable() for ch in lines[1].replace("\t", ""))
    assert qualify.unescape_field(fields[0]) == name


def test_cli_escapes_a_newline_in_a_consumer_name(qualify, tmp_path, capsys):
    figure = write(tmp_path, "docs/fig.png", "png")
    write(tmp_path, "src/a\nb\\c.txt", "fig.png\n")
    assert qualify.main(["--root", str(tmp_path), figure]) == 0
    out = capsys.readouterr().out
    assert out.count("\n") == 2
    evidence = out.split("\n")[1].split("\t")[3]
    assert evidence == "consumer:src/a\\nb\\\\c.txt"
    assert qualify.unescape_field(evidence) == "consumer:src/a\nb\\c.txt"


@pytest.mark.parametrize("text", ["plain", "a\\b", "\\t", "\\", "\t\n\\x", "é\u2029\x00\x7f\udc80"])
def test_field_escaping_round_trips(qualify, text):
    escaped = qualify.escape_field(text)
    assert "\t" not in escaped and len(escaped.splitlines()) <= 1
    assert qualify.unescape_field(escaped) == text


@pytest.mark.parametrize("bad", ["x\\q", "x\\", "x\\x4", "x\\u12"])
def test_malformed_escapes_are_refused(qualify, bad):
    with pytest.raises(ValueError):
        qualify.unescape_field(bad)


def test_bare_text_candidates_and_bad_roots_are_refused(qualify, tmp_path):
    write(tmp_path, "a.png")
    with pytest.raises(TypeError):
        qualify.qualify(tmp_path, "a.png")  # would be read one character at a time
    with pytest.raises(TypeError):
        qualify.qualify(tmp_path, b"a.png")
    for root in (None, True, 3, bytes(tmp_path), float("nan")):
        with pytest.raises(TypeError):
            qualify.qualify(root, ["a.png"])
    with pytest.raises(ValueError):
        qualify.qualify(tmp_path / "absent", ["a.png"])
    with pytest.raises(ValueError):
        qualify.qualify(tmp_path / "a.png", ["a.png"])


def test_an_undecodable_file_name_matches_its_bytes(qualify, tmp_path):
    name = os.fsdecode(b"fig\xff.png")  # how os.walk and sys.argv carry a non-UTF-8 name
    (tmp_path / "docs").mkdir()
    (tmp_path / "docs" / name).write_bytes(b"png")
    write(tmp_path, "src/model.txt", "x")
    (tmp_path / "src/model.txt").write_bytes(b"open('fig\xff.png')\n")
    row, = qualify.qualify(tmp_path, ["docs/" + name])
    assert (row["disposition"], row["evidence"]) == ("RETAIN_REQUIRED", "consumer:src/model.txt")


@pytest.mark.parametrize("bad", [".", "a\ud800.png", np.bool_(True), np.int64(1), np.timedelta64(1, "s"), np.datetime64("2026-01-01"), 1j, datetime.date(2026, 1, 1), datetime.timedelta(1), np.ma.masked])
def test_more_malformed_candidates_are_refused(qualify, tmp_path, bad):
    with pytest.raises((TypeError, ValueError)):
        qualify.qualify(tmp_path, [bad])


def test_a_link_to_a_candidate_retains_it_and_retained_scans_skip_missing(qualify, tmp_path):
    figure = write(tmp_path, "docs/fig.png", "png")
    os.symlink(tmp_path / figure, tmp_path / "current.png")
    script = write(tmp_path, "docs/run.py", "open('gone.png'); open('fig.png')\n")
    note = write(tmp_path, "docs/note.png", "png")
    rows = qualify.qualify(tmp_path, [figure, "docs/gone.png", script, note])
    assert [(r["disposition"], r["evidence"]) for r in rows] == [
        ("RETAIN_REQUIRED", "link:current.png"),
        ("RETAIN_UNRESOLVED", "missing"),
        ("RETAIN_REQUIRED", "kind:executable"),
        ("REVIEW_REQUIRED", ""),  # a missing file named by a retained one is not read
    ]
