"""Exercise the CLI on a disposable module report built with the repository kit."""

import json
import shutil
import subprocess
import sys
from pathlib import Path

import pytest

from scripts.reusable import advance_report_revision as tool

SCRIPT = Path("scripts/reusable/advance_report_revision.py")
BUILDER = Path("scripts/reports/build_example_module_report.py")
BUNDLE = Path("docs/reports/modules/example")
CALC = Path("src/calc.py")
REQUEST = (
    "slug: example\ndate: 2026-12-26\nchange: 'Check \"layers\" <limit> & load.'\n"
)

# A synthetic report uses the real builder interface and manifest writer.
SOURCE = """\
import sys
from pathlib import Path

import module_report_kit as kit

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "src"))
import calc

CHANGES = [{"revision": "A", "date": "2026-12-25", "change": "Initial α."},]
SPEC = kit.ReportSpec(
    slug="example", title="Example", subtitle="", package="", reviewed_revision="",
    builder="scripts/reports/build_example_module_report.py",
    report_test="test_example.py", sources=["src/calc.py"], changes=CHANGES, readme_intro="",
)

def build(scratch, output_dir):
    kit.check_scratch(scratch)
    kit.build(SPEC, calc.results(), [""] * 10, output_dir)

kit.main(build, __doc__)
"""

CAPACITY = "def results():\n    return {{'capacity': {}}}\n"


def run(root, *args):
    return subprocess.run(
        [sys.executable, "-B", SCRIPT, "revision.yaml", *args],
        cwd=root,
        capture_output=True,
        text=True,
        encoding="utf-8",
    )


@pytest.fixture
def report(tmp_path, request):
    for name in (
        SCRIPT,
        "scripts/reusable/_guarded_replace.py",
        "scripts/reports/module_report_kit.py",
        "docs/api/_assets/brand.css",
        "docs/api/cfd/turbulent-flat-plate-verification.html",
    ):
        target = tmp_path / name
        target.parent.mkdir(parents=True, exist_ok=True)
        shutil.copyfile(tool.ROOT / name, target)
    (tmp_path / "test_example.py").touch()
    (tmp_path / CALC).parent.mkdir()
    (tmp_path / CALC).write_text(CAPACITY.format(100), encoding="utf-8")
    source = SOURCE
    if getattr(request, "param", None) == "inline":
        rows = [
            {"revision": letter, "date": "2026-12-25", "change": f"Entry {letter}"}
            for letter in "ABCDEFGHIJKLMNOPQRSTUVWXYZ"
        ]
        source = source.replace(
            next(line for line in SOURCE.splitlines() if line.startswith("CHANGES =")),
            "",
        )
        source = source.replace("changes=CHANGES", f"changes={rows!r}")
    (tmp_path / BUILDER).write_text(source, encoding="utf-8")
    (tmp_path / "revision.yaml").write_text(REQUEST, encoding="utf-8")
    subprocess.run(
        [
            sys.executable,
            "-B",
            BUILDER,
            "--scratch",
            tmp_path.parent / "scratch",
            "--output-dir",
            BUNDLE,
        ],
        cwd=tmp_path,
        check=True,
    )
    return tmp_path


def snapshot(root):
    # Displaced files kept by _guarded_replace are recovery copies, not
    # delivered files; test_guarded_replace.py checks their content.
    return {
        p: p.read_bytes()
        for p in root.rglob("*")
        if p.is_file() and not p.parent.name.startswith(".recovery-")
    }


def test_preview_advance_and_repeat(report):
    before = snapshot(report)
    preview = run(report, "--dry")
    assert preview.returncode == 0, preview.stderr
    assert json.loads(preview.stdout)["status"] == "planned"
    assert snapshot(report) == before

    result = run(report)
    assert result.returncode == 0, result.stderr
    check = json.loads(result.stdout)
    assert check["status"] == "advanced"
    assert check["revision"] == check["checked_revision"] == "B"
    assert check["earlier_rows_preserved"] == 1
    # The builder and the five report files are replaced; each old copy is kept.
    kept = list(report.rglob(".recovery-*/*"))
    assert len(kept) == 6 and all(f"kept at {p}" in result.stderr for p in kept)
    history = report / BUNDLE / "changes.json"
    assert json.loads(history.read_bytes()) == [
        *json.loads(before[history]),
        {
            "revision": "B",
            "date": "2026-12-26",
            "change": 'Check "layers" <limit> & load.',
        },
    ]
    after = snapshot(report)
    again = run(report)
    assert again.returncode == 0, again.stderr
    assert json.loads(again.stdout)["status"] == "unchanged"
    assert snapshot(report) == after


@pytest.mark.parametrize("old,new", [("Z", "AA"), ("AZ", "BA"), ("ZZ", "AAA")])
def test_carry(old, new):
    assert tool.successor(old) == new


@pytest.mark.parametrize(
    "text",
    [
        REQUEST.replace("example", "../escape"),
        REQUEST.replace("12-26", "02-30"),
        REQUEST.replace("12-26", "12-24"),
        REQUEST + "slug: duplicate\n",
        REQUEST.split("change:")[0],
        REQUEST.split("change:")[0] + "change: null\n",
    ],
)
def test_bad_input_leaves_files_alone(report, text):
    (report / "revision.yaml").write_text(text, encoding="utf-8")
    before = snapshot(report)
    result = run(report)
    assert result.returncode and "error:" in result.stderr
    assert snapshot(report) == before


@pytest.mark.parametrize(
    "fault, message",
    [
        ("raise ValueError('failed build')", "failed build"),
        ("SPEC.changes.pop(0)", "changes.json"),
        ("kit.render = lambda *args: ''", "HTML revision table"),
    ],
)
def test_reject_failed_or_inconsistent_build(report, fault, message):
    builder = report / BUILDER
    builder.write_text(
        SOURCE.replace("    kit.build", f"    {fault}\n    kit.build"), encoding="utf-8"
    )
    before = snapshot(report)
    result = run(report)
    assert result.returncode and message in result.stderr
    assert snapshot(report) == before


def test_refuse_stale_history(report):
    (report / BUNDLE / "changes.json").write_text("[]", encoding="utf-8")
    before = snapshot(report)
    result = run(report)
    assert result.returncode and "changes.json" in result.stderr
    assert snapshot(report) == before


@pytest.mark.parametrize("report", ["inline"], indirect=True)
def test_inline_report_spec_z_to_aa(report):
    history = report / BUNDLE / "changes.json"
    earlier = json.loads(history.read_bytes())
    result = run(report)
    assert result.returncode == 0, result.stderr
    rows = json.loads(history.read_bytes())
    assert rows[:-1] == earlier
    assert rows[-1]["revision"] == "AA"
    assert json.loads(result.stdout)["earlier_rows_preserved"] == 26


def test_repeat_checks_digests(report):
    assert run(report).returncode == 0
    (report / BUNDLE / "results.json").write_text('{"capacity": 99}', encoding="utf-8")
    result = run(report)
    assert result.returncode and "manifest" in result.stderr


def test_repeat_refuses_stale_calculation(report):
    # Revision B binds capacity 100; the calculation now returns 80.
    assert run(report).returncode == 0
    (report / CALC).write_text(CAPACITY.format(80), encoding="utf-8")
    before = snapshot(report)
    result = run(report)
    assert result.returncode and "stale delivery: src/calc.py" in result.stderr
    assert snapshot(report) == before
    assert json.loads((report / BUNDLE / "results.json").read_bytes()) == {
        "capacity": 100
    }


@pytest.mark.parametrize("value", ["None", "{}", "[]"])
def test_refuse_missing_results_before_publication(report, value):
    (report / CALC).write_text(
        CAPACITY.format(100).replace("{'capacity': 100}", value), encoding="utf-8"
    )
    before = snapshot(report)
    result = run(report)
    assert result.returncode and "no computed results" in result.stderr
    assert snapshot(report) == before


@pytest.mark.parametrize(
    "text", ["null", "{}", "[]", '{"capacity": NaN}', '{"a": [1, -Infinity]}']
)
def test_repeat_refuses_missing_or_non_finite_results(report, text):
    assert run(report).returncode == 0
    bundle = report / BUNDLE
    results = bundle / "results.json"
    results.write_text(text, encoding="utf-8")
    manifest = json.loads((bundle / "manifest.json").read_bytes())
    manifest["artifacts"]["results.json"] = tool.digest(results)
    (bundle / "manifest.json").write_text(json.dumps(manifest), encoding="utf-8")
    result = run(report)
    assert result.returncode and "results.json holds" in result.stderr


@pytest.mark.parametrize(
    "field, fresh, replacement",
    [("capex", 0.0, False), ("capex", 1.0, True), ("gated", False, 0), ("gated", True, 1)],
)
def test_repeat_distinguishes_booleans_from_numbers(report, field, fresh, replacement):
    rows = [{"ratio": 1.0, "unused": None}, {field: fresh, "unused": None}]
    (report / CALC).write_text(CAPACITY.format(rows), encoding="utf-8")
    assert run(report).returncode == 0
    bundle = report / BUNDLE
    results = bundle / "results.json"
    manifest = bundle / "manifest.json"
    bindings = json.loads(manifest.read_bytes())
    rows[0]["ratio"] = 1  # Same JSON number, different spelling.
    for value, expected_code in ((fresh, 0), (replacement, 2)):
        rows[1][field] = value
        results.write_text(json.dumps({"capacity": rows}), encoding="utf-8")
        bindings["artifacts"]["results.json"] = tool.digest(results)
        manifest.write_text(json.dumps(bindings), encoding="utf-8")
        before = snapshot(report)
        result = run(report, "--dry")
        assert snapshot(report) == before
        assert result.returncode == expected_code, result.stdout + result.stderr
    assert "fresh calculation differs from results.json" in result.stderr


@pytest.mark.parametrize(
    "value", [True, 1, 2.5, None, "text", {"n": None}, [1, {"b": False}]]
)
def test_results_domain_accepts_finite_values_and_null_leaves(value):
    assert tool.check_results(json.dumps({"v": value}).encode()) == {"v": value}


def test_rollback_keeps_an_edit_saved_during_the_build(report):
    builder = report / BUILDER
    saved = "\n# edit saved by another process\n"
    fault = f"open(__file__, 'a').write({saved!r}); raise ValueError('failed build')"
    builder.write_text(
        SOURCE.replace("    kit.build", f"    {fault}\n    kit.build"), encoding="utf-8"
    )
    bundle = {p: b for p, b in snapshot(report).items() if BUNDLE.parts[-1] in p.parts}
    result = run(report)
    assert result.returncode and "changed during the advance; kept it" in result.stderr
    assert "failed build" in result.stderr
    assert builder.read_text(encoding="utf-8").endswith(saved)
    assert {p: p.read_bytes() for p in bundle} == bundle


def test_publication_keeps_a_report_file_edited_during_the_build(report):
    readme = report / BUNDLE / "README.md"
    fault = f"open({str(readme)!r}, 'a').write('saved note')"
    original = SOURCE.replace("    kit.build", f"    {fault}\n    kit.build")
    (report / BUILDER).write_text(original, encoding="utf-8")
    before = (report / BUNDLE / "changes.json").read_bytes()
    result = run(report)
    assert result.returncode and "README.md changed" in result.stderr
    assert readme.read_text(encoding="utf-8").endswith("saved note")
    assert (report / BUNDLE / "changes.json").read_bytes() == before
    assert (report / BUILDER).read_text(encoding="utf-8") == original


@pytest.mark.parametrize("rollback", [False, True])
def test_save_immediately_before_swap(report, monkeypatch, rollback):
    monkeypatch.setattr(tool, "ROOT", report)
    path = report / BUNDLE / "results.json"
    original = path.read_bytes()
    replacement = b'{"capacity": 77}'
    saved = b'{"capacity": 84}'
    replace = Path.replace

    def edit_at_rename(src, dest):
        if src == path or dest == path:
            path.write_bytes(saved)
        return replace(src, dest)

    monkeypatch.setattr(Path, "replace", edit_at_rename)
    if rollback:
        conflicts = []
        tool.restore(path, original, replacement, conflicts)
        assert conflicts
    else:
        with pytest.raises(tool.Conflict):
            tool.swap(path, original, replacement)
    assert path.read_bytes() == saved


def test_late_save_after_install_rolls_back_the_whole_bundle(report, monkeypatch):
    monkeypatch.setattr(tool, "ROOT", report)
    (report / CALC).write_text(CAPACITY.format(80), encoding="utf-8")
    before = snapshot(report)
    results = report / BUNDLE / "results.json"
    link = tool.os.link
    saved = b'{"capacity": 84}'

    def save_after_install(src, dst, *args, **kwargs):
        link(src, dst, *args, **kwargs)
        if dst == results and results.read_bytes() != before[results]:
            # Write through the displaced name to simulate an editor's open handle.
            (old,) = results.parent.glob(".recovery-*/results.json")
            old.write_bytes(saved)

    monkeypatch.setattr(tool.os, "link", save_after_install)
    with pytest.raises(tool.Conflict, match="Late save retained"):
        tool.advance(report / "revision.yaml", False)
    assert snapshot(report) == before
    assert saved in [p.read_bytes() for p in results.parent.glob(".recovery-*/results.json")]


@pytest.mark.parametrize("target", [BUNDLE / "results.json", BUILDER])
def test_verify_publication_before_success(report, monkeypatch, target):
    monkeypatch.setattr(tool, "ROOT", report)
    swap = tool.swap
    saved = b'{"capacity": 84}'
    before = (report / BUNDLE / "changes.json").read_bytes()

    def edit_before_manifest(path, old, new):
        if path.name == "manifest.json":
            (report / target).write_bytes(saved)
        swap(path, old, new)

    monkeypatch.setattr(tool, "swap", edit_before_manifest)
    with pytest.raises(tool.Conflict):
        tool.advance(report / "revision.yaml", False)
    assert (report / target).read_bytes() == saved
    assert (report / BUNDLE / "changes.json").read_bytes() == before


def test_source_changes_after_calculation(report):
    builder = report / BUILDER
    builder.write_text(SOURCE.replace(
        "    kit.build(SPEC, calc.results(),",
        f"    result = calc.results()\n    Path(calc.__file__).write_text({CAPACITY.format(80)!r})\n"
        "    kit.build(SPEC, result,",
    ), encoding="utf-8")
    before = snapshot(report)
    result = run(report)
    assert result.returncode == 2 and "src/calc.py" in result.stderr
    assert (report / CALC).read_text() == CAPACITY.format(80)
    assert all(path.read_bytes() == data for path, data in before.items() if path != report / CALC)


@pytest.mark.parametrize("fault", ["sources", "empty", "kit", "both", "conflict"])
def test_repeat_requires_source_and_kit_bindings(report, fault):
    assert run(report).returncode == 0
    path = report / BUNDLE / "manifest.json"
    manifest = json.loads(path.read_bytes())
    if fault in ("sources", "empty"):
        (report / CALC).write_text(CAPACITY.format(80))
        if fault == "empty":
            manifest["sources"] = {}
        else:
            del manifest["sources"]
    elif fault == "conflict":
        manifest["sources_at_build"] = dict(manifest["sources"])
        manifest["sources"][CALC.as_posix()] = "0" * 64
    else:
        kit = report / manifest.pop("kit")
        kit.write_bytes(kit.read_bytes() + b"\n")
        if fault == "both":
            del manifest["kit_sha256"]
    path.write_text(json.dumps(manifest))
    result = run(report)
    assert result.returncode == 2 and "manifest" in result.stderr


@pytest.mark.parametrize("entry", [CALC.as_posix(), "test_example.py"])
def test_repeat_refuses_manifest_missing_a_bound_source(report, entry):
    # Revision B delivers capacity 100. Change only the omitted file: the
    # calculation now returns 80 (100 would be 25 % high), or the test changes.
    assert run(report).returncode == 0
    if entry == CALC.as_posix():
        (report / CALC).write_text(CAPACITY.format(80), encoding="utf-8")
    else:
        (report / entry).write_text("def test_capacity():\n    pass\n", encoding="utf-8")
    path = report / BUNDLE / "manifest.json"
    manifest = json.loads(path.read_bytes())
    del manifest["sources"][entry]
    path.write_text(json.dumps(manifest), encoding="utf-8")
    before = snapshot(report)
    result = run(report)
    assert result.returncode == 2, result.stdout
    assert f"stale delivery: manifest omits {entry}" in result.stderr
    assert snapshot(report) == before
    assert json.loads((report / BUNDLE / "results.json").read_bytes()) == {
        "capacity": 100
    }


@pytest.mark.parametrize("edit", ["calculation", "results", "fresh"])
def test_repeat_refuses_an_edit_made_during_its_rebuild(report, monkeypatch, edit):
    # The second reader's case: revision B delivers capacity 100. While the
    # repeat --dry check rebuilds, the calculation changes to 80 before its
    # import (100 would then be 25 % high), or results.json changes to 84.
    # "fresh" isolates the comparison of the fresh results with the delivery.
    assert run(report).returncode == 0
    monkeypatch.setattr(tool, "ROOT", report)
    results = report / BUNDLE / "results.json"
    build = tool.run_builder

    def concurrent_writer(builder, temp, name, needs_scratch):
        if edit == "calculation":
            (report / CALC).write_text(CAPACITY.format(80), encoding="utf-8")
        output = build(builder, temp, name, needs_scratch)
        if edit == "results":
            results.write_text('{"capacity": 84}', encoding="utf-8")
        if edit == "fresh":
            (output / "results.json").write_text('{"capacity": 80}', encoding="utf-8")
        return output

    monkeypatch.setattr(tool, "run_builder", concurrent_writer)
    with pytest.raises(ValueError) as caught:
        tool.advance(report / "revision.yaml", True)
    message = {
        "calculation": "src/calc.py",
        "results": "manifest does not match report files",
        "fresh": "fresh calculation differs from results.json",
    }[edit]
    assert message in str(caught.value)
