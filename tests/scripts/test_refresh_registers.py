"""Run refreshes in isolated copies. The checked-in gates and pins stay untouched."""

import ast
from datetime import datetime, timedelta
import json
from pathlib import Path, PureWindowsPath
import re
import shutil
import sys

import numpy as np
import pytest
import yaml

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts/reusable"))
import refresh_registers as refresh  # noqa: E402


@pytest.fixture(autouse=True)
def scratch(tmp_path, monkeypatch):
    monkeypatch.chdir(tmp_path)


def copy(path):
    path = Path(path)
    path.parent.mkdir(parents=True, exist_ok=True)
    shutil.copyfile(ROOT / path, path)
    return path


def copy_coverage():
    register = copy("docs/standards/analysis-criteria-operator-coverage.yml")
    for row in yaml.safe_load(refresh.read(register))["rows"]:
        if row["class"] == "gap":
            copy(row["module"])
    return register


def review(data):
    Path("review.yml").write_text(yaml.safe_dump(data), encoding="utf-8")


def twice(command, *targets, source="review.yml"):
    args = [command, str(source)]

    def snapshot():
        return [p.read_bytes() if p.exists() else None for p in targets]

    before = snapshot()
    assert refresh.main([*args, "--dry"]) == 0
    assert snapshot() == before
    assert refresh.main(args) == 0
    after = snapshot()
    assert after != before
    assert refresh.main(args) == 0
    assert snapshot() == after


@pytest.mark.parametrize("package", ["tug", "foam_system"])
def test_current_symbols_and_history(package):
    folder = Path("src/digitalmodel") / package
    for source in (ROOT / folder).rglob("*.py"):
        copy(source.relative_to(ROOT))
    pack = copy(folder / "docs/agent-pack.md")
    original = refresh.read(pack)
    start, end, rows = refresh.table(original, r"2\.", "Public symbol")
    damaged = refresh.checker.LOCATOR.sub(r"[\1:L1-L1]", rows)
    pack.write_text(original[:start] + damaged + original[end:], encoding="utf-8")
    twice("locators", pack, source=pack)
    assert refresh.checker.check_pack(pack, Path.cwd()) == []
    assert refresh.checker.LOCATOR.sub("", refresh.read(pack)) == refresh.checker.LOCATOR.sub(
        "", original
    )
    assert refresh.read(pack).endswith(original[end:])


def test_historical_and_duplicate_symbols():
    source = Path("pkg/mod.py")
    pack = Path("pkg/docs/agent-pack.md")
    pack.parent.mkdir(parents=True)
    source.write_text("def run():\n    pass\n", encoding="utf-8")
    pack.write_text(
        "## 2. Symbols\n| Public symbol | Evidence |\n|---|---|\n"
        "| `run` | Historical [pkg/mod.py:L1-L1] |\n",
        encoding="utf-8",
    )
    original = pack.read_bytes()
    assert refresh.main(["locators", str(pack)]) == 0
    assert pack.read_bytes() == original
    source.write_text("def run(): pass\ndef run(): pass\n", encoding="utf-8")
    pack.write_bytes(original.replace(b"Historical", b"Current"))
    assert refresh.main(["locators", str(pack)]) == 1
    source.write_text("def run(): pass\ndef missing(): pass\n", encoding="utf-8")
    assert refresh.main(["locators", str(pack)]) == 1


@pytest.mark.parametrize("call", ["sp.run(args)", "launch(args)"])
def test_calls_and_inline_evidence(call, monkeypatch):
    original = (
        "import subprocess as sp\nfrom subprocess import Popen as launch\n"
        f"def start(args):\n    {call}\n"
    )
    monkeypatch.setattr(refresh, "previous", lambda rev, path: original)
    module = Path("solver.py")
    module.write_text("\n" + original, encoding="utf-8")
    Path("other.py").write_text(original, encoding="utf-8")  # unchanged evidence file
    register = Path("solver.yml")
    before = (
        "rows:\n- module: solver.py\n  calls: [4]  # assessed\n"
        "  C1_evidence: [{file: solver.py, line: 4}]\n"
        "  evidence: [{file: other.py, line: 4}]\n"
    )
    register.write_bytes(before.encode())
    args = ["locators", str(register), "--revision", "HEAD"]
    assert refresh.main(args) == 0
    assert refresh.main(args) == 1  # line 5 was not a launch at the supplied revision
    assert refresh.read(register) == before.replace("4", "5", 2)
    for invalid in [
        original.replace("args)", "other)"),
        original.replace("start", "end"),
        original + f"    {call}\n",
    ]:
        module.write_text(invalid, encoding="utf-8")
        assert refresh.main(args) == 1
        assert refresh.read(register) == before.replace("4", "5", 2)


def test_marine_tables_and_missing_review(capsys):
    package = Path("src/digitalmodel/marine_ops")
    output = copy(package / "docs/method-inventory.md")
    original = refresh.read(output)
    start, end, rows = refresh.table(original, "Direct definitions", "File")
    classifications = {}
    for line in rows.splitlines():
        filename, symbol, _, *cells = [v.strip().strip("`") for v in line.strip("|").split("|")]
        classifications[f"{filename}:{symbol}"] = cells
    for source in (ROOT / package).glob("*.py"):
        copy(source.relative_to(ROOT))
    data = {"package": str(package), "definitions": classifications}
    review(data)
    output.write_text(original[:start] + original[end:], encoding="utf-8")
    twice("inventory", output)
    result = refresh.read(output)
    for name in ["arps.py:arps_rate", "dp_capability.py:Thruster.allowed_wedges"]:
        filename, symbol = name.split(":")
        row = next(line for line in rows.splitlines() if f"| `{filename}` | `{symbol}`" in line)
        assert row in result
        del classifications[name]
    assert f"and {len(classifications) + 2} explicit definitions" in result
    review(data)
    assert refresh.main(["inventory", "review.yml"]) == 1
    assert "arps.py:arps_rate" in capsys.readouterr().err
    assert refresh.read(output) == result


def test_generated_criteria(tmp_path):
    register = copy_coverage()
    source = yaml.safe_load(refresh.read(register))
    tests = Path("tests/test_reviewed.py")
    expressions = {
        "elbow_response.py": "mom[-1] < limit",
        "cylinder_agreement.py": "difference <= tolerance",
    }
    rows = []
    for item in source["rows"]:
        name = Path(item["module"]).name
        if name in expressions:
            copy(item["module"])
            item["expression"] = expressions[name]
            del item["line"]
            rows.append(item)
    assert len(rows) == 2
    data = {"register": str(register), "tests": str(tests), "rows": rows}
    review(data)
    # Regenerate one missing row and correct one stale line.
    source = yaml.safe_load(refresh.read(register))
    source["rows"] = [r for r in source["rows"] if r["module"] != rows[0]["module"]]
    next(r for r in source["rows"] if r["module"] == rows[1]["module"])["line"] = 1
    register.write_text(yaml.safe_dump(source, sort_keys=False), encoding="utf-8")
    twice("criteria", register, tests)
    namespace = {"__file__": str(tmp_path / tests)}
    exec(compile(refresh.read(tests), str(tests), "exec"), namespace)
    for item in rows:
        namespace["test_reviewed_comparison"](item["module"])
    before = register.read_bytes(), tests.read_bytes()
    module = Path(rows[0]["module"])
    module.write_text(refresh.read(module) * 2, encoding="utf-8")
    assert refresh.main(["criteria", "review.yml"]) == 1
    module.write_bytes(b"")
    assert refresh.main(["criteria", "review.yml"]) == 1
    assert (register.read_bytes(), tests.read_bytes()) == before


@pytest.mark.parametrize("key", ["S011", "S022"])
def test_reviewed_gate(key):
    pack = copy("src/digitalmodel/solvers/orcawave/docs/agent-pack.md")
    records = copy(pack.with_name("gate-dispositions.json"))
    lint = copy("tests/solvers/orcawave/diffraction/test_pack_lint.py")
    copy(lint.with_name("test_pack_gates.py"))
    expected = json.loads(refresh.read(records))
    text = refresh.read(pack)
    reason = re.search(rf"^\| {key} \| .*? Resolved on main: (.*?) \|", text, re.M)[1]
    original = refresh.read(lint)
    binding = next(
        n
        for n in ast.parse(original).body
        if isinstance(n, ast.Assign) and getattr(n.targets[0], "id", "") == "FIXED_REGRESSIONS"
    )
    mapping = ast.literal_eval(binding.value)
    record = dict(
        id=key,
        status="fixed",
        issue=expected[key]["issue"],
        explanation=reason,
        tests=list(mapping[key]),
        pack=str(pack),
        mapping=str(lint),
    )
    review(record)
    pack.write_text(text.replace(" Resolved on main: " + reason, ""), encoding="utf-8")
    data = json.loads(refresh.read(records))
    data[key]["status"] = "deferred"
    records.write_text(json.dumps(data), encoding="utf-8")
    reduced = {k: v for k, v in mapping.items() if k != key}
    lint.write_text(
        original.replace(ast.get_source_segment(original, binding.value), repr(reduced)),
        encoding="utf-8",
    )
    twice("gate", pack, records, lint)
    assert refresh.read(pack) == text
    assert json.loads(refresh.read(records)) == expected
    assert (
        ast.literal_eval(
            next(
                n.value
                for n in ast.parse(refresh.read(lint)).body
                if isinstance(n, ast.Assign) and n.lineno == binding.lineno
            )
        )
        == mapping
    )
    review(dict(record, tests=["test_nonexistent"]))
    assert refresh.main(["gate", "review.yml"]) == 1
    assert refresh.read(pack) == text


def test_grid_changes_need_both_reviewed_digests():
    base = ROOT / "atlases/drilling_riser_operability"
    a, b = (base / pin / "grid.parquet" for pin in ("229487678a1a", "52cce70ba717"))
    refresh.check_grid(a, a, "unchanged")
    for policy in ["unchanged", "allow", {"after_sha256": "unknown"}]:
        with pytest.raises(ValueError):
            refresh.check_grid(a, b, policy)


def test_unsafe_inputs():
    assert refresh.main(["gate", "../review.yml"]) == 1
    assert refresh.main(["criteria", "missing.yml"]) == 1
    Path("review.yml").write_text("status: fixed\nstatus: deferred\n", encoding="utf-8")
    assert refresh.main(["gate", "review.yml"]) == 1


def test_ambiguous_launch_requires_review(monkeypatch):
    original = "import subprocess\n" + "subprocess.call(args)\n" * 2
    monkeypatch.setattr(refresh, "previous", lambda rev, path: original)
    Path("solver.py").write_text("\n" + original, encoding="utf-8")
    review(dict(rows=[dict(module="solver.py", calls=[2, 3])]))
    before = Path("review.yml").read_bytes()
    assert refresh.main(["locators", "review.yml", "--revision", "HEAD"]) == 1
    assert Path("review.yml").read_bytes() == before


def test_no_inferred_waiver_or_follow_up():
    Path("criterion.py").write_text("ok = result < limit\n", encoding="utf-8")
    for category in ["gap", "signed-by-design", "waived", "shared-operator"]:
        with pytest.raises((ValueError, KeyError)):
            refresh.criterion(
                {"module": "criterion.py", "expression": "result < limit", "class": category}
            )


def test_write_error_rolls_back(monkeypatch):
    first, second = Path("first"), Path("second")
    first.write_bytes(b"original")
    real_replace = refresh.replace

    def fail_second(path, data):
        if path == second:
            raise OSError("write failed")
        real_replace(path, data)

    monkeypatch.setattr(refresh, "replace", fail_second)
    with pytest.raises(OSError):
        refresh.publish({first: "candidate", second: "candidate"}, False)
    assert first.read_bytes() == b"original"
    assert not second.exists()


@pytest.mark.slow
@pytest.mark.parametrize("previous_id", ["50874776b1cd", "52cce70ba717"])
def test_real_offline_rebuild(previous_id):
    name = "drilling_riser_operability"
    base = Path("atlases") / name
    shutil.copytree(ROOT / base, base)
    pointer = base / "default.txt"
    current = refresh.read(pointer).strip()
    pins = copy("tests/parametric/test_atlas_pinned_versions.py")
    pointer.write_text(previous_id, encoding="utf-8")
    before = refresh.read(pins).replace(f'"{current}"', f'"{previous_id}"')
    pins.write_text(before.replace(f', "{previous_id}"', ""), encoding="utf-8")
    review(dict(atlas=name, previous_default=previous_id, retain="all", grid="unchanged"))
    pages = Path("docs/api/drilling")
    twice(
        "atlas", pins, pointer, pages / "results.json", pages / "operability-monitor.results.json"
    )
    assert refresh.read(pointer) == current
    assert f'assert atlas.atlas_id == "{current}"' in refresh.read(pins)
    assert previous_id in refresh.read(pins)
    for result in ("results.json", "operability-monitor.results.json"):
        assert json.loads(refresh.read(pages / result))["atlas_id"] == current
    assert len(list(pages.glob("*.html"))) == 2
    review(dict(atlas=name, previous_default="229487678a1a", retain="all", grid="unchanged"))
    assert refresh.main(["atlas", "review.yml"]) == 1
    assert refresh.read(pointer) == current


def orchestrator(monkeypatch):
    """Shift the real OrcaWave orchestrator by one line; return its recorded launch lines."""
    module = copy("src/digitalmodel/solvers/orcawave/diffraction/orchestrator.py")
    original = refresh.read(module)
    monkeypatch.setattr(refresh, "previous", lambda rev, path: original)
    module.write_text("\n" + original, encoding="utf-8")
    return module, sorted(refresh.launches(original))


def solver_register(module, calls, evidence):
    rows = [{"module": str(module), "calls": calls, "C1_evidence": evidence}]
    Path("solver.yml").write_text(yaml.safe_dump({"rows": rows}), encoding="utf-8")
    return ["locators", "solver.yml", "--revision", "HEAD"]


@pytest.mark.parametrize("calls_moved", [True, False])
def test_stale_evidence_moves_even_when_calls_are_current(monkeypatch, calls_moved):
    module, recorded = orchestrator(monkeypatch)
    assert len(recorded) == 3
    moved = [n + 1 for n in recorded]
    calls = moved if calls_moved else recorded
    args = solver_register(module, calls, [{"file": str(module), "line": n} for n in recorded])
    assert refresh.main(args) == 0
    assert refresh.main(args) == 1  # the old revision cannot confirm the new citations
    monkeypatch.setattr(refresh, "previous", lambda rev, path: refresh.read(path))
    assert refresh.main(args) == 0
    row = yaml.safe_load(refresh.read(Path("solver.yml")))["rows"][0]
    assert row["calls"] == moved
    assert [e["line"] for e in row["C1_evidence"]] == moved
    current = refresh.launches(refresh.read(module))
    assert all(e["line"] in current for e in row["C1_evidence"])


@pytest.mark.parametrize("calls_moved", [True, False])
def test_old_licence_check_at_current_launch_requires_review(monkeypatch, calls_moved):
    module = copy("src/digitalmodel/solvers/orcawave/diffraction/orchestrator.py")
    original = refresh.read(module)
    monkeypatch.setattr(refresh, "previous", lambda rev, path: original)
    recorded = sorted(refresh.launches(original))
    lines = original.splitlines()
    citation = next(i for i, s in enumerate(lines, 1) if "excerpt = license_failure_excerpt(" in s)
    shift = citation - recorded[0]
    module.write_bytes(("# inserted\n" * shift + original).encode())
    current = sorted(refresh.launches(refresh.read(module)))
    assert current[0] == citation
    assert refresh.read(module).splitlines()[citation + shift - 1] == lines[citation - 1]
    calls = current if calls_moved else recorded
    args = solver_register(module, calls, [{"file": module.as_posix(), "line": citation}])
    before = Path("solver.yml").read_bytes()
    assert refresh.main(args) == 1
    assert Path("solver.yml").read_bytes() == before


def test_unchanged_batch_evidence_uses_line_bounds(monkeypatch):
    module = copy("src/digitalmodel/solvers/orcawave/diffraction/orchestrator.py")
    batch = copy(module.parent / "scripts/run_diffraction_analysis.bat")
    monkeypatch.setattr(refresh, "previous", lambda rev, path: (ROOT / path).read_text("utf-8"))
    batch.write_bytes(batch.read_text("utf-8").replace("\n", "\r\n").encode())
    calls = sorted(refresh.launches(refresh.read(module)))
    count = len(refresh.read(batch).splitlines())
    args = solver_register(module, calls, [{"file": batch.as_posix(), "line": count}])
    assert refresh.main(args) == 0
    batch.write_bytes(b"rem inserted\r\n" + batch.read_bytes())
    assert refresh.main(args) == 1
    batch.write_bytes((ROOT / batch).read_bytes())
    args = solver_register(module, calls, [{"file": batch.as_posix(), "line": count + 1}])
    assert refresh.main(args) == 1


def test_unverifiable_or_ambiguous_evidence_is_refused(monkeypatch):
    module, recorded = orchestrator(monkeypatch)
    moved = [n + 1 for n in recorded]
    for line in [recorded[0] + 10, 10**6, 0, -1, True, 1.5, float("nan"), None, "5"]:
        args = solver_register(module, moved, [{"file": str(module), "line": line}])
        before = Path("solver.yml").read_bytes()
        assert refresh.main(args) == 1, line
        assert Path("solver.yml").read_bytes() == before
    # Line 3 is the first launch now and the second launch when recorded.
    original = "import subprocess\nsubprocess.run(a)\nsubprocess.call(b)\n"
    monkeypatch.setattr(refresh, "previous", lambda rev, path: original)
    Path("solver.py").write_text("\n" + original, encoding="utf-8")
    for calls in ([2, 3], [3, 4]):
        args = solver_register("solver.py", calls, [{"file": "solver.py", "line": 3}])
        before = Path("solver.yml").read_bytes()
        assert refresh.main(args) == 1
        assert Path("solver.yml").read_bytes() == before


@pytest.mark.parametrize(
    "line",
    [
        np.int32(4),
        np.timedelta64(4),
        np.bool_(True),
        np.float64("nan"),
        4 + 0j,
        datetime(2026, 1, 4),
    ],
)
def test_evidence_line_domain(monkeypatch, line):
    original = "import subprocess\nsubprocess.run(a)\n" * 2
    monkeypatch.setattr(refresh, "previous", lambda rev, path: original)
    Path("solver.py").write_text(original, encoding="utf-8")
    assert refresh.line_target(Path("solver.py"), 4, "HEAD", {}) == 4
    with pytest.raises((TypeError, ValueError)):
        refresh.line_target(Path("solver.py"), line, "HEAD", {})


def test_row_update_keeps_comments_of_the_next_row():
    register = copy_coverage()
    elbow = "src/digitalmodel/solvers/calculix/elbow_response.py"
    copy(elbow)
    text = refresh.read(register)
    row = next(r for r in yaml.safe_load(text)["rows"] if r["module"] == elbow)
    assert row["line"] == 120
    start = text.index(f"- module: {elbow}")
    following = text.index("  - module:", start)
    note = "  # Review note for src/digitalmodel/ansys/cylinder_agreement.py (line 38).\n\n"
    stale = text[:start] + text[start:following].replace("line: 120", "line: 119") + note
    register.write_text(stale + text[following:], encoding="utf-8")
    item = {k: row[k] for k in ("module", "operator", "class", "reason")}
    review(
        {
            "register": str(register),
            "tests": "tests/test_reviewed.py",
            "rows": [dict(item, expression="mom[-1] < limit")],
        }
    )
    assert refresh.main(["criteria", "review.yml"]) == 0
    result = refresh.read(register)
    assert note in result
    assert yaml.safe_load(result) == yaml.safe_load(text)
    # A comment inside the row being rewritten would be lost, so the rewrite stops.
    inside = stale.replace("line: 119", "line: 119  # checked by hand", 1)
    register.write_text(inside + text[following:], encoding="utf-8")
    Path("tests/test_reviewed.py").unlink()
    assert refresh.main(["criteria", "review.yml"]) == 1
    assert refresh.read(register) == inside + text[following:]


def test_gap_refresh_preserves_omitted_review_fields():
    module = copy("src/digitalmodel/solvers/calculix/elbow_response.py").as_posix()
    register = Path("coverage.yml")
    tests = Path("tests/test_reviewed.py")
    old = {
        "module": module,
        "line": 119,
        "operator": "relative post-peak drop",
        "class": "gap",
        "follow_up": 1,
        "reason": "Review the drop after the peak.",
    }
    register.write_text(yaml.safe_dump({"rows": [old]}), encoding="utf-8")
    item = {"module": module, "expression": "mom[-1] < limit", "class": "gap", "follow_up": 1}
    data = {"register": str(register), "tests": tests.as_posix(), "rows": [item]}
    review(data)
    twice("criteria", register, tests)
    assert yaml.safe_load(refresh.read(register))["rows"] == [dict(old, line=120)]
    item.pop("follow_up")
    item["reason"] = "Updated after review."
    review(data)
    assert refresh.main(["criteria", "review.yml"]) == 0
    assert yaml.safe_load(refresh.read(register))["rows"] == [
        dict(old, line=120, reason=item["reason"])
    ]
    before = register.read_bytes(), tests.read_bytes()
    for field, invalid in (("reason", None), ("operator", ""), ("follow_up", 0)):
        review(dict(data, rows=[dict(item, **{field: invalid})]))
        assert refresh.main(["criteria", "review.yml"]) == 1
        assert (register.read_bytes(), tests.read_bytes()) == before


@pytest.mark.parametrize("spelling", ["12:30", "12:30:00", "0123", "0x10", "1_000", "!!int 0123"])
@pytest.mark.parametrize("location", ["review", "register"])
def test_ambiguous_issue_spelling_stops_publication(spelling, location):
    module = copy("src/digitalmodel/solvers/calculix/elbow_response.py").as_posix()
    register = Path("coverage.yml")
    tests = Path("test_reviewed.py")
    item = {"module": module, "class": "gap", "expression": "mom[-1] < limit"}
    stored = {"module": module, "class": "gap", "line": 118, "operator": "drop > tol"}
    (item if location == "review" else stored)["follow_up"] = "ISSUE"
    for path, data in (
        (register, {"rows": [stored]}),
        (Path("review.yml"), {"register": str(register), "tests": str(tests), "rows": [item]}),
    ):
        path.write_text(yaml.safe_dump(data).replace("ISSUE", spelling), encoding="utf-8")
    before = register.read_bytes()
    assert refresh.main(["criteria", "review.yml"]) == 1
    assert register.read_bytes() == before
    assert not tests.exists()


def test_shared_criterion_cannot_be_reclassified_as_gap(capsys):
    module = copy("src/digitalmodel/solvers/orcaflex/analysis/comparative.py").as_posix()
    register = copy_coverage()
    tests = Path("test_reviewed.py")
    item = {
        "module": module,
        "class": "gap",
        "follow_up": 1,
        "expression": (
            "CONVERGED_CRITERION.evaluate(Quantity(Decimal(repr(float(percent))), '%'), "
            "_ZERO_PERCENT)"
        ),
    }
    review({"register": str(register), "tests": str(tests), "rows": [item]})
    before = register.read_bytes()
    assert refresh.main(["criteria", "review.yml"]) == 1
    assert f"{module}: gap delegates to" in capsys.readouterr().err
    assert register.read_bytes() == before
    assert not tests.exists()


@pytest.mark.parametrize("delegate, expression", [
    ("import pkg.shared", "result < limit"),
    ("from pkg import shared", "result < limit"),
    ("from pkg import (shared,)", "shared.criterion.evaluate(value, limit)"),
])
@pytest.mark.parametrize("existing_gap", [True, False])
def test_new_shared_module_invalidates_delegating_gap(delegate, expression, existing_gap):
    Path("src/pkg").mkdir(parents=True)
    Path("src/pkg/shared.py").write_text(
        "from digitalmodel.infrastructure.analysis_criteria import Criterion\n"
        "ok = criterion.evaluate(value, limit)\n",
        encoding="utf-8",
    )
    Path("local.py").write_text(f"{delegate}\nok = {expression}\n", encoding="utf-8")
    gap = {"module": "local.py", "class": "gap", "follow_up": 1}
    shared = {
        "module": "src/pkg/shared.py",
        "class": "shared-operator",
        "expression": "criterion.evaluate(value, limit)",
    }
    stored = [dict(gap, line=2, operator=expression)] if existing_gap else []
    rows = [shared] if existing_gap else [dict(gap, expression=expression), shared]
    register = Path("coverage.yml")
    tests = Path("test_reviewed.py")
    register.write_text(yaml.safe_dump({"rows": stored}), encoding="utf-8")
    review({"register": str(register), "tests": str(tests), "rows": rows})
    before = register.read_bytes()
    assert refresh.main(["criteria", "review.yml"]) == 1
    assert register.read_bytes() == before
    assert not tests.exists()


def test_unreviewed_gap_requires_follow_up_column():
    Path("local.py").write_text("ok = result < limit\n", encoding="utf-8")
    register = Path("coverage.yml")
    gap = {"module": "local.py", "operator": "result < limit", "line": 1, "class": "gap"}
    register.write_text(yaml.safe_dump({"rows": [gap]}), encoding="utf-8")
    before = register.read_bytes()
    item = {
        "module": copy("src/digitalmodel/solvers/calculix/elbow_response.py").as_posix(),
        "class": "signed-by-design",
        "reason": "Only the drop is compared.",
        "expression": "mom[-1] < limit",
    }
    review({"register": str(register), "tests": "test_reviewed.py", "rows": [item]})
    assert refresh.main(["criteria", "review.yml"]) == 1
    assert register.read_bytes() == before
    assert not Path("test_reviewed.py").exists()


def test_bad_or_missing_coverage_numbers_stop_publication():
    Path("criterion.py").write_text("ok = result < limit\n", encoding="utf-8")
    register = Path("coverage.yml")
    row = {"module": "criterion.py", "operator": "result < limit", "class": "gap"}
    item = dict(row, expression="result < limit", follow_up=1)
    review({"register": str(register), "tests": "test_reviewed.py", "rows": [item]})
    for bad in (
        {},
        {"line": None},
        {"line": float("nan")},
        {"line": True},
        {"line": "1"},
        {"line": 1, "follow_up": True},
        {"line": 1, "follow_up": float("nan")},
    ):
        before = yaml.safe_dump({"rows": [dict(row, follow_up=1) | bad]}).encode()
        register.write_bytes(before)
        assert refresh.main(["criteria", "review.yml"]) == 1, bad
        assert register.read_bytes() == before
        assert not Path("test_reviewed.py").exists()

    for bad in (
        True,
        np.bool_(True),
        np.int32(1),
        np.ma.masked,
        np.ma.array(1, mask=True),
        float("nan"),
        float("inf"),
        None,
        timedelta(days=1),
        np.timedelta64(1),
        datetime(2026, 1, 1),
        np.datetime64("2026-01-01"),
        1 + 0j,
        "1",
        "bad",
        0,
        -1,
        1.5,
    ):
        with pytest.raises((TypeError, ValueError)):
            refresh.criterion(dict(item, follow_up=bad))
        with pytest.raises((TypeError, ValueError)):
            refresh.criterion(dict(item, line=bad))


def test_publication_refuses_windows_roots_and_drives(monkeypatch):
    writes = []
    monkeypatch.setattr(refresh, "replace", lambda path, data: writes.append(path))
    for target in (
        r"\tests\test_reviewed.py",
        "/tests/test_reviewed.py",
        "C:tests/test_reviewed.py",
        r"C:\tests\test_reviewed.py",
        r"\\<server>\<share>\test_reviewed.py",
        r"tests\..\outside.py",
        ".GIT/config",
    ):
        with pytest.raises(ValueError, match="unsafe repository path"):
            refresh.publish({"first": "safe", target: "unsafe"}, False)
        assert writes == []
    assert refresh.path_for("tests/test_reviewed.py") == Path("tests/test_reviewed.py")


@pytest.mark.parametrize("windows_module", [False, True])
def test_generated_register_path_is_portable(monkeypatch, tmp_path, windows_module):
    register = copy_coverage()
    module = copy("src/digitalmodel/ansys/cylinder_agreement.py")
    tests = Path("tests/generated/test_reviewed.py")
    review(
        {
            "register": register.as_posix(),
            "tests": tests.as_posix(),
            "rows": [
                {
                    "module": str(PureWindowsPath(module)) if windows_module else module.as_posix(),
                    "class": "gap",
                    "follow_up": 1,
                    "expression": "difference <= tolerance",
                }
            ],
        }
    )
    # Give the generator a Windows path, but keep all I/O in the local scratch tree.
    native_path = refresh.path_for

    def windows_register(value):
        if value == register.as_posix():
            return PureWindowsPath(value)
        if isinstance(value, PureWindowsPath):
            value = value.as_posix()
        return native_path(value)

    monkeypatch.setattr(refresh, "path_for", windows_register)
    assert refresh.main(["criteria", "review.yml"]) == 0
    code = refresh.read(tests)
    assert repr(register.as_posix()) in code
    namespace = {"__file__": str(tmp_path / tests)}
    exec(compile(code, str(tests), "exec"), namespace)
    namespace["test_reviewed_comparison"](module.as_posix())
