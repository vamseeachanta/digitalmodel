"""Exercise coverage collection and comparison with small, independent evidence changes."""

import json
import runpy
import os
import shutil
import subprocess
import sys
from collections import defaultdict
from hashlib import sha256
from pathlib import Path
from types import SimpleNamespace
from xml.etree import ElementTree

import pytest

GATE = Path(__file__).resolve().parents[2] / "scripts/ci/coverage_gate.py"
FIXTURES = Path(__file__).parent / "fixtures/coverage_gate"
SHA = "a" * 40

# Resolve the script's sibling imports without depending on pytest's entry point.
with pytest.MonkeyPatch.context() as imports:
    imports.syspath_prepend(str(GATE.parent))
    gate = SimpleNamespace(**runpy.run_path(str(GATE)))
read_nodes = gate.read_nodes


def fixture_process(command, *, env=None, **kwargs):
    inherited = os.environ if env is None else env
    local = {key: value for key, value in inherited.items() if not key.startswith("GIT_")}
    return subprocess.run(command, env=local, **kwargs)


def run(*args, **kwargs):
    return fixture_process([sys.executable, GATE, *args], **kwargs).returncode


def git(cwd, *args):
    return fixture_process(["git", *args], cwd=cwd, check=True, stdout=subprocess.PIPE, text=True).stdout.strip()


CASES = [
    ("positive", None), ("dropped", "dropped node"), ("failure", "new failure"),
    ("skip", "skip reason changed"), ("lines", "lost covered lines"),
    ("empty", "empty baseline"), ("missing-file", "missing report file"),
    ("missing-env", "missing environment"), ("wrong-commit", "commit mismatch"),
    ("missing-module", "missing required module"), ("nightly", "pre-merge node moved to nightly"),
    ("collection", "collection error"), ("partial", "incomplete run"),
    ("hidden", "hidden baseline failure"), ("pass-to-skip", "passing node now skipped"),
    ("unmapped", "missing passing replacement"), ("mapped", None),
    ("missing-record", "missing commit record"), ("zero-byte", "empty baseline"),
    ("obligation", "obligation changed"), ("selection", "missing closure shard"),
    ("saving", None), ("failed-replacement", "missing passing replacement"),
    ("invalid", "invalid input"),
    ("dirty", "dirty worktree"), ("overlay", None),
    ("partial-overlay", "dirty worktree"), ("missing-blob", "dirty worktree"),
    ("missing-touched-modules", "invalid input"), ("removal-missing-touched-modules", "invalid input"),
    ("unchecked-closure", "pre-merge closure not checked"), ("daily", None),
    ("early-stop", "incomplete run"), ("early-stop-combined", "incomplete run"),
    ("early-stop-maxfail", "incomplete run"), ("replay", "incomplete run"), ("report-chars", None),
    ("missing-changed-paths", "dirty worktree"),
    ("teardown", None), ("teardown-mixed", None), ("duplicate", "invalid input"),
    ("windows-paths", None), ("separator-collision", "invalid input"),
]


@pytest.mark.parametrize(("case", "reason"), CASES, ids=[case for case, _ in CASES])
def test_compare(case, reason, tmp_path):
    for side in ("before", "after"):
        shutil.copytree(FIXTURES / "reference", tmp_path / side / "py")
    folder = FIXTURES / case
    if not (folder / "before.json").exists():
        shutil.copytree(FIXTURES / "defaults", tmp_path, dirs_exist_ok=True)
    shutil.copytree(folder, tmp_path, dirs_exist_ok=True)
    if (folder / "omit.json").exists():
        for path in json.loads((folder / "omit.json").read_text()):
            (tmp_path / path).unlink()
    kind = "removal" if (folder / "mapping.json").exists() else "consolidation"
    before, after = tmp_path / "before", tmp_path / "after"
    if (folder / "before.json").exists():
        kind, before, after = "selection", folder / "before.json", folder / "after.json"
    flags = []
    for name in ("required-envs", "required-modules", "touched-modules", "mapping",
                 "closure", "pr-path-nodes", "nightly-path-nodes"):
        manifest = tmp_path / f"{name}.json"
        if manifest.exists():
            flags.extend(["--" + name, manifest])
    report = tmp_path / "report.md"
    code = run("compare", "--before", before, "--after", after, "--kind", kind,
               "--commit", SHA, "--report", report, *flags,
               env=dict(os.environ, PYTHONUTF8="0", PYTHONCOERCECLOCALE="0", LC_ALL="C")
               if case == "report-chars" else None)
    assert code == (2 if reason == "invalid input" else int(reason is not None))
    content = report.read_text()
    headline = content.splitlines()[0]
    assert headline.startswith(f"Coverage gate at {SHA[:8]}: ")
    if reason:
        assert ": FAIL (" in headline and reason in headline
    else:
        assert headline.endswith(": PASS")
    if case == "saving":
        assert "intended saving" in content and "large" in content
    if case == "overlay":
        assert "line check: no touched modules" in content
    if case.endswith("missing-touched-modules"):
        assert "--touched-modules" in content
    if case in ("unchecked-closure", "mapped"):
        assert "pre-merge closure: not checked (no closure supplied)" in content
    if case == "teardown":
        assert "| py | 2 | 2 | 0 | 1 | 1 |" in content
    if case == "teardown-mixed":
        assert "| py | 4 | 4 | 1 | 2 | 1 |" in content
    if case == "windows-paths":
        assert "lib/core.py: 0" in content
    if case == "duplicate":
        assert "duplicate node" in content


@pytest.mark.parametrize("before, after", [
    ("call", "setup"), ("setup", "call"), ("call", "both"), ("both", "teardown"),
    ("both", "passed-then-teardown"),
])
def test_compare_failure_phases(tmp_path, before, after):
    for side, phase in (("before", before), ("after", after)):
        folder = tmp_path / side / "py"
        shutil.copytree(FIXTURES / "reference", folder)
        source = "teardown" if phase == "both" else "failure"
        shutil.copytree(FIXTURES / source / "after/py", folder, dirs_exist_ok=True)
        if phase in ("setup", "teardown", "passed-then-teardown"):
            xml = folder / "junit.xml"
            tree = ElementTree.parse(xml)
            tree.getroot().attrib.update(failures="0", errors="1")
            error = tree.find(".//failure")
            error.tag = "error"
            if phase == "passed-then-teardown":
                env = folder / "env.json"
                record = json.loads(env.read_text())
                record["call_outcomes"] = {"test_pair.py::test_one": "passed"}
                env.write_text(json.dumps(record))
                tree.getroot().set("tests", "3")
                phase = "teardown"
            error.set("message", f"failed on {phase} with RuntimeError")
            tree.write(xml)
    report = tmp_path / "report.md"
    code = run("compare", "--before", tmp_path / "before", "--after", tmp_path / "after",
               "--kind", "consolidation", "--commit", SHA, "--report", report,
               "--touched-modules", FIXTURES / "defaults/touched-modules.json",
               "--closure", FIXTURES / "defaults/closure.json",
               "--pr-path-nodes", FIXTURES / "defaults/pr-path-nodes.json",
               "--nightly-path-nodes", FIXTURES / "defaults/nightly-path-nodes.json")
    if after == "passed-then-teardown":
        assert code == 0
        return
    assert code == 1
    content = report.read_text()
    if after != "teardown":
        assert "new failure" in content
    if after in ("setup", "teardown"):
        assert "hidden baseline failure" in content


@pytest.mark.parametrize("kind", ["selection", "typo"])
@pytest.mark.parametrize("target", ["closure.json", "before/selected-shards.json"])
def test_report_preserves_selection_inputs(tmp_path, kind, target):
    shutil.copytree(FIXTURES / "saving", tmp_path, dirs_exist_ok=True)
    (tmp_path / "before").mkdir()
    (tmp_path / "before.json").rename(tmp_path / "before/selected-shards.json")
    report = tmp_path / target
    original = report.read_bytes()
    code = run("compare", "--kind", kind, "--before", tmp_path / "before",
               "--after", tmp_path / "after.json", "--closure", tmp_path / "closure.json",
               "--report", report, "--commit", SHA)
    assert report.read_bytes() == original
    assert code == 2


@pytest.mark.parametrize("kind", ["consolidation", "typo"])
def test_report_preserves_aliased_evidence(tmp_path, kind):
    for side in ("before", "after"):
        shutil.copytree(FIXTURES / "reference", tmp_path / side / "py")
    evidence = tmp_path / "after/py/junit.xml"
    report = tmp_path / "report.md"
    report.hardlink_to(evidence)
    original = evidence.read_bytes()
    code = run("compare", "--kind", kind, "--before", tmp_path / "before",
               "--after", tmp_path / "after", "--commit", SHA, "--report", report,
               "--touched-modules", FIXTURES / "defaults/touched-modules.json")
    assert evidence.read_bytes() == original
    assert code == 2


def test_usage_error(tmp_path):
    report = tmp_path / "report.md"
    report.write_text(f"Coverage gate at {SHA[:8]}: PASS\n")
    assert run("compare", "--kind", "typo", "--report", report, "--commit", SHA) == 2
    assert report.read_text().splitlines()[0] == f"Coverage gate at {SHA[:8]}: FAIL (invalid usage)"


@pytest.mark.parametrize("name", [*gate.COMPARE_INPUTS, "commit"])
def test_missing_input_value_replaces_pass(tmp_path, name):
    folder = FIXTURES / "saving"
    report = tmp_path / "report.md"
    args = ["compare", "--kind", "selection", "--before", folder / "before.json",
            "--after", folder / "after.json", "--report", report, "--commit", SHA,
            "--closure", folder / "closure.json"]
    assert run(*args) == 0
    assert report.read_text().splitlines()[0] == f"Coverage gate at {SHA[:8]}: PASS"

    option = "--" + name
    if option in args:
        args.pop(args.index(option) + 1)
    else:
        args.insert(args.index("--report"), option)
    assert run(*args) == 2
    revision = "unknown" if name == "commit" else SHA[:8]
    assert report.read_text().splitlines()[0] == f"Coverage gate at {revision}: FAIL (invalid usage)"


@pytest.mark.parametrize("extra", [["--required", "envs.json"], ["--required=envs.json"], ["--re", "x"]])
@pytest.mark.parametrize("report_option", ["--report", "--rep"])
def test_ambiguous_option_replaces_pass(tmp_path, extra, report_option):
    folder = FIXTURES / "saving"
    report = tmp_path / "report.md"
    args = ["compare", "--kind", "selection", "--before", folder / "before.json",
            "--after", folder / "after.json", report_option, report, "--commit", SHA,
            "--closure", folder / "closure.json"]
    assert run(*args) == 0
    assert report.read_text().splitlines()[0] == f"Coverage gate at {SHA[:8]}: PASS"
    assert run(*args, *extra) == 2
    # "--re" is itself ambiguous with --report, so only its abbreviation-free path is recovered.
    assert report.read_text().splitlines()[0] == f"Coverage gate at {SHA[:8]}: FAIL (invalid usage)"


@pytest.mark.parametrize("error", ["ambiguous", "bare", "preceding"])
def test_attached_report_with_spaces_replaces_pass(tmp_path, error):
    folder = FIXTURES / "saving"
    report = tmp_path / "gate result.md"
    args = ["compare", "--kind", "selection", "--before", folder / "before.json",
            "--after", folder / "after.json", "--closure", folder / "closure.json",
            "--commit", SHA, f"--report={report}"]
    assert run(*args) == 0
    assert report.read_text().splitlines()[0].endswith(": PASS")
    if error == "preceding":
        args.insert(-1, "--mapping")
    else:
        args.extend(["--required", "x"] if error == "ambiguous" else ["--mapping"])
    assert run(*args) == 2
    assert report.read_text().splitlines()[0] == f"Coverage gate at {SHA[:8]}: FAIL (invalid usage)"


@pytest.mark.parametrize("extra", [[], ["--kind", "typo"]])
def test_attached_repeated_input_with_spaces_is_protected(tmp_path, extra):
    folder = FIXTURES / "saving"
    original = (folder / "closure.json").read_bytes()
    earlier = tmp_path / "old closure.json"
    earlier.write_bytes(original)
    code = run("compare", f"--closure={earlier}", "--kind", "selection",
               "--before", folder / "before.json", "--after", folder / "after.json",
               "--closure", folder / "closure.json", "--report", earlier, "--commit", SHA, *extra)
    assert earlier.read_bytes() == original
    assert code == 2


@pytest.mark.parametrize("extra", [[], ["--mapping"]])
def test_selection_does_not_list_environments(tmp_path, monkeypatch, extra):
    folder = FIXTURES / "saving"
    report = tmp_path / "result.md"
    args = [str(GATE), "compare", "--kind", "selection", "--before", str(folder / "before.json"),
            "--after", str(folder / "after.json"), "--closure", str(folder / "closure.json"),
            "--commit", SHA, "--report", str(report)]
    monkeypatch.setattr(sys, "argv", args)
    assert gate.main() == 0
    assert report.read_text().splitlines()[0].endswith(": PASS")

    blocked = tmp_path / "blocked"
    blocked.mkdir()
    iterdir = Path.iterdir

    def deny_listing(path):
        if path == blocked:
            raise PermissionError(path)
        return iterdir(path)

    monkeypatch.setattr(Path, "iterdir", deny_listing)
    args[args.index("--before") + 1] = str(blocked)
    args.extend(extra)
    if extra:
        with pytest.raises(SystemExit) as exc:
            gate.main()
        assert exc.value.code == 2
    else:
        assert gate.main() == 2
    reason = "invalid usage" if extra else "invalid input"
    assert report.read_text().splitlines()[0] == f"Coverage gate at {SHA[:8]}: FAIL ({reason})"


def test_selection_cannot_stat_shard_list(tmp_path, monkeypatch):
    blocked = tmp_path / "blocked"
    blocked.mkdir()
    report = tmp_path / "result.md"
    report.write_text("PASS\n")
    stat = Path.stat

    def deny_stat(path, *args, **kwargs):
        if path == blocked / "selected-shards.json":
            raise PermissionError(path)
        return stat(path, *args, **kwargs)

    monkeypatch.setattr(Path, "stat", deny_stat)
    args = SimpleNamespace(kind="selection", before=blocked, report=report)
    gate.write_report(args, "FAIL (invalid input)\n")
    assert report.read_text() == "FAIL (invalid input)\n"


@pytest.mark.parametrize("repeat", [["--before"], ["--before", ""], ["--before="], ["--bef", ""]])
@pytest.mark.parametrize("complete", [False, True])
def test_missing_repeated_input_preserves_evidence(tmp_path, repeat, complete):
    before = tmp_path / "before"
    shutil.copytree(FIXTURES / "reference", before / "py")
    evidence = before / "py/junit.xml"
    report = tmp_path / "report.md"
    report.hardlink_to(evidence)
    original = evidence.read_bytes()
    rest = []
    if complete:
        if repeat == ["--before"]:
            pytest.skip("a bare option cannot pass argparse")
        shutil.copytree(FIXTURES / "reference", tmp_path / "after/py")
        rest = ["--after", tmp_path / "after", "--kind", "consolidation", "--commit", SHA,
                "--touched-modules", FIXTURES / "defaults/touched-modules.json"]
    result = fixture_process([sys.executable, GATE, "compare", "--before", before, *repeat,
                              "--report", report, *rest], capture_output=True, text=True, cwd=tmp_path)
    assert result.returncode == 2
    assert evidence.read_bytes() == original
    assert "--report conflicts with input" in result.stderr


@pytest.mark.parametrize("argv, expected", [
    (["--rep", "r", "--required", "e", "--report=s"], {"report": ["r", "s"]}),
    (["--before", "--after", "a", "--before", ""], {"after": ["a"], "before": [""]}),
    (["--before", "-5", "--commit", "-", "--", "--report", "r"], {"before": ["-5"], "commit": ["-"]}),
    (["--re", "x", "--=y", "--bogus", "--mapping", "m"], {"mapping": ["m"]}),
])
def test_locate(argv, expected):
    assert dict(gate.locate(argv)) == expected


def test_teardown_after_passing_call():
    report = FIXTURES / "teardown-phases/after-pass.xml"
    assert read_nodes(report, defaultdict(set), "after") == {"test_pair.py::test_after_pass": ("failed", {"teardown"})}


def test_call_in_another_suite_after_teardown_is_a_duplicate(tmp_path):
    tree = ElementTree.parse(FIXTURES / "teardown-phases/after-pass.xml")
    identity = tree.find(".//testcase").attrib
    other_suite = ElementTree.SubElement(tree.getroot(), "testsuite", tests="1", failures="1", errors="0", skipped="0")
    call = ElementTree.SubElement(other_suite, "testcase", identity)
    ElementTree.SubElement(call, "failure", message="assert False")
    report = tmp_path / "junit.xml"
    tree.write(report, encoding="utf-8")
    with pytest.raises(ValueError, match="duplicate node test_pair.py::test_after_pass"):
        read_nodes(report, defaultdict(set), "after")


@pytest.mark.parametrize("phase", ["after-pass", "setup-only", "mixed-skip"])
@pytest.mark.parametrize("total", ["0", "4"])
def test_teardown_rejects_impossible_suite_total(tmp_path, phase, total):
    tree = ElementTree.parse(FIXTURES / "teardown-phases" / f"{phase}.xml")
    tree.find("testsuite").set("tests", total)
    report = tmp_path / "junit.xml"
    tree.write(report, encoding="utf-8")
    with pytest.raises(ValueError, match="JUnit tests total disagrees"):
        read_nodes(report, defaultdict(set), "after")


@pytest.mark.parametrize("first", ["failure", "passed"])
def test_teardown_requires_same_suite_call_failure(tmp_path, first):
    root = ElementTree.Element("testsuites")
    identity = dict(classname="test_pair", name="test_after_pass", file="test_pair.py")
    suite = ElementTree.SubElement(root, "testsuite", tests="1", failures=str(int(first == "failure")),
                                   errors="0", skipped="0")
    call = ElementTree.SubElement(suite, "testcase", identity)
    if first == "failure":
        ElementTree.SubElement(call, "failure", message="assert False")
    suite = ElementTree.SubElement(root, "testsuite", tests="0", failures="0", errors="1", skipped="0")
    case = ElementTree.SubElement(suite, "testcase", identity)
    ElementTree.SubElement(case, "error", message="failed on teardown with RuntimeError")
    report = tmp_path / "junit.xml"
    ElementTree.ElementTree(root).write(report, encoding="utf-8")
    with pytest.raises(ValueError, match="duplicate node"):
        read_nodes(report, defaultdict(set), "after")


def test_teardown_does_not_merge_earlier_pass(tmp_path):
    tree = ElementTree.parse(FIXTURES / "teardown/before/py/junit.xml")
    tree.find(".//failure").clear()
    tree.find(".//testcase").remove(tree.find(".//failure"))
    report = tmp_path / "junit.xml"
    tree.write(report, encoding="utf-8")
    with pytest.raises(ValueError, match="duplicate node"):
        read_nodes(report, defaultdict(set), "after")


@pytest.mark.parametrize("phase, expected", [
    ("setup-only", {"test_pair.py::test_after_pass": ("failed", {"teardown"})}),
    ("mixed-skip", {"test_pair.py::test_double": ("failed", {"call", "teardown"}),
                    "test_pair.py::test_skip_at_teardown": ("skipped", "optional")}),
    ("skip-error", {"test_pair.py::test_skip_in_call": ("failed", {"teardown"})}),
])
def test_native_teardown_totals(phase, expected):
    assert read_nodes(FIXTURES / "teardown-phases" / f"{phase}.xml", defaultdict(set), "after") == expected


@pytest.mark.parametrize("called, total", [(True, "1"), (False, "2")])
def test_call_phase_evidence_rejects_wrong_native_total(tmp_path, called, total):
    tree = ElementTree.parse(FIXTURES / "teardown-phases/after-pass.xml")
    tree.find("testsuite").set("tests", total)
    report = tmp_path / "junit.xml"
    tree.write(report, encoding="utf-8")
    calls = {"test_pair.py::test_after_pass": "passed"} if called else {}
    with pytest.raises(ValueError, match="JUnit tests total disagrees"):
        read_nodes(report, defaultdict(set), "after", calls)


def test_call_outcome_must_be_text():
    import numpy as np

    calls = {"test_pair.py::test_after_pass": np.array(["passed"])}
    with pytest.raises(ValueError, match="invalid call-phase record"):
        read_nodes(FIXTURES / "teardown-phases/after-pass.xml", defaultdict(set), "after", calls)


def test_collect_diagnoses_missing_options(tmp_path, monkeypatch, capsys):
    namespace = gate.collect.__globals__
    monkeypatch.setitem(namespace, "tree_record", lambda _: {})
    monkeypatch.setitem(namespace, "find_spec", lambda _: True)
    monkeypatch.setattr(gate.subprocess, "check_output", lambda *a, **k: SHA)
    def child(command, **kwargs):
        dest = tmp_path / "py"
        (dest / "junit.xml").write_text("<testsuites/>", encoding="utf-8")
        (dest / "coverage.json").write_text('{"files": {}}', encoding="utf-8")
        return SimpleNamespace(returncode=0)
    monkeypatch.setattr(gate.subprocess, "run", child)
    assert gate.collect(SimpleNamespace(env="py", pytest=["--"], out=tmp_path,
                                       overlay=[], obligation="pre-merge")) == 1
    assert "options record is missing" in capsys.readouterr().err


EARLY_STOP = [["-x"], ["-qx"], ["--exitfirst"], ["--maxfail=2"], ["--maxfail", "2"], ["--sw"],
              ["--stepwise-skip"], ["--lf"], ["--last-failed"]]


@pytest.mark.parametrize("addopts", [False, True], ids=["argument", "PYTEST_ADDOPTS"])
@pytest.mark.parametrize("option", EARLY_STOP, ids=[" ".join(o) for o in EARLY_STOP])
def test_collect_refuses_early_stop(option, addopts, tmp_path):
    env = dict(os.environ)
    env.pop("PYTEST_ADDOPTS", None)
    if addopts:
        env["PYTEST_ADDOPTS"] = " ".join(option)
        option = []
    result = fixture_process([sys.executable, GATE, "collect", "--env", "py", "--out", "reports", "--",
                              "inputs", *option], cwd=tmp_path, env=env, capture_output=True, text=True)
    assert result.returncode == 2
    assert "early-stop or replay option" in result.stderr
    assert not (tmp_path / "reports").exists()


@pytest.fixture(scope="module")
def clone_template(tmp_path_factory):
    """One clone of this repository for the module; ``checkout`` copies it.

    A clone of a shallow checkout (the default in CI) cannot hard-link the
    source objects and writes a new pack: about 10 s and 370 MB for every test
    that cloned (PRO-133).
    """
    path = tmp_path_factory.mktemp("coverage-gate-clone") / "template"
    git(path.parent, "clone", "-q", "--shared", "--no-checkout", "--single-branch",
        "--no-tags", GATE.parents[2], path)
    return path


def _link_pack(source, target):
    """Hard-link the immutable pack files; copy everything else."""
    if Path(source).parent.name == "pack":
        try:
            os.link(source, target)
            return target
        except OSError:
            pass
    return shutil.copy2(source, target)


def checkout(path, template):
    shutil.copytree(template / ".git", path / ".git", copy_function=_link_pack)
    git(path, "sparse-checkout", "set", "--no-cone", "/README.md")
    git(path, "checkout", "-q", "HEAD")


@pytest.mark.parametrize("body, executed, pytest_code", [("assert 0", 1, 1), ("pass", 2, 0)],
                         ids=["stopped-on-failure", "all-passed"])
def test_collect_screens_config_early_stop(tmp_path, clone_template, body, executed, pytest_code):
    checkout(tmp_path, clone_template)
    (tmp_path / "pytest.ini").write_text("[pytest]\naddopts = -x\n", encoding="utf-8")
    (tmp_path / "test_pair.py").write_text(f"def test_one(): {body}\ndef test_two(): {body}\n", encoding="utf-8")
    config = tmp_path / ".coveragerc"
    config.write_text("[run]\nsource = .\n", encoding="utf-8")
    env = dict(os.environ, COVERAGE_RCFILE=str(config))
    env.pop("PYTEST_ADDOPTS", None)
    result = fixture_process([sys.executable, GATE, "collect", "--env", "py", "--out", "reports", "--",
                              "test_pair.py", "-q"], cwd=tmp_path, env=env, capture_output=True, text=True)
    evidence = tmp_path / "reports/py"
    suite = ElementTree.parse(evidence / "junit.xml").find(".//testsuite")
    assert len(suite.findall("testcase")) == executed
    if pytest_code == 0:
        assert all(suite.get(key) == "0" for key in ("errors", "failures", "skipped"))
        coverage = json.loads((evidence / "coverage.json").read_text(encoding="utf-8"))
        assert coverage["files"]["test_pair.py"]["executed_lines"]
        assert not any("coverage_gate_options" in key for key in coverage["files"])
    record = json.loads((evidence / "env.json").read_text(encoding="utf-8"))
    assert record["pytest_exit_code"] == pytest_code and record["complete"] is False
    assert result.returncode == 1, result.stderr + result.stdout
    assert "early-stop or replay option: --maxfail=1" in result.stderr


@pytest.fixture
def bound_caller(tmp_path, monkeypatch, clone_template):
    caller = tmp_path / "caller"
    checkout(caller, clone_template)
    git(caller, "sparse-checkout", "set", "--no-cone", "/LICENSE")
    (caller / "LICENSE").write_text("caller edit\n", encoding="utf-8")
    git_dir = caller / ".git"
    index = git_dir / "index"
    protected = [index, git_dir / "config", git_dir / "info/sparse-checkout", caller / "LICENSE"]
    if (git_dir / "config.worktree").exists():
        protected.append(git_dir / "config.worktree")
    original = {path: sha256(path.read_bytes()).digest() for path in protected}
    for name, value in {"GIT_DIR": git_dir, "GIT_COMMON_DIR": git_dir, "GIT_INDEX_FILE": index,
                        "GIT_WORK_TREE": caller}.items():
        monkeypatch.setenv(name, str(value))
    yield tmp_path / "subject"
    for path, digest in original.items():
        assert sha256(path.read_bytes()).digest() == digest, path.name
    assert not (caller / "README.md").exists()


def test_collect(bound_caller, clone_template):
    tmp_path = bound_caller
    checkout(tmp_path, clone_template)
    (tmp_path / "README.md").write_text("overlay\n")
    (tmp_path / "inputs").mkdir()
    extra = "inputs/extra config"
    (tmp_path / extra).write_text("[run]\nsource = inputs\n", encoding="utf-8")
    (tmp_path / "inputs/test_pair.py").write_text("def test_one(): pass\ndef test_two(): pass\n")
    paths = ["README.md", extra, "inputs/test_pair.py"]
    assert run("collect", "--env", "py", "--out", "reports", "--overlay", *paths, "--", "inputs/test_pair.py", "-q",
               cwd=tmp_path, env=dict(os.environ, COVERAGE_RCFILE=str(tmp_path / extra))) == 0
    evidence = tmp_path / "reports/py"
    record = json.loads((evidence / "env.json").read_text())
    head = git(tmp_path, "rev-parse", "HEAD")
    assert record["commit"] == head and record["clean"] is False
    assert sorted(record["changed_paths"]) == sorted(paths)
    assert record["overlay"] == {p: git(tmp_path, "hash-object", "--", p) for p in paths}
    assert record["complete"] is True and record["pytest_exit_code"] == 0
    assert record["call_outcomes"] == {"inputs/test_pair.py::test_one": "passed",
                                        "inputs/test_pair.py::test_two": "passed"}
    assert record["obligation"] == "pre-merge" and record["python_version"]
    assert "inputs/test_pair.py" in record["command"]
    assert len(ElementTree.parse(evidence / "junit.xml").findall(".//testcase")) == 2
    # coverage.py writes native separators; compare normalises them (windows-paths case).
    files = json.loads((evidence / "coverage.json").read_text())["files"]
    assert "inputs/test_pair.py" in {key.replace("\\", "/") for key in files}

    # Exercise native Windows JUnit paths even when the collector runs on POSIX.
    after = tmp_path / "windows"
    shutil.copytree(evidence, after / "py")
    xml = after / "py/junit.xml"
    tree = ElementTree.parse(xml)
    for case in tree.iter("testcase"):
        case.set("file", case.attrib["file"].replace("/", "\\"))
    tree.write(xml, encoding="utf-8")

    selected = tmp_path / "selected.json"
    selected.write_text(json.dumps(["inputs/test_pair.py::test_one", "inputs/test_pair.py::test_two"]),
                        encoding="utf-8")
    empty = tmp_path / "empty.json"
    empty.write_text("[]", encoding="utf-8")
    report = tmp_path / "comparison.md"
    assert run("compare", "--kind", "consolidation", "--commit", head,
               "--before", evidence.parent, "--after", after, "--report", report,
               "--closure", selected, "--pr-path-nodes", selected, "--nightly-path-nodes", empty,
               "--touched-modules", empty) == 0, report.read_text(encoding="utf-8")
    assert "| py | 2 | 2 | 2 | 0 | 0 |" in report.read_text(encoding="utf-8")


@pytest.mark.parametrize("setup_only", [False, True])
@pytest.mark.parametrize("outcome", ["error", "skip", "skip-error"])
def test_collect_native_phase_evidence(tmp_path, clone_template, setup_only, outcome):
    checkout(tmp_path, clone_template)
    (tmp_path / ".coveragerc").write_text("[run]\nsource = .\n", encoding="utf-8")
    finalizer = 'pytest.skip("optional")' if outcome == "skip" else 'raise RuntimeError("teardown")'
    call = 'pytest.skip("optional")' if outcome == "skip-error" else "pass"
    (tmp_path / "test_pair.py").write_text(
        f"import pytest\ndef resource():\n    yield\n    {finalizer}\n"
        "resource = pytest.fixture(resource)\n"
        f"def test_one(resource): {call}\n", encoding="utf-8")
    if setup_only:
        (tmp_path / "pytest.ini").write_text("[pytest]\naddopts = --setup-only\n", encoding="utf-8")
    flags = []
    result = fixture_process([sys.executable, GATE, "collect", "--env", "py", "--out", "reports", "--",
                              "test_pair.py", "-q", *flags], cwd=tmp_path,
                             env=dict(os.environ, COVERAGE_RCFILE=str(tmp_path / ".coveragerc")),
                             capture_output=True, text=True)
    evidence = tmp_path / "reports/py"
    record = json.loads((evidence / "env.json").read_text(encoding="utf-8"))
    assert record["complete"] is (not setup_only), result.stderr
    expected_calls = {} if setup_only else {"test_pair.py::test_one": "skipped" if outcome == "skip-error" else "passed"}
    assert record["call_outcomes"] == expected_calls
    state = "skipped" if outcome == "skip" else "failed"
    assert read_nodes(evidence / "junit.xml", defaultdict(set), "after", expected_calls) == {
        "test_pair.py::test_one": (state, "optional" if state == "skipped" else {"teardown"})}
    assert result.returncode == (1 if setup_only or state == "failed" else 0)


def comparison(tmp_path, kind):
    for side in ("before", "after"):
        shutil.copytree(FIXTURES / "reference", tmp_path / side / "py")
    defaults = FIXTURES / "defaults"
    args = [str(GATE), "compare", "--kind", kind, "--before", str(tmp_path / "before"),
            "--after", str(tmp_path / "after"), "--commit", SHA,
            "--touched-modules", str(defaults / "touched-modules.json")]
    for name in ("closure", "pr-path-nodes", "nightly-path-nodes"):
        args += ["--" + name, str(defaults / f"{name}.json")]
    if kind == "removal":
        (tmp_path / "mapping.json").write_text("{}")
        args += ["--mapping", str(tmp_path / "mapping.json")]
    return args


def deny_listing(monkeypatch, blocked):
    iterdir = Path.iterdir

    def listing(path):
        if path == blocked:
            raise PermissionError(13, "Access is denied", str(path))
        return iterdir(path)

    monkeypatch.setattr(Path, "iterdir", listing)


def verdict(args, monkeypatch, extra):
    monkeypatch.setattr(sys, "argv", [*args, *extra])
    try:
        return gate.main()
    except SystemExit as exc:
        return exc.code


def test_skipped_call_with_teardown_error_rejects_stale_pass(tmp_path, monkeypatch):
    args = comparison(tmp_path, "consolidation")
    for side in ("before", "after"):
        shutil.copytree(FIXTURES / "teardown/before/py", tmp_path / side / "py", dirs_exist_ok=True)
    after = tmp_path / "after/py"
    tree = ElementTree.parse(after / "junit.xml")
    suite = tree.find("testsuite")
    failure, teardown, _ = suite.findall("testcase")
    suite.remove(failure)
    teardown.insert(0, ElementTree.Element("skipped", message="optional"))
    # The skipped call and its teardown error count separately, plus test_two's skip.
    suite.attrib.update(tests="3", failures="0", skipped="2")
    tree.write(after / "junit.xml")
    env = after / "env.json"
    record = json.loads(env.read_text())
    record["call_outcomes"] = {"test_pair.py::test_one": "passed"}
    env.write_text(json.dumps(record))

    report = tmp_path / "report.md"
    assert verdict(args + ["--report", str(report)], monkeypatch, []) == 2
    content = report.read_text()
    assert "FAIL (invalid input)" in content
    assert "test_pair.py::test_one" in content


@pytest.mark.parametrize("kind", ["selection", "consolidation", "removal"])
@pytest.mark.parametrize("fault", ["stat", "loop"])
@pytest.mark.parametrize("extra", [[], ["--mapping"]])
def test_uninspectable_input_replaces_pass(tmp_path, monkeypatch, kind, fault, extra):
    if kind == "selection":
        folder = FIXTURES / "saving"
        args = [str(GATE), "compare", "--kind", kind, "--before", str(folder / "before.json"),
                "--after", str(folder / "after.json"), "--closure", str(folder / "closure.json"),
                "--commit", SHA]
    else:
        args = comparison(tmp_path, kind)
    report = tmp_path / "result.md"
    args += ["--report", str(report)]
    assert verdict(args, monkeypatch, []) == 0
    assert report.read_text().splitlines()[0].endswith(": PASS")

    blocked = tmp_path / fault
    if fault == "loop":
        blocked.symlink_to(blocked.name, target_is_directory=True)
    else:
        stat = Path.stat

        def deny_stat(path, *args, **kwargs):
            if path == blocked:
                raise PermissionError(path)
            return stat(path, *args, **kwargs)

        monkeypatch.setattr(Path, "stat", deny_stat)
        deny_listing(monkeypatch, blocked)
    args[args.index("--before") + 1] = str(blocked)
    assert verdict(args, monkeypatch, extra) == 2
    reason = "invalid usage" if extra else "invalid input"
    assert report.read_text().splitlines()[0] == f"Coverage gate at {SHA[:8]}: FAIL ({reason})"


@pytest.mark.parametrize("extra", [[], ["--mapping"]])
@pytest.mark.parametrize("report", ["before/py/junit.xml", "after/../before/py/junit.xml"])
def test_unlisted_directory_protects_symlinked_environment(tmp_path, monkeypatch, extra, report):
    args = comparison(tmp_path, "consolidation")
    blocked = tmp_path / "before"
    external = (blocked / "py").rename(tmp_path / "external")
    (blocked / "py").symlink_to(external, target_is_directory=True)
    evidence = external / "junit.xml"
    original = evidence.read_bytes()
    deny_listing(monkeypatch, blocked)
    monkeypatch.chdir(tmp_path)
    assert verdict(args + ["--report", report], monkeypatch, extra) == 2
    assert evidence.read_bytes() == original


@pytest.mark.parametrize("kind", ["consolidation", "removal"])
@pytest.mark.parametrize("extra", [[], ["--mapping"]])
@pytest.mark.parametrize("report_root", [
    "before",
    pytest.param("via/..", marks=pytest.mark.skipif(os.name == "nt", reason="Windows normalizes .. before links")),
])
def test_unlisted_alias_protects_linked_environment(tmp_path, monkeypatch, kind, extra, report_root):
    args = comparison(tmp_path, kind)
    before = tmp_path / "before"
    archive = tmp_path / "archive"
    archive.mkdir()
    environment = (before / "py").rename(archive / "py")
    (before / "py").symlink_to(environment, target_is_directory=True)
    current = tmp_path / "current"
    current.symlink_to(before, target_is_directory=True)
    if report_root == "via/..":
        (before / "sub").mkdir()
        (tmp_path / "via").symlink_to(before / "sub", target_is_directory=True)
    args[args.index("--before") + 1] = str(current)
    deny_listing(monkeypatch, current)
    evidence = environment / "junit.xml"
    original = evidence.read_bytes()

    report = tmp_path / report_root / "py/junit.xml"
    assert verdict(args + ["--report", str(report)], monkeypatch, extra) == 2
    assert evidence.read_bytes() == original


@pytest.mark.parametrize("kind", ["consolidation", "removal"])
@pytest.mark.parametrize("extra", [[], ["--mapping"]])
def test_unreadable_evidence_directory_replaces_pass(tmp_path, monkeypatch, kind, extra):
    args = comparison(tmp_path, kind)
    report = tmp_path / "result.md"
    args += ["--report", str(report)]
    assert verdict(args, monkeypatch, []) == 0
    assert report.read_text().splitlines()[0].endswith(": PASS")

    blocked = tmp_path / "blocked"
    shutil.copytree(FIXTURES / "reference", blocked / "py")
    deny_listing(monkeypatch, blocked)
    args[args.index("--before") + 1] = str(blocked)
    assert verdict(args, monkeypatch, extra) == 2
    reason = "invalid usage" if extra else "invalid input"
    assert report.read_text().splitlines()[0] == f"Coverage gate at {SHA[:8]}: FAIL ({reason})"


@pytest.mark.parametrize("link", ["inside", "hard link"])
def test_unreadable_evidence_directory_may_hold_report(tmp_path, monkeypatch, link):
    args = comparison(tmp_path, "consolidation")
    blocked = tmp_path / "before"
    evidence = blocked / "py/junit.xml"
    report = evidence if link == "inside" else tmp_path / "result.md"
    if link == "hard link":
        report.hardlink_to(evidence)
    original = evidence.read_bytes()
    deny_listing(monkeypatch, blocked)
    assert verdict(args + ["--report", str(report)], monkeypatch, ["--mapping"]) == 2
    assert evidence.read_bytes() == original


@pytest.mark.parametrize("extra", [[], ["--mapping"]])
def test_invalid_path_syntax_replaces_pass(tmp_path, monkeypatch, extra):
    folder = FIXTURES / "saving"
    report = tmp_path / "result.md"
    args = [str(GATE), "compare", "--kind", "selection", "--before", str(folder / "before.json"),
            "--after", str(folder / "after.json"), "--closure", str(folder / "closure.json"),
            "--report", str(report), "--commit", SHA]
    assert verdict(args, monkeypatch, []) == 0
    assert report.read_text().splitlines()[0].endswith(": PASS")

    samefile = Path.samefile

    def invalid_name(path, other):
        if "*" in str(other):
            # Windows refuses wildcard characters in a file name (WinError 123).
            raise OSError(22, "The filename syntax is incorrect", str(other))
        return samefile(path, other)

    monkeypatch.setattr(Path, "samefile", invalid_name)
    args[args.index("--before") + 1] = "*.json"
    assert verdict(args, monkeypatch, extra) == 2
    reason = "invalid usage" if extra else "invalid input"
    assert report.read_text().splitlines()[0] == f"Coverage gate at {SHA[:8]}: FAIL ({reason})"


def test_invalid_path_syntax_keeps_hard_link_protection(tmp_path, monkeypatch):
    folder = FIXTURES / "saving"
    closure = tmp_path / "closure.json"
    closure.write_bytes((folder / "closure.json").read_bytes())
    report = tmp_path / "result.md"
    report.hardlink_to(closure)
    original = closure.read_bytes()
    monkeypatch.setattr(Path, "samefile", lambda path, other: (_ for _ in ()).throw(OSError(22, "syntax")))
    args = [str(GATE), "compare", "--kind", "selection", "--before", "*.json",
            "--after", str(folder / "after.json"), "--closure", str(closure),
            "--report", str(report), "--commit", SHA]
    assert verdict(args, monkeypatch, ["--mapping"]) == 2
    assert closure.read_bytes() == original


@pytest.mark.parametrize("kind", ["consolidation", "removal"])
@pytest.mark.parametrize("extra", [[], ["--mapping"]])
@pytest.mark.parametrize("arrangement", ["file link", "directory link"])
def test_unlisted_directory_protects_chained_links(tmp_path, monkeypatch, kind, extra, arrangement):
    args = comparison(tmp_path, kind)
    before = tmp_path / "before"
    environment = (before / "py").rename(tmp_path / "archive")
    (before / "py").symlink_to(environment, target_is_directory=True)
    if arrangement == "file link":
        report = tmp_path / "report.md"
        report.symlink_to(before / "py/junit.xml")
    else:
        (tmp_path / "latest").symlink_to(before / "py", target_is_directory=True)
        report = tmp_path / "latest/junit.xml"
    evidence = environment / "junit.xml"
    original = evidence.read_bytes()
    deny_listing(monkeypatch, before)
    assert verdict(args + ["--report", str(report)], monkeypatch, extra) == 2
    assert evidence.read_bytes() == original


def test_trail_follows_links_one_at_a_time(tmp_path, monkeypatch):
    monkeypatch.chdir(tmp_path)
    (tmp_path / "evidence").mkdir()
    (tmp_path / "hop").symlink_to("evidence", target_is_directory=True)
    (tmp_path / "loop").symlink_to("loop")
    assert tmp_path / "evidence" in gate.trail("hop/x")
    # The first visit plus 40 followed links, then the walk stops.
    assert gate.trail("loop").count(tmp_path / "loop") == 41
