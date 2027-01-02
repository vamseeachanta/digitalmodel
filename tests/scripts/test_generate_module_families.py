"""Check generate_module_families.py against module-family-rules.json and the original map."""

from __future__ import annotations

import json
import subprocess
from pathlib import Path

import numpy as np
import pytest

from scripts.ci import generate_module_families as gen
from scripts.ci import select_family_tests as selector

ROOT = Path(__file__).resolve().parents[2]
MAP = ROOT / "config/ci/module-families.json"
BEFORE_MIGRATION = "027141f6b664872941618a71c077b5d68dffa947"
EMPTY = {"schema_version": 2, "module_to_family": {}, "test_file_to_family": {}}


def inventory_at_commit(commit):
    """fast_gate recognises this history reader and fetches main before the test."""
    return json.loads(subprocess.check_output(
        ["git", "show", f"{commit}:config/ci/module-families.json"], cwd=ROOT,
    ))


@pytest.fixture(scope="module")
def rules() -> dict:
    return gen.load_rules(gen.RULES)


@pytest.fixture(scope="module")
def committed() -> dict:
    return selector.load_family_map(MAP)


def test_committed_map_is_current():
    assert gen.main(["--check"]) == 0


def test_committed_map_holds_no_rows():
    """Every row is derived, so the file is identical on every branch (#9357)."""
    assert json.loads(MAP.read_text(encoding="utf-8")) == EMPTY


def test_check_refuses_a_matching_row_in_the_repository_file(new_files, monkeypatch, capsys):
    monkeypatch.setattr(gen, "OUTPUT", new_files)
    new_files.write_text(json.dumps(dict(
        EMPTY, test_file_to_family={"tests/fatigue/test_new.py": "structural"})), encoding="utf-8")
    assert gen.main(["--check"]) == 1
    assert "run --prune" in capsys.readouterr().err
    assert gen.main(["--prune"]) == 0
    assert json.loads(new_files.read_text(encoding="utf-8")) == EMPTY
    assert gen.main(["--check"]) == 0


def test_every_original_assignment_and_engine_dependency_matches(tmp_path):
    original = inventory_at_commit(BEFORE_MIGRATION)
    # Compare the classifier with the rules in force when the map was recorded.
    path = tmp_path / "rules.json"
    path.write_bytes(subprocess.check_output(
        ["git", "show", f"{BEFORE_MIGRATION}:config/ci/module-family-rules.json"], cwd=ROOT,
    ))
    rules = gen.load_rules(path)
    # Use the original source paths, including package initializers. Three tests
    # tracked at that commit had no recorded assignment to compare.
    sources = subprocess.check_output(
        ["git", "ls-tree", "-rz", "--name-only", BEFORE_MIGRATION, "--", "src/digitalmodel"],
        cwd=ROOT, encoding="utf-8",
    ).split("\0")
    assert gen.build_map([*sources, *original["test_file_to_family"]], rules) == original


def test_every_tracked_module_and_test_file_has_one_home(committed):
    paths = gen.tracked_paths(ROOT)
    modules = {selector.module_for_path(p) for p in paths} - {None}
    tests = {p for p in paths if p.startswith("tests/") and p.endswith(".py")}
    assert set(committed["module_to_family"]) == modules
    assert set(committed["test_file_to_family"]) == tests
    assert "ENGINE" in committed["families"]


def test_engine_boundary_is_exact_for_root_and_prefix_for_packages(committed):
    homes = committed["module_to_family"]
    assert homes["digitalmodel"] == "ENGINE"
    assert homes["digitalmodel.engine"] == "ENGINE"
    assert homes["digitalmodel.citations"] == "ENGINE"
    assert homes["digitalmodel.common.assumption_ledger"] == "ENGINE"
    assert homes["digitalmodel.infrastructure.utils.private_paths"] == "ENGINE"
    assert homes["digitalmodel.common"] == "platform"
    assert homes["digitalmodel.structural"] == "structural"


def test_engine_change_selects_every_family(committed):
    selection = selector.select_tests(["src/digitalmodel/engine.py"], committed)
    assert selection["families"] == sorted(committed["families"])


def test_rules_resolve_longest_prefix(rules):
    prefixes = {"a": "short", "a.b": "long"}
    assert gen.longest_prefix("a.b.c", prefixes, ".") == "long"
    assert gen.longest_prefix("a.bc", prefixes, ".") == "short"
    assert gen.longest_prefix("ab", prefixes, ".") is None
    assert gen.family_for_path("src/digitalmodel/units.py", rules) == "ENGINE"
    assert gen.family_for_path("src/digitalmodel/unitsx.py", rules) == "platform"
    assert gen.family_for_path("src/digitalmodel/riser_bom/parts.py", rules) == "subsea"
    assert gen.family_for_path("tests/solver/smoke_test.py", rules) == "solvers"
    assert gen.family_for_path("tests/reporting/test_x.py", rules) == "ENGINE"
    assert gen.family_for_path("tests/test_root_file.py", rules) == "platform"


def test_duplicate_module_and_bad_rules_are_refused(rules, tmp_path):
    with pytest.raises(ValueError, match="two files"):
        gen.build_map(["src/digitalmodel/a.py", "src/digitalmodel/a/__init__.py"], rules)
    bad = dict(rules, test_prefixes={"tests/x/": "nope"})
    path = tmp_path / "rules.json"
    path.write_text(json.dumps(bad), encoding="utf-8")
    with pytest.raises(ValueError, match="unknown family"):
        gen.load_rules(path)


@pytest.mark.parametrize("field", [
    "families", "engine_exact", "engine_prefixes", "module_prefixes", "test_prefixes",
])
@pytest.mark.parametrize("value", [pytest.param(..., id="missing"), None, "digitalmodel.engine"])
def test_invalid_rule_collections_stop_both_commands(
    rules, new_files, monkeypatch, capsys, field, value,
):
    bad = rules.copy()
    if value is ...:
        del bad[field]
    else:
        bad[field] = value
    path = new_files.with_name("rules.json")
    path.write_text(json.dumps(bad), encoding="utf-8")
    monkeypatch.setattr(gen, "RULES", path)
    before = new_files.read_bytes()
    for mode in ("--check", "--prune"):
        assert gen.main([mode, "--out", str(new_files)]) == 1
        expected = "object" if field in ("module_prefixes", "test_prefixes") else "array"
        assert f"{field} must be an {expected}" in capsys.readouterr().err
        assert new_files.read_bytes() == before
    assert selector.main([
        "--families-file", str(new_files), "--changed-path", "src/digitalmodel/engine.py",
    ]) == 2
    assert not capsys.readouterr().out


@pytest.mark.parametrize(("field", "value"), [
    ("schema_version", True),
    ("schema_version", 1.0),
    ("families", ["ENGINE", "ENGINE"]),
    ("engine_exact", {"digitalmodel": True}),
    ("engine_exact", [None]),
    ("engine_prefixes", [float("nan")]),
    ("engine_prefixes", [""]),
    ("module_prefixes", []),
    ("module_prefixes", {"": "platform"}),
    ("test_prefixes", {"tests/x/": False}),
])
def test_invalid_rule_entries_are_refused(rules, tmp_path, field, value):
    path = tmp_path / "rules.json"
    path.write_text(json.dumps({**rules, field: value}), encoding="utf-8")
    with pytest.raises(ValueError, match=field):
        gen.load_rules(path)


@pytest.mark.parametrize("value", [None, [], "digitalmodel.engine"])
def test_rules_require_a_json_object(tmp_path, value):
    path = tmp_path / "rules.json"
    path.write_text(json.dumps(value), encoding="utf-8")
    with pytest.raises(ValueError, match="rules object"):
        gen.load_rules(path)


def test_load_rules_requires_a_path():
    with pytest.raises(TypeError, match="Path"):
        gen.load_rules(None)


def test_check_reports_drift(tmp_path):
    out = tmp_path / "map.json"
    out.write_text("{}\n", encoding="utf-8")
    assert gen.main(["--check", "--out", str(out)]) == 1
    assert gen.main(["--out", str(out)]) == 0
    assert gen.main(["--check", "--out", str(out)]) == 0


@pytest.fixture
def new_files(tmp_path, monkeypatch):
    paths = [
        "src/digitalmodel/fatigue/new.py", "tests/fatigue/test_new.py",
        "src/digitalmodel/new_package/__init__.py", "tests/new_package/test_new.py",
        "src/digitalmodel/reporting/new.py",
    ]
    monkeypatch.setattr(gen, "tracked_paths", lambda root: paths)
    path = tmp_path / "families.json"
    path.write_text(json.dumps(EMPTY), encoding="utf-8")
    return path


def test_new_tracked_files_need_no_entry(new_files):
    before = new_files.read_bytes()
    assert gen.main(["--check", "--out", str(new_files)]) == 0
    inventory = selector.load_family_map(new_files)
    assert inventory["module_to_family"]["digitalmodel.new_package"] == "platform"
    result = selector.select_tests(["src/digitalmodel/fatigue/new.py"], inventory)
    assert result["families"] == ["structural"]
    assert result["test_roots"] == ["tests/fatigue/test_new.py"]
    engine = selector.select_tests(["src/digitalmodel/reporting/new.py"], inventory)
    assert engine["families"] == sorted(inventory["families"])
    assert new_files.read_bytes() == before


@pytest.fixture
def custom_rules(new_files, rules):
    path = new_files.with_name("branch-rules.json")
    custom = dict(rules, engine_prefixes=[*rules["engine_prefixes"], "digitalmodel.fatigue"])
    path.write_text(json.dumps(custom), encoding="utf-8")
    return path


@pytest.mark.parametrize("prune", [False, True], ids=["write", "prune"])
def test_custom_rules_preserve_selection(new_files, custom_rules, prune):
    out = new_files.with_name("branch.json")
    inventory = gen.build_map(gen.tracked_paths(ROOT), gen.load_rules(custom_rules))
    args = ["--rules", str(custom_rules), "--out", str(out)]
    if prune:
        out.write_text(json.dumps(inventory), encoding="utf-8")
    assert gen.main(["--prune", *args] if prune else args) == 0
    assert gen.main(["--check", *args]) == 0
    loaded = selector.load_family_map(out)
    result = selector.select_tests(["src/digitalmodel/fatigue/new.py"], loaded)
    assert result["families"] == sorted(inventory["families"])
    assert result["test_roots"] == sorted(inventory["test_file_to_family"])
    assert loaded == inventory
    assert json.loads(out.read_text(encoding="utf-8")) == inventory


@pytest.mark.parametrize("sparse", [True, False], ids=["sparse", "incomplete"])
def test_check_requires_complete_custom_inventory(new_files, custom_rules, sparse):
    if not sparse:
        record = gen.build_map(gen.tracked_paths(ROOT), gen.load_rules(custom_rules))
        del record["test_file_to_family"]["tests/new_package/test_new.py"]
        new_files.write_text(json.dumps(record), encoding="utf-8")
    before = new_files.read_bytes()
    args = ["--rules", str(custom_rules), "--out", str(new_files)]
    assert gen.main(["--check", *args]) == 1
    assert new_files.read_bytes() == before
    assert gen.main(["--prune", *args]) == 0
    assert gen.main(["--check", *args]) == 0


@pytest.mark.parametrize(("field", "name"), [
    ("module_to_family", "digitalmodel.fatigue.new"),
    ("test_file_to_family", "tests/fatigue/test_new.py"),
])
def test_check_requires_every_standalone_assignment(new_files, rules, monkeypatch, field, name):
    inventory = gen.build_map(gen.tracked_paths(ROOT), rules)
    new_files.write_text(json.dumps(inventory), encoding="utf-8")
    args = ["--check", "--out", str(new_files)]
    assert gen.main(args) == 0

    partial = gen.read_record(new_files)
    del partial[field][name]
    new_files.write_text(json.dumps(partial), encoding="utf-8")
    before = new_files.read_bytes()
    assert selector.load_family_map(new_files) == partial
    assert gen.main(args) == 1
    assert new_files.read_bytes() == before

    # At the repository path the selector fills in the missing row.
    monkeypatch.setattr(gen, "OUTPUT", new_files)
    assert gen.main(args) == 0
    assert selector.load_family_map(new_files) == inventory
    assert new_files.read_bytes() == before


@pytest.mark.parametrize("mode", [[], ["--check"], ["--prune"]])
def test_custom_rules_require_separate_output(new_files, custom_rules, monkeypatch, mode):
    monkeypatch.setattr(gen, "OUTPUT", new_files)
    before = new_files.read_bytes()
    assert gen.main([*mode, "--rules", str(custom_rules)]) == 1
    assert new_files.read_bytes() == before


@pytest.mark.parametrize("value", [
    True, np.bool_(False), np.ma.masked, float("nan"), None, np.int32(1),
    np.timedelta64(1, "s"), np.datetime64("2026-01-01"), 1j, " ", "bad\0path",
])
def test_invalid_rules_argument_leaves_output_untouched(new_files, value, capsys):
    before = new_files.read_bytes()
    assert gen.main(["--rules", value, "--out", str(new_files)]) == 1
    assert "arguments must be" in capsys.readouterr().err
    assert new_files.read_bytes() == before


@pytest.mark.parametrize("legacy", [False, True])
def test_matching_rows_pass_and_cleanup_is_idempotent(new_files, rules, legacy):
    inventory = gen.build_map(gen.tracked_paths(ROOT), rules)
    record = inventory if legacy else dict(
        EMPTY, module_to_family={"digitalmodel.fatigue.new": "structural"},
        test_file_to_family={"tests/fatigue/test_new.py": "structural"},
    )
    new_files.write_text(json.dumps(record), encoding="utf-8")
    before = new_files.read_bytes()
    args = ["--out", str(new_files)]
    # A matching version-two row is refused: committed rows make branches conflict.
    assert gen.main(["--check", *args]) == (0 if legacy else 1)
    assert new_files.read_bytes() == before
    assert selector.load_family_map(new_files) == inventory
    assert gen.main(["--prune", *args]) == 0
    clean = new_files.read_bytes()
    assert json.loads(clean) == EMPTY
    assert selector.load_family_map(new_files) == inventory
    assert gen.main(["--prune", *args]) == 0
    assert new_files.read_bytes() == clean


@pytest.mark.parametrize(("field", "name", "family"), [
    ("module_to_family", "digitalmodel.fatigue.new", "subsea"),
    ("test_file_to_family", "tests/fatigue/test_new.py", "subsea"),
    ("module_to_family", "digitalmodel.gone", "platform"),
    ("module_to_family", "digitalmodel.fatigue.new", "unknown"),
])
def test_invalid_rows_fail_without_rewriting(new_files, field, name, family):
    record = {**EMPTY, field: {name: family}}
    new_files.write_text(json.dumps(record), encoding="utf-8")
    before = new_files.read_bytes()
    args = ["--out", str(new_files)]
    assert gen.main(["--check", *args]) == 1
    with pytest.raises(ValueError, match=name):
        selector.load_family_map(new_files)
    assert gen.main(["--prune", *args]) == 1
    assert new_files.read_bytes() == before


def test_legacy_map_cannot_drop_an_engine_dependency(new_files, rules):
    record = gen.build_map(gen.tracked_paths(ROOT), rules)
    record["family_to_engine_deps"]["structural"] = []
    new_files.write_text(json.dumps(record), encoding="utf-8")
    before = new_files.read_bytes()
    assert gen.main(["--check", "--out", str(new_files)]) == 1
    assert gen.main(["--prune", "--out", str(new_files)]) == 1
    assert new_files.read_bytes() == before
