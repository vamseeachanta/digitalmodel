"""Contract tests for the committed module-family map and its generator."""

from __future__ import annotations

import json
import sys
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts" / "ci"))

import generate_module_families as gen  # noqa: E402
import select_family_tests as selector  # noqa: E402

MAP = ROOT / "config/ci/module-families.json"


@pytest.fixture(scope="module")
def rules() -> dict:
    return gen.load_rules(gen.RULES)


@pytest.fixture(scope="module")
def committed() -> dict:
    return selector.load_family_map(MAP)


def test_committed_map_is_current(rules):
    assert MAP.read_text(encoding="utf-8") == gen.render(gen.build_map(gen.tracked_paths(ROOT), rules))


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
    assert gen.module_family("digitalmodel.units", rules) == "ENGINE"
    assert gen.module_family("digitalmodel.unitsx", rules) == "platform"
    assert gen.module_family("digitalmodel.riser_bom.parts", rules) == "subsea"
    assert gen.test_family("tests/solver/smoke_test.py", rules) == "solvers"
    assert gen.test_family("tests/reporting/test_x.py", rules) == "ENGINE"
    assert gen.test_family("tests/test_root_file.py", rules) == "platform"


def test_duplicate_module_and_bad_rules_are_refused(rules, tmp_path):
    with pytest.raises(ValueError, match="two files"):
        gen.build_map(["src/digitalmodel/a.py", "src/digitalmodel/a/__init__.py"], rules)
    bad = dict(rules, test_prefixes={"tests/x/": "nope"})
    path = tmp_path / "rules.json"
    path.write_text(json.dumps(bad), encoding="utf-8")
    with pytest.raises(ValueError, match="unknown family"):
        gen.load_rules(path)


def test_check_reports_drift(tmp_path):
    out = tmp_path / "map.json"
    out.write_text("{}\n", encoding="utf-8")
    assert gen.main(["--check", "--out", str(out)]) == 1
    assert gen.main(["--out", str(out)]) == 0
    assert gen.main(["--check", "--out", str(out)]) == 0
