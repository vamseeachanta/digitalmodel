"""Check that domain CI selects the thermal correlation tests."""

from pathlib import Path

import yaml

from scripts.ci.detect_touched_domains import parse_domains
from tests.scripts._pytest_selection import pytest_selects_target


def test_specialized_shard_collects_thermal(pytestconfig):
    suite = "tests/thermal/"
    domains = parse_domains(Path("tests/DOMAINS.md"))
    assert [domain.name for domain in domains if suite in domain.roots] == [
        "specialized"
    ]
    config = Path(".claude/quality-gates.yaml").read_text(encoding="utf-8")
    gates = yaml.safe_load(config)["gates"]
    gate = gates["tests-specialized"]
    assert suite in gate["test_roots"]
    assert pytest_selects_target(
        pytestconfig,
        gate["command"],
        suite,
        (path.as_posix() for path in Path(suite).glob("test_*.py")),
        require_explicit_target=True,
    )
