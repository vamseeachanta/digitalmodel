"""A module with two or more codes needs a code_sensitivity registry entry or a pending reason.

Two sources name the multi-code modules:
- every Enum in src/digitalmodel whose class name ends in Code(s) or Standard(s)
  and has two or more members (found by reading the source, not by import);
- the modules of the code-variation study (#5488 item 3), listed below.
"""
from __future__ import annotations

import ast
import re
from pathlib import Path

import pytest

from digitalmodel.code_sensitivity import PENDING, REGISTRY

SRC = Path(__file__).resolve().parents[2] / "src"

STUDY_MODULES = {"pressure_containment", "collapse", "sn_fatigue", "mooring_strength", "cathodic_protection",
                 "on_bottom_stability", "viv_screening", "tubular_joints"}


@pytest.fixture(scope="module")
def multi_code_modules() -> dict[str, list[str]]:
    found: dict[str, list[str]] = {}
    for path in sorted((SRC / "digitalmodel").rglob("*.py")):
        try:
            tree = ast.parse(path.read_text(encoding="utf-8"))
        except (SyntaxError, UnicodeDecodeError):
            continue
        for node in ast.walk(tree):
            if not isinstance(node, ast.ClassDef) or not re.search(r"(Code|Standard)s?$", node.name):
                continue
            if not any("Enum" in ast.unparse(base) for base in node.bases):
                continue
            members = [t.id for s in node.body if isinstance(s, ast.Assign) for t in s.targets if isinstance(t, ast.Name)]
            if len(members) >= 2:
                module = ".".join(path.relative_to(SRC).with_suffix("").parts)
                found.setdefault(module, []).append(node.name)
    return found


def test_every_multi_code_module_has_an_entry_or_a_pending_reason(multi_code_modules):
    covered = {m for e in REGISTRY.values() for m in e.source_modules} | set(PENDING)
    missing = sorted(m for m in multi_code_modules if m not in covered and not any(m.startswith(c + ".") for c in covered))
    assert not missing, f"modules with two or more codes and no code_sensitivity registry entry: {missing}"


def test_the_study_modules_are_registered():
    missing = sorted(STUDY_MODULES - set(REGISTRY))
    assert not missing, f"code-variation study modules still missing from the registry: {missing}"


def test_pending_reasons_are_stated_and_the_scan_finds_the_known_enums(multi_code_modules):
    assert all(len(reason) > 20 for reason in PENDING.values())
    assert "digitalmodel.structural.analysis.wall_thickness" in multi_code_modules


def test_each_entry_states_its_codes_inputs_and_what_is_not_comparable():
    for entry in REGISTRY.values():
        assert entry.codes or entry.other_codes, entry.module
        assert len({c.code for c in entry.codes}) == len(entry.codes), entry.module
        if len(entry.codes) >= 2:
            assert entry.shared_inputs and entry.input_units, entry.module
            assert all(c.function.startswith("digitalmodel.") for c in entry.codes), entry.module
