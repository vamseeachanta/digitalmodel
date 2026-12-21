"""The model-generator check scripts must import modules that exist (#1641)."""

import ast
import importlib.util
from pathlib import Path

import pytest

SCRIPTS = Path(__file__).resolve().parents[2] / "scripts/testing"


@pytest.mark.parametrize("name", [
    "check_complete_workflow", "check_converter_advanced",
    "check_converter_live", "check_model_generator_basic",
])
def test_digitalmodel_imports_resolve(name):
    tree = ast.parse((SCRIPTS / f"{name}.py").read_text(encoding="utf-8"))
    modules = [
        node.module for node in ast.walk(tree)
        if isinstance(node, ast.ImportFrom) and (node.module or "").startswith("digitalmodel.")
    ]
    assert modules
    for module in modules:
        assert importlib.util.find_spec(module) is not None, module
