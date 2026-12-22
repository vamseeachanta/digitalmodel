"""Runtime gates in ``src/`` must hold under ``python -O`` (#2127).

``python -O`` strips every ``assert`` statement. A digest, identity or input
check written as ``assert`` therefore passes silently in optimized mode. These
tests cover two things:

1. An AST inventory of ``src/digitalmodel``: the only ``assert`` statements
   left are type-narrowing invariants of the form ``x is not None`` (optionally
   joined by ``and``), plus an explicit allow-list. A new ``assert`` used as a
   runtime gate fails this test; write ``if not ...: raise ...`` instead.
2. Optimized-mode refusal: the converted gates are executed in a ``python -O``
   subprocess and must still raise.
"""

from __future__ import annotations

import ast
import os
import subprocess
import sys
import textwrap
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
SRC = ROOT / "src" / "digitalmodel"

# Asserts that are not runtime trust gates, by (relative path, source text).
# Each entry states why stripping it under -O loses no protection.
ALLOWED_ASSERTS = {
    # Body of a self-test helper method, not a gate on caller data.
    (
        "infrastructure/utils/ETL_components.py",
        "assert len(sum_df) == len(df_array)",
    ),
}


def _is_none_narrowing(test: ast.expr) -> bool:
    """True for ``x is not None`` or ``a is not None and b is not None ...``."""
    if isinstance(test, ast.BoolOp) and isinstance(test.op, ast.And):
        return all(_is_none_narrowing(v) for v in test.values)
    return (
        isinstance(test, ast.Compare)
        and len(test.ops) == 1
        and isinstance(test.ops[0], ast.IsNot)
        and isinstance(test.comparators[0], ast.Constant)
        and test.comparators[0].value is None
    )


def _gate_asserts() -> list[str]:
    found = []
    for path in sorted(SRC.rglob("*.py")):
        rel = path.relative_to(SRC).as_posix()
        if "/tests/" in f"/{rel}" or path.name.startswith("test_"):
            continue
        source = path.read_text(encoding="utf-8")
        try:
            tree = ast.parse(source, filename=str(path))
        except SyntaxError:  # pragma: no cover - not importable either
            continue
        for node in ast.walk(tree):
            if not isinstance(node, ast.Assert) or _is_none_narrowing(node.test):
                continue
            text = ast.get_source_segment(source, node) or ""
            if (rel, text.splitlines()[0].strip()) in ALLOWED_ASSERTS:
                continue
            found.append(f"{rel}:{node.lineno}: {text.splitlines()[0].strip()}")
    return found


def test_src_has_no_assert_used_as_runtime_gate():
    offenders = _gate_asserts()
    assert not offenders, (
        "assert statements are stripped by python -O; use an explicit raise:\n"
        + "\n".join(offenders)
    )


def test_none_narrowing_classifier():
    assert _is_none_narrowing(ast.parse("x is not None", mode="eval").body)
    assert _is_none_narrowing(
        ast.parse("a is not None and b.c is not None", mode="eval").body
    )
    for expr in ("x == y", "x is None", "x is not None or y", "isinstance(x, dict)"):
        assert not _is_none_narrowing(ast.parse(expr, mode="eval").body)


def _run_optimized(code: str) -> subprocess.CompletedProcess:
    # The child imports what this test process imports (conftest path setup).
    env = dict(os.environ, PYTHONPATH=os.pathsep.join(p for p in sys.path if p))
    env.pop("PYTHONOPTIMIZE", None)
    return subprocess.run(
        [sys.executable, "-O", "-c", textwrap.dedent(code)],
        capture_output=True,
        text=True,
        timeout=120,
        cwd=ROOT,
        env=env,
    )


def test_interpreter_flag_strips_asserts():
    """Comparator for the refusal tests: -O really removes a bare assert."""
    proc = _run_optimized("assert False\nprint('stripped')")
    assert proc.returncode == 0 and "stripped" in proc.stdout


@pytest.mark.parametrize(
    "case, expected",
    [
        (
            """
            import json, pathlib, tempfile
            from assetutilities.workflow_api import ResultEnvelope
            from digitalmodel.workflow_api.golden import golden_workflow_test
            env = ResultEnvelope(
                workflow_id="wf", status="ok",
                result={"kind": "in_memory", "value": {"x": 1}},
                provenance={}, determinism={"result_hash": "drifted"},
                confidence=None, warnings=[],
            )
            g = pathlib.Path(tempfile.mkdtemp()) / "g.json"
            g.write_text(json.dumps({"result_hash": "golden", "result": env.result}))
            try:
                golden_workflow_test("wf", g, runner=lambda *a, **k: env)
            except AssertionError:
                print("REFUSED")
            """,
            "REFUSED",
        ),
        (
            """
            import numpy as np
            from digitalmodel.hydrodynamics.diffraction.output_schemas import (
                HydrodynamicMatrix,
            )
            try:
                HydrodynamicMatrix(matrix=np.zeros((3, 3)), frequency=1.0,
                                   matrix_type="added_mass", units={})
            except ValueError:
                print("REFUSED")
            """,
            "REFUSED",
        ),
        (
            """
            from digitalmodel.infrastructure.utils.data import PandasChainedAssignent
            try:
                PandasChainedAssignent("ignore")
            except ValueError:
                print("REFUSED")
            """,
            "REFUSED",
        ),
    ],
    ids=["golden-hash-drift", "matrix-shape", "chained-option"],
)
def test_gate_refuses_under_python_O(case, expected):
    # The gates import the package's runtime dependencies. The Repository
    # Structure workflow runs this folder in a minimal environment without
    # them; the PR test runners have them and run these cases.
    for module in ("numpy", "pandas", "assetutilities"):
        pytest.importorskip(module)
    proc = _run_optimized(case)
    assert proc.returncode == 0, proc.stderr[-2000:]
    assert expected in proc.stdout, proc.stdout + proc.stderr[-2000:]
