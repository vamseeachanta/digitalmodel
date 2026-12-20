"""Guards for the OrcaFlex generator-selection guidance (#1641).

Offline: no solver import, no script execution. The README must name the
spec-to-model console script registered in ``pyproject.toml``, every path in
its selection table must exist, and the OrcaFlex docs must import the
generator modules from their on-disk package, not through the deprecated
``digitalmodel.orcaflex`` redirect.
"""

from __future__ import annotations

import re
import tomllib
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[3]
PKG = ROOT / "src/digitalmodel"
README = PKG / "solvers/orcaflex/README.md"
ENTRY = "digitalmodel.solvers.orcaflex.modular_generator.cli:main"
DEPRECATED = re.compile(
    r"digitalmodel\.orcaflex\.(model_generator|orcaflex_converter_enhanced)\b"
)
DOC_ROOTS = (ROOT / "docs/domains/orcaflex",)


def _selection_section() -> str:
    text = README.read_text(encoding="utf-8")
    match = re.search(r"^## Which generator to use\n(.*?)(?=^## |\Z)", text, re.M | re.S)
    assert match, "README has no '## Which generator to use' section"
    return match.group(1)


def test_readme_names_registered_spec_to_model_script():
    scripts = tomllib.loads((ROOT / "pyproject.toml").read_text(encoding="utf-8"))[
        "project"
    ]["scripts"]
    keys = [key for key, value in scripts.items() if value == ENTRY]
    assert keys, f"no console script maps to {ENTRY}"
    section = _selection_section()
    assert any(f"`{key}`" in section for key in keys)
    assert any(f"{key} generate" in section for key in keys)


def test_readme_table_paths_exist():
    section = _selection_section()
    rows = [line for line in section.splitlines() if line.startswith("| ") and "`" in line]
    paths = [re.findall(r"`([^`]+)`", row)[0] for row in rows]
    assert len(paths) >= 8
    for path in paths:
        local = PKG / "solvers/orcaflex" / path
        grouped = PKG / path
        assert local.exists() or grouped.exists(), path


def test_readme_names_both_orcaflex_model_generator_files():
    section = _selection_section()
    defining = [
        PKG / "solvers/orcaflex/model_generator/__init__.py",
        PKG / "subsea/mooring_analysis/orcaflex_generator.py",
    ]
    for source in defining:
        assert "class OrcaFlexModelGenerator" in source.read_text(encoding="utf-8")
    assert "`model_generator/`" in section
    assert "`subsea/mooring_analysis/orcaflex_generator.py`" in section


def test_readme_local_links_resolve():
    text = README.read_text(encoding="utf-8")
    for target in re.findall(r"\]\(([^)#]+)\)", text):
        if target.startswith(("http://", "https://")):
            continue
        assert (README.parent / target).exists(), target


def _doc_files():
    for root in DOC_ROOTS:
        yield from sorted(p for p in root.rglob("*") if p.suffix in {".md", ".py"})


@pytest.mark.parametrize("path", list(_doc_files()), ids=lambda p: p.relative_to(ROOT).as_posix())
def test_orcaflex_docs_avoid_deprecated_generator_imports(path):
    hits = [
        f"{n}: {line.strip()}"
        for n, line in enumerate(path.read_text(encoding="utf-8").splitlines(), 1)
        if DEPRECATED.search(line)
    ]
    assert not hits, hits
