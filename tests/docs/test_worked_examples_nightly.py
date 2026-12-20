"""Worked examples in the documents, run on the current code (#5416).

Each module in tests/docs/worked_examples/ reproduces the worked examples of one document:
``DOCUMENT`` names it and ``cases()`` returns, per stated result, the value printed in the
document, the value the code gives now and the tolerance that the printed precision allows.
Markdown files whose examples are doctests run as doctests. A failure means that a document
and the code disagree: correct the document where the code is right, or the code with a test.

The run is marked slow, so the pull request gate leaves it out and the nightly full run keeps
it (pytest.ini, marker ``slow``). Document register: docs/audits/worked-examples-2026-12-20.md.
"""

from __future__ import annotations

import doctest
import importlib.util
import math
from pathlib import Path

import pytest

pytestmark = pytest.mark.slow

ROOT = Path(__file__).resolve().parents[2]
PROBES = sorted((Path(__file__).parent / "worked_examples").glob("doc_*.py"))

# Markdown documents whose worked examples are written as doctests.
DOCTEST_DOCUMENTS = (
    "src/digitalmodel/thermal/README.md",
    "src/digitalmodel/drilling_riser/global_model/docs/agent-pack.md",
    "src/digitalmodel/subsea/riser/docs/trajectory-clearance.md",
    "src/digitalmodel/naval_architecture/docs/compliance-inputs-example.md",
    "docs/bha_database.md",
    "docs/domains/materials/grade-matrix-validation-2026-06-28.md",
    "docs/domains/geotechnical/mudmat-input-validation.md",
)


def _load(path: Path):
    spec = importlib.util.spec_from_file_location(f"worked_examples_{path.stem}", path)
    module = importlib.util.module_from_spec(spec)
    assert spec.loader is not None
    spec.loader.exec_module(module)
    return module


def _number(value) -> bool:
    return isinstance(value, (int, float)) and not isinstance(value, bool)


def _within(stated, computed, tolerance) -> bool:
    if not (_number(stated) and _number(computed)):
        return stated == computed  # status, text, count list: equal or not
    return math.isfinite(computed) and abs(computed - stated) <= tolerance + 1e-12


@pytest.mark.parametrize("probe", PROBES, ids=[p.stem for p in PROBES])
def test_document_states_what_the_code_gives(probe, monkeypatch):
    # The examples name repository paths (inputs, example scripts) relative to the root.
    monkeypatch.chdir(ROOT)
    module = _load(probe)
    assert (ROOT / module.DOCUMENT).is_file(), module.DOCUMENT
    cases = module.cases()
    assert cases, f"{probe.name} has no case"
    wrong = [
        f"{c['label']}: document {c['stated']!r}, code {c['computed']!r} (tolerance {c.get('tolerance')})"
        for c in cases
        if not _within(c["stated"], c["computed"], c.get("tolerance", 0.0))
    ]
    assert not wrong, f"{module.DOCUMENT}:\n" + "\n".join(wrong)


@pytest.mark.parametrize("document", DOCTEST_DOCUMENTS)
def test_doctest_document(document):
    result = doctest.testfile(
        str(ROOT / document),
        module_relative=False,
        optionflags=doctest.ELLIPSIS | doctest.NORMALIZE_WHITESPACE,
        verbose=False,
        report=False,
    )
    assert result.attempted > 0, f"{document} has no doctest"
    assert result.failed == 0, (
        f"{document}: {result.failed} of {result.attempted} examples differ"
    )
