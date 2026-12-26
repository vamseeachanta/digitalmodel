"""Pipelay map rows cite the definition spans the generator would write (#6913).

check_map and map_staleness do not compare evidence spans, so a hand refresh
can move a row's ``line`` and leave its defect evidence on the old lines.
"""

import copy
import importlib.util
from pathlib import Path

import yaml

ROOT = Path(__file__).resolve().parents[2]
PIPELAY = "src/digitalmodel/orcaflex/pipelay_analysis.py"
_SPEC = importlib.util.spec_from_file_location(
    "implementation_map_generator_6913", ROOT / "scripts/generate_implementation_map.py")
_MODULE = importlib.util.module_from_spec(_SPEC)
_SPEC.loader.exec_module(_MODULE)


def _pipelay_rows(doc):
    return [row for row, _ in _MODULE.records(doc) if row.get("path") == PIPELAY]


def test_pipelay_rows_match_generator_refresh():
    text = (ROOT / "docs/registry/implementation-map.yaml").read_text(encoding="utf-8")
    stored = yaml.load(text, Loader=_MODULE.InventorySafeLoader)
    refreshed = copy.deepcopy(stored)
    _MODULE._refresh_references(refreshed, _MODULE.Sources(ROOT))
    rows = _pipelay_rows(stored)
    assert rows, "no pipelay_analysis.py rows in the implementation map"
    assert rows == _pipelay_rows(refreshed)


def test_jlay_sagbend_defect_span_covers_whole_function():
    text = (ROOT / "docs/registry/implementation-map.yaml").read_text(encoding="utf-8")
    doc = yaml.load(text, Loader=_MODULE.InventorySafeLoader)
    node = _MODULE.Sources(ROOT).index(PIPELAY)["JLayConfig.calculate_sagbend"]
    spans = [d["evidence"] for r in _pipelay_rows(doc)
             if r.get("symbol") == "JLayConfig.calculate_sagbend" for d in r.get("defects", [])]
    assert spans == [f"{PIPELAY}:L{_MODULE.start_line(node)}-L{node.end_lineno}"]
    assert spans == [f"{PIPELAY}:L296-L336"]
