"""Status check of each committed atlas (PRO-125, #5451).

For every registry row with a ``parametric:`` block the committed default atlas

* carries the fingerprint of its current basis (``refresh.refresh_status``), and
* still matches its response function at three stored grid nodes (first,
  middle and last row), re-evaluated now.

The second check sees a source that changed the response although the atlas
fingerprint does not hash it: #5446 changed chain EA in a file the FPSO mooring
atlas read, and the atlas still read as current until #5450. The fast gate runs
the node of an atlas when a file that the atlas's evaluation reads changes
(``scripts/ci/workflow_sources.json``).
"""

from __future__ import annotations

import math

import pytest

from digitalmodel.parametric import refresh
from digitalmodel.parametric.atlas import Atlas
from digitalmodel.parametric.generate import RESPONSE_FUNCS

REL_TOL = 1e-9


def _rows() -> list[dict]:
    return [row for row in refresh._registry_rows() if row.get("parametric")]


def _sample_rows(count: int) -> list[int]:
    return sorted({0, count // 2, count - 1})


@pytest.fixture
def citation_pages(tmp_path, monkeypatch):
    # Citation metadata as in test_atlas_coverage; no value is replaced.
    page = tmp_path / "wikis/engineering-standards/wiki/standards/dnv-st-0359.md"
    page.parent.mkdir(parents=True)
    page.write_text("---\ncode_id: DNV-ST-0359\npublisher: DNV\nrevision: 2025-12\n---\n",
                    encoding="utf-8", newline="\n")
    monkeypatch.setenv("LLM_WIKI_PATH", str(tmp_path))


@pytest.mark.usefixtures("citation_pages")
@pytest.mark.parametrize("row", _rows(), ids=lambda row: row["id"])
def test_atlas_matches_its_sources(row):
    status = refresh.refresh_status(row["id"])
    assert not status["stale"], (
        f"{row['id']}: {status['reason']}; run python -m digitalmodel.parametric.refresh --apply")
    block = row["parametric"]
    atlas = Atlas.load(refresh.DEFAULT_ATLAS_ROOT, row["basename"])
    response = block["response"]
    axes = [axis["name"] for axis in block["axes"]]
    for index in _sample_rows(len(atlas.grid)):
        stored_row = atlas.grid.iloc[index]
        point = {name: stored_row[name].item() if hasattr(stored_row[name], "item") else stored_row[name]
                 for name in axes}
        stored = float(stored_row[response])
        fresh = float(RESPONSE_FUNCS[row["basename"]](point, **block.get("response_kwargs", {})))
        assert math.isclose(fresh, stored, rel_tol=REL_TOL, abs_tol=0.0), (
            f"{row['id']} atlas {atlas.atlas_id} at {point}: stored {stored!r}, "
            f"the response now gives {fresh!r}. A source the fingerprint does not hash changed; "
            "add it to SOURCE_FILES in src/digitalmodel/parametric/refresh.py and rebuild.")
