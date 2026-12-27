# ABOUTME: Schema and consistency tests for the FFS offering catalog data
# ABOUTME: (industries x assets x defects x codes x engine status). Epic #1057.
"""Guards for ``asset_integrity/data/ffs_offering_catalog.yml``.

The catalog is the single source for the offering lookup tables. The rules live in
``digitalmodel.asset_integrity.offering_catalog`` (the loader's validator, #2197);
these tests call them one rule at a time so a failure names the rule that broke.
Every reference must resolve, statuses follow the documented semantics, licensed
numerics stay out, and the rendered page's coverage summary matches the data.
"""

from __future__ import annotations

import re
from collections import Counter
from pathlib import Path

import pytest

from digitalmodel.asset_integrity import offering_catalog as oc

REPO = Path(__file__).resolve().parents[2]
CATALOG = (
    REPO
    / "src"
    / "digitalmodel"
    / "asset_integrity"
    / "data"
    / "ffs_offering_catalog.yml"
)
DESIGN_CATALOG = (
    REPO
    / "src"
    / "digitalmodel"
    / "asset_integrity"
    / "data"
    / "ffs_design_screen_catalog.yml"
)
PAGE = REPO / "docs" / "domains" / "asset-integrity" / "ffs-offering-catalog.md"

STATUSES = oc.STATUSES
TIERS = oc.TIERS


@pytest.fixture(scope="module")
def cat() -> oc.Catalog:
    assert oc.FFS_CATALOG == CATALOG and oc.DESIGN_CATALOG == DESIGN_CATALOG
    return oc.load()


@pytest.fixture(scope="module")
def catalog(cat) -> dict:
    return cat.ffs


@pytest.fixture(scope="module")
def rows(cat) -> list[oc.Row]:
    return cat.rows


@pytest.fixture(scope="module")
def registry_ids() -> set[str]:
    return oc.load_registry_ids()


def test_top_level_shape(catalog):
    assert catalog["schema_version"] == 2
    assert set(catalog["tiers"]) == TIERS
    assert catalog["codes"] and catalog["engines"] and catalog["industries"]
    assert catalog["sources"]["items"], "sources block feeds the rendered page"
    for key, code in catalog["codes"].items():
        assert code.get("short"), (
            f"{key}: code needs a short label for the rendered tables"
        )


def test_engine_entries_are_consistent(cat, registry_ids):
    assert oc.check_engines(cat, registry_ids=registry_ids, import_modules=True) == []


def test_live_and_workflow_engines_need_a_registered_workflow_with_example(registry_ids):
    """``live``/``workflow`` mean a registered durable workflow with a committed example; no route field."""
    ok = {"module": "asset_integrity.corroded_pipe", "status": "workflow", "workflow": "ffs-metal-loss"}
    kw = dict(registry_ids=registry_ids, import_modules=False, repo=REPO)
    assert oc._check_engine("ok", ok, **kw) == []
    assert oc._check_engine("no-wf", {**ok, "workflow": None}, **kw)
    assert oc._check_engine("unknown-wf", {**ok, "workflow": "no-such-workflow"}, **kw)
    assert oc._check_engine("route", {**ok, "route": True}, **kw)
    live = {**ok, "status": "live"}
    assert oc._check_engine("live-no-record", live, **kw)  # live also needs a validation record


def test_defect_rows_resolve(cat):
    assert oc.check_rows(cat) == []


def test_status_semantics(cat):
    """Row status describes what can be delivered today for that mechanism.

    - ``none`` rows list no engines (nothing exists and nothing is filed).
    - Every other row lists at least one engine and is never stronger than the
      strongest engine it depends on.
    - ``planned`` rows point at a planned engine or carry their own issue.
    - ``live`` rows require every listed engine to be live or validated (a live
      deliverable cannot lean on an unvalidated engine).
    """
    assert oc.check_status_semantics(cat) == []


def test_no_licensed_numeric_thresholds_in_catalog(cat):
    """Percent or mm thresholds attributed to a standard must not appear in the catalog text."""
    assert oc.check_no_licensed_thresholds(cat) == []
    # the rule itself must still bite
    assert re.findall(oc.THRESHOLD_RE, "screen at <10% wall loss") == ["<10%"]


def test_design_screen_catalog_is_consistent(cat, registry_ids):
    """Design screens (owner decision D5) live apart from FFS verdicts but obey the same rules."""
    assert cat.design["source_catalog"] == "ffs_offering_catalog.yml"
    assert oc.check_design(cat, registry_ids=registry_ids, import_modules=True) == []


def test_page_summary_matches_catalog(rows):
    counts = Counter(r.status for r in rows)
    page = PAGE.read_text(encoding="utf-8")
    block = page.split("## Coverage summary", 1)[1]
    for status in STATUSES:
        m = re.search(rf"^\| {status} \| (\d+) \|", block, re.M)
        assert m, f"page summary lacks a row for {status}"
        assert int(m.group(1)) == counts.get(status, 0), (
            f"{status}: page {m.group(1)} vs data {counts.get(status, 0)}"
        )
    m = re.search(r"^\| total \| (\d+) \|", block, re.M)
    assert m and int(m.group(1)) == len(rows)


def test_fixed_platform_subsidence_row_uses_the_air_gap_engine(catalog):
    """#3443: the subsidence row names the air-gap engine, which has a module and a test."""
    engine = catalog["engines"]["air-gap"]
    assert engine["module"] == "asset_integrity.air_gap"
    assert engine["status"] == "engine"
    assert (REPO / engine["test"]).is_file()
    fixed = next(s for s in catalog["industries"] if s["id"] == "upstream-offshore-fixed")
    rows = [d for a in fixed["assets"] for d in a["defects"] if "subsidence" in d["mechanism"]]
    assert len(rows) == 1 and "air-gap" in rows[0]["engines"]


def test_empty_ffs_catalog(tmp_path):
    empty = tmp_path / "empty.yml"
    empty.write_text("", encoding="utf-8")
    with pytest.raises(oc.CatalogError, match="mapping"):
        oc.load(ffs_path=empty)


@pytest.mark.parametrize("engine,claim", [
    ("riser-fatigue", "validated"),
    ("circumferential", "workflow"),
])
def test_workflow_and_validation_require_distinct_evidence(cat, monkeypatch, engine, claim):
    # Each row has one engine. A workflow alone supplies zero validation records
    # and a validation record alone supplies zero registered workflows.
    row = next(d for i in cat.ffs["industries"] for a in i["assets"]
               for d in a["defects"] if d.get("engines") == [engine])
    monkeypatch.setitem(row, "status", claim)
    assert any(row["mechanism"] in problem for problem in oc.validate(cat))


@pytest.mark.parametrize("record", [".", True])
def test_validation_requires_a_file(cat, monkeypatch, record):
    monkeypatch.setitem(cat.ffs["engines"]["circumferential"], "validation", record)
    assert any("validation record" in problem for problem in oc.validate(cat))


@pytest.mark.parametrize("target", ["row", "engine"])
@pytest.mark.parametrize("status", [None, False, "unknown", []])
def test_bad_status_is_reported_before_ranking(cat, monkeypatch, target, status):
    item = (cat.ffs["industries"][0]["assets"][0]["defects"][0] if target == "row"
            else cat.ffs["engines"]["circumferential"])
    monkeypatch.setitem(item, "status", status)
    assert any("status" in problem for problem in oc.validate(cat))


@pytest.mark.parametrize("field,value", [
    ("parts", 9), ("engines", None), ("tiers", False), ("codes", None),
])
def test_malformed_row_lists(cat, monkeypatch, field, value):
    row = cat.ffs["industries"][0]["assets"][0]["defects"][0]
    monkeypatch.setitem(row, field, value)
    with pytest.raises(oc.CatalogError, match=field):
        oc.validate(cat)


def test_crosswalk_requires_the_declared_source_code(cat, monkeypatch):
    monkeypatch.setitem(cat.crosswalk, "taxonomy", "api-579-1")
    assert any("taxonomy" in problem for problem in oc.validate(cat))


@pytest.mark.parametrize("value", [[], None, False])
@pytest.mark.parametrize("field", ["categories", "mechanisms"])
def test_missing_crosswalk_lists(cat, monkeypatch, value, field):
    group = cat.crosswalk if field == "categories" else cat.crosswalk["categories"][0]
    monkeypatch.setitem(group, field, value)
    assert oc.validate(cat)


@pytest.mark.parametrize("value", [None, 9])
def test_malformed_crosswalk_part_list(cat, monkeypatch, value):
    mechanism = cat.crosswalk["categories"][0]["mechanisms"][0]
    monkeypatch.setitem(mechanism, "parts", value)
    assert any(mechanism["name"] in problem for problem in oc.validate(cat))
