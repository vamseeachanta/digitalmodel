"""Single-structure B401 report cites published input sources (#4349, after #4439)."""

import warnings
from pathlib import Path

import pytest
import yaml

from digitalmodel.cathodic_protection.report_adapters import anode_design_report
from digitalmodel.cathodic_protection.engine_adapter import run_cathodic_protection
from digitalmodel.reporting import TableBlock

JACKET = (
    Path(__file__).resolve().parents[1]
    / "fixtures" / "cathodic_protection" / "workflow_inputs" / "published_jacket_84m.yml"
)


def _references(keep_geometry=False, tabulated_zone=None):
    cfg = yaml.safe_load(JACKET.read_text(encoding="utf-8"))
    if tabulated_zone is not None:  # mixed variant: one zone loses its published density
        (zone,) = [z for z in cfg["inputs"]["structure"]["zones"] if z["zone"] == tabulated_zone]
        zone.pop("effective_current_density_A_m2")
        zone.pop("density_source")
    # Without verification evidence or report geometry the report uses the
    # generic References table (the published-verification layout has its own).
    # With report geometry but no evidence it uses the verification table.
    structure = cfg["inputs"]["structure"]
    structure.pop("verification_evidence", None)
    if not keep_geometry:
        structure.pop("report_geometry", None)
    with warnings.catch_warnings():
        warnings.simplefilter("ignore")
        cfg = run_cathodic_protection(cfg)
    assert not cfg["results"].get("anode_families")  # single-structure route
    spec = anode_design_report(cfg)
    _references.spec = spec
    (table,) = [
        b for s in spec.sections if s.key == "references" for b in s.blocks
        if isinstance(b, TableBlock)
    ]
    return cfg["results"], {row[0]: row[1] for row in table.rows}


def test_published_density_area_and_allowance_sources_are_cited():
    results, rows = _references()
    zones = [r["zone"] for r in results["input_sources"] if r.get("quantity") == "area"]
    assert zones, results["input_sources"]
    for zone in zones:
        assert "p. 242, Table 2 (" in rows[f"{zone}: published design current density"]
        assert "p. 242, Table 1 (" in rows[f"{zone}: published area"]
    (allowance,) = [k for k in rows if k.startswith("Connected allowances")]
    assert "https://" in rows[allowance]


def test_published_density_zone_has_no_empty_tabulated_row():
    results, rows = _references()
    published = {
        r["zone"] for r in results["input_sources"] if "zone" in r and r.get("quantity") != "area"
    }
    assert published
    for zone in published:
        assert f"{zone}: design current density" not in rows


# Desk ruling on the #4443 open point: keep the coating-breakdown row for a
# published-density zone and say where the coating effect is.
INCLUDED = "included in published density"


def test_published_density_zone_coating_row_says_included():
    results, rows = _references()
    published = {r["zone"] for r in results["input_sources"] if r.get("quantity") != "area" and "zone" in r}
    assert published
    for zone in published:
        assert rows[f"{zone}: coating breakdown"] == INCLUDED


def test_family_report_coating_row_says_included():
    from digitalmodel.cathodic_protection.b401_family_report import _citation_usage
    from tests.cathodic_protection.test_family_zone_demand_audit_4276 import _audit_case

    results = run_cathodic_protection(_audit_case("steel"))["results"]
    usage = dict(_citation_usage(results))
    assert usage["steel: coating breakdown"] == [INCLUDED]


def test_report_geometry_layout_cites_published_sources():
    from digitalmodel.reporting import TextBlock

    results, rows = _references(keep_geometry=True)
    assert "report_geometry" not in results  # sanity: geometry is an input, not a result
    density = {k: v for k, v in rows.items() if k.endswith(": published design current density")}
    area = {k: v for k, v in rows.items() if k.endswith(": published area")}
    allowance = {k: v for k, v in rows.items() if k.startswith("Connected allowances")}
    assert len(density) == len(area) == 4, sorted(rows)
    assert set(density.values()) == {"[2], p. 242, Table 2"}
    assert set(area.values()) == {"[2], p. 242, Table 1"}
    assert len(allowance) == 1 and next(iter(allowance.values())).startswith("[2], ")
    assert "Zone densities" not in rows
    assert rows["Coating"] == INCLUDED
    (references,) = [s for s in _references.spec.sections if s.key == "references"]
    text = " ".join(b.markdown for b in references.blocks if isinstance(b, TextBlock))
    assert "[2] " in text and "https://www.hillpublisher.com/" in text


# Allowance locator, read from the cited paper (Xu 2023, Engineering Advances
# 3(3), p. 242): Table 2 lists "Oil well casing (9 wells) ... 2A/well".
ALLOWANCE_LOCATOR = "p. 242, Table 2, oil well casing (9 wells), 2 A/well"


def test_fixture_allowance_has_its_own_locator():
    cfg = yaml.safe_load(JACKET.read_text(encoding="utf-8"))
    structure = cfg["inputs"]["structure"]
    (allowance,) = structure["connected_current_allowances"]
    assert (allowance["count"], allowance["current_A_each"]) == (9, 2)
    assert allowance["source"]["locator"] == ALLOWANCE_LOCATOR
    assert allowance["source"]["url"] == structure["zones"][0]["density_source"]["url"]


def test_reports_cite_the_allowance_locator():
    _, rows = _references()
    (generic,) = [v for k, v in rows.items() if k.startswith("Connected allowances")]
    assert ALLOWANCE_LOCATOR + " (" in generic
    _, rows = _references(keep_geometry=True)
    (layout,) = [v for k, v in rows.items() if k.startswith("Connected allowances")]
    assert layout == f"[2], {ALLOWANCE_LOCATOR}"


def test_one_reference_per_document_with_every_read_date():
    from digitalmodel.reporting import TextBlock

    _references(keep_geometry=True)
    (references,) = [s for s in _references.spec.sections if s.key == "references"]
    entries = [b.markdown for b in references.blocks if isinstance(b, TextBlock)]
    papers = [e for e in entries if "hillpublisher.com" in e]
    assert len(papers) == 1 and papers[0].startswith("[2] ")
    assert papers[0].endswith("Read 2026-10-13, 2026-12-05.")


# Density locator narrowed to Table 2 (Table 1 areas carry area_source).
def test_fixture_density_locator_is_table_2():
    cfg = yaml.safe_load(JACKET.read_text(encoding="utf-8"))
    structure = cfg["inputs"]["structure"]
    for zone in structure["zones"]:
        assert zone["density_source"]["locator"] == "p. 242, Table 2"
        assert zone["area_source"]["locator"] == "p. 242, Table 1"
    # The evidence layout's source record keeps its own copy, unchanged.
    assert structure["verification_evidence"]["source"]["locator"] == "p. 242, Tables 1–2"


def test_mixed_zones_coating_row_names_tabulated_and_published_zones():
    results, rows = _references(keep_geometry=True, tabulated_zone="coated-seawater")
    assert rows["Zone densities"] == "[1], design current density (tabulated zones: Coated steel in seawater)"
    coating = rows["Coating"]
    assert coating.startswith("[1], coating breakdown (tabulated zones: Coated steel in seawater); ")
    assert coating.endswith(
        # Zone labels contain commas, so the list separator is "; " (#4456 P3).
        "included in published density for Bare steel in seawater, 0–30 m; "
        "Bare steel in seawater, 30 m to mudline; Buried steel"
    )


# ENG-01 #4450 P2/P3: the published-verification layout (verification evidence
# present, as shipped) cites the well-casing allowance at Table 2 only, and
# reference [1] lists the date that locator was read.
def _evidence_references(other_source=None):
    cfg = yaml.safe_load(JACKET.read_text(encoding="utf-8"))
    if other_source:
        (allowance,) = cfg["inputs"]["structure"]["connected_current_allowances"]
        allowance["source"] = other_source
    with warnings.catch_warnings():
        warnings.simplefilter("ignore")
        cfg = run_cathodic_protection(cfg)
    spec = anode_design_report(cfg)
    (section,) = [s for s in spec.sections if s.key == "references"]
    (table,) = [b for b in section.blocks if isinstance(b, TableBlock)]
    texts = [b.markdown for b in section.blocks if hasattr(b, "markdown")]
    return {row[0]: row[1] for row in table.rows}, texts


def test_evidence_layout_allowance_cites_table_2_only():
    rows, _ = _evidence_references()
    assert "Effective phase densities and connected allowance" not in rows
    assert rows["Effective phase densities"] == "[1], p. 242, Table 2"
    assert rows["Connected allowance: 9 x 2 A"] == (
        "[1], p. 242, Table 2, oil well casing (9 wells), 2 A/well"
    )
    assert not any("Table 2 and Section 2" in v for v in rows.values())


def test_evidence_layout_reference_1_lists_both_read_dates():
    _, texts = _evidence_references()
    (ref1,) = [t for t in texts if t.startswith("[1] ")]
    assert ref1.endswith("Read 2026-10-13, 2026-12-05.")


def test_evidence_layout_cites_an_allowance_from_another_document():
    other = {"title": "Synthetic well survey", "url": "https://example.com/survey",
             "locator": "Table 7", "read_on": "2026-12-18"}
    rows, texts = _evidence_references(other)
    assert rows["Connected allowances: 9 x 2.0 A"] == "[3], Table 7"
    assert texts[-1] == "[3] Synthetic well survey. https://example.com/survey. Read 2026-12-18."
    assert not any(value.startswith("[1], Table 7") for value in rows.values())
