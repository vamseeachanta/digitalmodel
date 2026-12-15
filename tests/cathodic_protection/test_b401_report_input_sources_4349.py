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


def _references(*, area_only=False):
    cfg = yaml.safe_load(JACKET.read_text(encoding="utf-8"))
    # Without verification evidence or report geometry the report uses the
    # generic References table (the published-verification layout has its own).
    structure = cfg["inputs"]["structure"]
    structure.pop("verification_evidence", None)
    structure.pop("report_geometry", None)
    if area_only:
        zone = structure["zones"][0]
        zone.pop("effective_current_density_A_m2")
        zone.pop("density_source")
    with warnings.catch_warnings():
        warnings.simplefilter("ignore")
        cfg = run_cathodic_protection(cfg)
    assert not cfg["results"].get("anode_families")  # single-structure route
    spec = anode_design_report(cfg)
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
        assert "p. 242, Tables 1–2 (" in rows[f"{zone}: published design current density"]
        assert "p. 242, Table 1 (" in rows[f"{zone}: published area"]
    (allowance,) = [k for k in rows if k.startswith("Connected allowances")]
    assert "https://" in rows[allowance]


@pytest.mark.parametrize("area_only", [False, True], ids=["published-density", "area-only"])
def test_published_density_zone_has_no_empty_tabulated_row(area_only):
    results, rows = _references(area_only=area_only)
    published = {
        r["zone"] for r in results["input_sources"]
        if "zone" in r and r.get("quantity") != "area"
    }
    assert published
    for zone in published:
        assert f"{zone}: design current density" not in rows
    area_zones = {
        r["zone"] for r in results["input_sources"] if r.get("quantity") == "area"
    }
    area_only_zones = area_zones - published
    assert bool(area_only_zones) == area_only
    for zone in area_only_zones:
        assert f"{zone}: design current density" in rows
        assert f"{zone}: published area" in rows
        assert f"{zone}: published design current density" not in rows
