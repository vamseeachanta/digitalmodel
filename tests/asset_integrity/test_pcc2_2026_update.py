# ABOUTME: Pins the ASME PCC-2-2026 edition update (#4924): references, the Article 401 laminate-thickness
# ABOUTME: equation staying unimplemented, new repair methods, hot-tap coverage flag and re-evaluation checklist.
"""ASME PCC-2-2026 update guards (issue #4924).

Public summaries only (C. D. Rodery, PVP2026-174897, as summarised publicly); no clause text.
The 2026 edition removed a required Article 401 laminate-thickness equation that depended on a
minimum installation pressure. ``composite_repair`` maps repair classes only and must never
grow laminate sizing that could reintroduce it.
"""

from __future__ import annotations

import ast
import inspect
import re

import pytest

from digitalmodel.asset_integrity import composite_repair as cr
from digitalmodel.asset_integrity import offering_catalog as oc
from digitalmodel.asset_integrity.assessment import ffs_decision

SIZING_NAME_RE = re.compile(r"thick|laminate|layer|install|sizing|(?:^|_)t_(?:repair|min)(?:_|$)", re.I)
PAYLOAD_KEYS = [
    "candidate_classes",
    "excluded",
    "iso_defect_type",
    "reinspection_interval_yr",
    "standards_basis",
    "summary",
]


# --- item 1: edition and references -------------------------------------------------------------


def test_ffs_decision_cites_pcc2_2026_not_2022():
    doc = inspect.getsource(ffs_decision)
    assert "ASME PCC-2-2026" in doc
    assert "PCC-2-2022" not in doc


def test_composite_repair_basis_cites_2026_edition():
    assert cr.PCC2_EDITION == "2026"
    assert any("ASME PCC-2-2026" in note for note in cr.BASIS_NOTES)
    assert not any("2022" in note for note in cr.BASIS_NOTES)


def test_composite_repair_records_article_401_equation_removal():
    source = inspect.getsource(cr)
    assert "Article 401" in source
    assert "removed" in source.lower()
    assert cr.ARTICLE_401_THICKNESS_EQUATION_IMPLEMENTED is False


def test_no_article_401_laminate_thickness_equation_is_used():
    """Class mapping only: no sizing names anywhere in the module, no thickness in the payload."""
    tree = ast.parse(inspect.getsource(cr))
    names: set[str] = set()
    for node in ast.walk(tree):
        if isinstance(node, (ast.FunctionDef, ast.AsyncFunctionDef, ast.ClassDef)):
            names.add(node.name)
        elif isinstance(node, ast.arg):
            names.add(node.arg)
        elif isinstance(node, ast.Name):
            names.add(node.id)
        elif isinstance(node, ast.Attribute):
            names.add(node.attr)
        elif isinstance(node, ast.AnnAssign) and isinstance(node.target, ast.Name):
            names.add(node.target.id)
    allowed = {"ARTICLE_401_THICKNESS_EQUATION_IMPLEMENTED"}
    sizing = sorted(n for n in names - allowed if SIZING_NAME_RE.search(n))
    assert sizing == [], f"composite_repair grew laminate-sizing names: {sizing}"

    context_fields = set(cr.RepairContext.__dataclass_fields__)
    param_fields = set(cr.CompositeRepairParameters.__dataclass_fields__)
    assert not any(SIZING_NAME_RE.search(f) for f in context_fields | param_fields)

    payload = cr.recommend_composite_repair(
        {
            "active_leak": False,
            "through_wall_now": False,
            "through_wall_within_repair_life": False,
            "service": "oil",
            "pressure_psi": 500.0,
            "repair_life_yr": 20.0,
            "axial_load": False,
        }
    ).to_dict()
    assert sorted(payload) == PAYLOAD_KEYS


# --- items 2-4: catalogue ------------------------------------------------------------------------


@pytest.fixture(scope="module")
def cat() -> oc.Catalog:
    return oc.load()


@pytest.fixture(scope="module")
def pcc2_rows(cat) -> list[oc.Row]:
    return [r for r in cat.rows if "asme-pcc-2" in r.codes]


def _row(rows: list[oc.Row], needle: str) -> oc.Row:
    hits = [r for r in rows if needle in r.mechanism.lower()]
    assert len(hits) == 1, f"expected one PCC-2 row matching {needle!r}, got {len(hits)}"
    return hits[0]


def test_catalog_pcc2_code_is_2026_edition(cat):
    code = cat.ffs["codes"]["asme-pcc-2"]
    assert "PCC-2-2026" in code["title"]
    assert "2026" in code["edition_held"]
    assert "not held" in code["edition_held"]
    assert code["articles"][216] and code["articles"][401]


NEW_METHODS = (
    "external weld build-up",
    "leak mitigation during welded or mechanical repair",
    "injectable sealing",
    "body-seal repair",
    "in-situ valve-gate repair",
)


@pytest.mark.parametrize("needle", NEW_METHODS)
def test_new_2026_repair_methods_are_catalogued_as_repair_options(pcc2_rows, needle):
    row = _row(pcc2_rows, needle)
    assert row.mechanism.startswith("REPAIR option:")
    assert row.status == "none" and row.engines == ()
    assert row.issue == 4924
    assert re.search(r"Art\. (\d{3}|to confirm)", row.note or ""), row.note
    assert "PCC-2-2026" in (row.note or "")


def test_hot_tap_shear_check_is_flagged_not_covered(pcc2_rows):
    row = _row(pcc2_rows, "welded hot tap")
    assert row.status == "none" and row.engines == ()
    assert "Art. 216" in (row.note or "")
    assert "not covered" in (row.caveat or "")
    assert "shear" in row.mechanism and "buckling" in row.mechanism


def test_reevaluation_offering_is_a_t1_screening_checklist(pcc2_rows):
    row = _row(pcc2_rows, "re-evaluate previously engineered repairs")
    assert row.tiers == ("T1",)
    assert row.status == "none" and row.issue == 4924
    assert "Art. 216" in (row.note or "") and "Art. 401" in (row.note or "")
    assert "checklist" in (row.caveat or "").lower()


def test_rendered_page_carries_the_new_pcc2_rows():
    page = oc.PAGE.read_text(encoding="utf-8")
    for needle in NEW_METHODS + ("welded hot tap", "re-evaluate previously engineered repairs"):
        assert needle in page.lower()
