"""Edition references for the two F103 protected-length quantities (audit item 25)."""

from pathlib import Path

import pytest
import yaml

from digitalmodel.cathodic_protection.dnv_rp_f103 import BraceletDesignResult, design_bracelet_cp
from digitalmodel.cathodic_protection.engine_adapter import run_cathodic_protection
from digitalmodel.cathodic_protection.report_adapters import anode_design_report
from tests.cathodic_protection.test_dnv_rp_f103 import _a3_input

INPUTS = Path(__file__).resolve().parents[1] / "fixtures/cathodic_protection/workflow_inputs"


def _run(name, edition):
    cfg = yaml.safe_load((INPUTS / f"{name}.yml").read_text(encoding="utf-8"))
    cfg["inputs"]["design_data"]["edition"] = edition
    return run_cathodic_protection(cfg)


def _table(cfg, title):
    return next(block for section in anode_design_report(cfg).sections
                for block in section.blocks if getattr(block, "title", None) == title)


@pytest.mark.parametrize(("edition", "reference"), [
    ("2010", "Sec. 5.6 Eq. (14)"),
    ("2019", "Sec. 6.7 Eq. (16)"),
    ("2021", "Sec. 6.7 Eq. (16)"),
])
def test_bracelet_result_engine_and_report_reference(edition, reference):
    result = design_bracelet_cp(_a3_input(), edition=edition)
    assert result.model_dump()["protected_length_reference"] == reference
    assert BraceletDesignResult.model_validate(result.model_dump()) == result
    cfg = _run("pipeline", edition)
    assert cfg["results"]["attenuation_analysis"]["protected_length_reference"] == reference
    table = _table(cfg, "Anode mass, count and spacing")
    assert any(reference in row for row in table.rows)
    del cfg["results"]["attenuation_analysis"]["protected_length_reference"]
    archived_table = _table(cfg, "Anode mass, count and spacing")
    assert any(reference in row for row in archived_table.rows)


def test_bracelet_result_predating_edition_metadata_uses_2010_reference():
    legacy = design_bracelet_cp(_a3_input(), edition="2010").model_dump(
        exclude={"edition_used", "standard", "provenance", "protected_length_reference"}
    )
    restored = BraceletDesignResult.model_validate(legacy)
    assert restored.model_dump()["protected_length_reference"] == "Sec. 5.6 Eq. (14)"
    assert restored.protected_length_m == pytest.approx(3234.0, abs=0.5)


@pytest.mark.parametrize(("edition", "reference"), [
    ("2010", "Sec. 5.6 Eq. (16)-(17)"),
    ("2019", "Sec. 6.7 Eq. (20)"),
    ("2021", "Sec. 6.7 Eq. (20)"),
])
def test_isolated_bank_reference_and_report(edition, reference):
    cfg = _run("anode_bank", edition)
    result = cfg["results"]
    side = result["banks"][0]["sides"][0]
    assert "f103_eq20_protected_length_m" not in side
    assert side["isolated_bank_protected_length_reference"] == reference
    assert any(reference in entry for entry in result["formula_references"])
    if result["edition"] == "2019":
        assert any("Eq. (18)" in entry for entry in result["formula_references"])
        assert any("Eq. (15)" in note for note in result["model_limitations"])
    table = _table(cfg, "Protected length and far-end potential")
    row = dict(zip(table.columns, table.rows[0], strict=True))
    assert row["Isolated-bank protected length"] == side["isolated_bank_protected_length_m"]
    assert row["F103 reference"] == reference
    assert row["Fixed-load extension length"] == side["extended_protected_length_m"]


def test_archived_2010_report_reads_legacy_quantity_without_eq20_label():
    cfg = _run("anode_bank", "2010")
    side = cfg["results"]["banks"][0]["sides"][0]
    if "isolated_bank_protected_length_m" in side:
        side["f103_eq20_protected_length_m"] = side.pop("isolated_bank_protected_length_m")
    side.pop("isolated_bank_protected_length_reference", None)
    table = _table(cfg, "Protected length and far-end potential")
    row = dict(zip(table.columns, table.rows[0], strict=True))
    assert row["Isolated-bank protected length"] == side["f103_eq20_protected_length_m"]
    assert row["F103 reference"] == "Sec. 5.6 Eq. (16)-(17)"
