"""Tests for scripts/inventory/model_inventory.py (issue #1757)."""
import importlib.util
import json
import zipfile
from pathlib import Path

SCRIPT = Path(__file__).resolve().parents[2] / "scripts" / "inventory" / "model_inventory.py"
_spec = importlib.util.spec_from_file_location("model_inventory", SCRIPT)
mi = importlib.util.module_from_spec(_spec)
_spec.loader.exec_module(mi)

WB_XML = (
    '<workbook xmlns="http://schemas.openxmlformats.org/spreadsheetml/2006/main">'
    '<sheets><sheet name="Inputs" sheetId="1"/><sheet name="Results" sheetId="2"/></sheets>'
    "</workbook>"
)


def _xlsx(path: Path, xml: str = WB_XML) -> None:
    path.parent.mkdir(parents=True, exist_ok=True)
    with zipfile.ZipFile(path, "w") as z:
        z.writestr("xl/workbook.xml", xml)


def _tree(tmp_path: Path):
    models = tmp_path / "models"
    (models / "jumper").mkdir(parents=True)
    (models / "mooring").mkdir()
    (models / "jumper" / "spool_a.yml").write_text(
        "# Spool A model\n# Generated: today\n---\nGeneral:\n  X: 1\nLines:\n  - a\n"
    )
    (models / "mooring" / "m1.yml").write_text("General:\n  X: 1\n")
    (models / "top.yml").write_text("Env:\n  a: 1\n")
    wb = tmp_path / "wb"
    _xlsx(wb / "jumper" / "Spool_A_calc.xlsx")
    _xlsx(wb / "other" / "unrelated.xlsx")
    (wb / "bad.xlsx").write_text("not a zip")
    (wb / "run.sim").write_bytes(b"\0")
    return models, wb


def test_header_and_keys():
    h = mi.parse_yml_header("# T\n# G\n---\nGeneral:\n  A: 1\nLines:\n")
    assert h["header"] == ["T", "G"]
    assert h["top_level_keys"] == ["General", "Lines"]


def test_catalog_models(tmp_path):
    models, _ = _tree(tmp_path)
    rows = {r["path"]: r for r in mi.catalog_models(models)}
    assert set(rows) == {"jumper/spool_a.yml", "mooring/m1.yml", "top.yml"}
    assert rows["jumper/spool_a.yml"]["category"] == "jumper"
    assert rows["top.yml"]["category"] == "other"
    assert len(rows["top.yml"]["sha256"]) == 64


def test_workbooks_sheets_and_errors(tmp_path):
    _, wb = _tree(tmp_path)
    rows = {r["path"]: r for r in mi.index_workbooks(wb)}
    assert rows["jumper/Spool_A_calc.xlsx"]["sheets"] == ["Inputs", "Results"]
    assert rows["bad.xlsx"]["sheets"] == [] and rows["bad.xlsx"]["error"] == "BadZipFile"
    assert rows["run.sim"]["kind"] == "sim"


def test_jumper_xref(tmp_path):
    models, wb = _tree(tmp_path)
    inv = mi.build_inventory(models, [wb])
    assert inv["summary"]["model_count"] == 3
    assert inv["summary"]["models_by_category"]["jumper"] == 1
    assert inv["jumper_xref"] == [
        {"model": "jumper/spool_a.yml", "workbooks": ["jumper/Spool_A_calc.xlsx"]}
    ]


def test_cli_writes_json_and_rejects_missing(tmp_path, capsys):
    models, wb = _tree(tmp_path)
    out = tmp_path / "inv.json"
    assert mi.main(["--models", str(models), "--workbooks", str(wb), "-o", str(out)]) == 0
    assert json.loads(out.read_text())["summary"]["model_count"] == 3
    assert str(tmp_path) not in out.read_text()
    assert mi.main(["--models", str(tmp_path / "nope")]) == 2
