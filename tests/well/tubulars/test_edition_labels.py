# ABOUTME: Edition labels of the well tubulars package agree with public sources
# ABOUTME: and with docs/domains/codes-register.md (issue #6184).
"""Edition labels for the well tubulars package (issue #6184).

ISO publishes the casing and tubing equations as ISO/TR 10400:2007 (adopted
unchanged as CEN ISO/TR 10400:2011); there is no "ISO 10400:2011". The codes
register and ``api_5c3_collapse`` must name one document for the shared
collapse calculation in ``casing.py``.
"""
from pathlib import Path

from digitalmodel.well.tubulars import api_5c3_collapse, design_envelope

ROOT = Path(__file__).resolve().parents[3]
REGISTER = ROOT / "docs" / "domains" / "codes-register.md"
WELL_SRC = ROOT / "src" / "digitalmodel" / "well"


def _register_rows():
    return [
        [cell.strip() for cell in line.strip().strip("|").split("|")]
        for line in REGISTER.read_text(encoding="utf-8").splitlines()
        if line.startswith("| ")
    ]


def test_design_envelope_names_iso_tr_10400_2007():
    assert design_envelope.CODE_REFERENCE == "API TR 5C3 / ISO/TR 10400:2007"
    assert "ISO/TR 10400:2007" in design_envelope.__doc__


def test_no_iso_10400_2011_label_left_in_well_package():
    offenders = [
        str(path.relative_to(ROOT))
        for path in sorted(WELL_SRC.rglob("*"))
        if path.suffix in {".py", ".md"}
        and "ISO 10400:2011" in path.read_text(encoding="utf-8")
    ]
    assert offenders == []


def test_register_and_collapse_module_name_one_document():
    assert api_5c3_collapse.CODE_REFERENCE == "API Bulletin 5C3, 6th edition (1994)"
    rows = [row for row in _register_rows() if len(row) == 4]
    collapse_rows = [row for row in rows if "api_5c3_collapse.py" in row[2]]
    assert collapse_rows, "api_5c3_collapse.py missing from codes-register.md"
    for standard, edition, modules, _tests in collapse_rows:
        assert (standard, edition) == ("API Bulletin 5C3", "6th edition (1994)")
        assert "`well/tubulars/casing.py`" in modules
    # casing.py's collapse must not also be registered under a 2018 5C3 edition.
    assert not [
        row for row in rows
        if "5C3" in row[0] and row[1] == "2018"
        and "`well/tubulars/casing.py`" in row[2]
    ]
