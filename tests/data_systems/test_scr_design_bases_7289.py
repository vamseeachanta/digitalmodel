"""Published SCR case-study design bases (#7289).

Source: Granherne Inc, "New Touch Down Zone (TDZ) Solutions for Steel Catenary
Risers (SCRs)", JIP summary report to the US Minerals Management Service and
PHMSA, March 2008, BSEE Technical Assessment Program file 494aa.pdf. Values
are the Table 4.1 entries (page 4-1) and the Figure 4.1 caption (page 4-2),
read from the report on 25 Dec 2026. The imperial values are the report's
primary values; the SI values printed beside them are rounded by the report.
"""
from __future__ import annotations

import copy
import json
import math
import shutil
from pathlib import Path

import pytest

from digitalmodel.data_systems.engineering_databases import (
    CatalogueValidationError,
    load_scr_design_bases,
)
from digitalmodel.data_systems.scr_cases import cited_design_basis_ranges

ROOT = Path(__file__).resolve().parents[2]
DATA = ROOT / "data" / "scr_design_bases"
INCH = 0.0254
FOOT = 0.3048

# Table 4.1, columns left to right: id, region, host, riser type, service,
# water depth ft (printed m), OD in (printed mm), wall in (printed mm).
TABLE_4_1 = [
    ("mms-tdz-gom-semisub-production", "gulf_of_mexico", "semisubmersible", "production",
     "sour", 4000.0, 1220.0, 10.75, 273.0, 1.25, 31.8),
    ("mms-tdz-gom-semisub-oil-export", "gulf_of_mexico", "semisubmersible", "oil_export",
     "non_sour", 4000.0, 1220.0, 24.0, 609.0, 0.938, 23.8),
    ("mms-tdz-woa-fpso-production", "west_of_africa", "fpso", "production",
     "non_sour", 2460.0, 750.0, 10.75, 273.0, 0.866, 22.0),
]


def _copy(tmp_path: Path) -> Path:
    target = tmp_path / "scr_design_bases"
    shutil.copytree(DATA, target)
    return target


def _rewrite(directory: Path, edit) -> None:
    path = directory / "data.json"
    document = json.loads(path.read_text(encoding="utf-8"))
    edit(document["records"])
    path.write_text(json.dumps(document, indent=2), encoding="utf-8")


def test_rows_hold_table_4_1_values() -> None:
    rows = load_scr_design_bases(DATA)
    assert [row["id"] for row in rows] == [entry[0] for entry in TABLE_4_1]
    for row, entry in zip(rows, TABLE_4_1):
        (_, region, host, riser, service, depth_ft, depth_m_printed,
         od_in, od_mm_printed, wall_in, wall_mm_printed) = entry
        assert (row["region"], row["host_type"], row["riser_type"], row["service"]) == (
            region, host, riser, service)
        assert row["water_depth_ft"] == depth_ft
        assert row["od_in"] == od_in
        assert row["wall_thickness_in"] == wall_in
        assert row["water_depth_m"] == pytest.approx(depth_ft * FOOT, rel=1e-12)
        assert row["od_m"] == pytest.approx(od_in * INCH, rel=1e-12)
        assert row["wall_thickness_m"] == pytest.approx(wall_in * INCH, rel=1e-12)
        assert row["printed_si"] == {"water_depth_m": depth_m_printed, "od_mm": od_mm_printed,
                                     "wall_thickness_mm": wall_mm_printed}
        assert row["citation"]["source_class"] == "public_agency_report"


def test_hang_off_angle_and_pressure_only_where_the_report_gives_them() -> None:
    rows = {row["id"]: row for row in load_scr_design_bases(DATA)}
    production = rows["mms-tdz-gom-semisub-production"]
    assert production["hang_off_angle_from_vertical_deg"] == 20.0  # Figure 4.1 caption
    assert production["internal_pressure_psi"] == 10000.0  # Section 4.2
    for key in ("mms-tdz-gom-semisub-oil-export", "mms-tdz-woa-fpso-production"):
        assert rows[key]["hang_off_angle_from_vertical_deg"] is None
        assert rows[key]["internal_pressure_psi"] is None


def test_cited_ranges_over_the_bases() -> None:
    ranges = cited_design_basis_ranges(load_scr_design_bases(DATA))
    assert ranges["water_depth_m"] == pytest.approx((2460.0 * FOOT, 4000.0 * FOOT), rel=1e-12)
    assert ranges["od_m"] == pytest.approx((10.75 * INCH, 24.0 * INCH), rel=1e-12)
    assert ranges["wall_thickness_m"] == pytest.approx((0.866 * INCH, 1.25 * INCH), rel=1e-12)
    # D/t: 10.75/1.25 = 8.6 (GOM production) to 24/0.938 = 25.586 (export).
    assert ranges["od_over_wall"] == pytest.approx((8.6, 24.0 / 0.938), rel=1e-12)
    assert ranges["host_types"] == ("fpso", "semisubmersible")
    assert ranges["row_count"] == 3


@pytest.mark.parametrize(
    ("edit", "message"),
    [
        (lambda rows: rows[0].update(od_m=rows[0]["od_m"] * 1.001), "inch"),
        (lambda rows: rows[0].update(water_depth_m=1220.0), "foot"),
        (lambda rows: rows[0].update(wall_thickness_in=6.0,
                                     wall_thickness_m=6.0 * INCH), "half the OD"),
        (lambda rows: rows[0]["printed_si"].update(od_mm=290.0), "printed"),
    ],
)
def test_loader_refuses_inconsistent_rows(tmp_path: Path, edit, message: str) -> None:
    directory = _copy(tmp_path)
    _rewrite(directory, edit)
    with pytest.raises(CatalogueValidationError, match=message):
        load_scr_design_bases(directory)


def test_loader_refuses_unknown_host(tmp_path: Path) -> None:
    directory = _copy(tmp_path)
    _rewrite(directory, lambda rows: rows[0].update(host_type="tlp_guess"))
    with pytest.raises(CatalogueValidationError):
        load_scr_design_bases(directory)


def test_ranges_refuse_empty_input() -> None:
    with pytest.raises(ValueError):
        cited_design_basis_ranges([])


def test_ranges_do_not_mutate_rows() -> None:
    rows = load_scr_design_bases(DATA)
    before = copy.deepcopy(rows)
    cited_design_basis_ranges(rows)
    assert rows == before
    assert math.isclose(rows[0]["od_m"], 10.75 * INCH)
