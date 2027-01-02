"""Published SCR case-study design bases (#7289).

Source: Granherne Inc, "New Touch Down Zone (TDZ) Solutions for Steel Catenary
Risers (SCRs)", JIP summary report to the US Minerals Management Service and
PHMSA, March 2008, BSEE Technical Assessment Program file 494aa.pdf. Values
are the Table 4.1 entries (page 4-1) and the Figure 4.2 (page 4-2),
read from the report on 25 Dec 2026. The imperial values are the report's
primary values; the SI values printed beside them are rounded by the report.

The paper row is Table 2 ("Analysis data", page 13) and the section 4.1 text
of Ogbeifun, Oterkus, Race, Naik, Moorthy, Bhowmik and Ingram, "Vessel
relocation solution for steel catenary riser touch down fatigue management",
Ocean Engineering 237 (2021) 109632, accepted manuscript on Strathprints
(eprint 77387), read on 25 Dec 2026. Values are as printed,
including nominal inches and pressure in ksi.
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


PAPER_ROW_ID = "ogbeifun-2021-fpso-8in-x70"


def _report_rows() -> list[dict]:
    return [row for row in load_scr_design_bases(DATA) if "kind" not in row]


def test_rows_hold_table_4_1_values() -> None:
    rows = _report_rows()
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


def test_paper_row_holds_table_2_values() -> None:
    rows = {row["id"]: row for row in load_scr_design_bases(DATA)}
    row = rows[PAPER_ROW_ID]
    assert row["kind"] == "si_paper_design_basis"
    assert row["host_type"] == "fpso"
    assert row["top_termination"] == "flex_joint"  # section 4.1, page 13
    assert row["azimuth_to_vessel_heading_deg"] == 90.0  # section 4.1, page 13
    # Table 2, page 13, as printed.
    assert row["nominal_size_in"] == 8.0
    assert row["wall_thickness_mm"] == 16.7
    assert row["wall_thickness_m"] == pytest.approx(16.7e-3, rel=1e-12)
    assert row["smys_mpa"] == 482.0
    assert row["internal_design_pressure_ksi"] == 10.0
    assert row["hang_off_angle_from_vertical_deg"] == 12.0
    assert row["content_density_kg_m3"] == 600.0
    assert row["flex_joint_stiffness_linear_kn_m_per_deg"] == 12.0
    assert row["water_depth_m"] == 1500.0
    assert row["design_life_years"] == 30.0
    # The paper prints a nominal size only: the OD is not held.
    assert "od_m" not in row and "od_in" not in row
    assert row["citation"]["source_class"] == "public_paper"
    assert "CC BY-NC-ND 4.0" in row["citation"]["reuse_terms"]


def test_hang_off_angle_and_pressure_only_where_the_report_gives_them() -> None:
    rows = {row["id"]: row for row in load_scr_design_bases(DATA)}
    production = rows["mms-tdz-gom-semisub-production"]
    assert "Figure 4.2" in production["citation"]["page"]
    assert "100 m titanium segment" in production["citation"]["page"]
    assert production["hang_off_angle_from_vertical_deg"] == 20.0  # Figure 4.2
    assert production["internal_pressure_psi"] == 10000.0  # Section 4.2
    for key in ("mms-tdz-gom-semisub-oil-export", "mms-tdz-woa-fpso-production"):
        assert rows[key]["hang_off_angle_from_vertical_deg"] is None
        assert rows[key]["internal_pressure_psi"] is None


def test_cited_ranges_over_the_bases() -> None:
    ranges = cited_design_basis_ranges(load_scr_design_bases(DATA))
    # 749.808 m (WoA FPSO) to 1500 m (paper FPSO).
    assert ranges["water_depth_m"] == pytest.approx((2460.0 * FOOT, 1500.0), rel=1e-12)
    # OD and D/t over the three rows that hold an OD; the paper row holds none.
    assert ranges["od_m"] == pytest.approx((10.75 * INCH, 24.0 * INCH), rel=1e-12)
    assert ranges["od_row_count"] == 3
    # 16.7 mm (paper) to 1.25 in = 31.750 mm (GOM production).
    assert ranges["wall_thickness_m"] == pytest.approx((16.7e-3, 1.25 * INCH), rel=1e-12)
    # D/t: 10.75/1.25 = 8.6 (GOM production) to 24/0.938 = 25.586 (export).
    assert ranges["od_over_wall"] == pytest.approx((8.6, 24.0 / 0.938), rel=1e-12)
    # 12 deg (paper, Table 2) to 20 deg (GOM production, Figure 4.2).
    assert ranges["hang_off_angle_from_vertical_deg"] == (12.0, 20.0)
    assert ranges["hang_off_row_count"] == 2
    assert ranges["host_types"] == ("fpso", "semisubmersible")
    assert ranges["row_count"] == 4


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


def _paper(rows: list[dict]) -> dict:
    return next(row for row in rows if row.get("kind") == "si_paper_design_basis")


@pytest.mark.parametrize(
    "edit",
    [
        lambda rows: _paper(rows).update(wall_thickness_m=0.0168),
        lambda rows: _paper(rows).update(od_in=8.625),
        lambda rows: _paper(rows).pop("hang_off_angle_from_vertical_deg"),
        lambda rows: _paper(rows).update(kind="paper_guess"),
    ],
)
def test_loader_refuses_inconsistent_paper_rows(tmp_path: Path, edit) -> None:
    directory = _copy(tmp_path)
    _rewrite(directory, edit)
    with pytest.raises(CatalogueValidationError):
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


def test_ranges_refuse_rows_without_an_od() -> None:
    # The paper row gives a nominal size only, so it cannot give an OD range alone.
    rows = [row for row in load_scr_design_bases(DATA) if row["id"] == PAPER_ROW_ID]
    assert len(rows) == 1
    with pytest.raises(ValueError, match="with an OD"):
        cited_design_basis_ranges(rows)


def test_ranges_take_the_paper_od_from_its_nominal_size_when_asked() -> None:
    # Opt-in: the paper's 8 in nominal size read as NPS 8, OD 8.625 in per the
    # ASME B36.10M table in digitalmodel.materials.line_pipe.
    rows = load_scr_design_bases(DATA)
    ranges = cited_design_basis_ranges(rows, od_from_nominal_size=True)
    assert ranges["od_m"] == pytest.approx((8.625 * INCH, 24.0 * INCH), rel=1e-12)
    assert ranges["od_row_count"] == 4
    assert ranges["od_from_nominal_size_row_ids"] == (PAPER_ROW_ID,)
    # 8.625 in / 16.7 mm = 13.118 sits inside the D/t span of the other rows.
    assert ranges["od_over_wall"] == pytest.approx((8.6, 24.0 / 0.938), rel=1e-12)
    # The default keeps the cited ODs only.
    default = cited_design_basis_ranges(rows)
    assert default["od_row_count"] == 3
    assert default["od_from_nominal_size_row_ids"] == ()


def test_ranges_refuse_a_nominal_size_outside_the_nps_table() -> None:
    rows = load_scr_design_bases(DATA)
    _paper(rows)["nominal_size_in"] = 7.0
    with pytest.raises(ValueError, match="NPS"):
        cited_design_basis_ranges(rows, od_from_nominal_size=True)


def test_paper_unit_and_angle_basis():
    for name in ("README.md", "data.json", "schema.json", "sources.yml"):
        text = (DATA / name).read_text(encoding="utf-8")
        assert "nominal inches and pressure in ksi" in text
        assert "vertical reference assumed" not in text
        assert "vertical reference printed in Table 2" in text
    doc = load_scr_design_bases.__doc__
    assert "assumed" not in doc and "vertical reference printed in Table 2" in doc


def test_jip_coating_and_grade_scope():
    text = " ".join((DATA / "README.md").read_text(encoding="utf-8").split())
    assert "The three JIP case studies give no" not in text
    assert "three stored rows hold none of these fields" in text
    assert "Table 4.2" in text and "X65" in text
    # The report compares its alternatives with conventional X-65 welded riser
    # (494aa pp. 8-1 and 9-1), so X65 is not only an alternative-design grade.
    assert "not the case-study basis" not in text
    assert "Table 4.1 gives no" in text
    assert "conventional X-65 welded riser" in text
    assert "pp. 8-1 and 9-1" in text


def test_jip_scope_ends_before_paper_case():
    text = (DATA / "README.md").read_text(encoding="utf-8")
    assert text.index("three JIP") < text.index("A fourth row")
    assert "600 kg/m3" in text.split("A fourth row")[1]


def test_range_refuses_trailing_nan_angle():
    rows = load_scr_design_bases(DATA)
    rows[-1]["hang_off_angle_from_vertical_deg"] = math.nan
    with pytest.raises(ValueError, match="finite"):
        cited_design_basis_ranges(rows)
