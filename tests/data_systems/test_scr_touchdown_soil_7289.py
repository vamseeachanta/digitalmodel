"""SCR touchdown soil: seafloor-riser P-y parameters from a public report (#7289).

Source: C. P. Aubeny, G. Biscontin and J. Zhang, "Seafloor Interaction with
Steel Catenary Risers", Texas A&M University, final project report to the
Minerals Management Service, MMS project 510, OTRC library number 9/06A173,
September 2006, BSEE Technical Assessment Program file 510aa.pdf. Values are
read from printed page 9 (Table 1, Eqs. 4 to 8), page 18 (backbone fit in the
text), page 19 (Table 2) and page 20 (field test seabed), on 25 Dec 2026.
"""
from __future__ import annotations

import copy
import json
import shutil
from pathlib import Path

import pytest

from digitalmodel.data_systems.engineering_databases import (
    CatalogueValidationError,
    load_scr_touchdown_soil,
)
from digitalmodel.data_systems.scr_cases import touchdown_bearing_factor

ROOT = Path(__file__).resolve().parents[2]
DATA = ROOT / "data" / "scr_touchdown_soil"
INCH = 0.0254
FOOT = 0.3048
# 1 lbf/ft2 = 4.4482216152605 N / 0.09290304 m2 (NIST SP 811, 2008, App. B.9).
PSF_PA = 4.4482216152605 / 0.09290304

# Table 1 (page 9): roughness, first column a, b (h/D < 0.5), second column
# a, b (printed again as h/D < 0.5), then Eqs. 5 to 8: intercept, slope,
# w/D limit, plateau.
TABLE_1 = {
    "smooth": (4.97, 0.23, 4.88, 0.21, 6.73, 2.33, 2.0, 4.40),
    "rough": (6.73, 0.29, 6.15, 0.15, 7.74, 1.22, 2.75, 5.60),
}


def _rows() -> dict[str, dict]:
    return {row["id"]: row for row in load_scr_touchdown_soil(DATA)}


def _copy(tmp_path: Path) -> Path:
    target = tmp_path / "scr_touchdown_soil"
    shutil.copytree(DATA, target)
    return target


def _rewrite(directory: Path, edit) -> None:
    path = directory / "data.json"
    document = json.loads(path.read_text(encoding="utf-8"))
    edit({row["id"]: row for row in document["records"]})
    path.write_text(json.dumps(document, indent=2), encoding="utf-8")


def test_theoretical_rows_hold_table_1_and_eqs_5_to_8() -> None:
    rows = _rows()
    for roughness, values in TABLE_1.items():
        row = rows[f"aubeny-2006-theoretical-{roughness}"]
        a1, b1, a2, b2, intercept, slope, limit, plateau = values
        assert row["kind"] == "theoretical_backbone"
        assert row["roughness"] == roughness
        assert (row["backbone"]["a"], row["backbone"]["b"]) == (a1, b1)
        assert row["backbone"]["h_over_d_max"] == 0.5
        second = row["backbone_second_column"]
        assert (second["a"], second["b"]) == (a2, b2)
        assert second["printed_range"] == "h/D < 0.5"
        assert second["range_established"] is False
        cap = row["np_max_cap"]
        assert (cap["intercept"], cap["slope"], cap["w_over_d_limit"], cap["plateau"]) == (
            intercept, slope, limit, plateau)
        assert row["citation"]["source_class"] == "public_agency_report"


def test_measured_row_holds_table_2() -> None:
    row = _rows()["aubeny-2006-dunlap-1990-measured"]
    assert row["kind"] == "measured_py"
    assert (row["backbone"]["a"], row["backbone"]["b"]) == (6.70, 0.254)
    assert row["backbone_b_in_text"] == 0.253  # page 18 regression gives 0.253
    assert (row["ko_over_c"], row["omega"], row["phi"], row["psi"]) == (
        660.0, 0.433, 0.203, 0.661)


def test_measured_fit_is_bracketed_by_smooth_and_rough() -> None:
    # Page 18: the measured a and b are bracketed by the theoretical values.
    rows = _rows()
    measured = rows["aubeny-2006-dunlap-1990-measured"]["backbone"]
    smooth = rows["aubeny-2006-theoretical-smooth"]["backbone"]
    rough = rows["aubeny-2006-theoretical-rough"]["backbone"]
    assert smooth["a"] < measured["a"] < rough["a"]
    assert smooth["b"] < measured["b"] < rough["b"]


def test_field_test_seabed_row() -> None:
    row = _rows()["aubeny-2006-stride-field-test-seabed"]
    assert row["kind"] == "field_test_seabed"
    assert row["soil"] == "high_plasticity_clay"
    assert row["undrained_shear_strength_psf"] == 73.0
    assert row["undrained_shear_strength_kpa"] == pytest.approx(73.0 * PSF_PA / 1e3, rel=1e-12)
    assert row["undrained_shear_strength_kpa"] == pytest.approx(3.495, abs=5e-4)
    assert row["sensitivity"] == 3.3
    assert row["riser_od_in"] == 6.625
    assert row["riser_od_m"] == pytest.approx(6.625 * INCH, rel=1e-12)
    assert row["riser_length_ft"] == 360.0
    assert row["riser_length_m"] == pytest.approx(360.0 * FOOT, rel=1e-12)


@pytest.mark.parametrize(
    ("roughness", "h_over_d", "w_over_d", "expected"),
    [
        # Eq. 4, Table 1 first column; the Eq. 5 or 7 cap at w/D = 1 does not bind.
        ("smooth", 0.25, 1.0, 4.97 * 0.25 ** 0.23),
        ("rough", 0.25, 1.0, 6.73 * 0.25 ** 0.29),
        ("rough", 0.4, 1.0, 6.73 * 0.4 ** 0.29),
        # Wide trench: the Eq. 8 plateau 4.40 exceeds 4.97 * 0.49^0.23 = 4.218.
        ("smooth", 0.49, 3.0, 4.97 * 0.49 ** 0.23),
        # Eq. 6 plateau 5.60 exceeds 6.73 * 0.49^0.29 = 5.472.
        ("rough", 0.49, 4.0, 6.73 * 0.49 ** 0.29),
    ],
)
def test_bearing_factor_eq_4(roughness, h_over_d, w_over_d, expected) -> None:
    result = touchdown_bearing_factor(_rows().values(), roughness, h_over_d, w_over_d)
    assert result["np"] == pytest.approx(expected, rel=1e-12)
    assert result["np_eq4"] == pytest.approx(expected, rel=1e-12)
    assert result["cap_governs"] is False


@pytest.mark.parametrize(
    ("roughness", "w_over_d", "np_max"),
    [
        ("smooth", 1.0, 6.73),               # Eq. 7 at w/D = 1
        ("smooth", 1.5, 6.73 - 2.33 * 0.5),  # Eq. 7
        ("smooth", 2.0, 4.40),               # Eq. 8 from the limit
        ("smooth", 2.5, 4.40),               # Eq. 8
        ("rough", 1.5, 7.74 - 1.22 * 0.5),   # Eq. 5
        ("rough", 2.75, 5.60),               # Eq. 6 from the limit
        ("rough", 4.0, 5.60),                # Eq. 6
    ],
)
def test_trench_width_cap_eqs_5_to_8(roughness, w_over_d, np_max) -> None:
    result = touchdown_bearing_factor(_rows().values(), roughness, 0.3, w_over_d)
    assert result["np_max"] == pytest.approx(np_max, rel=1e-12)


def test_cap_never_governs_where_table_1_is_established() -> None:
    # Over 0 < h/D < 0.5, Eq. 4 stays below the lowest cap: smooth
    # 4.97 * 0.5^0.23 = 4.238 < 4.40, rough 6.73 * 0.5^0.29 = 5.504 < 5.60.
    rows = list(_rows().values())
    for roughness in ("smooth", "rough"):
        for h_over_d in (0.01, 0.1, 0.25, 0.4, 0.499):
            for w_over_d in (1.0, 1.7, 2.0, 2.75, 5.0):
                result = touchdown_bearing_factor(rows, roughness, h_over_d, w_over_d)
                assert result["cap_governs"] is False
                assert result["np"] < result["np_max"]


@pytest.mark.parametrize(
    ("roughness", "h_over_d", "w_over_d", "message"),
    [
        ("smooth", 0.5, 1.0, "not established"),
        ("rough", 1.2, 1.0, "not established"),
        ("rough", 0.0, 1.0, "h_over_d"),
        ("rough", 0.3, 0.9, "w_over_d"),
        ("measured", 0.3, 1.0, "roughness"),
        ("rough", float("nan"), 1.0, "h_over_d"),
    ],
)
def test_bearing_factor_refuses_outside_the_cited_range(
        roughness, h_over_d, w_over_d, message) -> None:
    with pytest.raises(ValueError, match=message):
        touchdown_bearing_factor(_rows().values(), roughness, h_over_d, w_over_d)


@pytest.mark.parametrize(
    ("edit", "message"),
    [
        (lambda rows: rows["aubeny-2006-theoretical-rough"]["np_max_cap"].update(plateau=5.9),
         "continuous"),
        (lambda rows: rows["aubeny-2006-stride-field-test-seabed"].update(
            undrained_shear_strength_kpa=3.6), "psf"),
        (lambda rows: rows["aubeny-2006-stride-field-test-seabed"].update(riser_od_m=0.17),
         "inch"),
        (lambda rows: rows["aubeny-2006-stride-field-test-seabed"].update(riser_length_m=110.0),
         "foot"),
        (lambda rows: rows["aubeny-2006-dunlap-1990-measured"].update(backbone_b_in_text=0.3),
         "text"),
    ],
)
def test_loader_refuses_inconsistent_rows(tmp_path: Path, edit, message: str) -> None:
    directory = _copy(tmp_path)
    _rewrite(directory, edit)
    with pytest.raises(CatalogueValidationError, match=message):
        load_scr_touchdown_soil(directory)


def test_loader_refuses_unknown_kind(tmp_path: Path) -> None:
    directory = _copy(tmp_path)
    _rewrite(directory, lambda rows: rows["aubeny-2006-theoretical-rough"].update(kind="guess"))
    with pytest.raises(CatalogueValidationError):
        load_scr_touchdown_soil(directory)


def test_bearing_factor_does_not_mutate_rows() -> None:
    rows = list(_rows().values())
    before = copy.deepcopy(rows)
    touchdown_bearing_factor(rows, "rough", 0.3, 2.0)
    assert rows == before
