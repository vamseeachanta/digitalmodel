# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Source readback of the Tokyo 2015 Case 2.1 EFD table (#7715).

Comparator: ``vary_Fr_2-1.xls`` from
https://t2015.nmri.go.jp/Instructions_KCS/Case_2.1/Case_2-1.html, reopened on
25 Dec 2026 (SHA-256 below). Sheet1 holds Fr (C5:C10), CT x 10^3 (D5:D10),
Sf x 10^2 m (E5:E10), Sa x 10^2 m (F5:F10), sigma x 10^2 m (G5:G10) and
trim in degrees (H5:H10). Cell C11 states positive sinkage upwards and positive
trim bow up; C16 and C17 define sigma = (Sf + Sa) / 2 and
tau = arctan((Sf - Sa) / Lm) * 180 / pi. The cell values below are a readback
record for the test, not a redistribution of the workbook.
"""

import math
import os
from pathlib import Path

import pytest
import yaml

from digitalmodel.solvers.openfoam.validation import kcs_step1 as qa

ROOT = Path(__file__).resolve().parents[4]
FIXTURE = ROOT / "tests/fixtures/test_vectors/marine/kcs_resistance_efd.yaml"
SOURCE_SHA256 = "37e8bae8eb23f8353abbd1fcf65d14d0a4d5d32e3599054b69797369bda9cfff"
LPP_M = 7.2786

# Sheet1 rows 5 to 10: Fr, CT x 10^3, Sf x 10^2 m, Sa x 10^2 m, sigma x 10^2 m, tau deg
CELLS = [
    (0.108, 3.796, -0.195, 0.015, -0.09, -0.017),
    (0.152, 3.641, -0.613, 0.063, -0.275, -0.053),
    (0.195, 3.475, -1.213, 0.015, -0.599, -0.097),
    (0.227, 3.467, -1.75, -0.138, -0.944, -0.127),
    (0.26, 3.711, -2.465, -0.322, -1.394, -0.169),
    (0.282, 4.501, -2.71, -0.695, -1.702, -0.159),
]


def _row():
    data = yaml.safe_load(FIXTURE.read_text(encoding="utf-8"))
    (row,) = [r for r in data["reference_rows"] if r["id"] == qa.ROW_ID]
    return row


def test_readback_record_names_the_workbook_cells():
    series = _row()["series"]
    readback = series["readback"]
    assert readback["status"] == "verified"
    assert readback["sheet_name"] == "Sheet1"
    assert readback["source_sha256"] == SOURCE_SHA256
    assert readback["cells"] == {
        "froude": "C5:C10", "ct": "D5:D10", "sinkage_cm": "G5:G10", "trim_deg": "H5:H10",
    }
    assert series["units_status"] == "verified"


def test_fixture_points_equal_the_workbook_cells_in_fixture_units():
    points = _row()["series"]["points"]
    assert len(points) == len(CELLS)
    for point, (fr, ct_e3, _sf, _sa, sigma_e2_m, tau) in zip(points, CELLS):
        assert point["froude"] == pytest.approx(fr, abs=0, rel=1e-12)
        assert point["ct"] == pytest.approx(ct_e3 * 1e-3, abs=0, rel=1e-12)
        # sigma x 10^2 in metres is centimetres
        assert point["sinkage_cm"] == pytest.approx(sigma_e2_m, abs=0, rel=1e-12)
        assert point["trim_deg"] == pytest.approx(tau, abs=0, rel=1e-12)


@pytest.mark.parametrize("cells", CELLS)
def test_workbook_definitions_confirm_the_centimetre_and_degree_units(cells):
    _fr, _ct, sf, sa, sigma, tau = cells
    # C16: sigma = (Sf + Sa) / 2, all x 10^2 m; three decimals in the sheet
    assert (sf + sa) / 2 == pytest.approx(sigma, abs=0.0005 + 1e-12)
    # C17 with Lm = Lpp 7.2786 m; Sf and Sa x 10^2 m converted to m
    computed = math.degrees(math.atan((sf - sa) * 1e-2 / LPP_M))
    assert computed == pytest.approx(tau, abs=0.0005 + 1e-12)


def test_committed_reference_is_source_qualified():
    row = _row()
    expected = qa.digest({k: row["series"][k] for k in ("points", "units", "sign_convention")})
    assert row["series"]["readback"]["table_sha256"] == expected
    assert qa.reference_is_qualified(row) is True


def test_changed_point_breaks_source_qualification():
    row = _row()
    row["series"]["points"][2]["trim_deg"] = -0.098
    assert qa.reference_is_qualified(row) is False


@pytest.mark.skipif("KCS_CASE21_XLS" not in os.environ,
                    reason="set KCS_CASE21_XLS to a downloaded vary_Fr_2-1.xls")
def test_live_workbook_matches_the_readback_record():
    import hashlib

    xlrd = pytest.importorskip("xlrd")
    path = Path(os.environ["KCS_CASE21_XLS"])
    assert hashlib.sha256(path.read_bytes()).hexdigest() == SOURCE_SHA256
    sheet = xlrd.open_workbook(str(path)).sheet_by_name("Sheet1")
    read = [tuple(sheet.cell_value(r, c) for c in range(2, 8)) for r in range(4, 10)]
    assert read == CELLS
