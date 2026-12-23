"""AGS4 SCPG/SCPT groups to CPTData (#5935).

The AGS4 text below is synthetic and written for these tests; only the
public AGS4 group and heading names are used. Hand values: 2.50 MN/m2 is
2.5e6 Pa, 30 kN/m2 is 3.0e4 Pa, 50 kN/m2 is 5.0e4 Pa.
"""

from __future__ import annotations

import math

import numpy as np
import pandas as pd
import pytest

from digitalmodel.geotechnical.ags4_cpt import (
    AGS4CPTError,
    cpt_from_ags4_tables,
    read_ags4_cpt,
)
from digitalmodel.geotechnical.cpt import CPTData, correct_cpt, normalise_cpt


def _frame(headings, unit, rows):
    records = [dict(zip(["HEADING", *headings], ["UNIT", *unit]))]
    records += [dict(zip(["HEADING", *headings], ["DATA", *r])) for r in rows]
    return pd.DataFrame(records, columns=["HEADING", *headings])


SCPT_HEAD = ["LOCA_ID", "SCPG_TESN", "SCPT_DPTH", "SCPT_RES", "SCPT_FRES", "SCPT_PWP2"]
SCPT_UNIT = ["", "", "m", "MN/m2", "kN/m2", "kN/m2"]


def _tables(rows=None, unit=SCPT_UNIT, head=SCPT_HEAD, car="0.80"):
    rows = rows if rows is not None else [
        ["CPT01", "1", "1.00", "2.50", "30", "50"],
        ["CPT01", "1", "2.00", "3.00", "40", "65"],
        ["CPT02", "1", "1.00", "9.99", "99", "99"],
    ]
    return {
        "SCPG": _frame(["LOCA_ID", "SCPG_TESN", "SCPG_CAR"], ["", "", ""],
                       [["CPT01", "1", car], ["CPT02", "1", "0.75"]]),
        "SCPT": _frame(head, unit, rows),
    }


def test_units_from_unit_row_hand_values():
    cpt = cpt_from_ags4_tables(_tables(), loca_id="CPT01")
    assert isinstance(cpt, CPTData)
    assert cpt.depth_m == (1.0, 2.0)
    assert cpt.qc_pa == pytest.approx((2.5e6, 3.0e6), rel=1e-12)
    assert cpt.fs_pa == pytest.approx((3.0e4, 4.0e4), rel=1e-12)
    assert cpt.u2_pa == pytest.approx((5.0e4, 6.5e4), rel=1e-12)
    assert cpt.area_ratio == pytest.approx(0.80)


def test_kpa_unit_row_gives_same_pa():
    unit = ["", "", "m", "kPa", "kPa", "kPa"]
    rows = [["CPT01", "1", "1.00", "2500", "30", "50"]]
    cpt = cpt_from_ags4_tables(_tables(rows=rows, unit=unit), loca_id="CPT01")
    assert cpt.qc_pa == (2.5e6,)


def test_result_feeds_correct_and_normalise_cpt():
    # qt = qc + u2 (1 - a) = 2.5e6 + 5.0e4 * 0.20 = 2.51e6 Pa (first row).
    rows = correct_cpt(
        cpt_from_ags4_tables(_tables(), loca_id="CPT01"),
        total_stress_pa=[18e3, 36e3], equilibrium_pore_pressure_pa=[10e3, 20e3],
    )
    assert rows[0].qt_pa == pytest.approx(2.51e6, rel=1e-12)
    assert len(normalise_cpt(rows)) == 2


def test_blank_and_nan_u2_are_missing_not_zero():
    rows = [["CPT01", "1", "1.00", "2.50", "30", ""],
            ["CPT01", "1", "2.00", "3.00", "40", float("nan")]]
    assert cpt_from_ags4_tables(_tables(rows=rows), loca_id="CPT01").u2_pa == (None, None)


def test_fully_missing_u2_column_gives_no_pore_pressure():
    head, unit = SCPT_HEAD[:-1], SCPT_UNIT[:-1]
    rows = [["CPT01", "1", "1.00", "2.50", "30"]]
    cpt = cpt_from_ags4_tables(_tables(rows=rows, head=head, unit=unit), loca_id="CPT01")
    assert cpt.u2_pa == (None,)


@pytest.mark.parametrize("column", ["SCPT_DPTH", "SCPT_RES", "SCPT_FRES"])
def test_fully_missing_required_column_is_refused(column):
    i = SCPT_HEAD.index(column)
    head = SCPT_HEAD[:i] + SCPT_HEAD[i + 1:]
    unit = SCPT_UNIT[:i] + SCPT_UNIT[i + 1:]
    rows = [r[:i] + r[i + 1:] for r in [["CPT01", "1", "1.00", "2.50", "30", "50"]]]
    with pytest.raises(AGS4CPTError, match=column):
        cpt_from_ags4_tables(_tables(rows=rows, head=head, unit=unit), loca_id="CPT01")


@pytest.mark.parametrize("bad", ["", float("nan"), "abc"])
def test_blank_nan_or_text_in_required_cell_is_refused(bad):
    rows = [["CPT01", "1", "1.00", bad, "30", "50"]]
    with pytest.raises(AGS4CPTError, match="SCPT_RES"):
        cpt_from_ags4_tables(_tables(rows=rows), loca_id="CPT01")


@pytest.mark.parametrize("unit", ["", "tsf", "MN/m3"])
def test_unknown_or_blank_pressure_unit_is_refused(unit):
    units = ["", "", "m", unit, "kN/m2", "kN/m2"]
    with pytest.raises(AGS4CPTError, match="SCPT_RES"):
        cpt_from_ags4_tables(_tables(unit=units), loca_id="CPT01")


def test_depth_not_in_metres_is_refused():
    units = ["", "", "ft", "MN/m2", "kN/m2", "kN/m2"]
    with pytest.raises(AGS4CPTError, match="SCPT_DPTH"):
        cpt_from_ags4_tables(_tables(unit=units), loca_id="CPT01")


def test_numpy_int32_cells_and_test_number_are_accepted():
    rows = [["CPT01", np.int32(1), np.int32(1), np.int32(2), np.int32(30), np.int32(50)]]
    cpt = cpt_from_ags4_tables(_tables(rows=rows), loca_id="CPT01", test_id=np.int32(1))
    assert cpt.qc_pa == (2.0e6,)
    assert cpt.depth_m == (1.0,)


def test_two_tests_at_one_location_need_a_test_id():
    rows = [["CPT01", "1", "1.00", "2.50", "30", "50"],
            ["CPT01", "2", "1.00", "4.00", "30", "50"]]
    tables = _tables(rows=rows)
    tables["SCPG"] = _frame(["LOCA_ID", "SCPG_TESN", "SCPG_CAR"], ["", "", ""],
                            [["CPT01", "1", "0.80"], ["CPT01", "2", "0.80"]])
    with pytest.raises(AGS4CPTError, match="test_id"):
        cpt_from_ags4_tables(tables, loca_id="CPT01")
    assert cpt_from_ags4_tables(tables, loca_id="CPT01", test_id=2).qc_pa == (4.0e6,)


def test_unknown_location_is_refused():
    with pytest.raises(AGS4CPTError, match="CPT99"):
        cpt_from_ags4_tables(_tables(), loca_id="CPT99")


def test_area_ratio_missing_everywhere_is_refused_not_defaulted():
    with pytest.raises(AGS4CPTError, match="area_ratio"):
        cpt_from_ags4_tables(_tables(car=""), loca_id="CPT01")
    cpt = cpt_from_ags4_tables(_tables(car=""), loca_id="CPT01", area_ratio=0.85)
    assert cpt.area_ratio == 0.85


def test_area_ratio_argument_conflicting_with_file_is_refused():
    with pytest.raises(AGS4CPTError, match="SCPG_CAR"):
        cpt_from_ags4_tables(_tables(), loca_id="CPT01", area_ratio=0.70)
    assert cpt_from_ags4_tables(_tables(), loca_id="CPT01", area_ratio=0.80).area_ratio == 0.80


def test_missing_scpt_group_is_refused():
    with pytest.raises(AGS4CPTError, match="SCPT"):
        cpt_from_ags4_tables({"SCPG": _tables()["SCPG"]}, loca_id="CPT01")


AGS_TEXT = "\r\n".join([
    '"GROUP","SCPG"',
    '"HEADING","LOCA_ID","SCPG_TESN","SCPG_CAR"',
    '"UNIT","","",""',
    '"TYPE","ID","X","2DP"',
    '"DATA","CPT01","1","0.80"',
    '',
    '"GROUP","SCPT"',
    '"HEADING","LOCA_ID","SCPG_TESN","SCPT_DPTH","SCPT_RES","SCPT_FRES","SCPT_PWP2"',
    '"UNIT","","","m","MN/m2","kN/m2","kN/m2"',
    '"TYPE","ID","X","2DP","2DP","0DP","0DP"',
    '"DATA","CPT01","1","1.00","2.50","30","50"',
    '"DATA","CPT01","1","2.00","3.00","40",""',
    '',
])


def test_read_ags4_file_with_python_ags4(tmp_path):
    pytest.importorskip("python_ags4")
    path = tmp_path / "synthetic.ags"
    path.write_text(AGS_TEXT, encoding="utf-8")
    cpt = read_ags4_cpt(path, loca_id="CPT01")
    assert cpt.qc_pa == pytest.approx((2.5e6, 3.0e6), rel=1e-12)
    assert cpt.u2_pa == (5.0e4, None)
    assert math.isclose(cpt.area_ratio, 0.80)


def test_read_without_python_ags4_names_the_optional_package(monkeypatch, tmp_path):
    monkeypatch.setitem(__import__("sys").modules, "python_ags4", None)
    with pytest.raises(ImportError, match="python-ags4"):
        read_ags4_cpt(tmp_path / "x.ags", loca_id="CPT01")
