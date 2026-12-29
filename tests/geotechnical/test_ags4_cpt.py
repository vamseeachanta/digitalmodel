"""AGS4 SCPG/SCPT groups to CPTData (#5935).

The AGS4 text below is synthetic and written for these tests; only the
public AGS4 group and heading names are used. Hand values: 2.50 MN/m2 is
2.5e6 Pa, 30 kN/m2 is 3.0e4 Pa, 50 kN/m2 is 5.0e4 Pa.
"""

from __future__ import annotations

import math
from decimal import Decimal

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


# Follow-up to #5941 (after-merge read). Each case must raise before CPTData.

SCPG_HEAD = ["LOCA_ID", "SCPG_TESN", "SCPG_CAR"]


@pytest.mark.parametrize("ratios", [("0.80", "0.70"), ("0.70", "0.80"), ("0.80", "0.80")])
def test_duplicate_scpg_parent_records_are_refused(ratios):
    # Unrefused, record order changes qt at 1 m: a = 0.70 gives
    # 2.5e6 + 5.0e4 * 0.30 = 2,515,000 Pa; a = 0.80 gives 2,510,000 Pa.
    t = _tables()
    t["SCPG"] = _frame(SCPG_HEAD, ["", "", ""], [["CPT01", "1", a] for a in ratios])
    with pytest.raises(AGS4CPTError, match="SCPG"):
        cpt_from_ags4_tables(t, loca_id="CPT01")
    with pytest.raises(AGS4CPTError, match="SCPG"):
        cpt_from_ags4_tables(t, loca_id="CPT01", area_ratio=0.80)


def test_missing_scpt_test_key_column_is_refused():
    # Without the key two pushes merge into one profile (1.0, 2.0) m.
    t = _tables()
    t["SCPG"].loc[3] = ["DATA", "CPT01", "2", "0.70"]
    t["SCPT"].loc[2, "SCPG_TESN"] = "2"
    t["SCPT"] = t["SCPT"].drop(columns="SCPG_TESN")
    with pytest.raises(AGS4CPTError, match="SCPG_TESN"):
        cpt_from_ags4_tables(t, loca_id="CPT01", area_ratio=0.80)


def test_missing_scpg_test_key_column_is_refused():
    t = _tables()
    t["SCPG"] = t["SCPG"].drop(columns="SCPG_TESN")
    with pytest.raises(AGS4CPTError, match="SCPG_TESN"):
        cpt_from_ags4_tables(t, loca_id="CPT01", area_ratio=0.80)


def test_scpt_test_without_scpg_parent_is_refused_even_with_area_ratio():
    t = _tables()
    t["SCPT"].loc[1, "SCPG_TESN"] = "2"
    t["SCPT"].loc[2, "SCPG_TESN"] = "2"
    with pytest.raises(AGS4CPTError, match="parent"):
        cpt_from_ags4_tables(t, loca_id="CPT01", test_id="2", area_ratio=0.80)


def test_null_test_key_value_matches_null_parent_key():
    # A present key heading with a null value is permitted; "" and NaN match.
    rows = [["CPT01", float("nan"), "1.00", "2.50", "30", "50"]]
    t = _tables(rows=rows)
    t["SCPG"] = _frame(SCPG_HEAD, ["", "", ""], [["CPT01", "", "0.80"]])
    cpt = cpt_from_ags4_tables(t, loca_id="CPT01")
    assert cpt.area_ratio == pytest.approx(0.80)


def test_blank_scpg_car_still_takes_caller_ratio():
    cpt = cpt_from_ags4_tables(_tables(car=float("nan")), loca_id="CPT01", area_ratio=0.85)
    # qt = 2.5e6 + 5.0e4 * 0.15 = 2,507,500 Pa
    assert correct_cpt(cpt, total_stress_pa=[18e3, 36e3],
                       equilibrium_pore_pressure_pa=[10e3, 20e3])[0].qt_pa == pytest.approx(
        2_507_500, rel=1e-12)


def test_conflicting_unit_rows_are_refused():
    # Unrefused, 3000 kPa is read as 3000 MN/m2 = 3.0e9 Pa (3000 kPa = 3.0e6 Pa).
    t = _tables()
    t["SCPT"].loc[4] = ["UNIT", "", "", "m", "kPa", "kN/m2", "kN/m2"]
    t["SCPT"].loc[5] = ["DATA", "CPT01", "1", "3.00", "3000", "40", "65"]
    with pytest.raises(AGS4CPTError, match="UNIT"):
        cpt_from_ags4_tables(t, loca_id="CPT01")


def test_conflicting_scpg_unit_rows_are_refused():
    t = _tables()
    t["SCPG"].loc[3] = ["UNIT", "", "", "%"]
    with pytest.raises(AGS4CPTError, match="UNIT"):
        cpt_from_ags4_tables(t, loca_id="CPT01")


def test_repeated_identical_unit_rows_are_accepted():
    t = _tables()
    t["SCPT"].loc[4] = ["UNIT", "", "", "m", "MN/m2", "kN/m2", "kN/m2"]
    assert cpt_from_ags4_tables(t, loca_id="CPT01").qc_pa == pytest.approx((2.5e6, 3.0e6))


@pytest.mark.parametrize("label", ["%", "kPa", "-"])
def test_area_ratio_unit_other_than_blank_is_refused(label):
    # 0.80 % would be a = 0.008: qt = 2.5e6 + 5.0e4 * 0.992 = 2,549,600 Pa, not 2,510,000.
    t = _tables()
    t["SCPG"].loc[0, "SCPG_CAR"] = label
    with pytest.raises(AGS4CPTError, match="SCPG_CAR unit"):
        cpt_from_ags4_tables(t, loca_id="CPT01")
    with pytest.raises(AGS4CPTError, match="SCPG_CAR unit"):
        cpt_from_ags4_tables(t, loca_id="CPT01", area_ratio=0.80)


def test_nan_area_ratio_unit_is_blank():
    t = _tables()
    t["SCPG"].loc[0, "SCPG_CAR"] = float("nan")
    assert cpt_from_ags4_tables(t, loca_id="CPT01").area_ratio == pytest.approx(0.80)


def test_numpy_integer_keys_match_text_parent_keys():
    rows = [["CPT01", np.int64(1), np.int64(1), np.int64(2), np.int64(30), np.int64(50)]]
    t = _tables(rows=rows)
    t["SCPG"] = t["SCPG"].astype(object)  # pandas 3 string columns refuse ints
    t["SCPG"].loc[1, "SCPG_TESN"] = np.int64(1)
    cpt = cpt_from_ags4_tables(t, loca_id="CPT01", test_id=np.int64(1))
    # qt = 2.0e6 + 5.0e4 * 0.20 = 2,010,000 Pa
    assert correct_cpt(cpt, total_stress_pa=[18e3],
                       equilibrium_pore_pressure_pa=[10e3])[0].qt_pa == pytest.approx(
        2_010_000, rel=1e-12)


# Round 2 of the second reader's review.


def test_orphan_test_with_area_ratio_is_refused_when_scpg_group_is_absent():
    # Unrefused, the orphan push gave qt 2,510,000 Pa at 1 m and 3,013,000 Pa at 2 m
    # (a = 0.80: 2.5e6 + 5.0e4 * 0.20; 3.0e6 + 6.5e4 * 0.20).
    t = _tables()
    t["SCPG"].loc[1, "SCPG_TESN"] = "2"
    with pytest.raises(AGS4CPTError, match="parent"):
        cpt_from_ags4_tables(t, loca_id="CPT01", area_ratio=0.80)
    with pytest.raises(AGS4CPTError, match="SCPG"):
        cpt_from_ags4_tables({"SCPT": t["SCPT"]}, loca_id="CPT01", area_ratio=0.80)


def test_missing_scpg_group_is_refused_even_with_area_ratio():
    with pytest.raises(AGS4CPTError, match="group SCPG"):
        cpt_from_ags4_tables({"SCPT": _tables()["SCPT"]}, loca_id="CPT01", area_ratio=0.80)


def test_parent_without_scpg_car_column_takes_caller_ratio():
    t = _tables()
    t["SCPG"] = t["SCPG"].drop(columns="SCPG_CAR")
    assert cpt_from_ags4_tables(t, loca_id="CPT01", area_ratio=0.85).area_ratio == 0.85
    with pytest.raises(AGS4CPTError, match="area_ratio"):
        cpt_from_ags4_tables(t, loca_id="CPT01")


def _blank_and_literal_nan_pushes():
    # Push 1 has a null SCPG_TESN; push 2 has the literal text "nan".
    t = _tables()
    for frame in t.values():
        frame.loc[1, "SCPG_TESN"] = ""
        frame.loc[2, "SCPG_TESN"] = "nan"
        frame.loc[2, "LOCA_ID"] = "CPT01"
    return t


@pytest.mark.parametrize("key", ["", float("nan"), np.float64("nan"),
                                 np.float32("nan"), np.float16("nan"), pd.NA])
def test_numeric_nan_selector_picks_the_null_key_push(key):
    d = cpt_from_ags4_tables(_blank_and_literal_nan_pushes(), loca_id="CPT01", test_id=key)
    assert d.depth_m == (1.0,)
    assert d.area_ratio == pytest.approx(0.80)
    assert d.qc_pa == (2.5e6,)


def test_literal_nan_text_selector_picks_its_own_push():
    d = cpt_from_ags4_tables(_blank_and_literal_nan_pushes(), loca_id="CPT01", test_id="nan")
    # Push 2 at 2 m, a = 0.75 (CPT02's former SCPG row, relabelled).
    assert d.depth_m == (2.0,)
    assert d.area_ratio == pytest.approx(0.75)
    assert d.qc_pa == (3.0e6,)


def test_float32_nan_key_cell_matches_null_parent_key():
    rows = [["CPT01", np.float32("nan"), "1.00", "2.50", "30", "50"]]
    t = _tables(rows=rows)
    t["SCPG"] = _frame(SCPG_HEAD, ["", "", ""], [["CPT01", "", "0.80"]])
    assert cpt_from_ags4_tables(t, loca_id="CPT01").area_ratio == pytest.approx(0.80)


# Round 3 of the second reader's review: NaN that is not a Real.
@pytest.mark.parametrize("key, label", [
    (Decimal("NaN"), "NaN"), (Decimal("sNaN"), "sNaN"), (Decimal("-NaN"), "-NaN"),
    (np.array(np.nan), "nan"), (np.array(np.float32("nan")), "nan"),
])
def test_non_real_nan_selector_picks_the_null_key_push(key, label):
    t = _blank_and_literal_nan_pushes()
    for frame in t.values():
        frame.loc[2, "SCPG_TESN"] = label
    for selector in ("", key):
        d = cpt_from_ags4_tables(t, loca_id="CPT01", test_id=selector)
        # Push 1 at 1 m, a = 0.80: qt = 2,500,000 + 50,000 * 0.20 = 2,510,000 Pa.
        assert (d.depth_m, d.area_ratio, d.qc_pa) == ((1.0,), pytest.approx(0.80), (2.5e6,))
    d = cpt_from_ags4_tables(t, loca_id="CPT01", test_id=label)
    # The literal text stays selectable: push 2 at 2 m, a = 0.75.
    assert (d.depth_m, d.area_ratio, d.qc_pa) == ((2.0,), pytest.approx(0.75), (3.0e6,))


def test_decimal_nan_key_cell_matches_null_parent_key():
    rows = [["CPT01", Decimal("NaN"), "1.00", "2.50", "30", "50"]]
    t = _tables(rows=rows)
    t["SCPG"] = _frame(SCPG_HEAD, ["", "", ""], [["CPT01", "", "0.80"]])
    assert cpt_from_ags4_tables(t, loca_id="CPT01").area_ratio == pytest.approx(0.80)


@pytest.mark.parametrize("key", [np.array(1), np.array(1, dtype=np.int32), Decimal("1")])
def test_zero_dim_integer_and_decimal_selectors_match_text_key(key):
    assert cpt_from_ags4_tables(_tables(), loca_id="CPT01", test_id=key).depth_m == (1.0, 2.0)


@pytest.mark.parametrize("key", [np.array([1]), np.array([np.nan]), [1], (1,), {"1"}, b"1"])
def test_non_scalar_or_bytes_selector_is_refused(key):
    with pytest.raises(AGS4CPTError, match="test_id"):
        cpt_from_ags4_tables(_tables(), loca_id="CPT01", test_id=key)


def _pushes(key1, key2):
    t = _blank_and_literal_nan_pushes()
    for frame in t.values():
        frame.loc[1, "SCPG_TESN"] = key1
        frame.loc[2, "SCPG_TESN"] = key2
    return t


# Round 4 of the second reader's review, point 1: a masked entry is missing,
# so its hidden value never selects a push; a temporal selector is refused.
@pytest.mark.parametrize("key", [np.ma.array(1, mask=True), np.ma.array(2, mask=True), np.ma.masked])
def test_masked_selector_is_missing_not_its_hidden_value(key):
    t = _pushes("1", "2")
    with pytest.raises(AGS4CPTError, match="no SCPT rows for test $"):
        cpt_from_ags4_tables(t, loca_id="CPT01", test_id=key)
    t = _pushes("", "2")
    # As a missing key it picks the null-key push: 1 m, a = 0.80.
    d = cpt_from_ags4_tables(t, loca_id="CPT01", test_id=key)
    assert (d.depth_m, d.area_ratio) == ((1.0,), pytest.approx(0.80))


def test_unmasked_zero_dim_masked_array_selects_its_value():
    d = cpt_from_ags4_tables(_pushes("1", "2"), loca_id="CPT01", test_id=np.ma.array(2, mask=False))
    # Push 2 at 2 m, a = 0.75: qt = 3,000,000 + 65,000 * 0.25 = 3,016,250 Pa.
    assert (d.depth_m, d.area_ratio) == ((2.0,), pytest.approx(0.75))


def test_masked_key_cell_does_not_match_its_hidden_value():
    t = _pushes("1", "2")
    t["SCPT"] = t["SCPT"].astype(object)
    t["SCPT"].at[1, "SCPG_TESN"] = np.ma.array(1, mask=True)
    with pytest.raises(AGS4CPTError, match="no SCPT rows for test 1"):
        cpt_from_ags4_tables(t, loca_id="CPT01", test_id="1")


@pytest.mark.parametrize("key", [
    np.datetime64(1, "ns"), np.timedelta64(1, "ns"), np.array(np.datetime64(1, "ns")),
    np.array(np.timedelta64(1, "ns")), np.datetime64("NaT"), np.timedelta64("NaT"),
])
def test_temporal_selector_is_refused(key):
    with pytest.raises(AGS4CPTError, match="test_id"):
        cpt_from_ags4_tables(_pushes("1", "2"), loca_id="CPT01", test_id=key)


# Point 2: a NumPy float keeps its own short text, as str() of the scalar.
@pytest.mark.parametrize("key", ["0.1", np.float32("0.1"), np.array(np.float32("0.1")),
                                 np.float64("0.1"), np.array(0.1), 0.1])
def test_float_selector_keeps_its_own_text(key):
    # Both labels exist; 13,421,773 / 134,217,728 = 0.10000000149011612 is float32(0.1).
    t = _pushes("0.1", "0.10000000149011612")
    d = cpt_from_ags4_tables(t, loca_id="CPT01", test_id=key)
    assert (d.depth_m, d.area_ratio) == ((1.0,), pytest.approx(0.80))
    d = cpt_from_ags4_tables(t, loca_id="CPT01", test_id="0.10000000149011612")
    assert (d.depth_m, d.area_ratio) == ((2.0,), pytest.approx(0.75))


# Round 5, point 1: a float32 key cell keeps its own text ("0.1") in both
# groups; pandas to_dict("records") would widen it to 0.10000000149011612.
LONG_ID = "0.10000000149011612"


@pytest.mark.parametrize("groups", [("SCPT",), ("SCPG",), ("SCPT", "SCPG")])
def test_float32_key_cell_keeps_its_own_text(groups):
    t = _pushes("0.1", LONG_ID)
    for name in groups:
        t[name] = t[name].astype(object)
        t[name].at[1, "SCPG_TESN"] = np.float32("0.1")
    # Long label: push 2 only, 2 m, a = 0.75.
    d = cpt_from_ags4_tables(t, loca_id="CPT01", test_id=LONG_ID)
    assert (d.depth_m, d.area_ratio, d.qc_pa) == ((2.0,), pytest.approx(0.75), (3.0e6,))
    # Short key, as text or float32: push 1 only, 1 m, a = 0.80.
    for key in ("0.1", np.float32("0.1")):
        d = cpt_from_ags4_tables(t, loca_id="CPT01", test_id=key)
        assert (d.depth_m, d.area_ratio, d.qc_pa) == ((1.0,), pytest.approx(0.80), (2.5e6,))
    with pytest.raises(AGS4CPTError, match="give test_id"):
        cpt_from_ags4_tables(t, loca_id="CPT01")


def test_float32_and_int32_typed_columns_keep_their_keys():
    # Whole key columns of NumPy dtype, read without widening. The blank UNIT
    # cell is NaN, as pandas writes it; row 3 is CPT02, test 1.
    t = _pushes("0.1", "0.2")
    for name in ("SCPT", "SCPG"):
        keys = np.array([np.nan, 0.1, 0.2, 1.0][: len(t[name])], dtype=np.float32)
        t[name]["SCPG_TESN"] = keys
        assert t[name]["SCPG_TESN"].dtype == np.float32
    for key in ("0.1", np.float32("0.1")):
        d = cpt_from_ags4_tables(t, loca_id="CPT01", test_id=key)
        assert (d.depth_m, d.area_ratio) == ((1.0,), pytest.approx(0.80))
    with pytest.raises(AGS4CPTError, match="no SCPT rows for test 0.1000"):
        cpt_from_ags4_tables(t, loca_id="CPT01", test_id=LONG_ID)
    t = _pushes("1", "2")
    for name in ("SCPT", "SCPG"):
        t[name] = t[name].astype(object)
        t[name].loc[1:2, "SCPG_TESN"] = [np.int32(1), np.int32(2)]
    d = cpt_from_ags4_tables(t, loca_id="CPT01", test_id=np.int32(2))
    assert (d.depth_m, d.area_ratio) == ((2.0,), pytest.approx(0.75))


@pytest.mark.parametrize("dtype", ["Int64", "Int32", "string", object])
def test_nullable_and_string_key_columns_keep_their_keys(dtype):
    # Null UNIT cell, CPT01 tests 1 and 2, CPT02 test 1.
    t = _pushes("1", "2")
    for name in ("SCPT", "SCPG"):
        keys = [None, 1, 2, 1][: len(t[name])]
        if dtype == "string":
            keys = [None, "1", "2", "1"][: len(t[name])]
        t[name]["SCPG_TESN"] = pd.array(keys, dtype=dtype)
    for key in ("2", 2, np.int32(2), np.int64(2)):
        d = cpt_from_ags4_tables(t, loca_id="CPT01", test_id=key)
        assert (d.depth_m, d.area_ratio) == ((2.0,), pytest.approx(0.75))
    with pytest.raises(AGS4CPTError, match="give test_id"):
        cpt_from_ags4_tables(t, loca_id="CPT01")


# Round 6 of the second reader's review, point 1: a NumPy date or duration in
# a numeric cell is refused. 2 ns read as 2 MN/m2 gave qc = 2,000,000 Pa and
# qt = 2,000,000 + 50,000 * 0.20 = 2,010,000 Pa at 1 m.
@pytest.mark.parametrize("value", [
    np.timedelta64(2, "ns"), np.timedelta64("NaT"), np.datetime64(2, "ns"),
    np.datetime64("NaT"), pd.Timedelta(2), pd.NaT,
])
@pytest.mark.parametrize("heading", ["SCPT_RES", "SCPT_FRES", "SCPT_DPTH", "SCPT_PWP2"])
def test_temporal_cell_is_refused(heading, value):
    t = _tables()
    t["SCPT"] = t["SCPT"].astype(object)
    t["SCPT"].at[1, heading] = value
    with pytest.raises(AGS4CPTError, match=f"{heading}: .* is not a number"):
        cpt_from_ags4_tables(t, loca_id="CPT01")


def test_temporal_scpg_car_is_refused():
    t = _tables()
    t["SCPG"] = t["SCPG"].astype(object)
    t["SCPG"].at[1, "SCPG_CAR"] = np.timedelta64(1, "ns")
    with pytest.raises(AGS4CPTError, match="SCPG_CAR: .* is not a number"):
        cpt_from_ags4_tables(t, loca_id="CPT01")


def test_numpy_integer_cells_stay_accepted_beside_temporal_check():
    # Control: int32 and int64 qc of 2 MN/m2 still give 2,000,000 Pa.
    for value in (np.int32(2), np.int64(2)):
        t = _tables()
        t["SCPT"] = t["SCPT"].astype(object)
        t["SCPT"].at[1, "SCPT_RES"] = value
        assert cpt_from_ags4_tables(t, loca_id="CPT01").qc_pa == (2.0e6, 3.0e6)


# Point 2: a group that repeats a heading is refused before any row is read,
# whatever the two columns hold. dict() kept the last one, so push 1 at 1 m
# took push 2's a = 0.75: qt 2,512,500 Pa, 2,500 Pa above 2,510,000 Pa.
@pytest.mark.parametrize("group", ["SCPT", "SCPG"])
@pytest.mark.parametrize("heading", ["SCPG_TESN", "LOCA_ID", "SCPT_RES"])
def test_repeated_heading_is_refused(group, heading):
    t = _pushes("1", "2")
    if heading == "SCPT_RES" and group == "SCPG":
        heading = "SCPG_CAR"
    frame = t[group]
    # An identical copy is still refused: which column is meant is not stated.
    frame.insert(3, heading, list(frame[heading]), allow_duplicates=True)
    for test_id in ("1", "2"):
        with pytest.raises(AGS4CPTError, match=f"{group} repeats heading {heading}"):
            cpt_from_ags4_tables(t, loca_id="CPT01", test_id=test_id)


def test_conflicting_repeated_key_heading_is_refused():
    # The reviewer's repro: the two SCPG_TESN columns disagree on 1 m.
    t = _pushes("1", "2")
    t["SCPT"].insert(3, "SCPG_TESN", ["", "2", "2", "1"], allow_duplicates=True)
    with pytest.raises(AGS4CPTError, match="SCPT repeats heading SCPG_TESN"):
        cpt_from_ags4_tables(t, loca_id="CPT01", test_id="2")


# Note: pandas NA in an optional cell is missing, like None and NaN.
def test_pandas_na_in_optional_cells_is_missing():
    t = _tables()
    t["SCPT"] = t["SCPT"].astype(object)
    t["SCPT"].at[1, "SCPT_PWP2"] = pd.NA
    assert cpt_from_ags4_tables(t, loca_id="CPT01").u2_pa[0] is None
    t = _tables()
    t["SCPG"] = t["SCPG"].astype(object)
    t["SCPG"].at[1, "SCPG_CAR"] = pd.NA
    assert cpt_from_ags4_tables(t, loca_id="CPT01", area_ratio=0.85).area_ratio == pytest.approx(0.85)
    t = _tables()
    t["SCPT"] = t["SCPT"].astype(object)
    t["SCPT"].at[1, "SCPT_RES"] = pd.NA
    with pytest.raises(AGS4CPTError, match="SCPT_RES is blank"):
        cpt_from_ags4_tables(t, loca_id="CPT01")


# Round 7: python-ags4 renames a repeated heading (SCPG_CAR -> SCPG_CAR_1) by
# default, which hid the repeat from the table check. Unrefused, the two
# orders give qt at 1 m of 2.5e6 + 5.0e4 * (1 - 0.80) = 2,510,000 Pa and
# 2.5e6 + 5.0e4 * (1 - 0.70) = 2,515,000 Pa, a 5,000 Pa swing.

_SCPT_BLOCK = AGS_TEXT.split("\r\n\r\n", 1)[1]


def _duplicate_heading_file(tmp_path, scpg_rows):
    path = tmp_path / "duplicate.ags"
    text = "\r\n".join([*scpg_rows, "", _SCPT_BLOCK])
    path.write_bytes(text.encode("ascii"))
    return path


@pytest.mark.parametrize("a, b", [("0.80", "0.70"), ("0.70", "0.80"), ("0.80", "0.80")])
def test_duplicate_car_heading_in_file_is_refused(tmp_path, a, b):
    pytest.importorskip("python_ags4")
    path = _duplicate_heading_file(tmp_path, [
        '"GROUP","SCPG"',
        '"HEADING","LOCA_ID","SCPG_TESN","SCPG_CAR","SCPG_CAR"',
        '"UNIT","","","",""',
        '"TYPE","ID","X","2DP","2DP"',
        f'"DATA","CPT01","1","{a}","{b}"',
    ])
    with pytest.raises(AGS4CPTError, match="duplicate"):
        read_ags4_cpt(path, loca_id="CPT01")


def test_duplicate_scpt_heading_in_file_is_refused(tmp_path):
    pytest.importorskip("python_ags4")
    path = tmp_path / "duplicate_scpt.ags"
    scpt = _SCPT_BLOCK.replace('"SCPT_RES","SCPT_FRES"', '"SCPT_RES","SCPT_RES"')
    scpg = AGS_TEXT.split("\r\n\r\n", 1)[0]
    path.write_bytes((scpg + "\r\n\r\n" + scpt).encode("ascii"))
    with pytest.raises(AGS4CPTError, match="duplicate"):
        read_ags4_cpt(path, loca_id="CPT01")


def test_reader_asks_python_ags4_not_to_rename_headings(monkeypatch, tmp_path):
    # Runs without the optional library: a stand-in records the call.
    import sys
    import types

    seen = {}

    def fake_to_dataframe(path, **kwargs):
        seen.update(kwargs)
        return _tables(), {}

    fake = types.ModuleType("python_ags4")
    fake.AGS4 = types.SimpleNamespace(
        AGS4_to_dataframe=fake_to_dataframe, AGS4Error=type("AGS4Error", (Exception,), {})
    )
    monkeypatch.setitem(sys.modules, "python_ags4", fake)
    read_ags4_cpt(tmp_path / "x.ags", loca_id="CPT01")
    assert seen.get("rename_duplicate_headers") is False


@pytest.mark.parametrize("marker", ["", "BAD", " DATA "])
def test_populated_record_marker(marker):
    tables = _tables(rows=[["CPT01", "1", z, qc, 30, 50]
                           for z, qc in enumerate([2.5, .3, 2.5], 1)])
    tables["SCPT"].loc[2, "HEADING"] = marker
    if marker.strip() == "DATA":
        assert cpt_from_ags4_tables(tables, loca_id="CPT01").qc_pa[1] == 300000
    else:
        with pytest.raises(AGS4CPTError, match="HEADING"):
            cpt_from_ags4_tables(tables, loca_id="CPT01")


def test_digit_separator_is_not_a_measurement():
    tables = _tables()
    tables["SCPT"].loc[1, "SCPT_RES"] = "1_0"
    with pytest.raises(AGS4CPTError, match="SCPT_RES"):
        cpt_from_ags4_tables(tables, loca_id="CPT01")
