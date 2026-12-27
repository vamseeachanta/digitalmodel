"""CPT file readers, module report revision D (#7103): gef_cpt and ags4_cpt inputs."""

import pandas as pd
import pytest

from digitalmodel.geotechnical.ags4_cpt import AGS4CPTError, cpt_from_ags4_tables
from digitalmodel.geotechnical.gef_cpt import GEFCPTError, cpt_from_gef_columns

UNITS = {"penetrationLength": "m", "coneResistance": "MPa", "localFriction": "MPa",
         "porePressureU2": "MPa"}


def _columns(**changes):
    columns = {"penetrationLength": [1.0, 2.0], "coneResistance": [1.5, 3.0],
               "localFriction": [0.02, 0.045], "porePressureU2": [0.1, -999.0]}
    columns.update(changes)
    return columns


def test_gef_hand_values():
    # 1.5 MPa = 1.5e6 Pa; 0.045 MPa = 4.5e4 Pa; the void u2 (-999) is kept as None.
    read = cpt_from_gef_columns(_columns(), units=UNITS, voids={"porePressureU2": -999.0},
                                area_ratio=0.8)
    assert read.cpt.qc_pa == pytest.approx((1.5e6, 3.0e6), rel=1e-12)
    assert read.cpt.fs_pa == pytest.approx((2.0e4, 4.5e4), rel=1e-12)
    assert read.cpt.u2_pa[0] == pytest.approx(1.0e5, rel=1e-12)
    assert read.cpt.u2_pa[1] is None
    assert read.area_ratio_source == "caller"


@pytest.mark.parametrize("column", ["penetrationLength", "coneResistance", "localFriction",
                                    "porePressureU2"])
def test_gef_boolean_cell_is_refused(column):
    # F16: True was read as 1 (1 MPa of cone resistance).
    columns = _columns(**{column: [1.0, True]})
    with pytest.raises(GEFCPTError, match=column):
        cpt_from_gef_columns(columns, units=UNITS, area_ratio=0.8)


def test_gef_text_cell_is_refused_as_a_reader_error():
    # F16: a text cell raised TypeError from the unit conversion.
    with pytest.raises(GEFCPTError, match="coneResistance"):
        cpt_from_gef_columns(_columns(coneResistance=["1.5", 3.0]), units=UNITS, area_ratio=0.8)


@pytest.mark.parametrize("keyword", ["area_ratio", "file_area_ratio"])
def test_gef_boolean_area_ratio_is_refused(keyword):
    # F17: area_ratio=True was read as 1.0.
    with pytest.raises(GEFCPTError, match="area ratio"):
        cpt_from_gef_columns(_columns(), units=UNITS, **{keyword: True})


def test_gef_integer_too_large_for_a_float_is_refused():
    # F18: OverflowError: int too large to convert to float.
    with pytest.raises(GEFCPTError, match="coneResistance"):
        cpt_from_gef_columns(_columns(coneResistance=[10**400, 3.0]), units=UNITS,
                             area_ratio=0.8)


def _frame(headings, units, rows):
    records = [["UNIT", *units]] + [["DATA", *r] for r in rows]
    return pd.DataFrame(records, columns=["HEADING", *headings])


def _tables(res="2.50"):
    head = ["LOCA_ID", "SCPG_TESN", "SCPT_DPTH", "SCPT_RES", "SCPT_FRES", "SCPT_PWP2"]
    unit = ["", "", "m", "MN/m2", "kN/m2", "kN/m2"]
    return {
        "SCPG": _frame(["LOCA_ID", "SCPG_TESN", "SCPG_CAR"], ["", "", ""], [["CPT01", "1", "0.80"]]),
        "SCPT": _frame(head, unit, [["CPT01", "1", "1.00", res, "30", "50"]]),
    }


def test_ags4_hand_values():
    # 2.50 MN/m2 = 2.5e6 Pa; 30 kN/m2 = 3.0e4 Pa; 50 kN/m2 = 5.0e4 Pa; SCPG_CAR 0.80.
    cpt = cpt_from_ags4_tables(_tables(), loca_id="CPT01")
    assert cpt.qc_pa == pytest.approx((2.5e6,), rel=1e-12)
    assert cpt.fs_pa == pytest.approx((3.0e4,), rel=1e-12)
    assert cpt.u2_pa == pytest.approx((5.0e4,), rel=1e-12)
    assert cpt.area_ratio == pytest.approx(0.80)


def test_ags4_integer_too_large_for_a_float_is_refused():
    # F18: OverflowError: int too large to convert to float.
    with pytest.raises(AGS4CPTError, match="SCPT_RES"):
        cpt_from_ags4_tables(_tables(res=10**400), loca_id="CPT01")
