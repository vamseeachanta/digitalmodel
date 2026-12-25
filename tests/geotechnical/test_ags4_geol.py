"""AGS4 GEOL group to shared soil-profile layers (#261, slice 2).

The AGS4 text below is synthetic and written for these tests; only public
AGS4 group and heading names are used. Hand values: BH01 has two strata,
0.00-4.50 m and 4.50-12.00 m; BH02 is a second location that must not mix in.
"""

from __future__ import annotations

import csv
import io

import pandas as pd
import pytest

from digitalmodel.geotechnical.ags4_cpt import AGS4CPTError
from digitalmodel.geotechnical.ags4_geol import (
    AGS4GeolError,
    profile_from_ags4_geol,
    read_ags4_geol,
)
from digitalmodel.geotechnical.soil_profile import SoilProfile, SoilType
from digitalmodel.geotechnical.soil_profile_yaml import dump_soil_profile, load_soil_profile


def _ags(geol_unit: str = "m", rows=None) -> str:
    rows = rows if rows is not None else [
        '"DATA","BH01","4.50","12.00","Stiff grey CLAY","201"',
        '"DATA","BH01","0.00","4.50","Loose brown SAND","101"',
        '"DATA","BH02","0.00","3.00","Soft CLAY","201"',
    ]
    return "\r\n".join([
        '"GROUP","GEOL"',
        '"HEADING","LOCA_ID","GEOL_TOP","GEOL_BASE","GEOL_DESC","GEOL_LEG"',
        f'"UNIT","","{geol_unit}","m","",""',
        '"TYPE","ID","2DP","2DP","X","PA"',
        *rows,
    ]) + "\r\n"


AGS_TEXT = _ags()
#: The one bad unit: GEOL_TOP given in feet.
BAD_UNIT_TEXT = _ags(geol_unit="ft")


def _tables(text: str) -> dict:
    """Hand-written AGS4 text to the frame layout python-ags4 returns.

    A minimal stand-in so the pure function is tested without the optional
    library: one GEOL group, HEADING row as columns, UNIT/TYPE/DATA kept.
    """
    lines = list(csv.reader(io.StringIO(text)))
    headings = next(r for r in lines if r and r[0] == "HEADING")
    records = [dict(zip(headings, r)) for r in lines if r and r[0] in ("UNIT", "TYPE", "DATA")]
    return {"GEOL": pd.DataFrame(records, columns=headings)}


def test_two_strata_sorted_with_supplied_text():
    hole = profile_from_ags4_geol(_tables(AGS_TEXT), loca_id="BH01")
    assert isinstance(hole.profile, SoilProfile)
    assert [(layer.top_m, layer.bottom_m) for layer in hole.profile.layers] == [(0.0, 4.5), (4.5, 12.0)]
    assert hole.legend == ("101", "201")
    assert hole.description == ("Loose brown SAND", "Stiff grey CLAY")
    assert all(layer.kind is SoilType.UNKNOWN for layer in hole.profile.layers)
    assert all(layer.su_pa is None and layer.bulk_weight_n_m3 is None for layer in hole.profile.layers)


def test_kind_only_from_caller_mapping():
    hole = profile_from_ags4_geol(_tables(AGS_TEXT), loca_id="BH01", kinds={"201": "clay"})
    assert [layer.kind for layer in hole.profile.layers] == [SoilType.UNKNOWN, SoilType.CLAY]


def test_bad_kind_in_mapping_refused():
    with pytest.raises(AGS4GeolError, match="SoilType"):
        profile_from_ags4_geol(_tables(AGS_TEXT), loca_id="BH01", kinds={"201": "peat"})


@pytest.mark.parametrize("unit", ["ft", "", "mm", "M"])
def test_unit_other_than_metre_refused(unit):
    with pytest.raises(AGS4GeolError, match="GEOL_TOP unit"):
        profile_from_ags4_geol(_tables(_ags(geol_unit=unit)), loca_id="BH01")


def test_bad_unit_fixture_refused():
    with pytest.raises(AGS4GeolError, match="'ft' is not m"):
        profile_from_ags4_geol(_tables(BAD_UNIT_TEXT), loca_id="BH01")


@pytest.mark.parametrize(
    ("rows", "match"),
    [
        (['"DATA","BH01","0.00","4.50","a","1"', '"DATA","BH01","5.00","9.00","b","2"'], "gap at 4.5 m"),
        (['"DATA","BH01","0.00","4.50","a","1"', '"DATA","BH01","4.00","9.00","b","2"'], "overlap at 4.5 m"),
        (['"DATA","BH01","1.00","4.50","a","1"'], "starts at 1.0 m"),
        (['"DATA","BH01","0.00","","a","1"'], "blank"),
        (['"DATA","BH01","0.00","x","a","1"'], "not a number"),
        (['"DATA","BH01","0.00","0.00","a","1"'], "bottom_m must exceed top_m"),
        (['"DATA","BH02","0.00","3.00","a","1"'], "BH01 has no GEOL rows"),
    ],
)
def test_strata_that_need_guessing_refused(rows, match):
    with pytest.raises(AGS4GeolError, match=match):
        profile_from_ags4_geol(_tables(_ags(rows=rows)), loca_id="BH01")


def test_missing_group_and_column_refused():
    with pytest.raises(AGS4GeolError, match="GEOL is not"):
        profile_from_ags4_geol({}, loca_id="BH01")
    frame = _tables(AGS_TEXT)["GEOL"].drop(columns=["GEOL_BASE"])
    with pytest.raises(AGS4GeolError, match="no GEOL_BASE column"):
        profile_from_ags4_geol({"GEOL": frame}, loca_id="BH01")


def test_error_is_an_ags4_reading_error():
    assert issubclass(AGS4GeolError, AGS4CPTError)
    assert issubclass(AGS4GeolError, ValueError)


def test_ags4_to_profile_to_yaml_keeps_depths():
    hole = profile_from_ags4_geol(_tables(AGS_TEXT), loca_id="BH01", kinds={"101": SoilType.SAND})
    again = load_soil_profile(dump_soil_profile(hole.profile))
    assert again == hole.profile
    assert [(layer.kind, layer.top_m, layer.bottom_m) for layer in again.layers] == [
        (SoilType.SAND, 0.0, 4.5), (SoilType.UNKNOWN, 4.5, 12.0)]


def test_read_ags4_file_with_python_ags4(tmp_path):
    pytest.importorskip("python_ags4")
    path = tmp_path / "synthetic.ags"
    path.write_bytes(AGS_TEXT.encode("ascii"))
    hole = read_ags4_geol(path, loca_id="BH01")
    assert [(layer.top_m, layer.bottom_m) for layer in hole.profile.layers] == [(0.0, 4.5), (4.5, 12.0)]
    bad = tmp_path / "bad.ags"
    bad.write_bytes(BAD_UNIT_TEXT.encode("ascii"))
    with pytest.raises(AGS4GeolError, match="GEOL_TOP unit"):
        read_ags4_geol(bad, loca_id="BH01")


def test_read_without_python_ags4_names_the_optional_package(monkeypatch, tmp_path):
    monkeypatch.setitem(__import__("sys").modules, "python_ags4", None)
    with pytest.raises(ImportError, match="python-ags4"):
        read_ags4_geol(tmp_path / "x.ags", loca_id="BH01")
