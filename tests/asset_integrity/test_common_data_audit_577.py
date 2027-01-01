"""Hand checks for synthetic load, damage and survey records."""

import json
import os
import stat
from contextlib import nullcontext
from io import BytesIO, StringIO
from tempfile import NamedTemporaryFile, SpooledTemporaryFile
from zipfile import ZipFile

import numpy as np
import pandas as pd
import pytest
import xlsxwriter

from digitalmodel.asset_integrity.common import DataFrame_To_xlsx as writers
from digitalmodel.asset_integrity.common.data import ReadData, SaveData, Transform, TransformData


@pytest.mark.parametrize("api", [writers, SaveData()])
def test_sheet_case_change_replaces_the_reading(tmp_path, api):
    path = tmp_path / "survey.xlsx"
    pd.DataFrame({"kN": [10]}).to_excel(path, sheet_name="UT")
    api.DataFrame_To_xlsx_openpyxl(
        pd.DataFrame({"kN": [20]}), dict(FileName=path, SheetName="ut")
    )
    sheets = pd.read_excel(path, sheet_name=None)
    assert list(sheets) == ["UT"]
    assert sheets["UT"]["kN"].tolist() == [20]


@pytest.mark.parametrize("api", [writers, SaveData()])
@pytest.mark.parametrize("engine", ["xlsxwriter", "openpyxl"])
@pytest.mark.parametrize("missing, name", [(True, "UT"), (False, None), (False, "")])
def test_invalid_single_sheet_preserves_prior_survey(tmp_path, api, engine, missing, name):
    path = tmp_path / "survey.xlsx"
    frame = pd.DataFrame({"kN": [10]})
    frame.to_excel(path, sheet_name="UT")
    before = path.read_bytes()
    with pytest.raises(ValueError, match="df|SheetName"):
        getattr(api, "DataFrame_To_xlsx_" + engine)(
            None if missing else frame, dict(FileName=path, SheetName=name)
        )
    assert path.read_bytes() == before


@pytest.mark.parametrize(
    "selection",
    [{}, {"start_line": 2}, {"lines_from_end": 0}, {"start_line": 2, "end_line": None}],
)
def test_peak_line_selects_the_peak_in_the_original_file(tmp_path, selection):
    path = tmp_path / "load.out"
    path.write_text("mean 10\npeak 20\n")
    reader = ReadData()
    line = reader.from_ascii_file_get_line_number_containing_keywords(
        dict(io=path, line=dict(key_words=["peak"] if selection else "peak"), **selection)
    )
    assert line == 2
    field = dict(column=2, delimiter=" ", data_type="float")
    assert reader.from_ascii_file_get_value(
        dict(io=path, start_line=line, end_line=None, filter=field)
    ) == 20


@pytest.mark.parametrize("keys", [[""], [None], None])
def test_empty_search_cannot_match_a_measurement(keys):
    with pytest.raises(ValueError, match="key_words"):
        ReadData().get_array_rows_containing_keywords(["mean 10", "peak 20"], keys)


@pytest.mark.parametrize(
    "scale, shift", [(False, 1), (1, False), (1, -2), (1, 1), (1, None), (np.nan, 0)]
)
def test_transformed_line_must_be_a_valid_position(tmp_path, scale, shift):
    path = tmp_path / "load.out"
    path.write_text("mean 10\npeak 20\n")
    line = dict(key_words=["peak"], transform=dict(scale=scale, shift=shift))
    with pytest.raises(ValueError, match="line|scale|shift"):
        ReadData().from_ascii_file_get_line_number_containing_keywords(dict(io=path, line=line))


def test_zero_dimensional_gain_does_not_wrap_the_count():
    cfg = dict(data=2**62, scale=np.array(2), shift=0)
    assert TransformData().linear(cfg)["data"] == 2**63


@pytest.mark.parametrize("export", ["dataframe_to_json", "dataframe_to_dict"])
@pytest.mark.parametrize("orient", ["split", "table", "values", "index", "columns", None])
def test_damage_survives_each_layout(export, orient):
    # D = n/N = 12 / 10**16. A second row and column check alignment.
    frame = pd.DataFrame({"cycles": [12, 24], "damage": [1.2e-15, 2.4e-15]})
    result = getattr(Transform(), export)(frame, dict(orient=orient, index=False))
    if isinstance(result, str):
        result = json.loads(result)
    if orient in ("columns", None):
        damage = list(result["damage"].values())
    elif orient == "index":
        damage = [row["damage"] for row in result.values()]
    elif orient == "table":
        damage = [row["damage"] for row in result["data"]]
        assert [row["index"] for row in result["data"]] == [0, 1]
    else:
        damage = [row[1] for row in (result["data"] if orient == "split" else result)]
    assert damage == [1.2e-15, 2.4e-15]


@pytest.mark.parametrize("export", ["dataframe_to_json", "dataframe_to_dict"])
def test_two_load_columns_cannot_share_one_json_key(export):
    frame = pd.DataFrame([[20, 10]], columns=[1, "1"])
    with pytest.raises(ValueError, match="key"):
        getattr(Transform(), export)(frame, dict(index=False))


def test_absent_table_cannot_generate_sample_results():
    with pytest.raises(ValueError, match="df"):
        Transform().dataframe_to_html(None)


def _project(lon, xy):
    gis = dict(
        zone=31,
        long_lat_to_northing_easting=dict(flag=not xy, Longitude="lon", Latitude="lat"),
        long_lat_to_x_y=dict(flag=xy, Longitude="lon", Latitude="lat"),
    )
    frame = pd.DataFrame(dict(lon=[lon], lat=[0]))
    return Transform().get_gis_converted_df_superseded(dict(gis=gis), frame)


def test_extended_grid_matches_proj():
    # PROJ 9.3.0, WGS84 transverse Mercator, central meridian 3 E, k0=0.9996,
    # false easting 500000 m. This extrapolation tests grid arithmetic only.
    frame = _project(63, True)
    assert frame.loc[0, ["x", "y"]].tolist() == pytest.approx([8919730.234, 0], abs=0.001)


def test_native_pyproj_round_trips_zone_31_latitude_limits():
    from pyproj import network

    # Exercise the compiled _network query without changing the user's setting.
    assert isinstance(network.is_network_enabled(), bool)
    convert = Transform().get_gis_converted_df_superseded
    forward = dict(
        zone=31,
        long_lat_to_northing_easting=dict(flag=True, Longitude="lon", Latitude="lat"),
        long_lat_to_x_y=dict(flag=False),
    )
    frame = pd.DataFrame(dict(lon=[3, 3], lat=[-80, 84]))
    grid = convert(dict(gis=forward), frame)
    # WGS84 meridian distances from the equator times 0.9996. This mixed
    # survey uses one northern grid, so the southern northing is negative.
    assert grid["Easting"].tolist() == pytest.approx([500000, 500000], abs=0.001)
    assert grid["Northing"].tolist() == pytest.approx([-8881585.816, 9328093.831], abs=0.001)

    # Use the unrounded metres so rounding cannot move either limit outside UTM.
    inverse = dict(
        zone=31,
        long_lat_to_northing_easting=dict(flag=False),
        long_lat_to_x_y=dict(flag=False),
        northing_easting_to_long_lat=dict(flag=True, Easting="Easting", Northing="Northing"),
    )
    back = convert(dict(gis=inverse), grid)
    assert back["Longitude"].tolist() == pytest.approx([3, 3], abs=1e-10)
    assert back["Latitude"].tolist() == pytest.approx([-80, 84], abs=1e-10)


@pytest.mark.parametrize("xy", [True, False])
def test_projection_singularity_has_no_finite_grid_reading(xy):
    # 93 E is 90 degrees from the zone 31 central meridian at the equator.
    with pytest.raises(ValueError, match="zone"):
        _project(93, xy)


def test_inverse_cannot_return_a_polar_utm_latitude():
    gis = dict(
        zone=31,
        long_lat_to_northing_easting=dict(flag=False),
        long_lat_to_x_y=dict(flag=False),
        northing_easting_to_long_lat=dict(flag=True, Easting="E", Northing="N"),
    )
    # EPSG:32631 ends at 84 N, northing 9328093.831 m on the central meridian.
    frame = pd.DataFrame(dict(E=[500000], N=[10000000]))
    with pytest.raises(ValueError, match="Latitude"):
        Transform().get_gis_converted_df_superseded(dict(gis=gis), frame)


def _populated_survey(path):
    pd.DataFrame({"kN": [10]}).to_excel(path, sheet_name="UT")
    return path.read_bytes()


@pytest.mark.parametrize("api", [writers, SaveData()])
@pytest.mark.parametrize("engine", ["xlsxwriter", "openpyxl"])
@pytest.mark.parametrize(
    "table",
    [
        pd.DataFrame(columns=["kN"]),
        pd.DataFrame({"kN": [np.nan, None]}),
        pd.DataFrame({"kN": pd.Series([pd.NA], dtype="Int32")}),
        pd.Series([], dtype="float64"),
        pd.read_csv(
            StringIO('kN\n""\n'), dtype=str, keep_default_na=False, index_col=False
        ),
        pd.Series([""], dtype="string"),
        pd.DataFrame({"kN": [None, ""]}),
    ],
    ids=[
        "no-rows", "all-nan", "all-na-int32", "empty-series",
        "blank-csv", "blank-series", "blank-and-null",
    ],
)
def test_empty_survey_cannot_replace_readings(tmp_path, api, engine, table):
    path = tmp_path / "survey.xlsx"
    before = _populated_survey(path)
    with pytest.raises(ValueError, match="reading"):
        getattr(api, "DataFrame_To_xlsx_" + engine)(
            table, dict(FileName=path, SheetName="ut")
        )
    assert path.read_bytes() == before
    assert list(tmp_path.iterdir()) == [path]


@pytest.mark.parametrize("api", [writers, SaveData()])
@pytest.mark.parametrize("engine", ["xlsxwriter", "openpyxl"])
@pytest.mark.parametrize("values", [[np.int32(0)], ["0"], ["7", "", "9"]])
def test_zero_and_partial_surveys_keep_their_cells(tmp_path, api, engine, values):
    path = tmp_path / "survey.xlsx"
    frame = pd.DataFrame({"kN": values, "missing": np.nan})
    getattr(api, "DataFrame_To_xlsx_" + engine)(
        frame, dict(FileName=path, SheetName="UT")
    )
    back = pd.read_excel(path, index_col=0, dtype=object, keep_default_na=False)
    assert back["kN"].tolist() == values
    assert back["missing"].tolist() == [""] * len(values)


@pytest.mark.parametrize("api", [writers, SaveData()])
@pytest.mark.parametrize("engine", ["xlsxwriter", "openpyxl"])
@pytest.mark.parametrize(
    "name",
    ["UT/2026", "UT:A", "UT[1]", "U*T", "UT?", "U\\T", "'UT", "UT'", "U" * 32,
     True, np.int32(1), np.timedelta64(1, "D"), 1.5,
     "History", "history", "hIsToRy", "U\x01T", "U\ufffeT", "U\ud800T"],
)
def test_excel_illegal_title_preserves_workbook(tmp_path, api, engine, name):
    path = tmp_path / "survey.xlsx"
    before = _populated_survey(path)
    with pytest.raises(ValueError, match="SheetName"):
        getattr(api, "DataFrame_To_xlsx_" + engine)(
            pd.DataFrame({"kN": [20]}), dict(FileName=path, SheetName=name)
        )
    assert path.read_bytes() == before
    assert list(tmp_path.iterdir()) == [path]


@pytest.mark.parametrize("engine", ["xlsxwriter", "openpyxl"])
def test_longest_legal_title_and_partial_table_are_written(tmp_path, engine):
    path = tmp_path / "survey.xlsx"
    _populated_survey(path)
    title = "U" * 31
    getattr(writers, "DataFrame_To_xlsx_" + engine)(
        pd.DataFrame({"kN": [np.int32(20), np.nan]}), dict(FileName=path, SheetName=title)
    )
    sheets = pd.read_excel(path, sheet_name=None, index_col=0)
    assert sheets[title]["kN"].tolist()[0] == 20
    assert list(tmp_path.iterdir()) == [path]


@pytest.mark.parametrize("engine", ["xlsxwriter", "openpyxl"])
def test_writer_failure_after_opening_leaves_workbook(tmp_path, monkeypatch, engine):
    # A late failure (here at close) must not reach the destination.
    path = tmp_path / "survey.xlsx"
    before = _populated_survey(path)

    handles = []

    def broken_close(self):
        handles.append(self._handles.handle)
        raise OSError("disk full")

    monkeypatch.setattr(pd.io.excel._util.get_writer(engine), "_save", broken_close)
    with pytest.raises(OSError, match="disk full"):
        getattr(writers, "DataFrame_To_xlsx_" + engine)(
            pd.DataFrame({"kN": [20]}), dict(FileName=path, SheetName="UT")
        )
    # Windows cannot unlink a workbook while the failed writer still holds it.
    assert handles[0].closed
    assert path.read_bytes() == before
    assert list(tmp_path.iterdir()) == [path]


@pytest.mark.skipif(os.name != "posix", reason="POSIX file modes and symlinks")
@pytest.mark.parametrize("engine", ["xlsxwriter", "openpyxl"])
def test_replacement_keeps_link_and_workbook_permissions(tmp_path, engine):
    path = tmp_path / "survey.xlsx"
    _populated_survey(path)
    path.chmod(0o600)
    link = tmp_path / "latest.xlsx"
    link.symlink_to(path.name)
    getattr(writers, "DataFrame_To_xlsx_" + engine)(
        pd.DataFrame({"kN": [20]}), dict(FileName=link, SheetName="UT")
    )
    assert link.is_symlink()
    assert stat.S_IMODE(path.stat().st_mode) == 0o600
    assert pd.read_excel(path)["kN"].tolist() == [20]


@pytest.mark.parametrize("engine", ["xlsxwriter", "openpyxl"])
def test_stream_staging_does_not_bypass_workbook_extension(tmp_path, engine):
    path = tmp_path / "survey.txt"
    path.write_bytes(b"original survey")
    with pytest.raises(ValueError, match="extension"):
        getattr(writers, "DataFrame_To_xlsx_" + engine)(
            pd.DataFrame({"kN": [20]}), dict(FileName=path, SheetName="UT")
        )
    assert path.read_bytes() == b"original survey"


@pytest.mark.parametrize("api", [writers, SaveData()])
@pytest.mark.parametrize("engine", ["xlsxwriter", "openpyxl"])
@pytest.mark.parametrize("memory", [False, True], ids=["file", "bytesio"])
def test_populated_stream_is_untouched(tmp_path, api, engine, memory):
    path = tmp_path / "survey.xlsx"
    with pd.ExcelWriter(path, engine="openpyxl") as writer:
        pd.DataFrame({"kN": [10]}).to_excel(writer, sheet_name="UT")
        pd.DataFrame({"kN": [70]}).to_excel(writer, sheet_name="Control")
    before = path.read_bytes()
    with BytesIO(before) if memory else path.open("r+b") as stream:
        with pytest.raises(ValueError, match="FileName"):
            getattr(api, "DataFrame_To_xlsx_" + engine)(
                pd.DataFrame({"kN": [20]}), dict(FileName=stream, SheetName="ut")
            )
        assert stream.tell() == 0
        assert stream.read() == before


@pytest.mark.parametrize(
    "data",
    [True, np.bool_(False), np.ma.masked, np.nan, None, np.timedelta64(1, "D"),
     np.datetime64("2026-01-01"), 1j, "survey.xlsx", np.int32(1)],
)
def test_writer_requires_destination_mapping(data):
    with pytest.raises(ValueError, match="data"):
        writers.DataFrame_To_xlsx_openpyxl(pd.Series([np.int32(7)]), data)


@pytest.mark.parametrize("engine", ["xlsxwriter", "openpyxl"])
@pytest.mark.parametrize("memory", [False, True], ids=["file", "bytesio"])
def test_empty_stream_keeps_partial_readings(tmp_path, engine, memory):
    frame = pd.DataFrame({
        "kN": pd.Series([np.int32(7), pd.NA, np.int32(9)], dtype="Int32"),
        "missing": [np.nan] * 3,
    })
    with BytesIO() if memory else (tmp_path / "survey.xlsx").open("w+b") as stream:
        getattr(writers, "DataFrame_To_xlsx_" + engine)(
            frame, dict(FileName=stream, SheetName="UT")
        )
        back = pd.read_excel(stream, sheet_name="UT", index_col=0)
        pd.testing.assert_frame_equal(back, frame, check_dtype=False)


@pytest.mark.parametrize("api", [writers, SaveData()])
@pytest.mark.parametrize("engine", ["xlsxwriter", "openpyxl"])
@pytest.mark.parametrize("mode", ["ab", "a+b"])
def test_empty_append_stream_round_trip(tmp_path, api, engine, mode):
    path = tmp_path / "survey.xlsx"
    frame = pd.DataFrame({"kN": [np.int32(20)], "missing": [np.nan]})
    with path.open(mode) as stream:
        getattr(api, "DataFrame_To_xlsx_" + engine)(
            frame, dict(FileName=stream, SheetName="UT")
        )
        assert not stream.closed

    back = pd.read_excel(path, sheet_name="UT", index_col=0)
    pd.testing.assert_frame_equal(back, frame, check_dtype=False)


@pytest.mark.parametrize("engine", ["xlsxwriter", "openpyxl"])
def test_short_stream_write_cannot_report_success(engine):
    class ShortWriter(BytesIO):
        def write(self, data):
            return super().write(data[:-1])

    with ShortWriter() as stream:
        with pytest.raises(ValueError, match="FileName"):
            getattr(writers, "DataFrame_To_xlsx_" + engine)(
                pd.Series([20]), dict(FileName=stream, SheetName="UT")
            )
        assert not stream.closed


@pytest.mark.parametrize("api", [writers, SaveData()])
@pytest.mark.parametrize("engine", ["xlsxwriter", "openpyxl"])
@pytest.mark.parametrize(
    "factory, rollover",
    [
        (NamedTemporaryFile, False),
        (SpooledTemporaryFile, False),
        (SpooledTemporaryFile, True),
    ],
    ids=["named", "spooled", "rolled"],
)
def test_temporary_stream_round_trip(api, engine, factory, rollover):
    frame = pd.DataFrame({"kN": [np.int32(20)], "missing": [np.nan]})
    write = getattr(api, "DataFrame_To_xlsx_" + engine)
    with factory(mode="w+b", suffix=".xlsx") as stream:
        if rollover:
            stream.rollover()
        destination = dict(FileName=stream, SheetName="UT")
        write(frame, destination)
        assert not stream.closed
        back = pd.read_excel(stream, sheet_name="UT", index_col=0)
        pd.testing.assert_frame_equal(back, frame, check_dtype=False)

        stream.seek(0)
        before = stream.read()
        stream.seek(0)
        with pytest.raises(ValueError, match="empty stream"):
            write(frame, destination)
        assert stream.tell() == 0
        assert stream.read() == before


@pytest.mark.parametrize("factory", [NamedTemporaryFile, SpooledTemporaryFile])
def test_temporary_text_stream_rejected(factory):
    with factory(mode="w+", suffix=".xlsx") as stream:
        with pytest.raises(ValueError, match="binary"):
            writers.DataFrame_To_xlsx_openpyxl(
                pd.Series([20]), dict(FileName=stream, SheetName="UT")
            )
        assert stream.tell() == 0
        assert stream.read() == ""


@pytest.mark.parametrize("api", [writers, SaveData()])
@pytest.mark.parametrize("engine", ["xlsxwriter", "openpyxl"])
def test_macro_workbook_is_untouched(tmp_path, api, engine):
    path = tmp_path / "survey.xlsm"
    payload = b"synthetic project"
    with xlsxwriter.Workbook(path) as workbook:
        workbook.add_vba_project(BytesIO(payload), is_stream=True)
        workbook.add_worksheet("UT").write("A1", 10)
        workbook.add_worksheet("Control").write("A1", 70)
    before = path.read_bytes()
    with pytest.raises(ValueError, match="extension"):
        getattr(api, "DataFrame_To_xlsx_" + engine)(
            pd.DataFrame({"kN": [20]}), dict(FileName=path, SheetName="ut")
        )
    assert path.read_bytes() == before
    with ZipFile(path) as archive:
        assert archive.read("xl/vbaProject.bin") == payload
        assert b"application/vnd.ms-excel.sheet.macroEnabled.main+xml" in archive.read(
            "[Content_Types].xml"
        )


@pytest.mark.parametrize("engine", ["xlsxwriter", "openpyxl"])
@pytest.mark.parametrize("handle", [False, True], ids=["path", "file"])
def test_no_new_macro_workbook(tmp_path, engine, handle):
    path = tmp_path / "survey.XLSM"
    with path.open("w+b") if handle else nullcontext(path) as target:
        with pytest.raises(ValueError, match="extension"):
            getattr(writers, "DataFrame_To_xlsx_" + engine)(
                pd.DataFrame({"kN": [20]}), dict(FileName=target, SheetName="UT")
            )
    assert path.read_bytes() == b"" if handle else not path.exists()


@pytest.mark.parametrize("engine", ["xlsxwriter", "openpyxl"])
def test_read_only_workbook_is_not_replaced(tmp_path, engine):
    path = tmp_path / "survey.xlsx"
    before = _populated_survey(path)
    path.chmod(stat.S_IREAD)
    try:
        if os.access(path, os.W_OK):
            pytest.skip("current user can write read-only files")
        with pytest.raises(PermissionError):
            getattr(writers, "DataFrame_To_xlsx_" + engine)(
                pd.DataFrame({"kN": [20]}), dict(FileName=path, SheetName="UT")
            )
        assert path.read_bytes() == before
        assert list(tmp_path.iterdir()) == [path]
    finally:
        path.chmod(stat.S_IREAD | stat.S_IWRITE)
