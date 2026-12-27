"""Synthetic measurements with hand checks for the asset integrity data helpers."""

import datetime
import json

import numpy as np
import pandas as pd
import pytest

from digitalmodel.asset_integrity.common import DataFrame_To_Image, DataFrame_To_xlsx
from digitalmodel.asset_integrity.common.data import (
    FromString,
    ReadData,
    SaveData,
    Transform,
    TransformData,
    transform_df_datetime_to_str,
)


@pytest.mark.parametrize("text, expected", [("-0 1/2", -0.5), (" 3  1/4 ", 3.25)])
def test_mixed_fraction_sign_applies_to_the_sum(text, expected):
    assert FromString().convert_fraction_to_float(text) == expected


@pytest.mark.parametrize(
    "value", [True, None, "1/0", "nan", "1/inf", "1 1/-2", "2 -1/2"]
)
def test_invalid_dimension_is_not_a_fraction(value):
    with pytest.raises(ValueError, match="frac_str"):
        FromString().convert_fraction_to_float(value)


@pytest.mark.parametrize(
    "field, value",
    [
        ("data", [3, True]),
        ("data", None),
        ("data", "3"),
        ("data", np.nan),
        ("scale", True),
        ("shift", False),
        ("scale", np.inf),
        ("data", 1e308),
    ],
)
def test_invalid_linear_reading_or_coefficient(field, value):
    cfg = dict(data=2, scale=2, shift=3)
    cfg[field] = value
    with pytest.raises(ValueError, match=field):
        TransformData().linear(cfg)


def test_linear_count_does_not_wrap():
    cfg = dict(data=np.int64(2**62), scale=2, shift=0)
    assert TransformData().linear(cfg)["data"] == 2**63


def test_single_ascii_record_keeps_digits_together(tmp_path):
    path = tmp_path / "load.out"
    path.write_text("123")
    reader = ReadData()
    cfg = dict(io=path, end_line=None, DataFrame=False, delimiter="space")
    assert reader.from_ascii_file_get_structured_data_delimited_white_space(cfg) == [
        [123]
    ]
    path.write_text("97 2001\n")
    cfg.update(DataFrame=True, columns=["station", "cycles"])
    frame = reader.from_ascii_file_get_structured_data_delimited_white_space(cfg)
    assert frame.values.tolist() == [[97, 2001]]


def test_single_ascii_value_without_line_selector(tmp_path):
    path = tmp_path / "frequency.out"
    path.write_text("0.017300(Hz)\n")
    cfg = dict(io=path, filter=dict(column=1, delimiter="(", data_type="float"))
    assert ReadData().from_ascii_file_get_value(cfg) == 0.0173


@pytest.mark.parametrize("text", ["", "12 34\n45", "12\n45 90", "12 nan", "12 inf"])
def test_missing_or_extra_measurements_cannot_shift_a_column(tmp_path, text):
    path = tmp_path / "measurements.out"
    path.write_text(text)
    cfg = dict(io=path, DataFrame=False, delimiter="space")
    with pytest.raises(ValueError):
        ReadData().from_ascii_file_get_structured_data_delimited_white_space(cfg)


@pytest.mark.parametrize(
    "selection",
    [
        dict(start_line=0),
        dict(start_line=4),
        dict(start_line=True),
        dict(start_line=1, end_line=-1),
        dict(lines_from_end=3),
    ],
)
def test_invalid_position_cannot_select_an_unrelated_reading(tmp_path, selection):
    path = tmp_path / "load.out"
    path.write_text("12\n24\n36")
    cfg = dict(io=path, end_line=None)
    cfg.update(selection)
    with pytest.raises(ValueError, match="line"):
        ReadData().from_ascii_file_get_lines_as_string_arrays(cfg)


def test_missing_keyword_cannot_define_a_row_offset(tmp_path):
    path = tmp_path / "load.out"
    path.write_text("load 12\n")
    line = dict(key_words=["peak"], transform=dict(scale=1, shift=0))
    with pytest.raises(ValueError, match="key_words"):
        ReadData().from_ascii_file_get_line_number_containing_keywords(
            dict(io=path, line=line)
        )


@pytest.mark.parametrize("column", [0, -1, True, 3, None])
def test_invalid_one_based_column(column):
    cfg = dict(text="97 2001", column=column, delimiter=" ", data_type="float")
    with pytest.raises(ValueError, match="column"):
        FromString().get_value_by_delimiter(cfg)


@pytest.mark.parametrize("text", ["NaN", "inf"])
def test_nonfinite_number_in_delimited_field(text):
    cfg = dict(text=text, column=1, delimiter=" ", data_type="float")
    with pytest.raises(ValueError, match="column"):
        FromString().get_value_by_delimiter(cfg)


@pytest.mark.parametrize(
    "writer",
    [
        DataFrame_To_xlsx.DataFrameArray_To_xlsx_openpyxl,
        SaveData().DataFrameArray_To_xlsx_openpyxl,
    ],
)
@pytest.mark.parametrize("names", [[], ["UT"], ["UT", "UT"]])
def test_invalid_sheet_mapping_leaves_previous_results_intact(tmp_path, writer, names):
    path = tmp_path / "survey.xlsx"
    frames = [pd.DataFrame({"mm": [2, 5]}), pd.DataFrame({"mm": [10]})]
    frames[0].to_excel(path)
    before = path.read_bytes()
    with pytest.raises(ValueError, match="SheetNames|dfArray"):
        writer(frames if names else [], dict(FileName=path, SheetNames=names))
    assert path.read_bytes() == before


@pytest.mark.parametrize(
    "render", [SaveData().render_df_table, DataFrame_To_Image.render_df_table]
)
@pytest.mark.parametrize("table", [None, pd.DataFrame(columns=["mm"])])
def test_empty_measurement_table(render, table):
    with pytest.raises(ValueError, match="data"):
        render(table)


@pytest.mark.parametrize("export", ["dataframe_to_dict", "dataframe_to_json"])
def test_damage_per_cycle_survives_export(export):
    # D = n/N = 12 / 10**12. Default absolute decimal rounding erased all 12 cycles.
    frame = pd.DataFrame(
        {
            "damage": [1.2e-11, 1.2e-10, 1.2e-15],
            "date": [pd.Timestamp("1970-01-01"), None, None],
        }
    )
    result = getattr(Transform(), export)(frame)
    records = json.loads(result) if isinstance(result, str) else result
    assert records[0]["date"] == 0
    assert [row["damage"] for row in records] == [1.2e-11, 1.2e-10, 1.2e-15]


def test_boolean_is_not_a_coordinate():
    df = pd.DataFrame(dict(lat=[True, 0, 0], lon=[3, False, 3]))
    cfg = dict(Latitude="lat", Longitude="lon", label="P")
    result = Transform().gis_deg_to_distance(df, cfg)
    assert result.loc[:1, ["P_x", "P_y", "P_zone", "P_ut"]].isna().all().all()
    # UTM zone 31 central meridian at the equator, in metres.
    assert result.loc[2, ["P_x", "P_y", "P_zone"]].tolist() == [500000, 0, 31]


def test_inverse_projection_uses_the_selected_columns():
    gis = dict(
        zone=31,
        long_lat_to_northing_easting=dict(flag=False, Easting="x", Northing="y"),
        long_lat_to_x_y=dict(flag=False),
        northing_easting_to_long_lat=dict(flag=True, Easting="E", Northing="N"),
    )
    df = pd.DataFrame(dict(x=[500000], y=[110530.1588], E=[500000], N=[0]))
    result = Transform().get_gis_converted_df_superseded(dict(gis=gis), df)
    # At 500 km false easting and zero northing, longitude = 6*31 - 183, latitude = 0.
    assert result.loc[0, ["Longitude", "Latitude"]].tolist() == pytest.approx([3, 0])


def test_forward_projection_takes_latitude_first():
    gis = dict(
        zone=31,
        long_lat_to_northing_easting=dict(flag=False),
        long_lat_to_x_y=dict(flag=True, Longitude="lon", Latitude="lat"),
    )
    df = pd.DataFrame(dict(lon=[3], lat=[0]))
    result = Transform().get_gis_converted_df_superseded(dict(gis=gis), df)
    assert result.loc[0, ["x", "y"]].tolist() == pytest.approx([500000, 0])


@pytest.mark.parametrize(
    "zone, eastings, northings",
    [
        (15, [794059.507, 796027.476], [3100806.648, 3100855.069]),
        (16, [203972.524, 205940.493], [3100855.069, 3100806.648]),
    ],
)
def test_xy_uses_configured_zone_across_90w(zone, eastings, northings):
    # PROJ 9.3.0, EPSG:4326 to EPSG:32615 or 32616, in metres.
    gis = dict(
        zone=zone,
        long_lat_to_northing_easting=dict(flag=False),
        long_lat_to_x_y=dict(flag=True, Longitude="lon", Latitude="lat"),
    )
    df = pd.DataFrame(dict(lon=[-90.01, -89.99], lat=[28, 28]))
    result = Transform().get_gis_converted_df_superseded(dict(gis=gis), df)
    assert result["x"].tolist() == pytest.approx(eastings, abs=0.001)
    assert result["y"].tolist() == pytest.approx(northings, abs=0.001)


def test_missing_inspection_date_stays_missing():
    df = pd.DataFrame({"inspection": [datetime.datetime(2024, 2, 29), None]})
    result = transform_df_datetime_to_str(df)
    assert result.inspection[0] == "2024-02-29 00:00:00"
    assert pd.isna(result.inspection[1])


@pytest.mark.parametrize("value", [True, 85.0])
def test_utm_projection_refuses_invalid_latitude(value):
    gis = dict(
        zone=31,
        long_lat_to_northing_easting=dict(flag=True, Latitude="lat", Longitude="lon"),
    )
    df = pd.DataFrame(dict(lat=[value], lon=[3]))
    with pytest.raises(ValueError, match="Latitude"):
        Transform().get_gis_converted_df_superseded(dict(gis=gis), df)


def test_inverse_projection_refuses_boolean_distance():
    gis = dict(
        zone=31,
        long_lat_to_northing_easting=dict(flag=False, Easting="E", Northing="N"),
        long_lat_to_x_y=dict(flag=False),
        northing_easting_to_long_lat=dict(flag=True, Easting="E", Northing="N"),
    )
    with pytest.raises(ValueError, match="Northing"):
        Transform().get_gis_converted_df_superseded(
            dict(gis=gis), pd.DataFrame(dict(E=[500000], N=[True]))
        )


@pytest.mark.parametrize(
    "writer",
    [
        DataFrame_To_xlsx.DataFrameArray_To_xlsx_openpyxl,
        SaveData().DataFrameArray_To_xlsx_openpyxl,
    ],
)
def test_missing_survey_cannot_truncate_workbook(tmp_path, writer):
    path = tmp_path / "survey.xlsx"
    pd.DataFrame({"mm": [2, 5]}).to_excel(path)
    before = path.read_bytes()
    with pytest.raises(ValueError, match="dfArray"):
        writer([None], dict(FileName=path, SheetNames=["UT"]))
    assert path.read_bytes() == before


def _xy_survey(zone, lat, lon):
    gis = dict(
        zone=zone,
        long_lat_to_northing_easting=dict(flag=False),
        long_lat_to_x_y=dict(flag=True, Longitude="lon", Latitude="lat"),
    )
    df = pd.DataFrame(dict(lon=lon, lat=lat))
    return Transform().get_gis_converted_df_superseded(dict(gis=gis), df)


def test_xy_survey_across_6e_stays_in_zone_31():
    # PROJ, zone 31 WGS84: x = 832864.275 m and 835092.849 m, so 2228.574 m apart.
    # Per-point zones gave 167135.725 m for 6.01 E, an apparent 665728.550 m gap.
    result = _xy_survey(31, [0, 0], [5.99, 6.01])
    assert result["x"].tolist() == pytest.approx([832864.275, 835092.849], abs=0.001)
    assert result["x"][1] - result["x"][0] == pytest.approx(2228.574, abs=0.001)


@pytest.mark.parametrize("zone, meridian", [(31, 3), (32, 9)])
def test_xy_survey_across_the_equator_keeps_one_false_northing(zone, meridian):
    # PROJ (WGS84 UTM north) gives ±1105.300 m at ±0.01° on either central meridian.
    result = _xy_survey(zone, [-0.01, 0.01], [meridian, meridian])
    assert result["y"].tolist() == pytest.approx([-1105.300, 1105.300], abs=0.001)


def test_xy_survey_in_the_south_keeps_the_southern_false_northing():
    # 10,000,000 m - 1105.300 m for both points, as the per-point zones gave.
    result = _xy_survey(31, [-0.01, -0.01], [3, 3])
    assert result["y"].tolist() == pytest.approx([9998894.700] * 2, abs=0.001)


@pytest.mark.parametrize(
    "zone", [True, 0, 61, 31.5, "31", None, np.nan, np.timedelta64(31), np.bool_(True)]
)
def test_xy_survey_refuses_an_invalid_zone(zone):
    with pytest.raises(ValueError, match="zone"):
        _xy_survey(zone, [0], [3])


@pytest.mark.parametrize(
    "lat, lon", [([np.nan], [3]), ([85], [3]), ([0], [181]), ([True], [3]), ([0], [None])]
)
def test_xy_survey_refuses_an_invalid_coordinate(lat, lon):
    with pytest.raises(ValueError, match="itude"):
        _xy_survey(31, lat, lon)


def test_xy_survey_accepts_numpy_integer_zone():
    result = _xy_survey(np.int32(31), [np.int32(0)], [np.int32(3)])
    assert result.loc[0, ["x", "y"]].tolist() == pytest.approx([500000, 0])


def test_linear_transforms_a_structured_dataframe(tmp_path):
    path = tmp_path / "load.out"
    path.write_text("1 2\n3 4\n5 6\n")
    cfg = dict(io=str(path), start_line=1, end_line=3, delimiter="space",
               DataFrame=True, columns=["X", "Y"])
    df = ReadData().from_ascii_file_get_structured_data_delimited_white_space(cfg)
    result = TransformData().linear(dict(data=df, scale=2, shift=3))["data"]
    # 2 * [1..6] + 3
    assert result.values.tolist() == [[5, 7], [9, 11], [13, 15]]
    assert list(result.columns) == ["X", "Y"]


@pytest.mark.parametrize("cell", [np.nan, None, True, "3", pd.Timestamp("2024-02-29")])
def test_linear_refuses_an_invalid_dataframe_cell(cell):
    df = pd.DataFrame({"X": [1, cell]}, dtype=object)
    with pytest.raises(ValueError, match="data"):
        TransformData().linear(dict(data=df, scale=2, shift=3))


def test_linear_dataframe_count_does_not_wrap():
    df = pd.DataFrame({"n": np.array([2**62], dtype=np.int64)})
    result = TransformData().linear(dict(data=df, scale=2, shift=0))["data"]
    assert int(result["n"][0]) == 2**63


@pytest.mark.parametrize("export", ["dataframe_to_dict", "dataframe_to_json"])
@pytest.mark.parametrize(
    "frame",
    [
        pd.DataFrame({"damage": [1.2e-15, "ND"]}),
        pd.DataFrame({pd.Timestamp("2024-02-29"): [1.2e-15, 2.4e-15]}),
        pd.DataFrame({7: np.array([1.2e-15, np.nan], dtype=np.float64)}),
    ],
)
def test_small_damage_survives_any_column_dtype_or_label(export, frame):
    # 15 decimal places round 1.2e-15 to 1e-15, a 16.7% understatement.
    result = getattr(Transform(), export)(frame.copy(), {"index": False})
    records = json.loads(result) if isinstance(result, str) else result
    assert list(records[0].values()) == [1.2e-15]
