"""Bundled ship listing and synthetic six-pair AQWA and OrcaFlex RAO tables."""

from datetime import datetime, timedelta
from pathlib import Path

import numpy as np
import pytest
import yaml

from digitalmodel.marine_ops.marine_analysis import aqwa_enhanced_parser as enhanced
from digitalmodel.marine_ops.marine_analysis import aqwa_reader_fixed as fixed
from digitalmodel.marine_ops.marine_analysis.orcaflex_reader import OrcaFlexFileError, OrcaFlexReader
from digitalmodel.marine_ops.marine_analysis.rao_interpolator import RAOInterpolator
from digitalmodel.marine_ops.marine_analysis.rao_processor import RAOData


HEADER = """R.A.O.S-VARIATION WITH WAVE DIRECTION
PERIOD FREQ DIRECTION X Y Z RX RY RZ
------
(S) (RAD/S) (DEG)
------
"""


def row(surge, heading=0, period=10, heave=1):
    prefix = f"{period:8.3f}{2*np.pi/period:8.3f}" if period else " " * 16
    fields = [surge, 0, 1, 0, heave, 30, 1, 0, 1, 0, 1, 0]
    return prefix + f"{heading:11.3f}" + "".join(f"{v:>9}" for v in fields) + "\n"


def listing(tmp_path, text, parser=None):
    path = tmp_path / "test.lis"
    path.write_text(HEADER + text)
    return (parser or fixed.AQWAReaderFixed()).parse_lis_file(str(path))["raos"]["surge"]["amplitude"]


def test_displacement_boundary(tmp_path):
    text = row(1) + "VEL " + HEADER + row(0.628) + "ACC " + HEADER + row(0.394)
    assert listing(tmp_path, text)[0, 0] == 1


def test_negative_continuation(tmp_path):
    text = row(1, -180) + row(9, -90, None) + row(2, 0, None)
    assert listing(tmp_path, text).max() == 9


def test_fixed_adjacent_columns(tmp_path):
    second = "   5.0001.256637" + row(2, period=5)[16:]
    path = tmp_path / "adjacent.lis"
    path.write_text(HEADER + row(1) + second)
    data = fixed.AQWAReaderFixed().parse_lis_file(path)
    assert data["frequencies"].tolist() == [0.628, 1.256637]
    assert data["raos"]["surge"]["amplitude"].tolist() == [[1], [2]]

    # The continuation belongs to the second block. The first now lacks -90°.
    with pytest.raises(fixed.AQWAFileError, match="Incomplete RAO grid"):
        listing(tmp_path, row(1) + second + row(8, -90, None))
    complete = row(1) + row(9, -90, None) + second + row(8, -90, None)
    assert listing(tmp_path, complete).tolist() == [[9, 1], [8, 2]]


def test_fixed_invalid_record_cannot_inherit_frequency(tmp_path):
    for prefix in ("****************", "     N/A   1.257", "     N/A1.256637", "           1.257",
                   "   5.000        ", "   5.000  -1.257", "   5.000    1_25"):
        with pytest.raises(fixed.AQWAFileError):
            listing(tmp_path, row(1) + prefix + row(2)[16:] + row(8, -90, None))
    with pytest.raises(fixed.AQWAFileError):
        listing(tmp_path, row(1, heave="") + row(2, period=5, heave=""))


def test_fixed_decorated_section_boundary(tmp_path):
    # The ship example ends the table with a page break and this heading.
    boundary = "1\n              * * * * H Y D R O D Y N A M I C   P A R A M E T E R S\n"
    assert listing(tmp_path, row(1) + boundary + row(2)).tolist() == [[1]]


def test_fixed_ship_pages_preserve_operating_limit():
    from digitalmodel.marine_ops.installation.models import CraneTipConfig, InstallationCriteria, Vessel
    from digitalmodel.marine_ops.installation.operability import (
        compute_operability, weather_window_operability,
    )

    path = Path(__file__).parents[3] / "docs/domains/aqwa/examples/03_dat/001_ship_raos/001_SHIP_RAOS.LIS"
    data = fixed.AQWAReaderFixed().parse_lis_file(path)
    assert data["frequencies"].tolist() == [0.100, 0.407, 0.715, 1.022, 1.330, 1.637, 1.945, 2.252]
    assert data["headings"].tolist() == list(range(-180, 181, 45))
    assert data["raos"]["heave"]["amplitude"][2, 6] == 1.2276
    vessel = Vessel("ship", data["frequencies"], data["headings"], data["raos"], CraneTipConfig(0, 0, 0))
    result = compute_operability(vessel, None, InstallationCriteria(), np.array([8], dtype=np.int32), 90)
    # At Hs 3 m, trapezoidal integration gives 1.005989 m/s. On the 0.1 m grid
    # the last step below 3 * 0.5 / 1.005989 = 1.491... m is 1.4 m.
    assert result.hs_limit_m == pytest.approx(1.4)
    assert weather_window_operability(result, [3], [8], [[1]]) == 0


def test_fixed_pages_share_one_grid(tmp_path):
    first = row(1) + row(2, period=5)
    second = row(9, -90) + row(8, -90, period=5)
    assert listing(tmp_path, first + "1\n" + HEADER + second).tolist() == [[9, 1], [8, 2]]
    with pytest.raises(fixed.AQWAFileError, match="Incomplete RAO grid"):
        listing(tmp_path, first + "1\n" + HEADER + row(9, -90))


@pytest.mark.parametrize("first", [
    row(2), row(1, heave="NaN"), row(1, heave="") + row(2, period=5, heave=""), "",
])
def test_fixed_invalid_first_page(tmp_path, first):
    with pytest.raises(fixed.AQWAFileError):
        listing(tmp_path, first + "1\n" + HEADER + row(1))


@pytest.mark.parametrize("other", ["2", "1\n(WITH RESPECT TO ANOTHER POINT)"])
def test_fixed_refuses_distinct_page_titles(tmp_path, other):
    title = "* * H Y D R O D Y N A M I C   P A R A M E T E R S   F O R   S T R U C T U R E   "
    path = tmp_path / "two.lis"
    path.write_text(title + "1\n" + HEADER + row(1) + "1\n" + title + other + "\n" + HEADER + row(2, period=5))
    with pytest.raises(fixed.AQWAFileError):
        fixed.AQWAReaderFixed().parse_lis_file(path)


def test_fixed_separate_result_after_velocity(tmp_path):
    with pytest.raises(fixed.AQWAFileError, match="Multiple"):
        listing(tmp_path, row(1) + "VEL " + HEADER + row(2) + HEADER + row(3, period=5))


def test_broken_frequency(tmp_path):
    text = row(1) + row(2, period=5, heave="*****") + row(8, 90, None)
    with pytest.raises(enhanced.AQWAFileError):
        listing(tmp_path, text, enhanced.AQWAEnhancedParser())


@pytest.mark.parametrize("missing", ["", "*****", "NaN"])
def test_missing_amplitude(tmp_path, missing):
    with pytest.raises(fixed.AQWAFileError):
        listing(tmp_path, row(1, heave=missing))


def test_matrix_needs_six_rows(tmp_path):
    path = tmp_path / "mass.lis"
    matrix = np.diag(np.arange(100, 601, 100))
    for count in (6, 5):
        path.write_text("ADDED MASS AT INFINITE FREQUENCY\n" +
                        "\n".join(" ".join(map(str, r)) for r in matrix[:count]))
        parse = enhanced.AQWAEnhancedParser().extract_added_mass_at_infinite_frequency
        if count == 6:
            assert parse(str(path))["diagonal"]["A66"] == 600
        else:
            with pytest.raises(enhanced.AQWAFileError):
                parse(str(path))


def test_conflicting_rows(tmp_path):
    with pytest.raises(enhanced.AQWAFileError, match="Conflicting"):
        listing(tmp_path, row(1) + row(0.3), enhanced.AQWAEnhancedParser())


def vessel_file(tmp_path, axes, phase=0, *, general=None, **conventions):
    tables = [
        {"RAODirection": heading, "RAOPeriodOrFreq, pairs": [
            [x, 1, 0, 1, 0, 1, phase, 0.02, 0, 0, 0, 0, 0] for x in grid
        ]} for heading, grid in axes.items()
    ]
    vessel = dict(Name="test", Draughts=[dict(DisplacementRAOs=dict(RAOs=tables))], **conventions)
    path = tmp_path / "test.yml"
    model = dict(VesselTypes=[vessel])
    if general is not None:
        model["General"] = general
    path.write_text(yaml.safe_dump(model))
    return OrcaFlexReader().parse_yml_file(str(path))


@pytest.mark.parametrize("field, opposite", [
    ("RollPositiveStarboard", "up"), ("PitchPositiveBow", "up"),
    ("YawPositiveBow", "starboard"), ("SurgePositive", "aft"),
    ("SwayPositive", "starboard"), ("HeavePositive", "down"),
    ("RollPositiveStarboard", None), ("HeavePositive", "unknown"),
])
def test_unsupported_motion_direction(tmp_path, field, opposite):
    conventions = dict(RAOResponseUnits="radians", RAOWaveUnit="amplitude",
                       HeavePositive="up", RollPositiveStarboard="down")
    periods = [20 * np.pi / i for i in range(1, 41)]
    # With y = -40 m, reversing roll changes |1 - 40 * 0.02| to |1 + 40 * 0.02|.
    data = vessel_file(tmp_path, {0: periods}, general={"UnitsSystem": "SI"}, **conventions)
    roll = data["raos"]["roll"]["amplitude"]
    np.testing.assert_allclose(roll, 0.02 * 180 / np.pi)
    conventions[field] = opposite
    with pytest.raises(OrcaFlexFileError, match=field):
        vessel_file(tmp_path, {0: periods}, **conventions)


@pytest.mark.parametrize("units", ["US", "User", None, True, np.nan, "unknown"])
def test_unsupported_length_basis(tmp_path, units):
    for angles in ("radians", "degrees"):
        with pytest.raises(OrcaFlexFileError, match="UnitsSystem"):
            vessel_file(tmp_path, {0: [20 * np.pi / i for i in range(1, 41)]},
                        general={"UnitsSystem": units}, RAOResponseUnits=angles,
                        RAOWaveUnit="amplitude", HeavePositive="up", RollPositiveStarboard="down")


def test_units_in_separate_yaml_document(tmp_path):
    vessel_file(tmp_path, {0: [10]}, RAOResponseUnits="radians")
    path = tmp_path / "test.yml"
    path.write_text("General:\n  UnitsSystem: US\n---\n" + path.read_text())
    with pytest.raises(OrcaFlexFileError, match="UnitsSystem"):
        OrcaFlexReader().parse_yml_file(path)


def test_rao_values_checked_before_conversion(tmp_path, monkeypatch):
    # Exercise typed inputs at the loader boundary, before NumPy can coerce them.
    vessel_file(tmp_path, {0: [10, 5]}, RAOResponseUnits="radians")
    path = tmp_path / "test.yml"
    model = yaml.safe_load(path.read_text())
    table = model["VesselTypes"][0]["Draughts"][0]["DisplacementRAOs"]["RAOs"][0]
    rows = table["RAOPeriodOrFreq, pairs"]
    monkeypatch.setattr(yaml, "safe_load_all", lambda stream: [model])
    read = OrcaFlexReader().parse_yml_file
    for record, key in [(table, "RAODirection"), (rows[0], 0), (rows[0], 7), (rows[0], 8)]:
        record[key] = np.int32(10)
        assert read(path)["frequencies"].size == 2
        for value in (True, np.bool_(False), np.ma.masked, np.nan, None, 1j, "1x", "1",
                      timedelta(seconds=1), datetime.min, np.timedelta64(1, "s"), np.datetime64("NaT")):
            record[key] = value
            with pytest.raises(OrcaFlexFileError):
                read(path)
        record[key] = np.int32(10)
    for record in rows:
        record[8] = None
    with pytest.raises(OrcaFlexFileError):
        read(path)


@pytest.mark.parametrize("axis, scale", [("frequency (rad/s)", 1), ("frequency (Hz)", 2*np.pi)])
def test_frequency_axis(tmp_path, axis, scale):
    data = vessel_file(tmp_path, {0: [0.8]}, WavesReferredToBy=axis)
    assert data["frequencies"][0] == pytest.approx(0.8 * scale)
    assert data["raos"]["heave"]["amplitude"][0, 0] == 1


def test_radian_angles(tmp_path):
    data = vessel_file(tmp_path, {0: [10]}, phase=np.pi/2, RAOResponseUnits="radians",
                       RAOPhaseUnitsConvention="radians")
    assert data["raos"]["roll"]["amplitude"][0, 0] == pytest.approx(1.145916)
    assert data["raos"]["heave"]["phase"][0, 0] == pytest.approx(90)


def test_incomplete_grid(tmp_path):
    with pytest.raises(OrcaFlexFileError):
        vessel_file(tmp_path, {0: [8, 10, 12], 90: [8, 12]})


def test_missing_phase(tmp_path):
    with pytest.raises(OrcaFlexFileError):
        vessel_file(tmp_path, {0: [8, 10, 12]}, phase=None)


def interpolate(target):
    response = dict(amplitude=np.array([[0.5], [1.0]]), phase=np.zeros((2, 1)))
    data = RAOData(np.array([0.8, 1.2]), np.array([0]), {"heave": response})
    interp = RAOInterpolator({"interpolation": {"method": "linear"}})
    return interp.interpolate_1d_frequency(data, np.array([target]))["heave"]["amplitude"][0]


def test_integer_target():
    assert interpolate(1) == pytest.approx(0.75)


def test_nan_target():
    with pytest.raises(ValueError):
        interpolate(np.nan)


@pytest.mark.parametrize("period", ["     NaN", "      5.", "     inf"])
def test_malformed_period_refused(tmp_path, period):
    broken = row(2, period=5)
    text = row(1) + period + broken[8:] + row(8, 90, None)
    parser = enhanced.AQWAEnhancedParser()
    if period.strip() == "5.":
        # A valid period written as "5." is read, and the continuation stays at 1.257 rad/s.
        path = tmp_path / "test.lis"
        path.write_text(HEADER + text)
        data = parser.parse_lis_file(str(path))
        assert list(np.round(data["frequencies"], 3)) == [0.628, 1.257]
        assert np.isnan(data["raos"]["surge"]["amplitude"][0, 1])
        assert data["raos"]["surge"]["amplitude"][1, 1] == 8
    else:
        with pytest.raises(enhanced.AQWAFileError):
            listing(tmp_path, text, parser)


def test_incomplete_heading_grid_refused(tmp_path):
    # No response at 1.257 rad/s and -90 deg: refuse, do not fill zeros.
    with pytest.raises(fixed.AQWAFileError, match="Incomplete RAO grid"):
        listing(tmp_path, row(1) + row(9, -90, None) + row(2, period=5))


def test_conflicting_continuations_refused(tmp_path):
    text = row(1) + row(9, -90, None) + row(0.3, -90, None)
    with pytest.raises(fixed.AQWAFileError, match="Conflicting"):
        listing(tmp_path, text)


@pytest.mark.parametrize("period", ["     NaN", "     inf"])
def test_fixed_malformed_period_refused(tmp_path, period):
    text = row(1) + period + row(2, period=5)[8:] + row(8, 90, None)
    with pytest.raises(fixed.AQWAFileError):
        listing(tmp_path, text)


@pytest.mark.parametrize("period", ["     NaN", "     inf", "    -inf", "   0.000", "  -5.000"])
def test_fixed_period_refused_on_complete_grid(tmp_path, period):
    # The grid is complete, so only the period check can refuse the record.
    text = row(1) + row(9, -90, None) + period + row(2, period=5)[8:] + row(3, -90, None)
    with pytest.raises(fixed.AQWAFileError):
        listing(tmp_path, text)


def test_fixed_complete_grid_with_negative_heading(tmp_path):
    text = (row(1) + row(9, -90, None) + row(2, period=5) + row(3, -90, None))
    data = listing(tmp_path, text)
    assert data.tolist() == [[9, 1], [3, 2]]


@pytest.mark.parametrize("conventions", [
    dict(RAOResponseUnits="radians", RAOWaveUnit="steepness"),
    dict(RAOWaveUnit="steepness"),
    dict(RAOWaveUnit=None),
    dict(RAOResponseUnits="grads"),
    dict(RAOPhaseUnitsConvention=float("nan")),
])
def test_unconverted_normalization_refused(tmp_path, conventions):
    with pytest.raises(OrcaFlexFileError, match="not converted"):
        vessel_file(tmp_path, {0: [10]}, **conventions)


def test_amplitude_normalization_read(tmp_path):
    data = vessel_file(tmp_path, {0: [10]}, RAOResponseUnits="radians", RAOWaveUnit="amplitude")
    # 0.02 rad = 0.02 * 180 / pi = 1.145916 deg per metre of wave amplitude.
    assert data["raos"]["roll"]["amplitude"][0, 0] == pytest.approx(1.145916)


def full_rao(**override):
    raos = {dof: dict(amplitude=np.ones((2, 2)), phase=np.zeros((2, 2)))
            for dof in ("surge", "sway", "heave", "roll", "pitch", "yaw")}
    for dof_field, value in override.items():
        dof, part = dof_field.split("_")
        raos[dof][part] = value
    return RAOData(np.array([0.5, 1.0]), np.array([0, 90]), raos)


def test_complete_rao_valid():
    assert full_rao().is_valid()
    assert full_rao(heave_amplitude=np.ones((2, 2), dtype=np.int32)).is_valid()


@pytest.mark.parametrize("override", [
    dict(heave_phase=[]), dict(heave_phase=np.zeros((2, 1))),
    dict(roll_amplitude=np.ones((1, 2))), dict(pitch_amplitude=-np.ones((2, 2))),
    dict(yaw_phase=np.full((2, 2), np.nan)), dict(yaw_phase=np.ones((2, 2), dtype=bool)),
    dict(sway_phase=None), dict(surge_amplitude=np.ones((2, 2)) + 0j),
    dict(surge_amplitude=np.ma.masked_array(np.ones((2, 2)), [[1, 0], [0, 0]])),
])
def test_incomplete_rao_invalid(override):
    assert not full_rao(**override).is_valid()


@pytest.mark.parametrize("axis, value", [
    ("frequencies", np.array([])), ("headings", np.array([])),
    ("frequencies", np.array([np.nan, 1.0])), ("headings", np.zeros((2, 1))),
])
def test_rao_axes_invalid(axis, value):
    data = full_rao()
    setattr(data, axis, value)
    assert not data.is_valid()


def test_missing_motion_invalid():
    data = full_rao()
    del data.raos["yaw"]["phase"]
    assert not data.is_valid()
