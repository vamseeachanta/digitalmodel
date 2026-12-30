"""Public RAO readers preserve units, field positions and coverage."""

from pathlib import Path

import numpy as np
import pytest
import yaml

from digitalmodel.marine_ops.marine_analysis import (
    AQWALISParser, AQWAParseError, OrcaFlexYMLParser, OrcaFlexParseError,
    UnifiedRAOReader, RAOReaderError,
)


def read_yaml(tmp_path, rows, **conventions):
    data = [{"RAODirection": heading, "RAOPeriodOrFreq": values}
            for heading, values in rows.items()]
    vessel = {"Name": "Test", **conventions,
              "Draughts": [{"DisplacementRAOs": {"RAOs": data}}]}
    path = tmp_path / "test.yml"
    path.write_text(yaml.safe_dump({"VesselTypes": [vessel]}))
    return OrcaFlexYMLParser().parse_yml_file(path).displacement


ROW = [10, 1, np.pi/2, 0, 0, 0, 0, 0.02, 0, 0, 0, 0, 0]


def test_pipeline_displacement_grid():
    path = (Path(__file__).resolve().parents[3] / "docs/domains/orcaflex/installation"
            / "pipeline/route_a/monolithic/Step1.yml")
    data = OrcaFlexYMLParser().parse_yml_file(path).displacement
    # All headings have 30 rows. Only the first prints 125.6637061 s as 125.7 s.
    assert data.surge.amplitude.shape == (30, 13)
    assert data.frequencies[0] == pytest.approx(2 * np.pi / 125.6637061)
    assert data.surge.amplitude[0, :2].tolist() == [0.968, 0.935]
    assert data.sway.amplitude[-1, 0] == 6.52e-19


def test_rounded_period_must_be_unambiguous(tmp_path):
    coarse = [125.7, *ROW[1:]]
    fine = [125.6637061, *ROW[1:]]
    other = [125.68, *ROW[1:]]
    with pytest.raises(OrcaFlexParseError, match="Missing"):
        read_yaml(tmp_path, {0: [coarse, other], 15: [fine, other]})
    with pytest.raises(OrcaFlexParseError, match="Missing"):
        read_yaml(tmp_path, {0: [coarse], 15: [[125.64, *ROW[1:]]]})
    data = read_yaml(tmp_path, {0: [coarse, fine], 15: [fine, coarse]})
    assert len(data.frequencies) == 2


@pytest.mark.parametrize("periods", [
    ("2.100", "2.140"),
    ("3.100", "3.149"),
    ("2100e-3", "2140e-3"),
    ("125.700", "125.6637061"),
    ("2.100", "2.1", "2.140"),
])
def test_disjoint_printed_periods_leave_a_partial_grid(tmp_path, periods):
    # Write the literal decimals. A float round trip loses the trailing zeros.
    path = tmp_path / "partial.yml"
    groups = "".join(
        f"      - RAODirection: {heading}\n"
        f"        RAOPeriodOrFreq: [[{period}, 1, 0, 1, 0, 0.7, 0, 2, 0, 0.2, 0, 0.1, 0]]\n"
        for heading, period in zip((0, 90, 180), periods)
    )
    path.write_text("VesselTypes:\n- Draughts:\n  - DisplacementRAOs:\n      RAOs:\n" + groups,
                    encoding="utf-8")
    with pytest.raises(OrcaFlexParseError, match="Missing RAO observations"):
        OrcaFlexYMLParser().parse_yml_file(path)


def test_overflowing_decimal_period_is_not_dc(tmp_path):
    path = tmp_path / "test.yml"
    read_yaml(tmp_path, {0: [[float("inf"), *ROW[1:]]]})
    assert OrcaFlexYMLParser().parse_yml_file(path).displacement.frequencies.tolist() == [0]
    path.write_text(path.read_text(encoding="utf-8").replace(".inf", "1.0e+999"), encoding="utf-8")
    with pytest.raises(OrcaFlexParseError, match="finite"):
        OrcaFlexYMLParser().parse_yml_file(path)


def test_exported_exponent_row(tmp_path):
    # First displacement row at 0 degrees in installation/pipeline/route_a/monolithic/Step1.yml.
    row = yaml.safe_load(
        "[3.9, 0.00731, -3, 652e-21, 90, 0.0013, -102, 541e-21, 158, 0.00514, -33, 1.29e-18, -27]"
    )
    data = read_yaml(tmp_path, {0: [row]})
    assert data.sway.amplitude[0, 0] == 6.52e-19
    assert data.roll.amplitude[0, 0] == 5.41e-19
    assert data.roll.phase[0, 0] == 158

    row[3:5] = ["800e-6", "-15E+1"]
    data = read_yaml(tmp_path, {0: [row]})
    assert data.sway.amplitude[0, 0] == 0.0008
    assert data.sway.phase[0, 0] == -150
    for invalid in ("1e", "1e-3s", "1_0e-3", "1e999", "-1e-3", True, None, np.nan):
        row[3] = invalid
        with pytest.raises(OrcaFlexParseError):
            read_yaml(tmp_path, {0: [row]})


@pytest.mark.parametrize("units,x,expected", [
    ("frequency (Hz)", 0.1, 0.62831853), ("frequency (rad/s)", 0.6, 0.6),
])
def test_frequency_convention(tmp_path, units, x, expected):
    data = read_yaml(tmp_path, {0: [[x, *ROW[1:]]]}, WavesReferredToBy=units)
    assert data.frequencies[0] == pytest.approx(expected)
    assert data.surge.amplitude[0, 0] == 1


@pytest.mark.parametrize("key", ["RAOResponseUnits", "RAOPhaseUnitsConvention"])
def test_radians(tmp_path, key):
    data = read_yaml(tmp_path, {0: [ROW]}, **{key: "radians"})
    assert data.roll.amplitude[0, 0] == pytest.approx(1.145916 if key == "RAOResponseUnits" else 0.02)
    assert data.surge.phase[0, 0] == pytest.approx(90 if key == "RAOPhaseUnitsConvention" else np.pi/2)
    assert data.surge.amplitude[0, 0] == 1


def test_us_displacement_example():
    # Orcina, General data and Vessel types, Conventions. NIST defines 1 ft as 0.3048 m.
    path = (Path(__file__).resolve().parents[3] / "docs/domains/orcaflex/risers"
            / "drilling/drilling_riser1/drilling_riser.yml")
    data = UnifiedRAOReader().read(str(path)).displacement
    assert data.frequencies[-1] == pytest.approx(2 * np.pi * 0.25)
    assert data.headings.tolist() == [180]
    assert data.pitch.amplitude[-1, 0] == pytest.approx(0.006096 / 0.3048)
    assert data.pitch.phase[-1, 0] == 35
    assert data.surge.amplitude[-1, 0] == 0.06


def test_user_metres_displacement_example():
    path = (Path(__file__).resolve().parents[3] / "docs/domains/orcaflex/risers"
            / "production/compression-study/EL.yml")
    data = OrcaFlexYMLParser().parse_yml_file(path).displacement
    model = yaml.safe_load(path.read_text(encoding="utf-8"))
    assert model["General"]["UnitsSystem"] == "User"
    assert model["General"]["LengthUnits"] == "m"
    groups = model["VesselTypes"][0]["Draughts"][0]["DisplacementRAOs"]["RAOs"]
    key = next(k for k in groups[0] if k.startswith("RAOPeriodOrFrequency"))
    # EL lists increasing periods. Main returns increasing angular frequencies
    # and the original dimensionless translations, degrees/m and phase degrees.
    np.testing.assert_array_equal(data.headings, [g["RAODirection"] for g in groups])
    motions = (data.surge, data.sway, data.heave, data.roll, data.pitch, data.yaw)
    for j, group in enumerate(groups):
        rows = np.asarray(group[key][::-1], dtype=float)
        np.testing.assert_array_equal(data.frequencies, 2 * np.pi / rows[:, 0])
        for i, motion in enumerate(motions):
            np.testing.assert_array_equal(motion.amplitude[:, j], rows[:, 2 * i + 1])
            np.testing.assert_array_equal(motion.phase[:, j], rows[:, 2 * i + 2])


def test_us_radians_and_model_units(tmp_path):
    path = tmp_path / "vessel.yml"
    rows = [{"RAODirection": 0, "RAOPeriodOrFreq": [[10] + [1, 0.5] * 6]}]
    vessel = {"RAOResponseUnits": "radians", "RAOPhaseUnitsConvention": "radians",
              "Draughts": [{"DisplacementRAOs": {"RAOs": rows}}]}
    for general, metres in [
        ({"UnitsSystem": "US"}, 0.3048), ({"UnitsSystem": "SI"}, 1),
        ({"UnitsSystem": "User", "LengthUnits": "ft"}, 0.3048),
        ({"UnitsSystem": "User", "LengthUnits": "m"}, 1),
    ]:
        docs = [{"General": general}, {"VesselTypes": [vessel]}]
        path.write_text(yaml.safe_dump_all(docs), encoding="utf-8")
        data = OrcaFlexYMLParser().parse_yml_file(path).displacement
        for translation in (data.surge, data.sway, data.heave):
            assert translation.amplitude[0, 0] == 1
        for rotation in (data.roll, data.pitch, data.yaw):
            assert rotation.amplitude[0, 0] == pytest.approx(180 / np.pi / metres)
            assert rotation.phase[0, 0] == pytest.approx(90 / np.pi)


@pytest.mark.parametrize("general,field", [
    (None, "General"),
    ({"UnitsSystem": None}, "UnitsSystem"),
    ({"UnitsSystem": True}, "UnitsSystem"),
    ({"UnitsSystem": "invalid"}, "UnitsSystem"),
    ({"UnitsSystem": "SI", "LengthUnits": "ft"}, "LengthUnits"),
    ({"UnitsSystem": "US", "LengthUnits": "m"}, "LengthUnits"),
    ({"UnitsSystem": "User"}, "LengthUnits"),
    ({"UnitsSystem": "User", "LengthUnits": "cm"}, "LengthUnits"),
    ({"UnitsSystem": "User", "LengthUnits": None}, "LengthUnits"),
    ({"UnitsSystem": "User", "LengthUnits": True}, "LengthUnits"),
    ({"UnitsSystem": "User", "LengthUnits": np.nan}, "LengthUnits"),
])
def test_invalid_model_units(tmp_path, general, field):
    path = tmp_path / "test.yml"
    read_yaml(tmp_path, {0: [ROW]})
    model = yaml.safe_load(path.read_text(encoding="utf-8"))
    path.write_text(yaml.safe_dump({**model, "General": general}), encoding="utf-8")
    with pytest.raises(OrcaFlexParseError, match=field):
        OrcaFlexYMLParser().parse_yml_file(path)


@pytest.mark.parametrize("index,value", [(0, True), (1, False), (1, None), (1, -0.5), (2, np.inf)])
def test_invalid_field(tmp_path, index, value):
    row = ROW.copy()
    row[index] = value
    with pytest.raises((ValueError, OrcaFlexParseError)):
        read_yaml(tmp_path, {0: [row]})


def test_truncated_row(tmp_path):
    with pytest.raises(OrcaFlexParseError):
        read_yaml(tmp_path, {0: [[5, *ROW[1:]], ROW[:-1]]})


def test_missing_direction(tmp_path):
    with pytest.raises(OrcaFlexParseError):
        read_yaml(tmp_path, {0: [[5, *ROW[1:]], ROW], 90: [[5, *ROW[1:]]]})


HEADER = "R.A.O.S-VARIATION WITH WAVE DIRECTION\nPERIOD FREQ DIRECTION X Y Z RX RY RZ\n"
LINE = "10 .628 0 1 0 1.2 0 .7 0 2 0 .2 0 .1 0\n"


def read_lis(tmp_path, text):
    path = tmp_path / "test.lis"
    path.write_text(HEADER + text)
    return AQWALISParser().parse_lis_file(path)


@pytest.mark.parametrize("kind,amp", [("VEL", ".628"), ("ACC", ".394")])
def test_displacement(tmp_path, kind, amp):
    data = read_lis(tmp_path, LINE + kind + "  " + HEADER + LINE.replace(" 1 ", f" {amp} "))
    assert data.displacement.surge.amplitude[0, 0] == 1


@pytest.mark.parametrize("prefix", ["10 .628 90 NaN", "5 1.257 90 1", "10 -.628 0 1",
                                    "-10 .628 0 1", "10 1.257 0 1"])
def test_invalid_lis(tmp_path, prefix):
    with pytest.raises(AQWAParseError):
        read_lis(tmp_path, LINE + LINE.replace("10 .628 0 1", prefix))


def test_truncated_full_lis_row(tmp_path):
    for line in ("5 1.257 90 1 0 1.2 0 .7 0 2 0 .2 0 .1\n",
                 "10 .628 90 1 0 1.2 0 .7 0 2 0 .2 0 .1\n",
                 "5 1.257 2 0 1.2 0 .7 0 2 0 .2 0 .1 0\n"):
        with pytest.raises(AQWAParseError, match="14-field"):
            read_lis(tmp_path, LINE + line)
    heading = "90 2 0 1.2 0 .7 0 2 0 .2 0 .1 0\n"
    with pytest.raises(AQWAParseError, match="13-field"):
        read_lis(tmp_path, LINE + heading)
    data = read_lis(tmp_path, LINE + " " * 16 + heading)
    assert data.displacement.surge.amplitude.tolist() == [[1, 2]]


def test_lis_missing_yaw_pair(tmp_path):
    path = tmp_path / "test.lis"
    responses = "".join(f"{x:9.3f}" for x in (1, 0, 1.2, 0, .7, 0, 2, 0, .2, 0, .1, 0))
    first = "   10.00   0.628       0.00" + responses + "\n"
    second = "    5.00   1.257      90.00" + responses[:-18] + "\n"
    path.write_text(HEADER + first + second, encoding="utf-8")
    with pytest.raises(RAOReaderError, match="13-field"):
        UnifiedRAOReader().read(str(path))
    for prefix in ("    5.00        ", "           1.257", "                "):
        with pytest.raises(AQWAParseError):
            read_lis(tmp_path, first + prefix + "      90.00" + responses[:-18])
    data = read_lis(tmp_path, first + "                      90.00" + responses)
    assert data.displacement.headings.tolist() == [0, 90]
    assert data.displacement.yaw.amplitude.tolist() == [[0.1, 0.1]]


def test_lis_continuation_domain(tmp_path):
    parse = AQWALISParser()._parse_rao_data_line
    line = " " * 16 + "90 2 0 1.2 0 .7 0 2 0 .2 0 .1 0"
    period, freq, heading, dofs = parse(line, np.int32(10), 0.628)
    assert (period, freq, heading, dofs["surge"]["amplitude"]) == (10, 0.628, 90, 2)
    for bad in (True, np.bool_(False), np.ma.masked, np.nan, None, np.timedelta64(1, "s"),
                np.datetime64("2020-01-01"), 1+0j, "bad"):
        for args in ((line, bad, 0.628), (line, 10, bad), (bad, 10, 0.628)):
            with pytest.raises(AQWAParseError):
                parse(*args)
    with pytest.raises(AQWAParseError):
        read_lis(tmp_path, line)
    with pytest.raises(AQWAParseError):
        read_lis(tmp_path, LINE + line.rsplit(" ", 1)[0])


@pytest.mark.parametrize("unit", ["max wave slope", "wave steepness", "bad", None])
def test_wave_normalization(tmp_path, unit):
    row = ROW.copy()
    row[7] = 1
    with pytest.raises(OrcaFlexParseError, match="RAOWaveUnit"):
        read_yaml(tmp_path, {0: [row]}, RAOResponseUnits="radians", RAOWaveUnit=unit)
    data = read_yaml(tmp_path, {0: [row]}, RAOResponseUnits="radians", RAOWaveUnit="amplitude")
    assert data.roll.amplitude[0, 0] == pytest.approx(180 / np.pi)


@pytest.mark.parametrize("same_group", [True, False])
def test_duplicate_observation(tmp_path, same_group):
    second = [10, 0.1, *ROW[2:]]
    groups = [{"RAODirection": 0, "RAOPeriodOrFreq": [ROW]}]
    if same_group:
        groups[0]["RAOPeriodOrFreq"].append(second)
    else:
        groups.append({"RAODirection": 0.0, "RAOPeriodOrFreq": [second]})
    vessel = {"Draughts": [{"DisplacementRAOs": {"RAOs": groups}}]}
    path = tmp_path / "duplicate.yml"
    path.write_text(yaml.safe_dump({"VesselTypes": [vessel]}), encoding="utf-8")
    with pytest.raises(OrcaFlexParseError, match="Duplicate"):
        OrcaFlexYMLParser().parse_yml_file(path)


@pytest.mark.parametrize("heading", [False, None, np.nan, np.inf, "bad"])
def test_invalid_direction(tmp_path, heading):
    with pytest.raises(OrcaFlexParseError, match="RAODirection"):
        read_yaml(tmp_path, {heading: [ROW]})


def test_numeric_rao_domains():
    parse = OrcaFlexYMLParser()._parse_orcaflex_rao_structure
    row = [np.int32(10)] + [np.int32(1)] * 12
    group = {"RAODirection": np.int32(0), "RAOPeriodOrFreq": [row]}
    raw = {"RAOs": [group]}
    freq, headings, dofs = parse(raw, {})
    assert headings.tolist() == [0] and dofs["surge"].amplitude.tolist() == [[1]]
    assert freq[0] == pytest.approx(2*np.pi / 10)
    for bad in (True, np.bool_(False), np.ma.masked, np.nan, None, np.timedelta64(1, "s"),
                np.datetime64("2020-01-01"), 1+0j, "bad"):
        with pytest.raises(OrcaFlexParseError):
            parse({**raw, "Headings": [bad]}, {})
        with pytest.raises(OrcaFlexParseError):
            parse({"RAOs": [{**group, "RAODirection": bad}]}, {})
        for index in (0, 1, 2):
            invalid = row.copy()
            invalid[index] = bad
            with pytest.raises((OrcaFlexParseError, ValueError)):
                parse({"RAOs": [{**group, "RAOPeriodOrFreq": [invalid]}]}, {})
    with pytest.raises(OrcaFlexParseError, match="RAODirection"):
        parse({"RAOs": [{"RAOPeriodOrFreq": [row]}]}, {})
