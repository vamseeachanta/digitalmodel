"""Public RAO readers preserve units, field positions and coverage."""

import numpy as np
import pytest
import yaml

from digitalmodel.marine_ops.marine_analysis import (
    AQWALISParser, AQWAParseError, OrcaFlexYMLParser, OrcaFlexParseError,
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
    data = read_lis(tmp_path, LINE + "90 2 0 1.2 0 .7 0 2 0 .2 0 .1 0\n")
    assert data.displacement.surge.amplitude.tolist() == [[1, 2]]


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
