# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Host and line-end connections of the A02 umbilical rows (#7296).

Comparator: every value is re-read here from the public Orcina A02 Steep S and
A02 Pliant S model files held in this repository (06_vessels.yml and
07_lines.yml). The line-end units are m, deg and kN.m/deg (Orcina, K02
10MW fixed-bottom OWT, p. 6, line data, End connections stiffness).
The source writes an infinite end bending stiffness as ``Infinity``; the
catalogue holds it as the string ``infinite``.
"""

import json
import math
import shutil
from copy import deepcopy
from datetime import datetime, timedelta
from pathlib import Path

import numpy as np
import pytest
import yaml

from digitalmodel.common import validate
from digitalmodel.data_systems.engineering_databases import CatalogueValidationError
from digitalmodel.parametrics.case_spec import validate_case_spec
from digitalmodel.solvers.orcaflex.modular_generator.builders.riser_lines_builder import (
    RiserLinesBuilder,
)
from digitalmodel.solvers.orcaflex.modular_generator.schema.riser import EndConnection
from digitalmodel.subsea.umbilicals import steep_s_assembly
from digitalmodel.subsea.umbilicals import umbilical_catalogue as uc

ROOT = Path(__file__).resolve().parents[3]
DIRECTORY = ROOT / "data/umbilicals"
EXAMPLES = ROOT / "docs/domains/orcaflex/examples/modular"
N_PER_KN = 1000.0
CONN = ("Connection, ConnectionX, ConnectionY, ConnectionZ, ConnectionAzimuth, "
        "ConnectionDeclination, ConnectionGamma, ConnectionReleaseStage, ConnectionzRelativeTo")
STIFF = "ConnectionxBendingStiffness, ConnectionyBendingStiffness"
CATALOGUE_STIFFNESS = "bending_stiffness_n_m_per_rad"
ROWS = {
    "a02-umb-upper": ("A02/A02 Steep S", "Umb upper"),
    "a02-umb-lower": ("A02/A02 Steep S", "Umb lower"),
    "a02-pliant-s-umb-upper": ("A02/A02 Pliant S", "Umb upper"),
    "a02-pliant-s-umb-lower": ("A02/A02 Pliant S", "Umb lower"),
}


def _model(folder, part):
    return yaml.safe_load((EXAMPLES / folder / "includes" / part).read_text(encoding="utf-8"))


def _named(items, name):
    (item,) = [x for x in items if x["Name"] == name]
    return item


def _stiffness(value: object) -> float | str:
    """Convert a finite non-negative real kN.m/deg to finite N.m/rad, or map 'Infinity'."""
    if isinstance(value, str) and value == "Infinity":
        return "infinite"
    per_degree = validate.non_negative("x stiffness (kN.m/deg)", value)
    return validate.finite(CATALOGUE_STIFFNESS, per_degree * N_PER_KN * (180 / math.pi))


@pytest.fixture(scope="module")
def catalogue():
    return uc.load_umbilicals(DIRECTORY)


@pytest.mark.parametrize("row_id", sorted(ROWS))
def test_end_connections_match_the_model(catalogue, row_id):
    folder, name = ROWS[row_id]
    line = _named(_model(folder, "07_lines.yml")["Lines"], name)
    _assert_end_connections_match(catalogue["configurations"][row_id], line)


def _assert_end_connections_match(row, line):
    """Compare an A02 catalogue row and model line, both ordered End A then End B.

    Positions are finite xyz triples. In degrees, azimuth is in [0, 360),
    declination in [0, 180] and gamma finite. Each x stiffness is non-negative
    and finite or the fixed-end token. A blank y cell means the same as x.
    """
    ends = row["end_connections"]
    assert [e["end"] for e in ends] == ["End A", "End B"]
    for end, source, stiff in zip(ends, line[CONN], line[STIFF], strict=True):
        assert end["object"] == source[0]
        position = validate.finite_values("position_m", end["position_m"])
        assert position.shape == (3,)
        source_position = validate.finite_values("source position", source[1:4])
        np.testing.assert_array_equal(position, source_position)
        angles = [
            validate.in_range("azimuth_deg", end["azimuth_deg"], 0, 360, high_inclusive=False),
            validate.in_range("declination_deg", end["declination_deg"], 0, 180),
            validate.finite("gamma_deg", end["gamma_deg"]),
        ]
        assert angles == [
            validate.finite("source azimuth", source[4]),
            validate.finite("source declination", source[5]),
            validate.finite("source gamma", source[6]),
        ]
        assert len(stiff) == 2, "expected x and y stiffness columns"
        assert stiff[1] is None
        expected = _stiffness(stiff[0])
        actual = end[CATALOGUE_STIFFNESS]
        if expected == "infinite":
            assert isinstance(actual, str) and actual == expected
        else:
            # Allow the worked example rounded to six decimals, keeping zero exact.
            assert validate.non_negative(CATALOGUE_STIFFNESS, actual) == pytest.approx(
                expected, rel=1e-11, abs=0
            )
    assert (ends[0]["object"], ends[1]["object"]) == (row["end_a"], row["end_b"])


@pytest.fixture
def pliant_lower(catalogue):
    """Isolate synthetic changes from the shared catalogue and held model."""
    row_id = "a02-pliant-s-umb-lower"
    folder, name = ROWS[row_id]
    line = _named(_model(folder, "07_lines.yml")["Lines"], name)
    return deepcopy(catalogue["configurations"][row_id]), line


def test_finite_stiffness_round_trip(pliant_lower):
    row, line = pliant_lower
    end = row["end_connections"][1]
    line[STIFF][1][0] = np.int64(1)
    # Synthetic 1 kN.m/deg gives 1000 * 180 / pi N.m/rad.
    end[CATALOGUE_STIFFNESS] = _stiffness(line[STIFF][1][0])
    assert end[CATALOGUE_STIFFNESS] == pytest.approx(57_295.77951308232, rel=1e-14)
    connection = EndConnection(**steep_s_assembly._end(end))
    assert RiserLinesBuilder._end_stiffness(connection) == pytest.approx(1.0, rel=1e-14)
    end[CATALOGUE_STIFFNESS] = 57_295.779513
    _assert_end_connections_match(row, line)


def test_rejects_stiffness_converted_as_per_radian(pliant_lower):
    row, line = pliant_lower
    line[STIFF][1][0] = 1
    row["end_connections"][1][CATALOGUE_STIFFNESS] = np.uint32(1000)
    with pytest.raises(AssertionError, match="1000"):
        _assert_end_connections_match(row, line)


@pytest.mark.parametrize("table", [STIFF, CONN], ids=["stiffness", "connections"])
def test_missing_end_b_cannot_hide_wrong_azimuth(pliant_lower, table):
    row, line = pliant_lower
    line[table].pop()
    row["end_connections"][1]["azimuth_deg"] = 222
    with pytest.raises(ValueError, match="zip"):
        _assert_end_connections_match(row, line)


@pytest.mark.parametrize("column", [0, 1], ids=["x", "y"])
def test_rejects_missing_stiffness_column(pliant_lower, column):
    row, line = pliant_lower
    for pair in line[STIFF]:
        pair.pop(column)
    with pytest.raises(AssertionError, match="x and y stiffness"):
        _assert_end_connections_match(row, line)


def test_rejects_boolean_source_coordinate(pliant_lower):
    row, line = pliant_lower
    line[CONN][0][1] = False
    with pytest.raises(ValueError, match="position"):
        _assert_end_connections_match(row, line)


def test_rejects_masked_source_angle(pliant_lower):
    row, line = pliant_lower
    line[CONN][1][4] = np.ma.array(10, mask=True)
    with pytest.raises(TypeError, match="azimuth"):
        _assert_end_connections_match(row, line)


@pytest.mark.parametrize("field", ["azimuth_deg", CATALOGUE_STIFFNESS])
def test_rejects_boolean_catalogue_zero(pliant_lower, field):
    row, line = pliant_lower
    end = row["end_connections"][0]
    line[STIFF][0][0] = 0
    end[CATALOGUE_STIFFNESS] = np.int32(0)
    end[field] = np.bool_(False)
    with pytest.raises(TypeError, match=field):
        _assert_end_connections_match(row, line)


@pytest.mark.parametrize("bad", [
    False, np.bool_(True), np.ma.masked, np.ma.array(1, mask=True),
    np.nan, np.inf, 1e308, -1, None, timedelta(days=1), datetime(2026, 1, 1),
    np.timedelta64(1, "s"), np.datetime64("2026-01-01"), 1 + 0j, np.complex128(1),
    "1", "1x", "Infinity ", "infinite",
])
def test_rejects_invalid_source_stiffness(bad):
    with pytest.raises((TypeError, ValueError), match="stiffness"):
        _stiffness(bad)


@pytest.mark.parametrize("row_id", sorted(ROWS))
def test_position_frames(catalogue, row_id):
    row = catalogue["configurations"][row_id]
    frames = {"FPSO": "vessel", "Arch": "buoy", "Anchored": "seabed"}
    for end in row["end_connections"]:
        assert end["position_frame"] == frames[end["object"]]
    arch = row["arch_buoy"]
    (on_arch,) = [e for e in row["end_connections"] if e["object"] == "Arch"]
    assert on_arch["end"] == arch["line_end"]
    assert on_arch["position_m"] == arch["position_on_buoy_m"]


@pytest.mark.parametrize("row_id", ["a02-umb-upper", "a02-pliant-s-umb-upper"])
def test_host_matches_the_model(catalogue, row_id):
    folder, _ = ROWS[row_id]
    vessel = _named(_model(folder, "06_vessels.yml")["Vessels"], "FPSO")
    host = catalogue["configurations"][row_id]["host"]
    assert host["vessel"] == "FPSO"
    assert host["initial_position_m"] == vessel["InitialPosition"]
    assert host["orientation_deg"] == vessel["Orientation"]


def test_lower_rows_hold_no_host(catalogue):
    for row_id in ("a02-umb-lower", "a02-pliant-s-umb-lower"):
        assert "host" not in catalogue["configurations"][row_id]


def test_spot_values_steep_s(catalogue):
    # A02 Steep S 'Umb upper' End A on the FPSO at (-0.970, -0.171, -7.5) m, azimuth 190 deg,
    # declination 170 deg, pinned; End B on the arch fixed (Infinity). 'Umb lower' End B
    # anchored 5 m above the seabed at x = 139.882 m, azimuth 10 deg, declination 170 deg.
    upper = catalogue["configurations"]["a02-umb-upper"]["end_connections"]
    assert upper[0]["position_m"] == pytest.approx([-0.969846310392953, -0.171010071662834, -7.5])
    assert (upper[0]["azimuth_deg"], upper[0]["declination_deg"]) == (190, 170)
    assert upper[0]["bending_stiffness_n_m_per_rad"] == 0
    assert upper[1]["bending_stiffness_n_m_per_rad"] == "infinite"
    lower = catalogue["configurations"]["a02-umb-lower"]["end_connections"]
    assert lower[1]["position_m"] == pytest.approx([139.8820257, 18.49353092, 5.0])
    assert (lower[1]["azimuth_deg"], lower[1]["declination_deg"]) == (10, 170)


def test_case_spec_carries_end_connections_and_host():
    spec = uc.base_case_spec("a02-umb-upper")
    validate_case_spec(spec)
    structure = spec["structure"]
    assert structure["host"]["initial_position_m"] == [35, 0, 0]
    assert [e["object"] for e in structure["end_connections"]] == ["FPSO", "Arch"]


def _copy(tmp_path):
    target = tmp_path / "umbilicals"
    shutil.copytree(DIRECTORY, target)
    return target, json.loads((target / "data.json").read_text(encoding="utf-8"))


def _write(target, data):
    (target / "data.json").write_text(json.dumps(data), encoding="utf-8")


def test_loader_rejects_end_object_that_is_not_the_row_end(tmp_path):
    target, data = _copy(tmp_path)
    (row,) = [c for c in data["configurations"] if c["id"] == "a02-umb-upper"]
    row["end_connections"][0]["object"] = "Arch"
    _write(target, data)
    with pytest.raises(CatalogueValidationError, match="end connection"):
        uc.load_umbilicals(target)


def test_loader_rejects_arch_position_that_differs_from_arch_buoy(tmp_path):
    target, data = _copy(tmp_path)
    (row,) = [c for c in data["configurations"] if c["id"] == "a02-umb-lower"]
    row["end_connections"][0]["position_m"] = [0.0, 0.0, 0.5]
    _write(target, data)
    with pytest.raises(CatalogueValidationError, match="arch"):
        uc.load_umbilicals(target)


def test_loader_rejects_host_that_is_not_the_vessel_end(tmp_path):
    target, data = _copy(tmp_path)
    (row,) = [c for c in data["configurations"] if c["id"] == "a02-umb-upper"]
    row["host"]["vessel"] = "Turret"
    _write(target, data)
    with pytest.raises(CatalogueValidationError, match="host"):
        uc.load_umbilicals(target)


def test_schema_rejects_a_negative_stiffness(tmp_path):
    target, data = _copy(tmp_path)
    (row,) = [c for c in data["configurations"] if c["id"] == "a02-umb-upper"]
    row["end_connections"][0]["bending_stiffness_n_m_per_rad"] = -1.0
    _write(target, data)
    with pytest.raises(CatalogueValidationError):
        uc.load_umbilicals(target)


@pytest.mark.parametrize("row_id", sorted(ROWS))
def test_a02_rejects_wrong_frame(tmp_path, row_id):
    target, data = _copy(tmp_path)
    row = next(c for c in data["configurations"] if c["id"] == row_id)
    # A02 lower End B is above the seabed (Steep S global z = -100 + 5 m).
    end = row["end_connections"][0 if row_id.endswith("upper") else 1]
    end["position_frame"] = "buoy"
    _write(target, data)
    with pytest.raises(CatalogueValidationError, match="frame"):
        uc.load_umbilicals(target)


@pytest.mark.parametrize("row_id, field", [
    (row_id, field) for row_id in ROWS
    for field in (["end_connections", "host"] if row_id.endswith("upper") else ["end_connections"])
])
def test_a02_requires_both_connections_and_upper_host(tmp_path, row_id, field):
    target, data = _copy(tmp_path)
    row = next(c for c in data["configurations"] if c["id"] == row_id)
    del row[field]
    _write(target, data)
    with pytest.raises(CatalogueValidationError, match="required"):
        uc.base_case_spec(row_id, target)
