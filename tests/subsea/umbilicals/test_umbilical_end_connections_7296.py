# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Host and line-end connections of the A02 umbilical rows (#7296).

Comparator: every value is re-read here from the public Orcina A02 Steep S and
A02 Pliant S model files held in this repository (06_vessels.yml and
07_lines.yml; OrcaFlex SI units: m, deg, kN.m/rad; 1 kN.m/rad = 1000 N.m/rad).
The source writes an infinite end bending stiffness as ``Infinity``; the
catalogue holds it as the string ``infinite``.
"""

import json
import shutil
from pathlib import Path

import pytest
import yaml

from digitalmodel.data_systems.engineering_databases import CatalogueValidationError
from digitalmodel.parametrics.case_spec import validate_case_spec
from digitalmodel.subsea.umbilicals import umbilical_catalogue as uc

ROOT = Path(__file__).resolve().parents[3]
DIRECTORY = ROOT / "data/umbilicals"
EXAMPLES = ROOT / "docs/domains/orcaflex/examples/modular"
KN = 1000.0
CONN = ("Connection, ConnectionX, ConnectionY, ConnectionZ, ConnectionAzimuth, "
        "ConnectionDeclination, ConnectionGamma, ConnectionReleaseStage, ConnectionzRelativeTo")
STIFF = "ConnectionxBendingStiffness, ConnectionyBendingStiffness"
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


def _stiffness(value):
    return "infinite" if value == "Infinity" else float(value) * KN


@pytest.fixture(scope="module")
def catalogue():
    return uc.load_umbilicals(DIRECTORY)


@pytest.mark.parametrize("row_id", sorted(ROWS))
def test_end_connections_match_the_model(catalogue, row_id):
    folder, name = ROWS[row_id]
    line = _named(_model(folder, "07_lines.yml")["Lines"], name)
    row = catalogue["configurations"][row_id]
    ends = row["end_connections"]
    assert [e["end"] for e in ends] == ["End A", "End B"]
    for end, source, stiff in zip(ends, line[CONN], line[STIFF]):
        assert end["object"] == source[0]
        assert end["position_m"] == source[1:4]
        assert (end["azimuth_deg"], end["declination_deg"], end["gamma_deg"]) == tuple(source[4:7])
        assert end["bending_stiffness_n_m_per_rad"] == _stiffness(stiff[0])
        # y stiffness '~' in the source: same as x.
        assert stiff[1] is None
    assert (ends[0]["object"], ends[1]["object"]) == (row["end_a"], row["end_b"])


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
