# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Pipelay installation catalogue, loader and case generator (#7300).

Comparator: every catalogue value is re-read here from the public Orcina E01 to E04
model files held in this repository, which use the OrcaFlex SI
unit system (m, te, kN), and converted with exact factors (1 te = 1000 kg,
1 kN = 1000 N). Section properties are checked against hand values for a
250 mm OD x 15 mm wall pipe (A = pi/4 (0.25^2 - 0.22^2) = 0.0110741 m^2,
steel mass 7850 A = 86.9318 kg/m, EI = 212e9 pi/64 (0.25^4 - 0.22^4)
= 1.62726e7 N m^2) and a 300 mm OD x 20 mm wall pipe (A = 0.0175929 m^2,
steel mass 138.1044 kg/m).
"""

import json
import math
import shutil
from pathlib import Path

import numpy as np
import pytest
import yaml

from digitalmodel.data_systems import pipelay_cases
from digitalmodel.data_systems.engineering_databases import CatalogueValidationError
from digitalmodel.parametrics.case_spec import validate_case_spec

ROOT = Path(__file__).resolve().parents[2]
DIRECTORY = ROOT / "data/pipelay_installation"
EXAMPLES = ROOT / "docs/domains/orcaflex/examples/modular"
TE, KN = 1000.0, 1000.0
# row id -> (model folder, pipe line type, has a winch file); the tension is the
# sum over every winch with a connection on the line Pipe (#7418 after-merge read).
SOURCES = {
    "e01-simple-stinger": ("E01/E01 Simple geometry stinger",
                           "250mm OD x 15mm WT Steel Pipe", None),
    "e02-hinged-stinger-piggyback": ("E02/E02 Rigid hinged stinger with piggyback line",
                                     "Laypipe", True),
    "e03-detailed-hinged-stinger": ("E03/E03 Detailed hinged stinger",
                                    "250mm OD x 15mm WT Steel Pipe", True),
    "e04-articulated-stinger": ("E04/E04 Articulated stinger",
                                "250mm OD x 15mm WT Steel Pipe", None),
    "e01-explicit-stinger": ("E01/E01 Explicit geometry stinger",
                             "250mm OD x 15mm WT Steel Pipe", None),
}


def _model(folder, part):
    path = EXAMPLES / folder / "includes" / part
    return yaml.safe_load(path.read_text(encoding="utf-8"))


def _named(items, name):
    (item,) = [x for x in items if x["Name"] == name]
    return item


def _expected(row_id):
    folder, pipe_type, winch = SOURCES[row_id]
    assert _model(folder, "01_general.yml")["General"]["UnitsSystem"] == "SI"
    env = _model(folder, "03_environment.yml")["Environment"]
    wave = env["WaveTrains"][0]
    pipe = _named(_model(folder, "05_line_types.yml")["LineTypes"], pipe_type)
    line = _named(_model(folder, "07_lines.yml")["Lines"], "Pipe")
    connection = next(v for k, v in line.items() if k.startswith("Connection,"))
    if "Sections" in line:
        length = sum(s["Length"] for s in line["Sections"])
    else:
        length = sum(r[1] for r in line["LineType, Length, TargetSegmentLength"])
    vessel = _model(folder, "06_vessels.yml")["Vessels"][0]
    stinger = _simple_support_path(vessel)
    if stinger is None:
        # A hinged stinger is a 6D buoy that carries the pipe's supports (E02, E03).
        buoys = _model(folder, "08_buoys.yml")["6DBuoys"] if (
            EXAMPLES / folder / "includes" / "08_buoys.yml").exists() else []
        paths = [_simple_support_path(b) for b in buoys if "Pipe" in b.get("SupportedLine", [])]
        paths = [p for p in paths if p is not None]
        assert len(paths) <= 1
        stinger = paths[0] if paths else None
    if stinger is None:
        stinger = {"radius_m": None, "curved_length_m": None, "straight_length_m": None}
    tension = None
    if winch:
        tension = 0.0
        for item in _model(folder, "12_winches.yml")["Winches"]:
            (key,) = [k for k in item if k.startswith("Connection,")]
            if not any(c[0] == "Pipe" for c in item[key]):
                continue
            stages = item["StageMode, StageValue"]
            assert stages[-1][0] == "Specified tension"
            tension += stages[-1][1] * KN
    return {
        "water_depth_m": env["WaterDepth"],
        "seawater_density_kg_m3": env["Density"] * TE,
        "pipe": {"outer_diameter_m": pipe["OD"], "inner_diameter_m": pipe["ID"],
                 "steel_density_kg_m3": pipe["MaterialDensity"] * TE,
                 "youngs_modulus_pa": float(pipe["E"]) * KN,
                 "poisson_ratio": pipe["PoissonRatio"],
                 "coating_thickness_m": pipe["CoatingThickness"]},
        **_contents(line),
        "line_length_m": length,
        "vessel_end": {"x_m": connection[0][1], "z_m": connection[0][3],
                       "declination_deg": connection[0][5]},
        "stinger": stinger,
        "tensioner_set_tension_n": tension,
        "seabed": {"normal_stiffness_n_m_m2": env["SeabedNormalStiffness"] * KN,
                   "shear_stiffness_n_m_m2": env["SeabedShearStiffness"] * KN,
                   "lateral_friction": pipe["SeabedLateralFrictionCoefficient"]},
        "source_environment": {
            "wave": {"type": wave["WaveType"], "hs_m": wave["WaveHs"], "tz_s": wave["WaveTz"],
                     "direction_deg": wave["WaveDirection"],
                     "spectral_directions": wave["WaveNumberOfSpectralDirections"],
                     "spreading_exponent": wave.get("WaveDirectionSpreadingExponent"),
                     "jonswap_parameters": wave["WaveJONSWAPParameters"]},
            "current_reference_speed_m_s": env["RefCurrentSpeed"],
            "current_direction_deg": env["RefCurrentDirection"]},
    }


def _contents(line):
    """Contents of the Pipe line: uniform density, or free flooding (E04)."""
    if line["ContentsMethod"] == "Free flooding":
        # Free flooding: the line fills with sea water below the surface, so no
        # contents density is stated in the model.
        assert "ContentsDensity" not in line
        return {"contents_method": "free_flooding", "contents_density_kg_m3": None}
    assert line["ContentsMethod"] == "Uniform"
    return {"contents_density_kg_m3": line["ContentsDensity"] * TE}


def _simple_support_path(obj):
    """Straight and curved lengths and bend radius of a simple support path.

    The path is a list of (section length, bend radius) pairs; a radius of
    Infinity is straight. ``None`` when the supports are given explicitly
    (positions on frame lines, E03), because no radius is stated there.
    """
    if obj.get("SupportGeometrySpecification") != "Simple":
        return None
    sections = obj["SupportPathSectionLength, SupportPathSectionBendRadius"]
    def is_straight(radius):  # the YAML holds the text "Infinity"
        return str(radius) in {"Infinity", "inf"}
    straight = float(sum(length for length, radius in sections if is_straight(radius)))
    curved = [(length, radius) for length, radius in sections if not is_straight(radius)]
    assert len(curved) == 1, "one curved section per catalogue row"
    (length, radius), = curved
    return {"radius_m": radius, "curved_length_m": length, "straight_length_m": straight}


def _assert_close(actual, expected, where=""):
    if isinstance(expected, dict):
        assert set(actual) == set(expected), where
        for key in expected:
            _assert_close(actual[key], expected[key], f"{where}.{key}")
    elif expected is None or isinstance(expected, str):
        assert actual == expected, where
    else:
        assert actual == pytest.approx(expected, rel=1e-12, abs=0.0), where


@pytest.fixture(scope="module")
def rows():
    return {row["id"]: row for row in pipelay_cases.load_pipelay_installation(DIRECTORY)}


def test_catalogue_rows_match_their_source_models(rows):
    assert set(rows) == set(SOURCES)
    for row_id, row in rows.items():
        expected = _expected(row_id)
        _assert_close({k: row[k] for k in expected}, expected, row_id)
        assert row["status"] == "cited"
        assert row["lay_method"] == "s_lay"
        assert row["citation"]["catalogue_number"] == row_id[:3].upper()


def test_spot_values(rows):
    e01 = rows["e01-simple-stinger"]
    assert e01["stinger"] == {"straight_length_m": 20.0, "curved_length_m": 100.0,
                              "radius_m": 150.0}
    assert e01["tensioner_set_tension_n"] is None
    assert e01["line_length_m"] == 595.0  # 120 + 205 + 50 + 220
    # E02 12_winches.yml: Pipe Tensioner1 and Pipe Tensioner2, 240 kN each on the pipe.
    assert rows["e02-hinged-stinger-piggyback"]["tensioner_set_tension_n"] == 480_000.0
    # E02 08_buoys.yml, "Stinger Buoy": one 50 m support-path section, bend radius 124 m.
    assert rows["e02-hinged-stinger-piggyback"]["stinger"] == {
        "straight_length_m": 0.0, "curved_length_m": 50.0, "radius_m": 124.0}
    assert rows["e03-detailed-hinged-stinger"]["stinger"]["radius_m"] is None
    assert rows["e03-detailed-hinged-stinger"]["tensioner_set_tension_n"] == 150_000.0
    assert rows["e02-hinged-stinger-piggyback"]["pipe"]["outer_diameter_m"] == 0.3
    # E04 07_lines.yml, "Pipe": End A on Vessel1 at x = -30 m, z = 7.5 m, declination 90 deg;
    # sections 150 + 153.776 + 100 + 300 m; ContentsMethod "Free flooding"; no winch.
    e04 = rows["e04-articulated-stinger"]
    assert e04["stinger_type"] == "articulated"
    assert e04["line_length_m"] == pytest.approx(703.776, rel=1e-12)
    assert e04["vessel_end"] == {"x_m": -30.0, "z_m": 7.5, "declination_deg": 90.0}
    assert e04["contents_method"] == "free_flooding"
    assert e04["contents_density_kg_m3"] is None
    assert e04["tensioner_set_tension_n"] is None
    assert e04["stinger"]["radius_m"] is None
    # OrcaFlex Direction conventions and E04 03_environment.yml give propagation
    # towards 180 degrees, so the wave approaches from 0 degrees.
    wave_from_deg = 0.0
    assert (wave_from_deg + 180) % 360 == e04["source_environment"]["wave"]["direction_deg"]
    assert e04["source_environment"]["wave"] == {
        "type": "JONSWAP", "hs_m": 1.5, "tz_s": 8.0, "direction_deg": 180.0,
        "spectral_directions": 1, "spreading_exponent": None,
        "jonswap_parameters": "Automatic"}
    assert e04["source_environment"]["current_reference_speed_m_s"] == 0.5


def test_e01_explicit_geometry_stinger(rows):
    # E01 Explicit geometry stinger, 06_vessels.yml "Vessel1": SupportGeometrySpecification
    # Explicit, 13 supports (4 on "Vessel Supports Origin", 9 on "Stinger Supports Origin"),
    # so no bend radius is stated. 07_lines.yml "Pipe": End A on Vessel1 at x = -30 m,
    # z = 10.325 m, declination 90 deg; sections 120 + 205 + 50 + 220 m; no winch.
    explicit = rows["e01-explicit-stinger"]
    simple = rows["e01-simple-stinger"]
    assert explicit["stinger_type"] == "explicit_geometry_rigid"
    assert explicit["stinger"] == {"straight_length_m": None, "curved_length_m": None,
                                   "radius_m": None}
    assert explicit["explicit_support_count"] == 13
    vessel = _model(SOURCES["e01-explicit-stinger"][0], "06_vessels.yml")["Vessels"][0]
    assert vessel["SupportGeometrySpecification"] == "Explicit"
    assert len(vessel["Supports"]) == explicit["explicit_support_count"]
    assert explicit["line_length_m"] == 595.0
    assert explicit["vessel_end"] == {"x_m": -30.0, "z_m": 10.325, "declination_deg": 90.0}
    assert explicit["tensioner_set_tension_n"] is None
    # Same pipe, depth, sea state and current as the simple-geometry variant.
    for key in ("pipe", "water_depth_m", "source_environment", "seabed"):
        assert explicit[key] == simple[key], key
    spec = pipelay_cases.base_case_spec("e01-explicit-stinger", DIRECTORY)
    validate_case_spec(spec)
    assert spec["basis"]["status"] == "cited"
    assert spec["structure"]["explicit_support_count"] == 13
    assert "explicit_support_count" not in pipelay_cases.base_case_spec(
        "e01-simple-stinger", DIRECTORY)["structure"]


def test_line_type_section_properties_match_hand_values(rows):
    small = pipelay_cases.line_type(rows["e01-simple-stinger"])
    assert small["wall_thickness_m"] == pytest.approx(0.015, rel=1e-12)
    assert small["steel_mass_kg_per_m"] == pytest.approx(86.9318, rel=1e-6)
    assert small["axial_stiffness_n"] == pytest.approx(212e9 * 0.0110741, rel=1e-5)
    assert small["bending_stiffness_n_m2"] == pytest.approx(1.62726e7, rel=1e-5)
    assert small["displaced_mass_kg_per_m"] == pytest.approx(50.3146, rel=1e-6)
    assert small["smys_pa"] is None
    large = pipelay_cases.line_type(rows["e02-hinged-stinger-piggyback"])
    assert large["wall_thickness_m"] == pytest.approx(0.020, rel=1e-12)
    assert large["steel_mass_kg_per_m"] == pytest.approx(138.1044, rel=1e-6)


def test_base_case_spec_is_cited_and_schema_valid():
    spec = pipelay_cases.base_case_spec("e03-detailed-hinged-stinger", DIRECTORY)
    validate_case_spec(spec)
    assert spec["basis"]["status"] == "cited"
    assert "Orcina Ltd" in spec["basis"]["statement"]
    assert spec["structure"]["tensioner_set_tension_n"] == 150_000.0
    assert spec["structure"]["stinger"]["radius_m"] is None
    assert spec["environment"]["water_depth_m"] == 100.0
    e01 = pipelay_cases.base_case_spec("e01-simple-stinger", DIRECTORY)
    assert e01["structure"]["tensioner_note"].startswith("not established")
    assert e01["structure"]["contents_method"] == "uniform"
    e04 = pipelay_cases.base_case_spec("e04-articulated-stinger", DIRECTORY)
    validate_case_spec(e04)
    assert e04["structure"]["stinger_type"] == "articulated"
    assert e04["structure"]["contents_method"] == "free_flooding"
    assert e04["structure"]["contents_density_kg_per_m3"] is None


def test_worked_matrix_three_depths_three_sea_states_two_sizes():
    """Worked matrix: 2 pipe sizes (rows) x 3 water depths x 3 sea states = 18 cases."""
    depths = [100.0, 150.0, 200.0]
    seas = [{"type": "JONSWAP", "hs_m": hs, "tz_s": tz, "direction_deg": 180.0}
            for hs, tz in [(1.0, 5.0), (1.5, 6.0), (2.0, 7.0)]]
    cases = []
    for row_id in ("e01-simple-stinger", "e02-hinged-stinger-piggyback"):
        cases += pipelay_cases.expand_matrix(
            row_id, {"environment.water_depth_m": depths, "environment.wave": seas}, DIRECTORY)
    assert len(cases) == 18
    assert len({c["case_id"] for c in cases}) == 18
    for case in cases:
        validate_case_spec(case)
        assert case["basis"]["status"] == "synthetic"
        assert case["structure"]["line_length_m"] is None
        assert case["environment"]["water_depth_m"] == case["parameters"]["environment.water_depth_m"]
    sizes = {c["line_types"][0]["outer_diameter_m"] for c in cases}
    assert sizes == {0.25, 0.3}


def test_matrix_without_depth_keeps_the_cited_length():
    cases = pipelay_cases.expand_matrix(
        "e01-simple-stinger", {"environment.current.reference_speed_m_per_s": [0.5, 1.0]},
        DIRECTORY)
    assert [c["structure"]["line_length_m"] for c in cases] == [595.0, 595.0]


def _copy(tmp_path):
    target = tmp_path / "catalogue"
    shutil.copytree(DIRECTORY, target)
    return target


def _edit(directory, change):
    data = json.loads((directory / "data.json").read_text(encoding="utf-8"))
    change(data)
    (directory / "data.json").write_text(json.dumps(data), encoding="utf-8")


def test_rejects_inner_diameter_not_below_outer(tmp_path):
    directory = _copy(tmp_path)
    _edit(directory, lambda d: d["records"][0]["pipe"].update(inner_diameter_m=0.25))
    with pytest.raises(CatalogueValidationError, match="inner diameter"):
        pipelay_cases.load_pipelay_installation(directory)


def test_rejects_contents_density_that_disagrees_with_method(tmp_path):
    directory = _copy(tmp_path)
    _edit(directory, lambda d: d["records"][3].update(contents_density_kg_m3=1025.0))
    with pytest.raises(CatalogueValidationError, match="free flooding"):
        pipelay_cases.load_pipelay_installation(directory)
    directory = _copy(tmp_path / "second")
    _edit(directory, lambda d: d["records"][0].update(contents_density_kg_m3=None))
    with pytest.raises(CatalogueValidationError, match="uniform contents"):
        pipelay_cases.load_pipelay_installation(directory)


def test_rejects_radius_without_curved_length(tmp_path):
    directory = _copy(tmp_path)
    _edit(directory, lambda d: d["records"][0]["stinger"].update(curved_length_m=None))
    with pytest.raises(CatalogueValidationError, match="stinger radius"):
        pipelay_cases.load_pipelay_installation(directory)


def test_rejects_unresolved_citation_and_bad_units(tmp_path):
    directory = _copy(tmp_path)
    _edit(directory, lambda d: d["records"][0].update(citation_id="missing-source"))
    with pytest.raises(CatalogueValidationError, match="unresolved"):
        pipelay_cases.load_pipelay_installation(directory)
    directory = _copy(tmp_path / "second")
    _edit(directory, lambda d: d["units"].update(water_depth_m="ft"))
    with pytest.raises(CatalogueValidationError, match="units"):
        pipelay_cases.load_pipelay_installation(directory)


def test_unknown_row_is_refused():
    with pytest.raises(ValueError, match="no pipelay row"):
        pipelay_cases.pipelay_row("j-lay-example", DIRECTORY)


def test_matrix_recomputes_section_after_variation():
    # E01 steel and modulus, synthetic 260 mm OD and fresh water.
    (case,) = pipelay_cases.expand_matrix("e01-simple-stinger", {
        "line_types.0.outer_diameter_m": [0.26], "environment.seawater_density_kg_per_m3": [1000]})
    pipe = case["line_types"][0]
    area = math.pi * (0.26**2 - 0.22**2) / 4
    assert pipe["wall_thickness_m"] == pytest.approx(0.020)
    assert pipe["steel_mass_kg_per_m"] == pytest.approx(7850 * area)
    assert pipe["axial_stiffness_n"] == pytest.approx(212e9 * area)
    assert pipe["bending_stiffness_n_m2"] == pytest.approx(212e9 * math.pi * (0.26**4 - 0.22**4) / 64)
    assert pipe["displaced_mass_kg_per_m"] == pytest.approx(1000 * math.pi * 0.26**2 / 4)


@pytest.mark.parametrize("bore", [-0.22, 0.25, 0.26])
def test_invalid_pipe_bore(bore):
    row = pipelay_cases.pipelay_row("e01-simple-stinger")
    row["pipe"]["inner_diameter_m"] = bore
    with pytest.raises(ValueError):
        pipelay_cases.line_type(row)


def test_unmodelled_coating_cannot_omit_displacement():
    row = pipelay_cases.pipelay_row("e01-simple-stinger")
    row["pipe"]["coating_thickness_m"] = 0.01
    # The 270 mm coated diameter displaces 58.687 kg/m, but coating mass is unknown.
    with pytest.raises(ValueError, match="coating"):
        pipelay_cases.line_type(row)


@pytest.mark.parametrize("path,value", [("water_depth_m", -10), ("water_depth_m", 0),
                                        ("wave.hs_m", -3), ("wave.tz_s", -4), ("wave.tz_s", 0)])
def test_impossible_environment_axis(path, value):
    with pytest.raises(ValueError):
        pipelay_cases.expand_matrix("e01-simple-stinger", {"environment." + path: [value]})


def test_matrix_cannot_override_derived_thickness():
    with pytest.raises(ValueError, match="derived"):
        pipelay_cases.expand_matrix("e01-simple-stinger", {"line_types.0.wall_thickness_m": [0.1]})


def test_density_cases_own_their_lines_and_refuse_derived_axes():
    row_id = "e01-simple-stinger"
    line = pipelay_cases.line_type(pipelay_cases.pipelay_row(row_id))
    line["smys_pa"] = 355e6
    line.pop("smys_note")
    density = "environment.seawater_density_kg_per_m3"
    axes = {density: [np.int32(1025), np.int32(1000)]}
    with pytest.raises(ValueError, match="derived"):
        pipelay_cases.expand_matrix(row_id, {"line_types.0": [line], **axes})

    sea, fresh = pipelay_cases.expand_matrix(row_id, axes)
    first, second = sea["line_types"][0], fresh["line_types"][0]
    assert first is not second
    area = math.pi * 0.25**2 / 4  # E01 outside diameter in metres
    assert first["displaced_mass_kg_per_m"] == pytest.approx(1025 * area)
    assert second["displaced_mass_kg_per_m"] == pytest.approx(1000 * area)


def test_e04_matrix_switch_to_uniform_removes_flooding_note():
    case, = pipelay_cases.expand_matrix("e04-articulated-stinger", {
        "structure.contents_method": ["uniform"],
        "structure.contents_density_kg_per_m3": [0.0],
    })
    structure = case["structure"]
    assert structure["contents_density_kg_per_m3"] == 0
    assert "contents_note" not in structure


@pytest.mark.parametrize("field,value", [("contents_method", "uniform"),
                                         ("contents_method", "unknown"),
                                         ("contents_density_kg_per_m3", 1025)])
def test_e04_matrix_refuses_inconsistent_contents(field, value):
    with pytest.raises(ValueError, match="contents"):
        pipelay_cases.expand_matrix("e04-articulated-stinger", {f"structure.{field}": [value]})


def test_uniform_matrix_refuses_negative_contents_density():
    with pytest.raises(ValueError, match="contents_density"):
        pipelay_cases.expand_matrix("e01-simple-stinger", {
            "structure.contents_density_kg_per_m3": [-1.0]})
