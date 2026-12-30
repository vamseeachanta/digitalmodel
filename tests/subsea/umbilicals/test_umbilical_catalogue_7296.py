# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Umbilical line-type catalogue, loader and case generator (#7296).

Comparator: every catalogue value is re-read here from the public Orcina A02, A03,
A04 and C03 model files held in this repository. They use the OrcaFlex SI
unit system (m, te, kN), and the catalogue converts with exact factors
(1 te = 1000 kg, 1 kN = 1000 N). The submerged mass is checked against a hand
value for the A04 umbilical: 110.7072 - 1025 pi/4 0.248^2 = 110.7072 - 49.5128
= 61.1944 kg/m.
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
TE, KN = 1000.0, 1000.0
LINK_CONNECTION = "Connection, ConnectionX, ConnectionY, ConnectionZ, ConnectionzRelativeTo"
# row id -> (model folder, line type name)
LINE_TYPES = {
    "a03-umbilical": ("A03/A03 Jumper to high tower", "Umbilicals"),
    "a04-umbilical": ("A04/A04 Disconnecting turret system", "Umbilical"),
    "a04-umbilical-buoyancy": ("A04/A04 Disconnecting turret system", "Umb+Buoys"),
    "c03-umbilical": ("C03/C03 Turret moored FPSO", "Umbilical"),
    "c03-umbilical-buoyancy": ("C03/C03 Turret moored FPSO", "Umb+Buoys"),
    "a02-umbilical": ("A02/A02 Steep S", "Umb"),
}
# model folder -> folder whose line type rows it uses (field-by-field equal,
# see test_a02_pliant_s_umbilical_pair)
SHARED_LINE_TYPES = {"A02/A02 Pliant S": "A02/A02 Steep S"}
# configuration id -> (model folder, line name)
CONFIGURATIONS = {
    "a03-control-n": ("A03/A03 Jumper to high tower", "Control N"),
    "a04-umb": ("A04/A04 Disconnecting turret system", "Umb"),
    "c03-umb-1": ("C03/C03 Turret moored FPSO", "Umb 1"),
    "a02-umb-upper": ("A02/A02 Steep S", "Umb upper"),
    "a02-umb-lower": ("A02/A02 Steep S", "Umb lower"),
    "a02-pliant-s-umb-upper": ("A02/A02 Pliant S", "Umb upper"),
    "a02-pliant-s-umb-lower": ("A02/A02 Pliant S", "Umb lower"),
}


def _model(folder, part):
    path = EXAMPLES / folder / "includes" / part
    return yaml.safe_load(path.read_text(encoding="utf-8"))


def _named(items, name):
    (item,) = [x for x in items if x["Name"] == name]
    return item


def _number_or_none(value):
    return value if isinstance(value, (int, float)) and not isinstance(value, bool) else None


def _expected_line_type(row_id):
    folder, name = LINE_TYPES[row_id]
    assert _model(folder, "01_general.yml")["General"]["UnitsSystem"] == "SI"
    lt = _named(_model(folder, "05_line_types.yml")["LineTypes"], name)
    assert lt["Category"] == "General" and lt["ID"] == 0
    gj = float(lt["GJ"])
    radius = lt["MinRadius"][0]
    return {
        "outer_diameter_m": lt["OD"],
        "mass_per_length_kg_m": lt["MassPerUnitLength"] * TE,
        "bending_stiffness_n_m2": float(lt["EI"][0]) * KN,
        "axial_stiffness_n": float(lt["EA"]) * KN,
        # Catalogue convention for GJ. IncludeTorsion is a separate line setting.
        "torsional_stiffness_n_m2": gj * KN if gj > 0 else None,
        "minimum_bend_radius_m": radius,
        "normal_added_mass_coefficient": lt["Ca"][0],
        # A named drag variable (for example "Generic Drag") is not one number.
        "normal_drag_coefficient": _number_or_none(lt["Cd"][0]),
        "axial_drag_coefficient": _number_or_none(lt["Cd"][2]),
    }


def _expected_configuration(config_id):
    folder, name = CONFIGURATIONS[config_id]
    env = _model(folder, "03_environment.yml")["Environment"]
    depth = env.get("WaterDepth", env.get("SeabedOriginDepth"))
    line = _named(_model(folder, "07_lines.yml")["Lines"], name)
    connection = next(v for k, v in line.items() if k.startswith("Connection,"))
    types_folder = SHARED_LINE_TYPES.get(folder, folder)
    by_name = {LINE_TYPES[r][1]: r for r in LINE_TYPES if LINE_TYPES[r][0] == types_folder}
    expected = {
        "water_depth_m": depth,
        "seawater_density_kg_m3": env["Density"] * TE,
        "end_a": connection[0][0],
        "end_b": connection[1][0],
        "sections": [{"line_type_id": by_name[s[0]], "length_m": s[1]}
                     for s in line["LineType, Length, TargetSegmentLength"]],
    }
    tether = _expected_tether(folder, name)
    if tether is not None:
        expected["tether"] = tether
    return expected


def _expected_tether(folder, name):
    """The seabed tether link on the line in the example's 11_links.yml, or None."""
    path = ROOT / "docs/domains/orcaflex/examples/modular" / folder / "includes/11_links.yml"
    if not path.exists():
        return None
    links = [link for link in yaml.safe_load(path.read_text(encoding="utf-8"))["Links"]
             if any(c[0] == name for c in link[LINK_CONNECTION])]
    if not links:
        return None
    (link,) = links
    ends = {c[0]: c for c in link[LINK_CONNECTION]}
    anchor, on_line = ends["Anchored"], ends[name]
    return {
        "link": link["Name"],
        "link_type": link["LinkType"].lower(),
        "anchor_position_m": anchor[1:4],
        "line_arclength_m": on_line[3],
        "arclength_from": on_line[4],
        "unstretched_length_m": link["UnstretchedLength"],
        "axial_stiffness_n": float(link["Stiffness"]) * KN,
    }


def _assert_close(actual, expected, where=""):
    if isinstance(expected, dict):
        assert set(actual) >= set(expected), where
        for key in expected:
            _assert_close(actual[key], expected[key], f"{where}.{key}")
    elif isinstance(expected, list):
        assert len(actual) == len(expected), where
        for i, (a, e) in enumerate(zip(actual, expected)):
            _assert_close(a, e, f"{where}[{i}]")
    elif expected is None or isinstance(expected, str):
        assert actual == expected, where
    else:
        assert actual == pytest.approx(expected, rel=1e-12, abs=0.0), where


@pytest.fixture(scope="module")
def catalogue():
    return uc.load_umbilicals(DIRECTORY)


def test_line_types_match_their_source_models(catalogue):
    rows = catalogue["line_types"]
    assert set(rows) == set(LINE_TYPES)
    for row_id, row in rows.items():
        _assert_close(row, _expected_line_type(row_id), row_id)
        assert row["status"] == "cited"
        assert row["citation"]["catalogue_number"] == row_id[:3].upper()


def test_configurations_match_their_source_models(catalogue):
    configs = catalogue["configurations"]
    assert set(configs) == set(CONFIGURATIONS)
    for config_id, config in configs.items():
        _assert_close(config, _expected_configuration(config_id), config_id)


def test_only_tethered_lines_carry_a_tether(catalogue):
    configs = catalogue["configurations"]
    tethered = {cid for cid, row in configs.items() if "tether" in row}
    expected = {cid for cid, (folder, name) in CONFIGURATIONS.items()
                if _expected_tether(folder, name) is not None}
    assert tethered == expected == {"a02-pliant-s-umb-lower"}


def test_a02_pliant_s_umb_tether(catalogue):
    # A02 Pliant S 11_links.yml "Umb tether": on "Umb lower" at z = 55.4166666666668 m
    # from End B, anchored at (141.3592373, 18.75400319, 4) m; 2.2 m, 545e3 kN.
    tether = catalogue["configurations"]["a02-pliant-s-umb-lower"]["tether"]
    assert tether == {
        "link": "Umb tether", "link_type": "tether",
        "anchor_position_m": [141.3592373, 18.75400319, 4.0],
        "line_arclength_m": 55.4166666666668, "arclength_from": "End B",
        "unstretched_length_m": 2.2, "axial_stiffness_n": 545e6,
    }
    lower = catalogue["configurations"]["a02-pliant-s-umb-lower"]
    from_arch = sum(s["length_m"] for s in lower["sections"]) - tether["line_arclength_m"]
    assert from_arch == pytest.approx(48.5833333333)
    readme = " ".join((DIRECTORY / "README.md").read_text(encoding="utf-8").split())
    assert "near touchdown by the link `Umb tether`" in readme
    spec = uc.base_case_spec("a02-pliant-s-umb-lower", DIRECTORY)
    assert spec["structure"]["tether"] == tether
    assert "tether" not in uc.base_case_spec("a02-pliant-s-umb-upper", DIRECTORY)["structure"]


@pytest.mark.parametrize("field", ["outer_diameter_m", "mass_per_length_kg_m"])
@pytest.mark.parametrize("bad", [0, -1, float("nan"), float("inf"), True])
def test_line_type_rejects_invalid_row(catalogue, field, bad):
    row = catalogue["line_types"]["a04-umbilical"]
    with pytest.raises((TypeError, ValueError), match=field):
        uc.line_type({**row, field: bad}, 1025)


def test_torsion_setting_is_independent_of_stiffness(catalogue):
    for config in ("a03-control-n", "a04-umb", "c03-umb-1"):
        folder, name = CONFIGURATIONS[config]
        line = _named(_model(folder, "07_lines.yml")["Lines"], name)
        assert line["IncludeTorsion"] is False
    assert catalogue["line_types"]["a03-umbilical"]["torsional_stiffness_n_m2"] == 80_000
    props = uc.line_type(catalogue["line_types"]["a04-umbilical"], 1025)
    assert "IncludeTorsion" in props["torsional_note"]


def test_wave_labels_state_geometry_limit():
    note = (DIRECTORY / "README.md").read_text(encoding="utf-8")
    assert "Lazy and steep waves can share the same section order" in note
    assert "not established here without the solved touchdown geometry" in note


def test_spot_values(catalogue):
    a04 = catalogue["line_types"]["a04-umbilical"]
    # A04 05_line_types.yml "Umbilical": OD 0.248 m, 0.1107072 te/m, EI 45.758976 kN m^2,
    # EA 357.12e3 kN, MinRadius 3.3 m (stored as 3.29999995231628).
    assert a04["outer_diameter_m"] == 0.248
    assert a04["mass_per_length_kg_m"] == pytest.approx(110.7072, rel=1e-12)
    assert a04["bending_stiffness_n_m2"] == pytest.approx(45_758.976, rel=1e-12)
    assert a04["axial_stiffness_n"] == pytest.approx(357.12e6, rel=1e-12)
    assert a04["minimum_bend_radius_m"] == pytest.approx(3.3, rel=1e-7)
    assert a04["torsional_stiffness_n_m2"] is None
    a03 = catalogue["line_types"]["a03-umbilical"]
    assert a03["torsional_stiffness_n_m2"] == pytest.approx(80_000.0, rel=1e-12)
    assert a03["minimum_bend_radius_m"] is None
    assert a03["normal_drag_coefficient"] is None
    c03b = catalogue["line_types"]["c03-umbilical-buoyancy"]
    assert c03b["outer_diameter_m"] == 0.8038
    assert c03b["normal_drag_coefficient"] == 0.73
    assert catalogue["configurations"]["a04-umb"]["water_depth_m"] == 200
    assert [s["length_m"] for s in catalogue["configurations"]["a04-umb"]["sections"]] == [
        95, 65, 100]
    assert catalogue["configurations"]["a03-control-n"]["water_depth_m"] == 1350
    assert catalogue["configurations"]["c03-umb-1"]["water_depth_m"] == 80


def test_a02_steep_s_umbilical_pair(catalogue):
    # A02 Steep S 05_line_types.yml "Umb": OD 0.254 m, 0.1161288 te/m, EI 49.161192 kN m^2,
    # EA 365.76e3 kN, GJ 0, MinRadius blank, Cd "Generic drag" (a table), axial Cd 0.008.
    umb = catalogue["line_types"]["a02-umbilical"]
    assert umb["outer_diameter_m"] == 0.254
    assert umb["mass_per_length_kg_m"] == pytest.approx(116.1288, rel=1e-12)
    assert umb["bending_stiffness_n_m2"] == pytest.approx(49_161.192, rel=1e-12)
    assert umb["axial_stiffness_n"] == pytest.approx(365.76e6, rel=1e-12)
    assert umb["torsional_stiffness_n_m2"] is None
    assert umb["minimum_bend_radius_m"] is None
    assert umb["normal_drag_coefficient"] is None
    assert umb["axial_drag_coefficient"] == 0.008
    # 07_lines.yml: "Umb upper" FPSO to 6D buoy Arch, 5 + 120 + 12 m;
    # "Umb lower" Arch to the anchor, 8 + 32 + 5 m; 100 m of water.
    upper = catalogue["configurations"]["a02-umb-upper"]
    lower = catalogue["configurations"]["a02-umb-lower"]
    assert (upper["configuration"], upper["end_a"], upper["end_b"]) == (
        "steep_s_upper", "FPSO", "Arch")
    assert (lower["configuration"], lower["end_a"], lower["end_b"]) == (
        "steep_s_lower", "Arch", "Anchored")
    assert [s["length_m"] for s in upper["sections"]] == [5, 120, 12]
    assert [s["length_m"] for s in lower["sections"]] == [8, 32, 5]
    assert upper["water_depth_m"] == lower["water_depth_m"] == 100
    spec = uc.base_case_spec("a02-umb-upper", DIRECTORY)
    validate_case_spec(spec)
    assert spec["structure"]["total_length_m"] == 137
    assert uc.base_case_spec("a02-umb-lower", DIRECTORY)["structure"]["total_length_m"] == 45
    # Submerged mass: 0.254^2 = 0.064516; 805.0331 x 0.064516 = 51.938 kg/m;
    # 116.1288 - 51.938 = 64.191 kg/m.
    props = uc.line_type(umb, 1025.0)
    assert props["submerged_mass_kg_per_m"] == pytest.approx(64.191, abs=5e-4)


def test_a02_pliant_s_umbilical_pair(catalogue):
    # A02 Pliant S 05_line_types.yml "Umb" equals the A02 Steep S "Umb" field by field,
    # so both pairs use the one line type row a02-umbilical.
    steep = _named(_model("A02/A02 Steep S", "05_line_types.yml")["LineTypes"], "Umb")
    pliant = _named(_model("A02/A02 Pliant S", "05_line_types.yml")["LineTypes"], "Umb")
    assert steep == pliant
    # 07_lines.yml: "Umb upper" FPSO to 6D buoy Arch, 5 + 118 + 12 m;
    # "Umb lower" Arch to the anchor, 9 + 95 m; 100 m of water.
    upper = catalogue["configurations"]["a02-pliant-s-umb-upper"]
    lower = catalogue["configurations"]["a02-pliant-s-umb-lower"]
    assert (upper["configuration"], upper["end_a"], upper["end_b"]) == (
        "pliant_s_upper", "FPSO", "Arch")
    assert (lower["configuration"], lower["end_a"], lower["end_b"]) == (
        "pliant_s_lower", "Arch", "Anchored")
    assert {s["line_type_id"] for s in upper["sections"] + lower["sections"]} == {"a02-umbilical"}
    assert [s["length_m"] for s in upper["sections"]] == [5, 118, 12]
    assert [s["length_m"] for s in lower["sections"]] == [9, 95]
    assert upper["water_depth_m"] == lower["water_depth_m"] == 100
    # 03_environment.yml Density 1.025 te/m^3 = 1025 kg/m^3.
    assert upper["seawater_density_kg_m3"] == lower["seawater_density_kg_m3"] == 1025.0
    assert uc.base_case_spec("a02-pliant-s-umb-upper", DIRECTORY)["structure"][
        "total_length_m"] == 135
    assert uc.base_case_spec("a02-pliant-s-umb-lower", DIRECTORY)["structure"][
        "total_length_m"] == 104


def test_derived_masses_match_hand_values(catalogue):
    props = uc.line_type(catalogue["line_types"]["a04-umbilical"], 1025.0)
    # 1025 pi/4 = 805.0331; 0.248^2 = 0.061504; 805.0331 x 0.061504 = 49.5128 kg/m;
    # 110.7072 - 49.5128 = 61.1944 kg/m. Tolerance: half a unit in the last digit.
    assert props["displaced_mass_kg_per_m"] == pytest.approx(49.5128, abs=5e-5)
    assert props["submerged_mass_kg_per_m"] == pytest.approx(61.1944, abs=5e-5)
    # The A04 buoyancy section floats: 0.58497^2 = 0.342190; 805.0331 x 0.342190
    # = 275.474 kg/m; 209.304 - 275.474 = -66.170 kg/m.
    buoyant = uc.line_type(catalogue["line_types"]["a04-umbilical-buoyancy"], 1025.0)
    assert buoyant["displaced_mass_kg_per_m"] == pytest.approx(275.474, abs=5e-4)
    assert buoyant["submerged_mass_kg_per_m"] == pytest.approx(-66.170, abs=5e-4)


def test_base_case_spec_is_cited_and_schema_valid():
    spec = uc.base_case_spec("a04-umb", DIRECTORY)
    validate_case_spec(spec)
    assert spec["basis"]["status"] == "cited"
    assert "Orcina Ltd" in spec["basis"]["statement"]
    assert spec["structure"]["configuration"] == "lazy_wave"
    assert spec["structure"]["total_length_m"] == 260
    assert [lt["name"] for lt in spec["line_types"]] == ["a04-umbilical", "a04-umbilical-buoyancy"]
    assert spec["environment"]["water_depth_m"] == 200
    assert uc.base_case_spec("a03-control-n", DIRECTORY)["structure"]["configuration"] == (
        "jumper")


def test_worked_matrix_three_depths_three_sea_states_two_umbilicals():
    """Worked matrix: 2 configurations x 3 water depths x 3 sea states = 18 cases."""
    depths = [100.0, 200.0, 300.0]
    seas = [{"type": "JONSWAP", "hs_m": hs, "tp_s": tp} for hs, tp in
            [(2.0, 8.0), (4.0, 10.0), (6.0, 12.0)]]
    cases = []
    for config_id in ("a04-umb", "c03-umb-1"):
        cases += uc.expand_matrix(
            config_id, {"environment.water_depth_m": depths, "environment.wave": seas},
            DIRECTORY)
    assert len(cases) == 18
    assert len({c["case_id"] for c in cases}) == 18
    for case in cases:
        validate_case_spec(case)
        assert case["basis"]["status"] == "synthetic"
        assert case["environment"]["water_depth_m"] == case["parameters"][
            "environment.water_depth_m"]
        assert case["structure"]["total_length_m"] is None


def _copy(tmp_path):
    target = tmp_path / "catalogue"
    shutil.copytree(DIRECTORY, target)
    return target


def _edit(directory, change):
    data = json.loads((directory / "data.json").read_text(encoding="utf-8"))
    change(data)
    (directory / "data.json").write_text(json.dumps(data), encoding="utf-8")


@pytest.mark.parametrize("end", ["End A", "End B"])
def test_tether_cannot_extend_beyond_line(tmp_path, end):
    directory = _copy(tmp_path)
    config_id = "a02-pliant-s-umb-lower"

    def set_attachment(data, distance):
        row = next(c for c in data["configurations"] if c["id"] == config_id)
        row["tether"].update(arclength_from=end, line_arclength_m=distance)

    # A02 Pliant S, 07_lines.yml: the lower line has 9 m and 95 m sections.
    _edit(directory, lambda data: set_attachment(data, 104))
    assert uc.base_case_spec(config_id, directory)["structure"]["total_length_m"] == 104
    _edit(directory, lambda data: set_attachment(data, 105))
    with pytest.raises(CatalogueValidationError, match="line_arclength_m"):
        uc.base_case_spec(config_id, directory)


def test_rejects_section_with_unknown_line_type(tmp_path):
    directory = _copy(tmp_path)
    _edit(directory, lambda d: d["configurations"][0]["sections"][0].update(
        line_type_id="missing"))
    with pytest.raises(CatalogueValidationError, match="unknown line type"):
        uc.load_umbilicals(directory)


def test_rejects_unresolved_citation_and_bad_units(tmp_path):
    directory = _copy(tmp_path)
    _edit(directory, lambda d: d["line_types"][0].update(citation_id="missing-source"))
    with pytest.raises(CatalogueValidationError, match="unresolved"):
        uc.load_umbilicals(directory)
    directory = _copy(tmp_path / "second")
    _edit(directory, lambda d: d["units"].update(outer_diameter_m="mm"))
    with pytest.raises(CatalogueValidationError, match="units"):
        uc.load_umbilicals(directory)


def test_unknown_configuration_is_refused():
    with pytest.raises(ValueError, match="no umbilical configuration"):
        uc.base_case_spec("steep-wave-example", DIRECTORY)


def test_umb_tether_anchor_is_on_the_seabed_side(catalogue):
    # The anchor z (4 m above the 100 m seabed origin) lies within the water depth.
    lower = catalogue["configurations"]["a02-pliant-s-umb-lower"]
    assert 0.0 <= lower["tether"]["anchor_position_m"][2] < lower["water_depth_m"]
    assert lower["tether"]["line_arclength_m"] < sum(s["length_m"] for s in lower["sections"])
