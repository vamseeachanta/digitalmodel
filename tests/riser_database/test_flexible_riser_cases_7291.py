"""Flexible riser configuration catalogue, neutral cases and OrcaFlex bridge (#7291).

Rows come from the converted public OrcaFlex examples A01 held in
docs/domains/orcaflex/examples/modular/A01/, and the lazy-S row from
docs/domains/orcaflex/examples/modular/A02/A02 Lazy S simple/includes/:
07_lines.yml (line '10" riser N'), 05_line_types.yml ('10"'), 08_buoys.yml
(6D buoy 'Arch'), 10_constraints.yml ('10" riser N clamp'), 03_environment.yml.
"""

from __future__ import annotations

import json
import math
import shutil
from pathlib import Path

import numpy as np
import pytest
import yaml

from digitalmodel.data_systems.engineering_databases import CatalogueValidationError
from digitalmodel.riser_database.flexible_riser_cases import (
    DATABASE_DIR,
    expand_cases,
    extract_row,
    load_flexible_rows,
    to_modular_spec,
)

ROOT = Path(__file__).resolve().parents[2]
WAVES = [{"name": "source", "height_m": 6.0, "period_s": 7.0},
         {"name": "h4", "height_m": 4.0, "period_s": 6.0},
         {"name": "h8", "height_m": 8.0, "period_s": 9.0}]


@pytest.fixture(scope="module")
def rows():
    # The untethered A01 rows; the A02 lazy-S row is tested below, the A01
    # pliant-wave rows in test_flexible_riser_pliant_wave_7291.py and
    # test_flexible_riser_pliant_wave_detailed_7291.py.
    return [row for row in load_flexible_rows(DATABASE_DIR)
            if row["citation"]["catalogue_number"] == "A01"
            and row["configuration"] not in ("pliant_wave", "pliant_wave_detailed")]


def test_three_cited_configurations(rows):
    assert [row["configuration"] for row in rows] == ["catenary", "lazy_wave", "steep_wave"]
    assert {row["citation"]["catalogue_number"] for row in rows} == {"A01"}


@pytest.mark.parametrize("index", [0, 1, 2])
def test_row_equals_its_example_extraction(rows, index):
    row = rows[index]
    expected = extract_row(ROOT / row["source_dir"], row["line_name"])
    for key, value in expected.items():
        got = row[key]
        if key == "seabed":
            got = {name: got[name] for name in value}
        assert _same(got, value), key


@pytest.fixture
def lazy_wave_line_types(rows, tmp_path):
    includes = tmp_path / "includes"
    shutil.copytree(ROOT / rows[1]["source_dir"] / "includes", includes)
    return includes / "05_line_types.yml"


@pytest.mark.parametrize("decimal, exponent", [
    ("- 0.008", "- 8e-3"),
    ("- 0.44180532849625226", "- 44180532849625226e-17"),
    ("AxialDragLiftDiameter: 0.3556", "AxialDragLiftDiameter: 3556e-4"),
    ("OD: 0.3556", "OD: 3556e-4"),  # bare pipe defaults axial diameter to OD
    ("StressOD: 0.3556", "StressOD: 3556e-4"),
    ("StressID: 0.254", "StressID: 254e-3"),
])
def test_lazy_wave_yaml_exponents_match_decimal_line_types(
        rows, tmp_path, lazy_wave_line_types, decimal, exponent):
    row = rows[1]
    source = lazy_wave_line_types.read_text(encoding="utf-8")
    assert decimal in source
    lazy_wave_line_types.write_text(source.replace(decimal, exponent, 1), encoding="utf-8")

    extracted = extract_row(tmp_path, row["line_name"])
    assert extracted["line_types"] == row["line_types"]


@pytest.mark.parametrize("field, token", [
    ("StressOD", "0e0"), ("StressID", "-1e-3"),
    ("StressOD", ".nan"), ("StressID", "1e999"),
    ("StressOD", "true"), ("StressID", "254e-"),
])
def test_invalid_source_stress_diameter_is_refused(
        rows, tmp_path, lazy_wave_line_types, field, token):
    source = lazy_wave_line_types.read_text(encoding="utf-8")
    changed = source.replace(f"{field}: ~", f"{field}: {token}", 1)
    lazy_wave_line_types.write_text(changed, encoding="utf-8")
    with pytest.raises((TypeError, ValueError), match="stress"):
        extract_row(tmp_path, rows[1]["line_name"])


def _same(a, b):
    if isinstance(a, dict):
        return a.keys() == b.keys() and all(_same(a[k], b[k]) for k in a)
    if isinstance(a, list):
        return len(a) == len(b) and all(_same(x, y) for x, y in zip(a, b))
    if isinstance(a, float) or isinstance(b, float):
        return a == pytest.approx(b, rel=1e-12)
    return a == b


def test_spot_values_and_criteria(rows):
    flexible = rows[0]["line_types"]['10" flexible variable Cd']
    # A01 Catenary riser, 05_line_types.yml: 0.1842262 te/m, EI 124.86942768 kN.m2,
    # EA 711.2e3 kN, MBR 3.675 m, allowable tension 5000 kN, OD 0.3556 m.
    assert flexible["mass_per_length_kg_m"] == pytest.approx(184.2262)
    assert flexible["bending_stiffness_nm2"] == pytest.approx(124869.42768)
    assert flexible["axial_stiffness_n"] == pytest.approx(711.2e6)
    assert flexible["minimum_bend_radius_m"] == 3.675
    assert flexible["allowable_tension_n"] == pytest.approx(5.0e6)
    assert rows[0]["water_depth_m"] == 100.0
    assert sum(s["length_m"] for s in rows[0]["sections"]) == 130.0
    # Lazy wave: 50 m buoyed section between 80 m and 130 m from End A.
    arcs = [s["length_m"] for s in rows[1]["sections"]]
    assert rows[1]["sections"][2]["line_type"] == '10"+Floats'
    assert sum(arcs[:2]) == 80.0 and arcs[2] == 50.0
    # Steep wave: End B on the base, 4.5 m above the seabed, pointing up (180 deg).
    assert rows[2]["end_b"]["position_m"][2] == 4.5
    assert rows[2]["end_b"]["declination_deg"] == 180.0


def test_worked_matrix_3_configurations_3_waves_3_offsets(rows):
    cases = expand_cases(rows, waves=WAVES, vessel_offsets_m=[-5.0, 0.0, 5.0])
    assert len(cases) == 27
    assert len({c["case_id"] for c in cases}) == 27
    mean = next(c for c in cases if c["case_id"] == "orcina-a01-lazy-wave_source_x0")
    assert mean["environment"]["wave_source"].startswith("cited")
    assert mean["geometry"]["end_a"]["host_position_m"] == [-35.0, 0.0, 0.0]
    # The anchor (x = 89.5) lies at larger x than End A (x = -33.27), so +5 m is a near offset.
    near = next(c for c in cases if c["case_id"] == "orcina-a01-lazy-wave_h8_x5")
    assert near["geometry"]["end_a"]["host_position_m"][0] == -30.0
    assert near["load_case"]["offset_relative_to_anchor"] == "near"
    assert near["environment"]["wave_source"] == "parametric input, not site data"
    assert near["criteria"]['10" flexible']["minimum_bend_radius_m"] == 3.675
    assert mean["soil"]["soil_type"].startswith("not established")
    # The source rows are not mutated by an offset.
    assert rows[1]["end_a"]["host_position_m"] == [-35.0, 0.0, 0.0]


def test_modular_specs_validate_and_build(rows, tmp_path):
    from digitalmodel.solvers.orcaflex.modular_generator import ModularModelGenerator
    from digitalmodel.solvers.orcaflex.modular_generator.schema import ProjectInputSpec

    for case in expand_cases(rows, waves=WAVES[:1], vessel_offsets_m=[0.0]):
        spec = ProjectInputSpec.model_validate(to_modular_spec(case))
        line = spec.riser.lines[0]
        assert line.get_total_length() == pytest.approx(case["geometry"]["total_length_m"])
        out = tmp_path / case["case_id"]
        ModularModelGenerator.from_spec(spec).generate(out)
        lines = yaml.safe_load((out / "includes" / "07_riser_lines.yml").read_text())
        assert lines
    floats = next(lt for lt in spec.riser.line_types if lt.description == '10"+Floats')
    # Drag on the 0.3556 m drag diameter is kept: Cd x 0.3556 / OD.
    assert floats.drag_coefficient == pytest.approx(2.0698312710911 * 0.3556 / 0.807385172021384)
    assert floats.min_bend_radius == 3.675


@pytest.fixture
def lazy_wave_floats(rows, tmp_path):
    from digitalmodel.solvers.orcaflex.modular_generator import ModularModelGenerator
    from digitalmodel.solvers.orcaflex.modular_generator.schema import ProjectInputSpec

    case, = expand_cases([rows[1]], waves=WAVES[:1], vessel_offsets_m=[0])
    spec = ProjectInputSpec.model_validate(to_modular_spec(case))
    ModularModelGenerator.from_spec(spec).generate(tmp_path)
    path = tmp_path / "includes" / "05_riser_line_types.yml"
    types = yaml.safe_load(path.read_text(encoding="utf-8"))["LineTypes"]
    return next(lt for lt in types if lt["Name"] == "lt2")


def test_float_axial_loads(lazy_wave_floats):
    # A01 Lazy wave, 05_line_types.yml, 10"+Floats. Axial drag at 1 m/s
    # uses the wetted perimeter, added mass uses displaced area.
    lt = lazy_wave_floats
    diameter = lt["AxialDragLiftDiameter"] or lt["OD"]
    assert lt["Cd"][2] * diameter == pytest.approx(0.387687694038245 * 0.3556)
    assert lt["Ca"][2] == pytest.approx(0.441805328496252)
    assert 0.5 * 1025 * math.pi * diameter * lt["Cd"][2] == pytest.approx(221.96654)
    assert 1025 * math.pi / 4 * lt["OD"]**2 * lt["Ca"][2] == pytest.approx(231.84954)


def test_float_wall_stress(lazy_wave_floats):
    # A01 Lazy wave, 05_line_types.yml, 10"+Floats. Stress in MPa at 1 MN.
    od, bore = lazy_wave_floats["StressOD"], lazy_wave_floats["StressID"]
    assert (od, bore) == (0.3556, 0.254)
    assert 4 / (math.pi * (od**2 - bore**2)) == pytest.approx(20.55755)


def _floats_case(rows, **overrides):
    case, = expand_cases([rows[1]], waves=WAVES[:1], vessel_offsets_m=[0])
    props = case["materials"]["line_types"]['10"+Floats']
    # Float OD 0.8073851720213842 m, bore 0.254 m, stress OD/ID 0.3556/0.254 m.
    assert props["outer_diameter_m"] == pytest.approx(0.8073851720213842)
    assert props["inner_diameter_m"] == 0.254
    assert (props["stress_od_m"], props["stress_id_m"]) == (0.3556, 0.254)
    props.update(overrides)
    return case


@pytest.mark.parametrize("field, label", [
    ("axial_drag_diameter_m", "axial drag diameter"),
    ("outer_diameter_m", "outer diameter"),
])
@pytest.mark.parametrize("value", [
    0.0, -1, float("nan"), float("inf"), None, True, np.bool_(True), np.ma.masked,
    np.timedelta64(1, "s"), np.datetime64("2026-01-01"), 1 + 0j, "bad",
])
def test_invalid_drag_scaling_diameter_is_refused(rows, field, label, value):
    case = _floats_case(rows, **{field: value})
    with pytest.raises((TypeError, ValueError), match=label):
        to_modular_spec(case)


def test_missing_axial_drag_diameter_column_is_refused(rows):
    case = _floats_case(rows)
    for props in case["materials"]["line_types"].values():
        del props["axial_drag_diameter_m"]
    with pytest.raises(TypeError, match="axial drag diameter"):
        to_modular_spec(case)


@pytest.mark.parametrize("field", ["axial_drag_coefficient", "axial_added_mass_coefficient"])
@pytest.mark.parametrize("value", [-1, float("nan"), np.bool_(False), np.timedelta64(1, "s")])
def test_invalid_axial_coefficients_are_refused(rows, field, value):
    with pytest.raises((TypeError, ValueError), match="axial"):
        to_modular_spec(_floats_case(rows, **{field: value}))


def test_zero_axial_cd_with_positive_diameter_is_kept(rows):
    case = _floats_case(rows, axial_drag_diameter_m=np.int32(1), axial_drag_coefficient=0.0)
    types = to_modular_spec(case)["riser"]["line_types"]
    assert next(lt for lt in types if lt["name"] == "lt2")["axial_drag_coefficient"] == 0.0


@pytest.mark.parametrize("stress_od, stress_id", [
    (0.254, None),      # null ID is the line ID 0.254 m: zero wall area
    (None, 0.81),       # null OD is the float OD 0.8073851720213842 m < 0.81 m
    (0.254, 0.3556),    # reversed: 0.254**2 - 0.3556**2 < 0
    (0.3, 0.3),
])
def test_stress_diameters_without_wall_are_refused(rows, stress_od, stress_id):
    case = _floats_case(rows, stress_od_m=stress_od, stress_id_m=stress_id)
    with pytest.raises(ValueError, match="stress ID .* must be less than stress OD"):
        to_modular_spec(case)


@pytest.mark.parametrize("field, value", [
    ("stress_od_m", float("nan")), ("stress_od_m", 0.0), ("stress_od_m", -0.3556),
    ("stress_od_m", True), ("stress_od_m", np.bool_(True)), ("stress_od_m", "0.3556"),
    ("stress_od_m", np.timedelta64(1, "s")), ("stress_od_m", 0.3556 + 0j),
    ("stress_id_m", float("nan")), ("stress_id_m", -0.1), ("stress_id_m", False),
    ("stress_id_m", np.ma.masked), ("stress_id_m", np.datetime64("2026-01-01")),
])
def test_bad_stress_diameter_is_refused(rows, field, value):
    case = _floats_case(rows, **{field: value})
    with pytest.raises((TypeError, ValueError)):
        to_modular_spec(case)


@pytest.mark.parametrize("stress_od, stress_id", [
    (None, None), (0.3556, 0.254), (None, 0.0), (np.int32(1), np.float32(0.25)),
])
def test_stress_diameters_with_wall_are_kept(rows, stress_od, stress_id):
    spec = to_modular_spec(_floats_case(rows, stress_od_m=stress_od, stress_id_m=stress_id))
    entry = next(lt for lt in spec["riser"]["line_types"] if lt["description"] == '10"+Floats')
    assert (entry["stress_od"], entry["stress_id"]) == (stress_od, stress_id)


def test_case_anchor_is_independent(rows):
    row = dict(rows[0], end_b=dict(rows[0]["end_b"], position_m=[57.0, 0.0, 0.1778]))
    first, second = expand_cases([row], waves=WAVES[:1], vessel_offsets_m=[0, 5])
    first["geometry"]["end_b"]["position_m"][0] = 100
    assert second["geometry"]["end_b"]["position_m"][0] == 57
    assert row["end_b"]["position_m"][0] == 57


@pytest.mark.parametrize("filename, original, replacement, error", [
    ("07_lines.yml", "Anchored", "Fixed", "End B"),
    ("03_environment.yml", "WaveType: Dean stream", "WaveType: Airy", "WaveType"),
    ("03_environment.yml", "WaveType: Dean stream", "", "WaveType"),
])
def test_unsupported_source_is_refused(rows, tmp_path, filename, original, replacement, error):
    row = rows[0]
    includes = tmp_path / "includes"
    shutil.copytree(ROOT / row["source_dir"] / "includes", includes)
    path = includes / filename
    text = path.read_text(encoding="utf-8")
    assert original in text
    path.write_text(text.replace(original, replacement), encoding="utf-8")
    with pytest.raises(ValueError, match=error):
        extract_row(tmp_path, row["line_name"])


def test_bad_inputs_are_refused(rows):
    with pytest.raises(ValueError):
        expand_cases(rows, waves=WAVES, vessel_offsets_m=[])
    with pytest.raises(ValueError):
        expand_cases(rows, waves=[{"name": "x", "height_m": -1.0, "period_s": 5.0}],
                     vessel_offsets_m=[0.0])
    with pytest.raises(ValueError):
        expand_cases(rows, waves=WAVES, vessel_offsets_m=[float("inf")])


def _copy(tmp_path):
    target = tmp_path / "flexible_riser_configurations"
    shutil.copytree(DATABASE_DIR, target)
    return target


def test_undefined_section_line_type_is_refused(tmp_path):
    target = _copy(tmp_path)
    data = json.loads((target / "data.json").read_text())
    data["records"][0]["sections"][0]["line_type"] = "missing"
    (target / "data.json").write_text(json.dumps(data))
    with pytest.raises(CatalogueValidationError):
        load_flexible_rows(target)


def test_unreferenced_citation_is_refused(tmp_path):
    target = _copy(tmp_path)
    data = json.loads((target / "data.json").read_text())
    data["records"] = [row for row in data["records"]
                       if row["citation_id"] != "orcina-a01-steep-wave-riser"]
    (target / "data.json").write_text(json.dumps(data))
    with pytest.raises(CatalogueValidationError):
        load_flexible_rows(target)


# A02 Lazy S simple: lazy-S row with its mid-water arch.
LAZY_S_WAVES = [{"name": "source", "height_m": 7.0, "period_s": 12.0}]
@pytest.fixture(scope="module")
def lazy_s():
    rows = [row for row in load_flexible_rows(DATABASE_DIR) if row["configuration"] == "lazy_s"]
    assert len(rows) == 1
    return rows[0]


def test_lazy_s_row_equals_its_example_extraction(lazy_s):
    expected = extract_row(ROOT / lazy_s["source_dir"], lazy_s["line_name"])
    for key, value in expected.items():
        got = lazy_s[key]
        if key == "seabed":
            got = {name: got[name] for name in value}
        assert got == value, key


def test_lazy_s_spot_values(lazy_s):
    assert lazy_s["citation"]["catalogue_number"] == "A02"
    assert lazy_s["water_depth_m"] == 100.0
    # Sections 123 + 12 + 1 + 5 + 70 + 20 + 30 m.
    assert sum(s["length_m"] for s in lazy_s["sections"]) == 261.0
    assert lazy_s["end_b"]["position_m"] == [-203.5, 3.0, 0.1778]
    assert lazy_s["contents"]["density_kg_m3"] == pytest.approx(429.0)
    riser = lazy_s["line_types"]['10"']
    assert riser["mass_per_length_kg_m"] == pytest.approx(184.2262)
    # The example states no minimum bend radius or allowable tension.
    assert riser["minimum_bend_radius_m"] is None
    assert riser["allowable_tension_n"] is None
    arch = lazy_s["mid_water_arch"]
    assert arch["buoy"] == "Arch"
    assert arch["buoy_mass_kg"] == pytest.approx(102300.0)
    assert arch["buoy_volume_m3"] == 183.2
    assert arch["buoy_initial_position_m"] == [-102.0, 0.0, -44.0]
    assert arch["clamp"] == '10" riser N clamp'
    assert arch["clamp_position_on_buoy_m"] == [0.0, -3.0, 0.19]
    assert arch["clamp_arclengths_m"] == [135.0, 136.0]
    assert lazy_s["source_environment"]["wave"] == {
        "type": "dean_stream", "height_m": 7.0, "period_s": 12.0, "direction_deg": 315.0}


def test_lazy_s_cases_carry_the_arch_and_name_the_missing_criteria(lazy_s):
    cases = expand_cases([lazy_s], waves=LAZY_S_WAVES, vessel_offsets_m=[-5.0, 0.0, 5.0])
    assert len(cases) == 3
    case = cases[1]
    assert case["geometry"]["mid_water_arch"]["clamp_arclengths_m"] == [135.0, 136.0]
    criteria = case["criteria"]['10"']
    assert criteria["minimum_bend_radius_m"].startswith("not established")
    assert criteria["allowable_tension_n"].startswith("not established")


def test_bridge_refuses_a_mid_water_arch_it_cannot_build(lazy_s):
    case = expand_cases([lazy_s], waves=LAZY_S_WAVES, vessel_offsets_m=[0.0])[0]
    with pytest.raises(ValueError, match="mid-water arch"):
        to_modular_spec(case)
