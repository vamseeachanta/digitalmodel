"""#7295 slice: modular-generator writer for the hybrid riser tower neutral case.

``hybrid_riser_tower_cases.to_modular_spec`` writes one neutral case of the
A03 riser tower row as a ``ProjectInputSpec`` dictionary (m, te, kN). The
comparators are the catalogue row, which a committed test keeps equal to the
public OrcaFlex example A03 "Jumper to high tower" (converted copy in
``docs/domains/orcaflex/examples/modular/A03/``), and closed-form section
properties (``math`` only). No OrcaFlex licence is used.
"""

from __future__ import annotations

import copy
import datetime
import json
import math
import shutil
from collections import Counter

import numpy as np
import pytest
import yaml

from digitalmodel.riser_database import hybrid_riser_tower_cases as hrt
from digitalmodel.solvers.orcaflex.modular_generator import ModularModelGenerator
from digitalmodel.solvers.orcaflex.modular_generator.schema import ProjectInputSpec

BRIDGE = {
    "axial_drag_coefficient": 0.008, "segment_length_m": 10.0,
    "end_bending_stiffness_kn_m_per_rad": 1.0e8,
    "seabed_normal_stiffness_kn_m_m2": 100.0, "seabed_shear_stiffness_kn_m_m2": 100.0,
}
BAD_NUMBERS = [True, np.bool_(False), np.ma.masked, math.nan, math.inf, None,
               np.timedelta64(1, "s"), datetime.timedelta(seconds=1),
               np.datetime64("2000-01-01"), datetime.datetime(2000, 1, 1),
               1 + 0j, "1 m"]


@pytest.fixture(scope="module")
def case():
    rows = hrt.load_tower_rows()
    return hrt.expand_cases(rows, sea_states=[{"name": "source"}],
                            riser_contents_kg_m3=[860.0])[0]


@pytest.mark.parametrize("bending", [BRIDGE["end_bending_stiffness_kn_m_per_rad"], np.int64(0)],
                         ids=["source_case", "zero_bending"])
def test_a03_generated_connections_keep_fixed_twist_at_both_ends(case, tmp_path, bending):
    key = ("ConnectionxBendingStiffness, ConnectionyBendingStiffness, "
           "ConnectionTwistingStiffness, ConnectionDamping")
    source = hrt.ROOT / case["sources"]["source_dir"] / "includes" / "07_lines.yml"
    original = {line["Name"]: line for line in yaml.safe_load(source.read_text())["Lines"]}
    # A zero bending override must still leave twist fixed.
    bridge = dict(BRIDGE, end_bending_stiffness_kn_m_per_rad=bending)
    spec = ProjectInputSpec(**hrt.to_modular_spec(case, bridge=bridge))
    ModularModelGenerator.from_spec(spec).generate(tmp_path)
    generated = tmp_path / "includes" / "07_riser_lines.yml"
    lines = yaml.safe_load(generated.read_text())["Lines"]
    assert {line["Name"] for line in lines} == {
        "Tower", "Product Riser1", "Product Riser2", "Product Riser3", "Product Riser4"}
    for line in lines:
        cited = original[line["Name"]]
        assert cited["IncludeTorsion"] is True
        assert line["IncludeTorsion"] in (True, "Yes")
        connection = next(k for k in cited if k.startswith("Connection, "))
        assert line[connection] == cited[connection]
        assert [row[0] for row in line[key]] == pytest.approx([math.radians(bending)] * 2)
        expected = [row[2] for row in cited[key]]
        assert expected == ["Infinity", "Infinity"]
        assert [row[2] for row in line[key]] == expected, line["Name"]


def test_unequal_fixed_end_angles_survive_extraction_and_generation(tmp_path):
    row = hrt.load_tower_rows()[0]
    source = hrt.ROOT / row["source_dir"] / "includes"
    path = shutil.copytree(source, tmp_path / "includes") / "07_lines.yml"
    data = yaml.safe_load(path.read_text())
    # Synthetic A03 variant. Keep the tower vertical and rotate only its anchor.
    # Also vary all three angles on a riser to catch shared or swapped ends.
    angles = {"Tower": [[0, 180, 0], [0, 180, 5]],
              "Product Riser4": [[30, 170, -7.5], [315, 175, 12]]}
    for line in data["Lines"]:
        if line["Name"] in angles:
            for end, orientation in zip(line[hrt._CONNECTION], angles[line["Name"]]):
                end[4:7] = orientation
    path.write_text(yaml.safe_dump(data))
    row.update(hrt.extract_row(tmp_path, row["can_name"], row["tower_line"], row["riser_lines"]))
    case = hrt.expand_cases([row], sea_states=[{"name": "source"}],
                            riser_contents_kg_m3=[860.0])[0]
    spec = ProjectInputSpec(**hrt.to_modular_spec(case, bridge=BRIDGE))
    out = tmp_path / "model"
    ModularModelGenerator.from_spec(spec).generate(out)
    generated = yaml.safe_load((out / "includes" / "07_riser_lines.yml").read_text())["Lines"]
    lines = {line["Name"]: line for line in generated}
    for name, expected in angles.items():
        assert [end[4:7] for end in lines[name][hrt._CONNECTION]] == expected
        assert [end[2] for end in lines[name][hrt._STIFFNESS]] == ["Infinity", "Infinity"]


@pytest.fixture(scope="module")
def tower_source(case):
    source = hrt.ROOT / case["sources"]["source_dir"]
    line = hrt._named(hrt._include(source, "07_lines.yml")["Lines"], "Tower")
    types = hrt._include(source, "05_line_types.yml")["LineTypes"]
    drag = hrt._include(source, "02_var_data.yml")["VariableData"]["Dragcoefficient"]
    tables = {item["Name"]: item["IndependentValue, DependentValue"] for item in drag}
    return line, types, tables, case["geometry"]["can_name"]


@pytest.mark.parametrize("fault", ["missing column", "short row"])
def test_extraction_requires_both_complete_orientations(tower_source, fault):
    line, *args = copy.deepcopy(tower_source)
    if fault == "missing column":
        key = hrt._CONNECTION.replace("ConnectionGamma, ", "")
        line[key] = [end[:6] + end[7:] for end in line.pop(hrt._CONNECTION)]
    else:
        line[hrt._CONNECTION][1].pop(6)
    with pytest.raises(ValueError, match="ConnectionGamma"):
        hrt._pipe(line, *args)


@pytest.mark.parametrize("fault", ["implicit orientation", "wrong anchor"])
def test_extraction_requires_the_source_orientation_frames(tower_source, fault):
    line, *args = copy.deepcopy(tower_source)
    if fault == "implicit orientation":
        line["LengthAndEndOrientations"] = "Calculated from end positions"
    else:
        line[hrt._CONNECTION][1][0] = "Other buoy"
    with pytest.raises(ValueError, match="Explicit|Anchored"):
        hrt._pipe(line, *args)


@pytest.mark.parametrize("bad", BAD_NUMBERS, ids=repr)
def test_source_angles_require_finite_reals(tower_source, bad):
    for index in (0, 1):
        for column, angle in enumerate(("Azimuth", "Declination", "Gamma"), start=4):
            line, *args = copy.deepcopy(tower_source)
            line[hrt._CONNECTION][index][column] = bad
            with pytest.raises((TypeError, ValueError), match=angle):
                hrt._pipe(line, *args)


@pytest.mark.parametrize("bad", BAD_NUMBERS, ids=repr)
def test_case_angles_require_finite_reals(case, bad):
    for key in ("top_orientation_deg", "base_orientation_deg"):
        for angle in ("azimuth", "declination", "gamma"):
            changed = copy.deepcopy(case)
            changed["geometry"]["risers"][-1][key][angle] = bad
            with pytest.raises((TypeError, ValueError), match=angle):
                hrt.to_modular_spec(changed, bridge=BRIDGE)


def test_orientation_ranges_match_modular_end_connections(case, tower_source):
    for column, angle, bad in [(4, "azimuth", -1), (4, "azimuth", 360),
                               (5, "declination", -1), (5, "declination", 181)]:
        line, *args = copy.deepcopy(tower_source)
        line[hrt._CONNECTION][0][column] = bad
        with pytest.raises(ValueError, match=angle.title()):
            hrt._pipe(line, *args)
        changed = copy.deepcopy(case)
        changed["geometry"]["tower"]["base_orientation_deg"][angle] = bad
        with pytest.raises(ValueError, match=angle):
            hrt.to_modular_spec(changed, bridge=BRIDGE)


def test_numpy_integer_angles_are_preserved(tower_source, case):
    line, *args = copy.deepcopy(tower_source)
    line[hrt._CONNECTION][0][4:7] = [np.int32(359), np.int32(0), np.int32(-5)]
    pipe = hrt._pipe(line, *args)
    assert pipe["top_orientation_deg"] == {"azimuth": 359, "declination": 0, "gamma": -5}
    changed = copy.deepcopy(case)
    changed["geometry"]["tower"]["base_orientation_deg"]["gamma"] = np.int32(5)
    end = hrt.to_modular_spec(changed, bridge=BRIDGE)["riser"]["lines"][0]["end_b"]
    assert end["gamma"] == 5.0


@pytest.mark.parametrize("key", ["top_orientation_deg", "base_orientation_deg"])
def test_catalogue_and_writer_require_end_orientations(case, tmp_path, key):
    target = shutil.copytree(hrt.DATABASE_DIR, tmp_path / "catalogue")
    data = json.loads((target / "data.json").read_text())
    data["records"][0]["risers"][-1].pop(key, None)
    (target / "data.json").write_text(json.dumps(data))
    with pytest.raises(hrt.CatalogueValidationError, match="required"):
        hrt.load_tower_rows(target)
    changed = copy.deepcopy(case)
    changed["geometry"]["tower"].pop(key, None)
    with pytest.raises(ValueError, match=key):
        hrt.to_modular_spec(changed, bridge=BRIDGE)


@pytest.mark.parametrize("bad", [np.ma.masked, None, "free"], ids=repr)
def test_writer_refuses_an_unconfirmed_twist(case, bad):
    changed = copy.deepcopy(case)
    changed["geometry"]["risers"][-1]["end_twist"] = bad
    with pytest.raises(ValueError, match="end_twist"):
        hrt.to_modular_spec(changed, bridge=BRIDGE)


@pytest.mark.parametrize("fault", ["no column", "blank anchor", "no torsion"])
def test_extraction_requires_evidence_of_fixed_twist_at_both_ends(case, tmp_path, fault):
    source = hrt.ROOT / case["sources"]["source_dir"] / "includes"
    path = shutil.copytree(source, tmp_path / "includes") / "07_lines.yml"
    data = yaml.safe_load(path.read_text())
    line = next(line for line in data["Lines"] if line["Name"] == "Product Riser4")
    key = next(k for k in line if "ConnectionTwistingStiffness" in k)
    if fault == "no column":
        line["ConnectionxBendingStiffness, ConnectionyBendingStiffness"] = [
            row[:2] for row in line.pop(key)]
    elif fault == "blank anchor":
        line[key][1][2] = None
    else:
        line["IncludeTorsion"] = False
    path.write_text(yaml.safe_dump(data))
    geometry = case["geometry"]
    with pytest.raises(ValueError, match="twist"):
        hrt.extract_row(tmp_path, geometry["can_name"], geometry["tower"]["line_name"],
                        [r["line_name"] for r in geometry["risers"]])


@pytest.mark.parametrize("kind, words", [
    ("Around", ("clamps", "1 m")), ("Outside", ("contact", "tower core")),
])
def test_a03_gaps_disclose_omitted_clamps_and_core_contact(case, tmp_path, kind, words):
    source = hrt.ROOT / case["sources"]["source_dir"] / "includes" / "01_general.yml"
    contacts = yaml.safe_load(source.read_text())["LineContactData"]["Relationships"]
    assert Counter(r["PenetratingLineIs"] for r in contacts if r["Enabled"]) == {
        "Around": 4, "Outside": 4}

    spec = ProjectInputSpec(**hrt.to_modular_spec(case, bridge=BRIDGE))
    ModularModelGenerator.from_spec(spec).generate(tmp_path)
    includes = list((tmp_path / "includes").glob("*.yml"))
    assert includes
    for path in includes:
        data = yaml.safe_load(path.read_text())
        relationships = data.get("LineContactData", {}).get("Relationships", [])
        assert not any(r["Enabled"] in (True, "Yes") for r in relationships), path.name

    assert any(kind in gap and all(word in gap for word in words)
               for gap in hrt.MODULAR_BRIDGE_GAPS), f"missing {kind} disclosure"


@pytest.mark.parametrize("bad", BAD_NUMBERS, ids=repr)
def test_writer_rechecks_numeric_inputs_before_generation(case, bad):
    changed = copy.deepcopy(case)
    geometry = changed["geometry"]
    can = geometry["buoyancy_can"]
    for obj, key in [(geometry["tower"], "outer_diameter_m"),
                     (geometry["risers"][-1], "contents_density_kg_m3"),
                     (can, "mass_kg"),
                     (changed["environment"]["current"], "exponent"),
                     (changed["environment"]["wave_trains"][-1], "direction_deg")]:
        original = obj[key]
        obj[key] = bad
        with pytest.raises((TypeError, ValueError), match=key):
            hrt.to_modular_spec(changed, bridge=BRIDGE)
        obj[key] = original
    for obj, key in [(geometry["risers"][-1], "top_on_can_m"),
                     (can, "moments_of_inertia_kg_m2"),
                     (can["cylinders"][-1], "drag_area_normal_axial_m2")]:
        original = obj[key][1]
        obj[key][1] = bad
        with pytest.raises((TypeError, ValueError), match=key):
            hrt.to_modular_spec(changed, bridge=BRIDGE)
        obj[key][1] = original
    for key in BRIDGE:
        with pytest.raises((TypeError, ValueError), match=key):
            hrt.to_modular_spec(case, bridge={**BRIDGE, key: bad})


def test_spec_is_valid_and_builds_the_model_files(case, tmp_path):
    data = hrt.to_modular_spec(case, bridge=BRIDGE)
    ModularModelGenerator.from_spec(ProjectInputSpec(**data)).generate(tmp_path)
    inc = tmp_path / "includes"
    lines = yaml.safe_load((inc / "07_riser_lines.yml").read_text(encoding="utf-8"))["Lines"]
    assert [line["Name"] for line in lines] == [
        "Tower", "Product Riser1", "Product Riser2", "Product Riser3", "Product Riser4"]
    env = yaml.safe_load((inc / "03_environment.yml").read_text(encoding="utf-8"))["Environment"]
    assert env["VerticalCurrentVariationMethod"] == "Power law"
    assert (env["CurrentSpeedAtSurface"], env["CurrentSpeedAtSeabed"], env["CurrentExponent"]) == (
        1.5, 0.45, 7.0)
    assert [(w["WaveType"], w["WaveHeight"], w["WavePeriod"], w["WaveDirection"])
            for w in env["WaveTrains"]] == [("Dean stream", 7.5, 16.0, 270.0),
                                            ("Dean stream", 3.0, 9.0, 0.0)]


def test_can_is_one_lumped_buoy_with_the_stacked_cylinder_totals(case):
    buoy = hrt.to_modular_spec(case, bridge=BRIDGE)["riser"]["buoys"][0]
    can = case["geometry"]["buoyancy_can"]
    assert buoy["name"] == "Top Can"
    assert buoy["mass"] == pytest.approx(350.0)  # te; A03 Mass 350
    assert buoy["moments_of_inertia"] == pytest.approx([62025.0, 62025.0, 4050.0])
    assert buoy["centre_of_mass"] == [-0.5, 0.0, 5.0]
    assert buoy["position"] == pytest.approx(can["initial_position_m"])
    # Five 10 m x 8 m solid cylinders: V = 5 pi 10^2 8 / 4, height 40 m.
    assert buoy["volume"] == pytest.approx(5 * math.pi * 100 * 8 / 4, rel=1e-12)
    assert buoy["height"] == pytest.approx(40.0)
    # Stack base at z = -20 in buoy axes: centre of volume at -20 + 40 / 2.
    assert buoy["centre_of_volume"] == pytest.approx([0.0, 0.0, 0.0])
    assert buoy["drag_area"] == pytest.approx([240.0, 240.0, 28.0])
    assert buoy["drag_coefficient"] == pytest.approx([0.8, 0.8, 0.85])
    assert buoy["added_mass_coefficient"] == pytest.approx([1.0, 1.0, 0.06])


@pytest.mark.parametrize("index, centre_z", [(0, 16.0), (2, 0.0), (-1, -16.0)])
def test_can_centre_weights_each_cylinder_by_displaced_volume(case, index, centre_z):
    # OrcaFlex numbers spar cylinders backwards along the stack axis (help page
    # "6D buoys: Spar buoy and towed fish properties"): the first listed is at
    # the top, the last listed at the stack base. Synthetic A03 variant: five
    # equal 8 m cylinders from the base at -20, centres -16, -8, 0, 8, 16 m in
    # base-up order, so listed cylinder 1 is at +16 and cylinder 5 at -16.
    changed = copy.deepcopy(case)
    changed["geometry"]["buoyancy_can"]["cylinders"][index]["outer_diameter_m"] = 8.0
    spec = ProjectInputSpec(**hrt.to_modular_spec(changed, bridge=BRIDGE))
    # The common pi L / 4 cancels: z = centre (64 - 100) / (4 x 100 + 64).
    z = centre_z * (64 - 100) / (400 + 64)
    assert spec.riser.buoys[0].centre_of_volume == pytest.approx([0, 0, z], abs=1e-12)


def test_segment_length_limit_matches_riser_section(case):
    bridge = dict(BRIDGE, segment_length_m=50)
    spec = ProjectInputSpec(**hrt.to_modular_spec(case, bridge=bridge))
    assert all(line.sections[0].segment_length == 50 for line in spec.riser.lines)
    for length in (50.01, 60):
        with pytest.raises(ValueError, match="segment_length_m"):
            hrt.to_modular_spec(case, bridge=dict(BRIDGE, segment_length_m=length))


def test_lines_hang_from_the_can_to_their_cited_anchors(case):
    data = hrt.to_modular_spec(case, bridge=BRIDGE)
    lines = {line["name"]: line for line in data["riser"]["lines"]}
    for pipe in [case["geometry"]["tower"], *case["geometry"]["risers"]]:
        line = lines[pipe["line_name"]]
        assert line["end_a"]["type"] == "buoy" and line["end_a"]["name"] == "Top Can"
        assert line["end_a"]["position"] == pipe["top_on_can_m"]
        assert line["end_b"]["type"] == "anchor"
        assert line["end_b"]["position"] == pipe["base_position_m"]
        assert sum(s["length"] for s in line["sections"]) == pytest.approx(1270.0)
        assert line["contents"]["density"] == pytest.approx(pipe["contents_density_kg_m3"] / 1000)


def test_line_types_carry_closed_form_section_properties(case):
    types = {lt["name"]: lt for lt in hrt.to_modular_spec(case, bridge=BRIDGE)["riser"]["line_types"]}
    riser = case["geometry"]["risers"][0]
    lt = types[riser["line_type"]]
    od, id_ = 0.3, 0.28  # A03 'Production Riser'
    steel = math.pi / 4 * (od**2 - id_**2)
    ei = 212.0e9 * math.pi / 64 * (od**4 - id_**4)
    assert lt["mass_per_length"] == pytest.approx(7850.0 * steel / 1000, rel=1e-12)
    assert lt["axial_stiffness"] == pytest.approx(212.0e9 * steel / 1000, rel=1e-12)
    assert lt["bending_stiffness"] == pytest.approx(ei / 1000, rel=1e-12)
    assert lt["torsional_stiffness"] == pytest.approx(ei / (1 + 0.293) / 1000, rel=1e-12)
    assert (lt["drag_coefficient"], lt["added_mass_coefficient"]) == (1.2, 1.0)
    assert set(types) == {"Support", "Production Riser"}


def test_line_weight_in_water_matches_the_hand_check(case):
    data = hrt.to_modular_spec(case, bridge=BRIDGE)
    types = {lt["name"]: lt for lt in data["riser"]["line_types"]}
    rho = case["environment"]["water_density_kg_m3"]
    for line, pipe in zip(data["riser"]["lines"],
                          [case["geometry"]["tower"], *case["geometry"]["risers"]]):
        lt = types[line["sections"][0]["line_type"]]
        od, id_ = lt["outer_diameter"], lt["inner_diameter"]
        written = (lt["mass_per_length"] * 1000 + line["contents"]["density"] * 1000
                   * math.pi / 4 * id_**2 - rho * math.pi / 4 * od**2) * hrt.STANDARD_GRAVITY
        assert written == pytest.approx(hrt.line_submerged_weight_n_m(pipe, rho), rel=1e-12)


@pytest.mark.parametrize("drop", sorted(BRIDGE))
def test_every_bridge_input_is_required(case, drop):
    bridge = copy.deepcopy(BRIDGE)
    del bridge[drop]
    with pytest.raises(ValueError, match="no value is defaulted"):
        hrt.to_modular_spec(case, bridge=bridge)


@pytest.mark.parametrize("key, value", [
    ("segment_length_m", 0.0), ("axial_drag_coefficient", -0.1),
    ("end_bending_stiffness_kn_m_per_rad", float("nan")),
    ("seabed_normal_stiffness_kn_m_m2", float("inf")),
])
def test_bridge_values_out_of_range_are_refused(case, key, value):
    with pytest.raises(ValueError):
        hrt.to_modular_spec(case, bridge=dict(BRIDGE, **{key: value}))


def test_cylinders_with_different_coefficients_are_refused(case):
    changed = copy.deepcopy(case)
    changed["geometry"]["buoyancy_can"]["cylinders"][0]["drag_coefficient_normal_axial"] = [1.0, 0.85]
    with pytest.raises(ValueError, match="lumped"):
        hrt.to_modular_spec(changed, bridge=BRIDGE)


def test_bridge_gaps_are_named():
    gaps = " ".join(hrt.MODULAR_BRIDGE_GAPS)
    for word in ("lumped", "jumpers", "vessel", "drag table", "stream function", "static equilibrium"):
        assert word in gaps


@pytest.mark.parametrize("value", [True, np.bool_(False), np.timedelta64(8), float("nan"),
                                   float("inf"), None, 8 + 0j, "8", np.ma.masked, -8.0, 0.0])
@pytest.mark.parametrize("field", ["length_m", "outer_diameter_m"])
def test_can_cylinder_dimensions_refuse_non_positive_or_non_real(case, field, value):
    changed = copy.deepcopy(case)
    changed["geometry"]["buoyancy_can"]["cylinders"][-1][field] = value
    with pytest.raises((TypeError, ValueError), match=field):
        hrt.to_modular_spec(changed, bridge=BRIDGE)


@pytest.mark.parametrize("value", [True, float("nan"), None, -1.0, "0"])
def test_can_cylinder_inner_diameter_refuses_negative_or_non_real(case, value):
    changed = copy.deepcopy(case)
    changed["geometry"]["buoyancy_can"]["cylinders"][0]["inner_diameter_m"] = value
    with pytest.raises((TypeError, ValueError), match="inner_diameter_m"):
        hrt.to_modular_spec(changed, bridge=BRIDGE)


@pytest.mark.parametrize("field, value", [
    ("stack_base_centre_m", [0.0, float("nan"), -20.0]),
    ("stack_base_centre_m", [0.0, True, -20.0]),
    ("stack_base_centre_m", [0.0, 0.0]),
    ("cylinders", []),
])
def test_can_stack_refuses_malformed_base_or_empty_stack(case, field, value):
    changed = copy.deepcopy(case)
    changed["geometry"]["buoyancy_can"][field] = value
    with pytest.raises((TypeError, ValueError), match=field):
        hrt.to_modular_spec(changed, bridge=BRIDGE)


def test_can_cylinder_accepts_numpy_integer_dimensions(case):
    changed = copy.deepcopy(case)
    for cylinder in changed["geometry"]["buoyancy_can"]["cylinders"]:
        cylinder["length_m"] = np.int32(8)
        cylinder["outer_diameter_m"] = np.int64(10)
    buoy = hrt.to_modular_spec(changed, bridge=BRIDGE)["riser"]["buoys"][0]
    assert buoy["volume"] == pytest.approx(5 * math.pi * 100 * 8 / 4, rel=1e-12)
