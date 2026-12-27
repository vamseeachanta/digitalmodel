"""Synthetic S-lay, J-lay and flotation checks. No native solver required."""

import math

import numpy as np
import pytest
import yaml

from digitalmodel.solvers.orcaflex.modular_generator import ModularModelGenerator
from digitalmodel.solvers.orcaflex.modular_generator.builders.context import BuilderContext
from digitalmodel.solvers.orcaflex.modular_generator.builders.lines_builder import LinesBuilder
from digitalmodel.solvers.orcaflex.modular_generator.schema import ProjectInputSpec
from digitalmodel.solvers.orcaflex.modular_generator.schema.riser import ClumpType
from digitalmodel.solvers.orcaflex.modular_generator.slay_probe import evaluate_static_acceptance, screen_case
from digitalmodel.solvers.orcaflex.modular_generator.slay_readback import last_contact


@pytest.fixture
def pipe():
    return {
        "name": "Pipe", "material": "X65",
        "dimensions": {"outer_diameter": 0.5, "wall_thickness": 0.025},
        "segments": [{"type": "X65+coating", "length": 500, "segment_length": 5}],
        "coatings": {"corrosion": {"thickness": 0.005, "density": 1.025}, "weight": []},
    }


def model(pipe, floating=False, slope=0, surface=0, **equipment):
    if floating:
        equipment["tugs"] = {"count": 1, "spacing": 50, "first_position": [0, 0, 0],
                             "properties": {"mass": 30, "volume": 100}}
    else:
        equipment["vessel"] = {"name": "V", "properties": {
            "loa": 180, "beam": 40, "draft": 8, "cog": [90, 0, 12], "gyration_radii": [14, 45, 45]}}
    return ProjectInputSpec(
        metadata={"name": "test", "description": "test", "structure": "pipeline",
                  "operation": "installation"},
        environment={"water": {"depth": 100}, "seabed": {"slope": slope, "stiffness": {}},
                     "raw_properties": {"WaterSurfaceZ": surface, "SeabedSlopeDirection": 0}},
        pipeline=pipe, equipment=equipment,
    )


def screen(tmp_path, pipe, *, heading=0, z=0, span=475, depth=50, tension=180,
           radius=100, offset=-0.755, gravity=9.81):
    folder = tmp_path / "models" / "case" / "includes"
    folder.mkdir(parents=True, exist_ok=True)

    def write(file, data):
        file.write_text(yaml.safe_dump(data))

    stinger = {"radius": radius, "origin_position": [0, 0, 0], "sections": [{"length": 50}],
               "rollers": [{"z_offset": offset}]}
    write(tmp_path / "case-table.yml", {
        "basis": {"pipeline": pipe, "steel_density_te_m3": 7.85, "water_density_te_m3": 1.025,
                  "gravity_m_s2": gravity, "equipment": {"stinger": stinger}},
        "cases": [{"id": "case", "depth_m": depth, "top_tension_kn": tension}]})
    write(folder / "13_supports.yml", {"SupportTypes": [{"Name": "R", "Diameter": 1}]})
    write(folder / "06_vessels.yml", {"Vessels": [{"InitialPosition": [100, 0, z],
        "InitialHeading": heading, "Supports": [{"SupportType": "R"}]}]})
    angle = math.radians(heading)
    write(folder / "07_lines.yml", {"Lines": [{"Connection, ConnectionX, ConnectionY, ConnectionZ": [
        ["Free", 100, 0, z], ["Anchored", 100 - span * math.cos(angle), -span * math.sin(angle), 0]]}]})
    write(folder / "11_winches.yml", {"Winches": [{
        "Connection, ConnectionX, ConnectionY, ConnectionZ, ConnectionzRelativeTo": [["V", 10, 0, 0]]}]})
    return screen_case(tmp_path, "case")


def test_rotated_span_and_lead(tmp_path, pipe):
    result = screen(tmp_path, pipe, heading=60)
    # Horizontal chord 475 m. Inextensible catenary (NREL/TP-500-41958, sec. 2.5).
    assert result["current"]["excess_m"] == pytest.approx(500 - 485.663072, abs=1e-5)
    assert result["lead_m"] == pytest.approx(10)


def test_submerged_stinger(tmp_path, pipe):
    current = screen(tmp_path, pipe, z=-5)["current"]
    # h = 45 - 100(1-cos(0.5)), H = 180 - 45w, s² = h² + 2Hh/w.
    assert current["height_m"] == pytest.approx(32.758256)
    assert current["horizontal_tension_kn"] == pytest.approx(139.564, abs=0.001)
    assert current["suspended_length_m"] == pytest.approx(106.062, abs=0.001)


def test_impossible_touchdown(tmp_path, pipe):
    pipe["segments"][0]["length"] = 160  # 60.397 + 103.717 > 160 m
    with pytest.raises(ValueError, match="grounded"):
        screen(tmp_path, pipe, span=140)


def test_unused_coating_does_not_shift_axis(tmp_path, pipe):
    pipe["coatings"]["weight"].append({"name": "CWC50", "thickness": 0.05, "density": 3})
    # Corrosion density equals water. w = 9.81 pi/4 [7.85(.5²-.45²) - 1.025(.5²)].
    assert screen(tmp_path, pipe)["weight_kn_m"] == pytest.approx(0.898567)
    with pytest.raises(ValueError, match="axis"):
        screen(tmp_path, pipe, offset=-0.805)


def test_deep_water_tangent(tmp_path, pipe):
    pipe["segments"][0]["length"] = 800
    combined = screen(tmp_path, pipe, depth=250, tension=500, span=730)["combined"]
    # Root of [500 - 100w(1-cos(theta))]cos(theta) = 500 - 250w.
    assert combined["supported_arc_m"] == pytest.approx(93.471, abs=0.001)


@pytest.mark.parametrize("bad", ["wall", "length", "radius", "gravity", "bore", "weight"])
def test_nonphysical_screen(tmp_path, pipe, bad):
    if bad == "length":
        pipe["segments"][0]["length"] = 0
    if bad in {"wall", "bore", "weight"}:
        pipe["dimensions"]["wall_thickness"] = {"wall": math.nan, "bore": 0.25, "weight": 0.001}[bad]
    with pytest.raises(ValueError):
        screen(tmp_path, pipe, radius=0 if bad == "radius" else 100,
               gravity=0 if bad == "gravity" else 9.81)


def test_negative_contact_station():
    with pytest.raises(ValueError, match="nonnegative"):
        last_contact([-5, 0], [1, 0], 0)


@pytest.mark.parametrize("reading,reference", [(-5, 0), (0, -5)])
def test_lift_off_domain_precedes_tolerance(reading, reference):
    with pytest.raises(ValueError, match="nonnegative"):
        evaluate_static_acceptance(
            diameter=0.5, radius=100, wire_length=10, end_a_reaction=1, last_support_force=0,
            grounded_tension=[0, 1], overbend_strain=0.002, lift_off_arc=reading,
            departure_angle=21, reference={"lift_off_arc": reference, "departure_angle": 21})


def test_no_fixed_radius_correction(tmp_path, pipe):
    # Recompute at depth reduced by the 0.255 m contact radius.
    base = screen(tmp_path, pipe)
    corrected = screen(tmp_path, pipe, depth=49.745)
    delta = corrected["current"]["excess_m"] - base["current"]["excess_m"]
    assert delta == pytest.approx(0.091777, abs=1e-6)
    assert "0.2-0.4" not in base["touchdown_assumption"]


@pytest.mark.parametrize("floating,stations", [
    (False, [20, 40, 60]), (False, [100, 110, 120, 130, 140]), (True, [100, 110, 120, 130, 140]),
])
def test_one_module_per_station(tmp_path, pipe, floating, stations):
    # Orcina, Line data, Attachments. The parent is itself connected to the line.
    spec = model(pipe, floating, buoyancy_modules={
        "spacing": stations[1] - stations[0], "properties": {"volume": 1},
        "start_arc_length": stations[0], "end_arc_length": stations[-1]})
    output = tmp_path / "model"
    ModularModelGenerator.from_spec(spec).generate(output)
    includes = output / "includes"
    buoys = yaml.safe_load((includes / "08_buoys.yml").read_text())["6DBuoys"]
    parent, = [b for b in buoys if b["Name"] == "BM"]
    assert parent["Connection"] == "Pipe"
    lines = yaml.safe_load((includes / "07_lines.yml").read_text())["Lines"]
    clones = lines[0]["Attachments"]
    assert all(a["AttachmentType"] == "BM" for a in clones)
    assert [parent["InitialPosition"][2], *[a["AttachmentPosition"][2] for a in clones]] == stations
    # 6D buoy attachments can only be used when the line includes torsion.
    assert lines[0]["IncludeTorsion"] == "Yes"


@pytest.mark.parametrize("start,end", [(None, 0), (480, 520)])
def test_modules_on_pipe_only(pipe, start, end):
    spec = model(pipe, True, buoyancy_modules={"start_arc_length": start, "end_arc_length": end,
                 "spacing": 10, "properties": {"volume": 1}})
    with pytest.raises(ValueError, match="zone"):
        spec.get_buoyancy_module_positions()


def test_exact_coating_name_in_jlay_balance(pipe):
    pipe["segments"][0]["type"] = "X65+coating+CWC80"
    pipe["coatings"]["corrosion"]["density"] = 1
    pipe["coatings"]["weight"] = [{"name": name, "thickness": 0.08, "density": density}
                                  for name, density in [("HD-CWC80", 3.5), ("CWC80", 2.3)]]
    spec = model(pipe, jlay={"tower_top": [0, 0, 10], "tower_angle": 15})
    seed = LinesBuilder(spec, BuilderContext()).jlay_seed()
    # Wet and dry annular weights, kN/m. T = (100w + 10w_dry)/(1-sin(15°)).
    assert seed["weight"] == pytest.approx(2.75037, abs=1e-5)
    assert seed["dry_weight"] == pytest.approx(6.29429, abs=1e-5)
    assert seed["top_tension"] == pytest.approx(456.00, abs=0.01)


@pytest.mark.parametrize("surface,slope", [(-10, 0), (0, 5)])
def test_reach_uses_global_anchor_elevation(pipe, surface, slope):
    pipe["segments"][0]["length"] = 143
    spec = model(pipe, surface=surface, slope=slope, slay_end_b_x=-100)
    # Chords of 148.47 m and 147.55 m exceed 143 m.
    with pytest.raises(ValueError, match="reach"):
        LinesBuilder(spec, BuilderContext()).build()


@pytest.mark.parametrize("field,value", [("drag_area", -2), ("drag_area", math.nan),
    ("drag_coefficient", math.nan), ("added_mass_coefficient", math.nan)])
def test_clump_hydrodynamic_inputs(field, value):
    with pytest.raises(ValueError, match=field):
        ClumpType(name="C", mass=1, volume=1, **{field: [value, 1]})


def test_boolean_modulus(pipe):
    pipe["youngs_modulus"] = True
    with pytest.raises(ValueError, match="youngs_modulus"):
        model(pipe)


@pytest.mark.parametrize("modulus", [207000000, 207e6, np.int32(207000)])
def test_valid_modulus_override(pipe, modulus):
    pipe["youngs_modulus"] = modulus
    assert model(pipe).pipeline.youngs_modulus == pytest.approx(float(modulus))
