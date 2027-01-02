"""Modular-generator bridge for the B01 drilling riser case spec (#7293).

Hand checks (closed form, not a solver result):

* line mass per metre = main-tube steel + 2 x choke/kill effective mass, so
  that OrcaFlex, which adds the mud over the main bore and buoyancy over the
  main OD only, carries the catalogue's total effective mass per metre;
* the B01 tensioner links run from (+-2.8, 0, 25) m on the host to the
  tensioner ring at z = 20 m: link length hypot(2.8, 5) = 5.7306 m, inside
  the 4-8 m segment of the cited SpringLength/SpringTension table, so the
  tension in the generated geometry is 2800 + (5.7306 - 4) x 200/4
  = 2886.53 kN per unit. The table is written as cited: its 2300 kN at zero
  length is a preload that a linear spring of positive unstretched length
  cannot carry (L0 = 5.73 - 2886.5/50 < 0 for the 50 kN/m segment slope).
"""

import json
import math
import shutil
from decimal import Decimal

import numpy as np
import pytest
import yaml

from digitalmodel.riser_database import drilling_riser_bridge as bridge_mod
from digitalmodel.riser_database import drilling_riser_stackups as drs
from digitalmodel.solvers.orcaflex.modular_generator import ModularModelGenerator
from digitalmodel.solvers.orcaflex.modular_generator.schema import ProjectInputSpec

ROW = "orcina-b01-drilling-riser"


def _bridge():
    geometry = bridge_mod.source_tensioner_geometry(drs.stackup_row(ROW))
    return {"segment_length_m": 10.0,
            "tensioner_radius_m": geometry["radius_m"],
            "top_elevation_m": geometry["ring_elevation_m"],
            "seabed_normal_stiffness_kn_m_m2": 100.0,
            "seabed_shear_stiffness_kn_m_m2": 10.0}


def test_source_geometry_is_read_from_the_held_example():
    g = bridge_mod.source_tensioner_geometry(drs.stackup_row(ROW))
    assert g == {"radius_m": pytest.approx(2.8, rel=1e-12),
                 "ring_elevation_m": pytest.approx(20.0, rel=1e-12),
                 "riser_base_elevation_m": pytest.approx(-1000.0, rel=1e-12)}


def test_line_type_carries_the_total_effective_mass():
    data = bridge_mod.to_modular_spec(drs.base_case_spec(ROW), bridge=_bridge())
    lt = data["riser"]["line_types"][0]
    row = drs.stackup_row(ROW)
    w = drs.effective_mass_per_length(row)
    od, bore = 0.65, 0.60
    orcaflex_effective = (lt["mass_per_length"] * 1000.0 + 2200.0 * math.pi / 4 * bore**2
                          - 1025.0 * math.pi / 4 * od**2)
    assert orcaflex_effective == pytest.approx(w["total_effective_kg_m"], rel=1e-12)
    assert lt["axial_stiffness"] == pytest.approx(212e9 * math.pi / 4 * (od**2 - bore**2) / 1000)
    assert lt["bending_stiffness"] == pytest.approx(212e9 * math.pi / 64 * (od**4 - bore**4) / 1000)


def test_riser_base_is_the_b01_flex_joint_height_above_the_seabed():
    data = bridge_mod.to_modular_spec(drs.base_case_spec(ROW), bridge=_bridge())
    line = data["riser"]["lines"][0]
    assert data["riser"]["buoys"][0]["position"] == [0.0, 0.0, 20.0]
    assert line["end_a"]["position"] == [0.0, 0.0, 0.0]
    assert line["end_a"]["name"] == "Tensioner Ring"
    assert line["end_b"]["type"] == "anchor"
    assert line["end_b"]["position"] == pytest.approx([0.0, 0.0, 20.0])  # 1020 + 20 - 1020
    assert sum(s["length"] for s in line["sections"]) == pytest.approx(1020.0)
    assert line["contents"]["density"] == pytest.approx(2.2)


def test_tensioners_carry_the_cited_table_and_damping():
    data = bridge_mod.to_modular_spec(drs.base_case_spec(ROW), bridge=_bridge())
    links = data["riser"]["links"]
    row = drs.stackup_row(ROW)
    assert len(links) == 4
    for link in links:
        assert link["length_tension"] == row["tensioners"]["link_length_tension_m_kn"]
        assert link["damping"] == pytest.approx(5.0)
        host, top = link["connections"]
        assert math.hypot(host["x"], host["y"]) == pytest.approx(2.8)
        assert host["z"] == pytest.approx(25.0)
        assert top == {"object_name": "Tensioner Ring", "x": 0.0, "y": 0.0, "z": 0.0}


def test_initial_link_tension_hand_check():
    table = drs.stackup_row(ROW)["tensioners"]["link_length_tension_m_kn"]
    length = math.hypot(2.8, 5.0)
    assert bridge_mod.initial_link_tension(table, length) == pytest.approx(2886.53, abs=0.01)
    assert bridge_mod.initial_link_tension(table, 4.0) == pytest.approx(2800.0)


def test_generator_writes_the_riser_and_four_tensioner_links(tmp_path):
    data = bridge_mod.to_modular_spec(drs.base_case_spec(ROW), bridge=_bridge())
    ModularModelGenerator.from_spec(ProjectInputSpec(**data)).generate(tmp_path)
    lines = yaml.safe_load((tmp_path / "includes" / "07_riser_lines.yml").read_text())["Lines"]
    assert [line["Name"] for line in lines] == ["Riser"]
    links = yaml.safe_load((tmp_path / "includes" / "08_riser_links.yml").read_text())["Links"]
    assert len(links) == 4
    assert links[0]["LinearSpring"] == "No"
    assert links[0]["SpringLength, SpringTension"][0] == [0.0, 2300.0]
    assert links[0]["DampingConstant"] == pytest.approx(5.0)
    assert "UnstretchedLength" not in links[0]


def test_a_varied_depth_without_a_riser_length_is_refused():
    case = drs.expand_matrix(ROW, water_depths_m=[1500.0], mud_densities_kg_m3=[2200.0],
                             wave_heights_m=[1.5])[0]
    with pytest.raises(ValueError, match="riser_length_m"):
        bridge_mod.to_modular_spec(case, bridge=_bridge())


def test_a_link_length_outside_the_cited_table_is_refused():
    b = _bridge()
    b["top_elevation_m"] = 5.0  # link length hypot(2.8, 20) = 20.2 m > 16 m
    with pytest.raises(ValueError, match="outside the cited"):
        bridge_mod.to_modular_spec(drs.base_case_spec(ROW), bridge=b)


@pytest.mark.parametrize("drop", sorted(bridge_mod.BRIDGE_KEYS))
def test_every_bridge_input_is_required(drop):
    b = _bridge()
    del b[drop]
    with pytest.raises(ValueError, match=drop):
        bridge_mod.to_modular_spec(drs.base_case_spec(ROW), bridge=b)


def test_gaps_name_what_the_bridge_does_not_carry():
    text = " ".join(bridge_mod.MODULAR_BRIDGE_GAPS)
    for word in ("slip joint", "choke and kill", "drill string", "flex joint", "static"):
        assert word in text


def _link(**extra):
    from digitalmodel.solvers.orcaflex.modular_generator.schema.riser import RiserLink
    conns = [{"object_name": "Host", "x": 0, "y": 0, "z": 0},
             {"object_name": "Riser", "x": 0, "y": 0, "z": 0, "z_relative_to": "End A"}]
    return RiserLink(name="L", connections=conns, **extra)


def test_link_schema_keeps_linear_links_and_checks_tables():
    assert _link(unstretched_length=1.0, stiffness=2.0).length_tension is None
    assert _link(link_type="spring_damper", length_tension=[[0, 1], [2, 3]]).damping == 0
    with pytest.raises(ValueError, match="required unless"):
        _link(unstretched_length=1.0)
    with pytest.raises(ValueError, match="spring_damper"):
        _link(length_tension=[[0, 1], [2, 3]])
    with pytest.raises(ValueError, match="not both"):
        _link(link_type="spring_damper", length_tension=[[0, 1], [2, 3]], stiffness=1.0)
    with pytest.raises(ValueError, match="increasing"):
        _link(link_type="spring_damper", length_tension=[[2, 1], [1, 3]])
    with pytest.raises(ValueError, match="two or more"):
        _link(link_type="spring_damper", length_tension=[[0, 1]])


# Case wave and current. Source: B01 03_environment.yml, wave train 'Wave 1'
# (Dean stream, height 1.5 m, period 8 s, direction 180 deg) and RefCurrentSpeed 0.


def test_case_wave_train_is_written():
    env = bridge_mod.to_modular_spec(drs.base_case_spec(ROW), bridge=_bridge())["environment"]
    assert env["waves"]["trains"] == [{"name": "Wave 1", "type": "dean_stream", "height": 1.5,
                                       "period": 8.0, "direction": 180.0}]
    assert env["current"] == {"speed": 0.0, "direction": 180.0,
                              "profile": [[0.0, 1.0], [100.0, 1.0]]}


def test_still_water_reaches_the_generated_model(tmp_path):
    case = drs.base_case_spec(ROW)
    case["environment"]["wave"]["height_m"] = 0
    data = bridge_mod.to_modular_spec(case, bridge=_bridge())
    ModularModelGenerator.from_spec(ProjectInputSpec(**data)).generate(tmp_path)
    env = yaml.safe_load((tmp_path / "includes" / "03_environment.yml").read_text())["Environment"]
    assert env["WaveTrains"][0]["WaveHeight"] == 0.0


@pytest.mark.parametrize("depths", [np.array([1020.0, 1100.0]), range(1000, 1200, 100)])
def test_matrix_array_and_range_axes_match_lists(depths):
    cases = drs.expand_matrix(ROW, water_depths_m=depths, mud_densities_kg_m3=(2200,),
                              wave_heights_m=np.array([0.0, 1.5]))
    expected = drs.expand_matrix(ROW, water_depths_m=list(depths), mud_densities_kg_m3=[2200],
                                 wave_heights_m=[0.0, 1.5])
    assert len(cases) == 4
    assert cases == expected


@pytest.mark.parametrize("bad", [1020, np.array(1020), "1020", b"1020", bytearray(b"12"), {1020},
                                  {1020: 1}, iter([1020]), [None, None]])
def test_matrix_refuses_non_sequence_depths(bad):
    with pytest.raises(ValueError, match="water_depths_m"):
        drs.expand_matrix(ROW, water_depths_m=bad, mud_densities_kg_m3=[2200],
                          wave_heights_m=[1.5])


def test_matrix_preserves_still_water_and_b01_wave_height():
    cases = drs.expand_matrix(ROW, water_depths_m=[1020], mud_densities_kg_m3=[1500],
                              wave_heights_m=[0, 1.5])
    assert [case["environment"]["wave"]["height_m"] for case in cases] == [0, 1.5]


@pytest.mark.parametrize("bad", [-1, math.nan, math.inf, -math.inf, False, "0", None])
def test_matrix_and_edited_case_refuse_invalid_wave_heights(bad):
    with pytest.raises(ValueError, match="wave_heights_m"):
        drs.expand_matrix(ROW, water_depths_m=[1020], mud_densities_kg_m3=[1500],
                          wave_heights_m=[1.5, bad])
    case = drs.base_case_spec(ROW)
    case["environment"]["wave"]["height_m"] = bad
    with pytest.raises(ValueError, match="height_m"):
        bridge_mod.to_modular_spec(case, bridge=_bridge())


def test_matrix_wave_height_reaches_the_generated_model(tmp_path):
    case = drs.expand_matrix(ROW, water_depths_m=[1020.0], mud_densities_kg_m3=[1500.0],
                             wave_heights_m=[4.0])[0]
    data = bridge_mod.to_modular_spec(case, bridge=_bridge())
    ModularModelGenerator.from_spec(ProjectInputSpec(**data)).generate(tmp_path)
    env = yaml.safe_load((tmp_path / "includes" / "03_environment.yml").read_text())["Environment"]
    train = env["WaveTrains"][0]
    assert train["WaveType"] == "Dean stream"
    assert (train["WaveHeight"], train["WavePeriod"], train["WaveDirection"]) == (4.0, 8.0, 180.0)


# B01 03_environment.yml: RefCurrentDirection 180, CurrentDepth, CurrentFactor,
# CurrentRotation rows (0, 1, 0) and (100, 1, 0).


def test_case_current_carries_the_source_direction_and_profile():
    current = drs.base_case_spec(ROW)["environment"]["current"]
    assert current == {"reference_speed_m_per_s": 0.0, "reference_direction_deg": 180.0,
                       "profile_depth_m_factor_rotation_deg": [[0.0, 1.0, 0.0],
                                                               [100.0, 1.0, 0.0]]}


def test_source_current_profile_is_read_from_the_held_example():
    row = drs.stackup_row(ROW)
    assert drs.source_current_profile(row) == (
        row["source_environment"]["current_profile_depth_m_factor_rotation_deg"])


def test_a_non_zero_case_current_reaches_the_generated_model(tmp_path):
    case = drs.base_case_spec(ROW)
    case["environment"]["current"]["reference_speed_m_per_s"] = 0.5
    data = bridge_mod.to_modular_spec(case, bridge=_bridge())
    assert data["environment"]["current"] == {"speed": 0.5, "direction": 180.0,
                                              "profile": [[0.0, 1.0], [100.0, 1.0]]}
    ModularModelGenerator.from_spec(ProjectInputSpec(**data)).generate(tmp_path)
    env = yaml.safe_load((tmp_path / "includes" / "03_environment.yml").read_text())["Environment"]
    assert env["RefCurrentSpeed"] == pytest.approx(0.5)
    assert env["RefCurrentDirection"] == pytest.approx(180.0)
    assert env["CurrentDepth, CurrentFactor, CurrentRotation"] == [[0.0, 1.0, 0], [100.0, 1.0, 0]]


@pytest.mark.parametrize("drop", ["reference_direction_deg",
                                  "profile_depth_m_factor_rotation_deg"])
def test_a_current_the_case_cannot_place_is_refused(drop):
    case = drs.base_case_spec(ROW)
    case["environment"]["current"]["reference_speed_m_per_s"] = 0.5
    del case["environment"]["current"][drop]
    with pytest.raises(ValueError, match="current direction and profile"):
        bridge_mod.to_modular_spec(case, bridge=_bridge())


def test_a_current_without_direction_at_zero_speed_keeps_the_old_output():
    case = drs.base_case_spec(ROW)
    for key in ("reference_direction_deg", "profile_depth_m_factor_rotation_deg"):
        del case["environment"]["current"][key]
    env = bridge_mod.to_modular_spec(case, bridge=_bridge())["environment"]
    assert env["current"] == {"speed": 0.0, "direction": 0}


@pytest.mark.parametrize("profile, match", [
    ([[0.0, 1.0, 15.0], [100.0, 1.0, 0.0]], "rotation"),
    ([[0.0, 1.0, 0.0]], "two or more"),
    ([[0.0, 1.0, 0.0], [0.0, 0.5, 0.0]], "increasing"),
    ([[0.0, -1.0, 0.0], [100.0, 1.0, 0.0]], "factor"),
    ([[0.0, 1.0], [100.0, 1.0]], "depth, factor, rotation"),
    ([[0.0, float("nan"), 0.0], [100.0, 1.0, 0.0]], "finite"),
])
def test_a_current_profile_the_bridge_cannot_write_is_refused(profile, match):
    case = drs.base_case_spec(ROW)
    case["environment"]["current"]["reference_speed_m_per_s"] = 0.5
    case["environment"]["current"]["profile_depth_m_factor_rotation_deg"] = profile
    with pytest.raises(ValueError, match=match):
        bridge_mod.to_modular_spec(case, bridge=_bridge())


# B01 03_environment.yml, wave train 'Wave 1': WaveStreamFunctionOrder 5.


def test_case_wave_carries_the_source_stream_function_order():
    wave = drs.base_case_spec(ROW)["environment"]["wave"]
    assert wave["stream_function_order"] == 5


@pytest.mark.parametrize("order", [5.0, 9])
def test_case_stream_function_order_reaches_the_generated_model(tmp_path, order):
    case = drs.base_case_spec(ROW)
    case["environment"]["wave"]["stream_function_order"] = order
    data = bridge_mod.to_modular_spec(case, bridge=_bridge())
    ModularModelGenerator.from_spec(ProjectInputSpec(**data)).generate(tmp_path)
    env = yaml.safe_load((tmp_path / "includes" / "03_environment.yml").read_text())["Environment"]
    train = env["WaveTrains"][0]
    assert train["WaveType"] == "Dean stream"
    assert train["WaveStreamFunctionOrder"] == order
    assert type(train["WaveStreamFunctionOrder"]) is int
    assert (train["WaveHeight"], train["WavePeriod"], train["WaveDirection"]) == (1.5, 8.0, 180.0)


@pytest.mark.parametrize("order", [0, 2.5, True, "5"])
def test_a_stream_function_order_that_is_not_a_positive_integer_is_refused(order):
    case = drs.base_case_spec(ROW)
    case["environment"]["wave"]["stream_function_order"] = order
    with pytest.raises(ValueError, match="stream function order"):
        bridge_mod.to_modular_spec(case, bridge=_bridge())


def test_a_stream_function_order_on_another_wave_theory_is_refused():
    case = drs.base_case_spec(ROW)
    case["environment"]["wave"]["type"] = "airy"
    with pytest.raises(ValueError, match="stream function order"):
        bridge_mod.to_modular_spec(case, bridge=_bridge())


def test_generated_ring_and_local_attachments_match_b01(tmp_path):
    """Orcina 11.5e B01, includes 07_lines, 08_buoys and 11_links."""
    source = drs._source_dir(drs.stackup_row(ROW))
    native = drs._read_include(source, "08_buoys.yml")["6DBuoys"]
    expected = next(b for b in native if b["Name"] == "Tensioner Ring")
    case = drs.base_case_spec(ROW)
    assert case["structure"]["tensioner_ring"] == {
        "mass_kg": 1.0, "height_m": 6.0, "volume_m3": 0.0,
    }
    spec = bridge_mod.to_modular_spec(case, bridge=_bridge())
    ModularModelGenerator.from_spec(ProjectInputSpec(**spec)).generate(tmp_path)
    includes = tmp_path / "includes"
    ring, = yaml.safe_load((includes / "06_riser_buoys.yml").read_text())["6DBuoys"]
    assert ring["Mass"] == 0.001  # 1 kg / 1000 kg per tonne
    assert ring["Height"] == 6 and ring["Volume"] == 0
    assert ring["InitialPosition"] == [0, 0, 20]
    assert ring["MomentsOfInertia"] == ring["DragArea"] == ring["AddedMassCoefficient"] == [0] * 3
    for key, value in ring.items():
        assert value == expected[key], key

    line, = yaml.safe_load((includes / "07_riser_lines.yml").read_text())["Lines"]
    native_lines = drs._read_include(source, "07_lines.yml")["Lines"]
    riser = next(item for item in native_lines if item["Name"] == "Riser")
    assert line[drs._CONN][0] == riser[drs._CONN][0]
    stiffness = next(key for key in riser if key.startswith("ConnectionxBendingStiffness"))
    assert line[stiffness][0][0] == riser[stiffness][0][0] == "Infinity"

    links = yaml.safe_load((includes / "08_riser_links.yml").read_text())["Links"]
    native_links = drs._read_include(source, "11_links.yml")["Links"]
    conn = "Connection, ConnectionX, ConnectionY, ConnectionZ, ConnectionzRelativeTo"
    assert len(links) == len(native_links) == 4
    vertical_kn = 0.0
    for link, original in zip(links, native_links):
        host, local = link[conn]
        assert local == original[conn][1] == [ring["Name"], 0, 0, 0]
        length = math.dist(host[1:], ring["InitialPosition"])
        tension = bridge_mod.initial_link_tension(link["SpringLength, SpringTension"], length)
        vertical_kn += tension * (host[3] - ring["InitialPosition"][2]) / length
    # At the initial position each link acts through 5 m vertically.
    # 4 x 2886.531 x 5 / sqrt(25 + 7.84) = 10074.06 kN before ring weight.
    assert vertical_kn == pytest.approx(10074.06, abs=0.01)


def test_assumed_ring_position_hits_published_eight_metre_knot():
    # Assumed 3:4:5 triangle scaled by 1.6, with the B01 host at z = 25 m.
    b = dict(_bridge(), tensioner_radius_m=4.8, top_elevation_m=18.6)
    riser = bridge_mod.to_modular_spec(drs.base_case_spec(ROW), bridge=b)["riser"]
    ring, = riser["buoys"]
    link = riser["links"][0]
    host = link["connections"][0]
    length = math.dist([host["x"], host["y"], host["z"]], ring["position"])
    assert length == pytest.approx(8.0)
    knot = drs.source_tensioners(drs.stackup_row(ROW))[0][2]
    assert knot == [8, 3000]
    assert bridge_mod.initial_link_tension(link["length_tension"], length) == pytest.approx(knot[1])


@pytest.mark.parametrize("field", ["mass_kg", "height_m", "volume_m3"])
@pytest.mark.parametrize("bad", [None, True, "1", math.nan, math.inf, -1])
def test_invalid_ring_is_refused(field, bad):
    case = drs.base_case_spec(ROW)
    case["structure"]["tensioner_ring"][field] = bad
    with pytest.raises(ValueError, match=field):
        bridge_mod.to_modular_spec(case, bridge=_bridge())


@pytest.mark.parametrize("ring", [None, {}, {"volume_m3": 1, "height_m": 6, "mass_kg": 1},
                                  {"volume_m3": 0, "height_m": 6, "mass_kg": 0},
                                  {"volume_m3": 0, "height_m": 0, "mass_kg": 1}])
def test_only_a_complete_non_displacing_ring_is_supported(ring):
    case = drs.base_case_spec(ROW)
    case["structure"]["tensioner_ring"] = ring
    with pytest.raises(ValueError, match="tensioner_ring"):
        bridge_mod.to_modular_spec(case, bridge=_bridge())


@pytest.mark.parametrize("bad", [math.nan, math.inf, None, True, "1", -1])
def test_link_checks_all_rows_even_after_the_interpolation_interval(bad):
    table = [[0, 2300], [4, 2800]]
    for row in ([bad, 3000], [8, bad], [4, 3000], [3, 3000], [8, 0], [8]):
        with pytest.raises(ValueError, match="tensioner table"):
            bridge_mod.initial_link_tension([*table, row], 2.0)
    with pytest.raises(ValueError, match="link length"):
        bridge_mod.initial_link_tension(table, bad)


@pytest.mark.parametrize(("key", "value"), [
    ("count", False), ("count", 0), ("count", 2.5), ("damping_kn_s_m", -1),
    ("connection_height_on_host_m", "25"), ("link_length_tension_m_kn", [[0, 1], [8, True]]),
])
def test_bridge_refuses_invalid_tensioners(key, value):
    case = drs.base_case_spec(ROW)
    case["structure"]["tensioners"][key] = value
    with pytest.raises(ValueError):
        bridge_mod.to_modular_spec(case, bridge=_bridge())


@pytest.mark.parametrize("group", ["choke_and_kill", "tensioners"])
@pytest.mark.parametrize("dtype", [np.int32, np.int64])
def test_numpy_counts_match_python_counts(group, dtype):
    case = drs.base_case_spec(ROW)
    b = _bridge()
    expected = bridge_mod.to_modular_spec(case, bridge=b)
    counts = case["structure"][group]
    counts["count"] = dtype(counts["count"])
    assert bridge_mod.to_modular_spec(case, bridge=b) == expected


@pytest.mark.parametrize("group", ["choke_and_kill", "tensioners"])
def test_whole_float_catalogue_counts_generate_the_same_model(tmp_path, group):
    directory = shutil.copytree(drs.DATABASE_DIR, tmp_path / "catalogue")
    path = directory / "data.json"
    data = json.loads(path.read_text(encoding="utf-8"))
    component = data["records"][0][group]
    component["count"] = float(component["count"])
    path.write_text(json.dumps(data), encoding="utf-8")

    bridge = _bridge()
    case = drs.base_case_spec(ROW, directory)
    spec = bridge_mod.to_modular_spec(case, bridge=bridge)
    assert spec == bridge_mod.to_modular_spec(drs.base_case_spec(ROW), bridge=bridge)
    # B01 steel plus two effective choke and kill masses, converted to t/m.
    assert spec["riser"]["line_types"][0]["mass_per_length"] == pytest.approx(
        0.5616131720514042, rel=1e-12)


@pytest.mark.parametrize("group", ["choke_and_kill", "tensioners"])
@pytest.mark.parametrize("bad", [
    -1, 2.5, Decimal("2.00000000000000001"), math.nan, math.inf, None, True,
    np.bool_(True), np.ma.masked, np.ma.array(2, mask=True), np.timedelta64(2, "s"),
    np.datetime64("2025-08-20"), 2 + 0j, "2", "two",
])
def test_edited_case_refuses_invalid_counts(group, bad):
    case = drs.base_case_spec(ROW)
    case["structure"][group]["count"] = bad
    with pytest.raises(ValueError, match="count"):
        bridge_mod.to_modular_spec(case, bridge=_bridge())


def test_zero_mud_matrix_reaches_generated_line(tmp_path):
    case, = drs.expand_matrix(ROW, water_depths_m=[np.int32(1020)],
                              mud_densities_kg_m3=[np.int32(0)], wave_heights_m=[0])
    data = bridge_mod.to_modular_spec(case, bridge=_bridge())
    ModularModelGenerator.from_spec(ProjectInputSpec(**data)).generate(tmp_path)
    line, = yaml.safe_load((tmp_path / "includes" / "07_riser_lines.yml").read_text())["Lines"]
    assert line["ContentsDensity"] == 0.0


@pytest.mark.parametrize("bad", [
    True, np.bool_(False), None, "heavy", math.nan, -1, np.ma.masked, np.ma.array(1, mask=True),
    np.timedelta64(1, "s"), np.datetime64("NaT"), 1 + 0j,
])
def test_matrix_and_edited_case_refuse_invalid_mud_density(bad):
    with pytest.raises(ValueError, match="mud_densities_kg_m3"):
        drs.expand_matrix(ROW, water_depths_m=[1020], mud_densities_kg_m3=[bad],
                          wave_heights_m=[1.5])
    case = drs.base_case_spec(ROW)
    case["structure"]["contents_density_kg_per_m3"] = bad
    with pytest.raises(ValueError, match="contents_density"):
        bridge_mod.to_modular_spec(case, bridge=_bridge())


@pytest.mark.parametrize(("field", "bad"), [
    ("outer_diameter_m", 0.6), ("poisson_ratio", 0.51), ("youngs_modulus_pa", True),
    ("drag_coefficient", "1"), ("added_mass_coefficient", -1), ("outer_diameter_m", 1e200),
])
def test_invalid_line_properties_stop_generation(field, bad):
    case = drs.base_case_spec(ROW)
    case["line_types"][0][field] = bad
    with pytest.raises(ValueError):
        bridge_mod.to_modular_spec(case, bridge=_bridge())


@pytest.mark.parametrize(("field", "bad"), [
    ("mass", np.bool_(True)), ("volume", np.bool_(False)), ("height", np.bool_(True)),
    ("mass", np.timedelta64(1, "s")), ("height", np.int32(0)),
])
def test_generated_ring_refuses_numpy_booleans_before_conversion(tmp_path, field, bad):
    """Second-reader round 2: numpy.bool_ was read as 1.0 t, 0 m3 or 1 m."""
    spec = bridge_mod.to_modular_spec(drs.base_case_spec(ROW), bridge=_bridge())
    spec["riser"]["buoys"][0][field] = bad
    with pytest.raises(ValueError, match=field):
        ModularModelGenerator.from_spec(ProjectInputSpec(**spec)).generate(tmp_path)
    assert not (tmp_path / "includes" / "06_riser_buoys.yml").exists()


def test_generated_ring_accepts_numpy_integer_height(tmp_path):
    spec = bridge_mod.to_modular_spec(drs.base_case_spec(ROW), bridge=_bridge())
    spec["riser"]["buoys"][0]["height"] = np.int32(6)
    ModularModelGenerator.from_spec(ProjectInputSpec(**spec)).generate(tmp_path)
    ring, = yaml.safe_load((tmp_path / "includes" / "06_riser_buoys.yml").read_text())["6DBuoys"]
    assert ring["Height"] == 6 and ring["Mass"] == 0.001 and ring["Volume"] == 0


# Flex joint at the riser base (Orcina B01, 07_lines.yml, Flex Joint Rigid
# Piece End B: 120, OrcaFlex connection bending stiffness, kN.m/deg assumed).
_FLEX = "lower_end_bending_stiffness_kn_m_per_deg"


def _generated_end_b_stiffness(tmp_path, case):
    spec = bridge_mod.to_modular_spec(case, bridge=_bridge())
    ModularModelGenerator.from_spec(ProjectInputSpec(**spec)).generate(tmp_path)
    line, = yaml.safe_load(
        (tmp_path / "includes" / "07_riser_lines.yml").read_text())["Lines"]
    key = next(k for k in line if k.startswith("ConnectionxBendingStiffness"))
    return line[key][1][0]


def test_riser_base_carries_the_cited_flex_joint_stiffness(tmp_path):
    source = drs._source_dir(drs.stackup_row(ROW))
    native = next(item for item in drs._read_include(source, "07_lines.yml")["Lines"]
                  if item["Name"] == "Flex Joint Rigid Piece")
    key = next(k for k in native if k.startswith("ConnectionxBendingStiffness"))
    assert native[key][1][0] == 120
    written = _generated_end_b_stiffness(tmp_path, drs.base_case_spec(ROW))
    assert math.isclose(written, 120.0, rel_tol=1e-12)
    spec = bridge_mod.to_modular_spec(drs.base_case_spec(ROW), bridge=_bridge())
    # The modular schema holds kN.m/rad: 120 x 180 / pi = 6875.4935 kN.m/rad.
    assert spec["riser"]["lines"][0]["end_b"]["bending_stiffness"] == pytest.approx(
        6875.4935, abs=1e-4)


@pytest.mark.parametrize("value", [np.int32(120), np.float64(120.0), Decimal("120")])
def test_numpy_and_decimal_flex_joint_stiffness_match_python(tmp_path, value):
    case = drs.base_case_spec(ROW)
    case["structure"]["flex_joint"][_FLEX] = value
    assert math.isclose(_generated_end_b_stiffness(tmp_path, case), 120.0, rel_tol=1e-12)


@pytest.mark.parametrize("bad", [
    0, 0.0, -120.0, 1e308, math.nan, math.inf, True, np.bool_(True), None, "120",
    "not established: no value", 120 + 0j, np.ma.masked,
    np.datetime64("2026-01-01"), np.timedelta64(1, "s")])
def test_invalid_flex_joint_stiffness_is_refused(bad):
    case = drs.base_case_spec(ROW)
    case["structure"]["flex_joint"][_FLEX] = bad
    with pytest.raises(ValueError, match="flex_joint"):
        bridge_mod.to_modular_spec(case, bridge=_bridge())


def test_a_case_without_a_flex_joint_is_refused():
    case = drs.base_case_spec(ROW)
    del case["structure"]["flex_joint"]
    with pytest.raises(ValueError, match="flex_joint"):
        bridge_mod.to_modular_spec(case, bridge=_bridge())


def test_smallest_positive_flex_joint_stiffness_is_written(tmp_path):
    case = drs.base_case_spec(ROW)
    case["structure"]["flex_joint"][_FLEX] = 0.1 * 3  # built like a caller: 0.30000000000000004
    assert math.isclose(_generated_end_b_stiffness(tmp_path, case), 0.3, rel_tol=1e-9)
