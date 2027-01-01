"""Synthetic equilibrium checks in inches, lbf and psi unless noted."""

import math
from copy import deepcopy

import numpy as np
import pandas as pd
import pytest

from digitalmodel.subsea.pipeline.buckling_common import CommonBucklingCaculations
from digitalmodel.subsea.pipeline.calculations.pipe_properties import calculate_section_properties
from digitalmodel.subsea.pipeline.lateral_buckling import LateralBuckling
from digitalmodel.subsea.pipeline.upheaval_buckling import UpheavalBuckling


INVALID = (True, np.bool_(False), np.ma.masked, None, math.nan, math.inf,
           np.timedelta64(1, "D"), np.datetime64("2026-01-01"), 1j, "bad")


def pipeline():
    return {
        "pipe_properties": [{
            "section": {"A": 20, "Ai": 100, "I": 1100 / math.pi},
            "internal_fluid": {"pressure": 0},
            "material": {"E": 30e6, "ThermalExpansionCoefficient": 12e-6, "Poissonsratio": 0.3},
            "coating": [{"OD": 12}],
        }],
        "system_properties": {"A": 20, "mass": {"water": {"with_internal_fluid": 5}}},
        "soil": {"submerged_load_basis": "weight_per_length",
                 "axial_breakout_friction_coeff": 0.4, "lateral_breakout_friction_coeff": 0.6},
        "friction_force": {"axial": 2, "lateral": 3},
        "route": {"curve_radius": 1016},
        "length": 5080,
        "water_depth": {"length_factor": [0, 1], "depth": [0, 0]},
        "crossection": [{
            "internal_fluid": {"density": 0, "pressure": {"pressure": 0, "top_side_elevation": 0}},
            "external_fluid": {"density": 0.037},
            "temperature": {"length_factor": [0, 1], "temperature": [10, 10]},
        }],
    }


@pytest.mark.parametrize("external", [0, 100])
def test_wall_thrust_and_mean_hoop(external):
    pipe = pipeline()
    pipe["pipe_properties"][0]["section"] = {"A": 5.25 * math.pi, "Ai": 25 * math.pi}
    pipe["tension"] = {"unit": "kip", "lay_tension": 20}
    common = CommonBucklingCaculations()
    df = pd.DataFrame(dict(pressure_internal=[1000], pressure_external=[external],
                           differential_temperature=[0]))
    for step in (common.get_circumferential_stress, common.get_longitudinal_stress_fully_restrained,
                 common.get_longitudinal_force_fully_restrained):
        step({"pipeline": pipe}, df)
    # Orcina line pressure effects, N = S + pi Ai - po Ao.
    wall = 20000 + (0.6 * 1000 * 25 - external * 30.25) * math.pi
    assert df.true_wall_force_fully_restrained[0] == pytest.approx(wall)
    assert df.longitudinal_stress_fully_restrained[0] == pytest.approx(wall / (5.25 * math.pi))
    assert df.circumferential_stress[0] == pytest.approx((5000 - external * 5.5) / 0.5)


@pytest.mark.parametrize("solver", [CommonBucklingCaculations(), LateralBuckling(), UpheavalBuckling()])
def test_friction_needs_contact(solver):
    pipe = pipeline()
    pipe["soil"]["friction_coefficient"] = 0.4
    pipe["system_properties"]["mass"]["water"]["with_internal_fluid"] = -2
    with pytest.raises(ValueError):
        solver.get_friction_force({"pipeline": pipe})


def solve(pipe):
    df = LateralBuckling().get_lateral_buckling({"pipeline": pipe})
    return pipe["lateral_buckling"], df


@pytest.mark.parametrize("entry", ["route", "restraint", "verdict"])
def test_buckling_rejects_multi_pipe_system(entry):
    pipe = pipeline()
    _, df = solve(pipe)
    pipe["length"] = 5000
    for key in ("crossection", "pipe_properties"):
        pipe[key].append(deepcopy(pipe[key][0]))
    outer, inner = pipe["pipe_properties"]
    outer["section"] = calculate_section_properties(14, 13)
    inner["section"] = calculate_section_properties(10, 8.75)
    system = pipe["system_properties"]
    system["A"] = outer["section"]["A"] + inner["section"]["A"]
    system["EA"] = 30e6 * system["A"]
    system["mass"]["water"]["with_internal_fluid"] = 5.629243161380782
    pipe["soil"]["lateral_breakout_friction_coeff"] = 0.5
    cfg = {"pipeline": pipe}
    solver = LateralBuckling()
    pipe["friction_force"] = solver.get_friction_force(cfg)
    # Common expansion would give 3600 * (21.20575 + 18.40777) = 142609 lbf.
    # Using only the outer pipe gives 76341 lbf, below the 112585 lbf limit.
    with pytest.raises(ValueError, match="single pipe"):
        if entry == "route":
            solve(pipe)
        elif entry == "restraint":
            CommonBucklingCaculations().get_longitudinal_force_fully_restrained(cfg, df)
        else:
            solver.calculateLateralBuckling(cfg, df)
    if entry == "route":
        assert "lateral_buckling" not in pipe


def test_adjacent_stations_on_tensioned_friction_line():
    pipe = pipeline()
    pipe["length"] = np.int32(8000)
    pipe["tension"] = {"unit": "kip", "start": np.int32(100), "end": 0}
    pipe["soil"]["axial_breakout_friction_coeff"] = 0.26
    pipe["friction_force"] = LateralBuckling().get_friction_force({"pipeline": pipe})
    temperature = pipe["crossection"][0]["temperature"]
    temperature["temperature"] = np.full(11, 20, dtype=np.int32)
    temperature["length_factor"] = [i / 10 for i in range(11)]
    expected, _ = solve(pipe)
    temperature["length_factor"] = [i * 0.1 for i in range(11)]
    result, df = solve(pipe)
    # The end lines meet at (1.3 * 8000 / 0.0254 - 100000) / 2 = 154724 lbf
    # compression. Restraint caps it at 30e6 * 20 * 12e-6 * 20 = 144000 lbf.
    assert result == expected
    assert result["peak_compression_kip"] == pytest.approx(144)
    assert result["min_critical_buckling_load"] == pytest.approx(-120000)
    assert result["lateral_buckling_check"] == "Fail"
    adjacent = df.loc[np.isclose(df.length_factor, 0.3)]
    assert len(adjacent) == 2
    np.testing.assert_allclose(adjacent.effective_axial_force, 100000 - 1.3 * adjacent.length)


def test_cooling_interval_requires_interior_slip():
    pipe = pipeline()
    assert solve(pipe)[0]["lateral_buckling_check"] == "Pass"
    pipe["crossection"][0]["temperature"] = {
        "length_factor": [0, 0.5, 0.505, 0.51, 1],
        "temperature": np.array([20, 20, 10, 20, 20], dtype=np.int32),
    }
    # Hand equilibrium: EA alpha * 10 = 72000 lbf change over 1000 in.
    # Only 2 * 1000 = 2000 lbf can transfer across either half.
    with pytest.raises(ValueError, match="axial friction"):
        solve(pipe)
    assert "lateral_buckling" not in pipe


def test_friction_limit_includes_intersections_between_stations():
    pipe = pipeline()
    pipe["friction_force"]["axial"] = np.int32(2)
    df = pd.DataFrame(dict(length=[0, 4, 6, 10],
                           longitudinal_force_fully_restrained=[-7, -7, -11, -11]),
                      dtype=np.int32)
    profile = LateralBuckling()._force_profile
    # At exactly 2 lbf/in the restrained line meets the right line at 5.25 in.
    x, force, _, _ = profile({"pipeline": pipe}, df)
    assert force[x == 5.25].tolist() == [-9.5]
    # The sampled forces at 4 and 6 in remain -7 and -8 lbf, but the
    # crossing at 5 in now needs 3 lbf/in from the 4 in station.
    df.loc[2, "longitudinal_force_fully_restrained"] = -13
    with pytest.raises(ValueError, match="axial friction"):
        profile({"pipeline": pipe}, df)


def test_null_tension_defaults_only_the_optional_block():
    pipe = pipeline()
    baseline, expected = solve(pipe)
    for block in (None, {}):
        pipe["tension"] = block
        result, df = solve(pipe)
        # No pressure or lay tension. EA alpha * 10 = 72000 lbf.
        assert result == baseline
        assert result["peak_compression_kip"] == pytest.approx(72)
        assert result["lateral_buckling_check"] == "Pass"
        pd.testing.assert_frame_equal(df, expected)
    for key in ("lay_tension", "internal_pressure_at_lay"):
        for bad in INVALID:
            pipe["tension"] = {key: bad}
            with pytest.raises((TypeError, ValueError), match=key):
                solve(pipe)


def test_restrained_force_requires_mapping_or_null_tension():
    pipe = pipeline()
    df = pd.DataFrame(dict(pressure_internal=[0], pressure_external=[0],
                           differential_temperature=[10]), dtype=np.int32)
    force = CommonBucklingCaculations().get_longitudinal_force_fully_restrained
    for bad in (False, np.bool_(False), np.ma.masked, "", [], 0, "bad"):
        pipe["tension"] = bad
        with pytest.raises((TypeError, ValueError), match="tension"):
            force({"pipeline": pipe}, df)
    for bad in INVALID:
        pipe["tension"] = {"unit": bad}
        with pytest.raises(ValueError, match="unit"):
            force({"pipeline": pipe}, df)
    pipe["tension"] = None
    force({"pipeline": pipe}, df)
    assert df.longitudinal_force_fully_restrained.tolist() == [-72000]


@pytest.mark.parametrize("start,end", [(-150, -150), (-150, 0), (0, -150), (-1, 0)])
def test_expansion_refuses_end_compression(start, end):
    pipe = pipeline()
    # Restraint is 30e6 * 20 * 12e-6 * 10 = 72000 lbf. A 150 kip
    # compressive boundary alone exceeds 3 * (1016 / 0.0254) lbf by 30 kip.
    assert solve(pipe)[0]["lateral_buckling_check"] == "Pass"
    pipe["tension"] = {"unit": "kip", "start": np.int32(start), "end": np.int32(end)}
    with pytest.raises(ValueError, match="start|end"):
        solve(pipe)
    assert "lateral_buckling" not in pipe


def test_expansion_preserves_both_end_tensions():
    pipe = pipeline()
    # Friction can transfer up to 2 * 200000 lbf between ends.
    pipe["tension"] = {"unit": "kip", "start": np.int32(400), "end": 0}
    _, df = solve(pipe)
    assert df.effective_axial_force.iloc[[0, -1]].tolist() == [400000, 0]
    for side in ("start", "end"):
        for bad in (*INVALID, 401):
            pipe["tension"] = {"unit": "kip", side: bad}
            with pytest.raises((TypeError, ValueError), match=side):
                solve(pipe)


def test_buckling_uses_unique_distances():
    pipe = pipeline()
    pipe["length"] = np.int32(5080)
    pipe["crossection"][0]["temperature"] = {
        "length_factor": [i * 0.1 for i in range(11)],
        "temperature": np.full(11, 20, dtype=np.int32),
    }
    result, df = solve(pipe)
    # 5080 m = 200000 in. Both 7 * 0.1 and 70 / 100 map to 140000 in.
    assert (df.length == 140000).sum() == 1
    assert np.all(np.diff(df.length) > 0)
    # EA alpha dT = 30e6 * 20 * 12e-6 * 20 lbf. Route limit = 3 * 40000 lbf.
    assert result["peak_compression_kip"] == pytest.approx(144)
    assert result["min_critical_buckling_load"] == pytest.approx(-120000)
    assert result["lateral_buckling_check"] == "Fail"


def test_depth_knots_survive_mesh_collision():
    pipe = pipeline()
    # With fractional friction the adjacent stations lie on the same end
    # line. Subtraction of their rounded forces must not imply extra slip.
    pipe["friction_force"]["axial"] = 0.4
    # Even the nearest distinct station must keep its own value.
    nearby = math.nextafter(0.7, 0)
    pipe["water_depth"] = {"length_factor": [0, nearby, 0.7, 7 * 0.1, 1],
                           "depth": [0, 10, 20, 20, 0]}
    result, df = solve(pipe)
    assert result["peak_compression_kip"] == pytest.approx(40)  # 0.4 * 100000 lbf
    assert df.loc[df.length == nearby * 200000, "water_depth"].tolist() == [10]
    assert df.loc[df.length == 140000, "water_depth"].tolist() == [20]
    pipe["water_depth"]["depth"][3] = 30
    with pytest.raises(ValueError, match="depth"):
        solve(pipe)


def test_buckling_int32_stiffness():
    pipe = pipeline()
    props = pipe["pipe_properties"][0]
    props["section"]["A"] = pipe["system_properties"]["A"] = np.int32(100)
    props["material"]["E"] = np.int32(30000000)
    result, _ = solve(pipe)
    # EA = 3e9 lbf. Restraint gives 3e9 * 12e-6 * 10 = 360 kip.
    # Friction limits the peak to 2 lbf/in * 100000 in at midspan.
    assert result["fully_restrained_axial_force"]["L=0"] == -360
    assert result["peak_compression_kip"] == pytest.approx(200)
    assert result["lateral_buckling_check"] == "Fail"


def test_restrained_force_requires_real_columns():
    cfg = {"pipeline": pipeline()}
    force = CommonBucklingCaculations().get_longitudinal_force_fully_restrained
    df = pd.DataFrame(dict(pressure_internal=[0], pressure_external=[0],
                           differential_temperature=[10]), dtype=np.int32)
    for key in df.columns:
        with pytest.raises(ValueError, match=key):
            force(cfg, df.drop(columns=key))
        for bad in INVALID:
            with pytest.raises((TypeError, ValueError), match=key):
                force(cfg, df.assign(**{key: [bad]}))


def test_buckling_validates_profiles_before_interpolation():
    for bad in INVALID:
        pipe = pipeline()
        pipe["length"] = bad
        with pytest.raises((TypeError, ValueError), match="length"):
            solve(pipe)
        pipe = pipeline()
        for profile, name in ((pipe["water_depth"], "depth"),
                              (pipe["crossection"][0]["temperature"], "temperature")):
            for key in ("length_factor", name):
                original = profile[key]
                profile[key] = [0, bad]
                with pytest.raises((TypeError, ValueError), match=key):
                    solve(pipe)
                profile[key] = original


def test_buckling_requires_complete_profiles():
    for key in ("length_factor", "depth"):
        pipe = pipeline()
        del pipe["water_depth"][key]
        with pytest.raises(ValueError, match=key):
            solve(pipe)
    for fractions in ([0, 0.9], [0, 0, 1], [0, 1.1], [0, 0.5, 1], []):
        pipe = pipeline()
        pipe["water_depth"]["length_factor"] = fractions
        with pytest.raises(ValueError, match="depth"):
            solve(pipe)


def test_buckling_scalar_inputs():
    pipe = pipeline()
    section = pipe["crossection"][0]
    props = pipe["pipe_properties"][0]
    pipe["tension"] = {"internal_pressure_at_lay": 0}
    for fields, keys in (
        (section["internal_fluid"], ["density"]),
        (section["external_fluid"], ["density"]),
        (section["internal_fluid"]["pressure"], ["pressure", "top_side_elevation"]),
        (props["material"], ["E", "Poissonsratio", "ThermalExpansionCoefficient"]),
        (props["section"], ["A", "Ai", "I"]),
        (pipe["system_properties"], ["A"]),
        (pipe["tension"], ["internal_pressure_at_lay"]),
        (pipe["friction_force"], ["axial", "lateral"]),
        (pipe["route"], ["curve_radius"]),
    ):
        for key in keys:
            original = fields[key]
            for bad in INVALID:
                fields[key] = bad
                with pytest.raises((TypeError, ValueError), match=key):
                    solve(pipe)
            fields[key] = original


@pytest.mark.parametrize("peak", [0.5, 0.505])
def test_peak_between_anchors(peak):
    pipe = pipeline()
    pipe["crossection"][0]["temperature"] = {
        "length_factor": [0, peak, 1], "temperature": [10, 20, 10]}
    result, df = solve(pipe)
    # EA alpha dT = 144 kip, route capacity = 3 * 40000 lbf.
    assert result["lateral_buckling_check"] == "Fail"
    assert df.effective_axial_force.min() == pytest.approx(-144000)


def test_exact_anchor_transition():
    pipe = pipeline()
    pipe["length"] = 45720
    pipe["crossection"][0]["temperature"]["temperature"] = [17.5, 17.5]
    result, _ = solve(pipe)
    assert result["effective_axial_load"]["anchor_start"] == -126
    assert result["lateral_buckling_check"] == "Fail"


def test_intersection_between_stations():
    pipe = pipeline()
    pipe["length"] = 2540
    pipe["route"]["curve_radius"] = 99 * 1000 / 3 * 0.0254
    pipe["tension"] = {"start": 1200}
    pipe["crossection"][0]["temperature"]["temperature"] = [20, 20]
    # 1200 - 2x = -2(100000 - x) at 50300 in, between 1% stations.
    # Neither adjacent sample exceeds 99 kip.
    result, df = solve(pipe)
    assert result["peak_compression_kip"] == pytest.approx(99.4)
    assert result["anchor_length"] == {"start": 1277.6, "end": 1277.6}
    assert result["lateral_buckling_check"] == "Fail"


def test_overlap_meets_at_friction_intersection():
    pipe = pipeline()
    pipe["length"] = 2540
    pipe["route"]["curve_radius"] = 762
    pipe["crossection"][0]["temperature"]["temperature"] = [20, 20]
    result, df = solve(pipe)
    assert result["anchor_length"] == {"start": 1270, "end": 1270}
    assert df.effective_axial_force.min() == pytest.approx(-100000)
    assert result["lateral_buckling_check"] == "Fail"


@pytest.mark.parametrize("depth,pressure,density,lay,dt,kip,status", [
    ([0, 2000], 1000, 0.035, 0, 10, 128.8, "Fail"),
    ([0, 0], 1500, 0, 1000, 10, 92, "Pass"),
    ([2000, 2000], 1500, 0, 0, 5, 96, "Pass"),
])
def test_local_pressure_change(depth, pressure, density, lay, dt, kip, status):
    pipe = pipeline()
    pipe["water_depth"]["depth"] = depth
    pipe["tension"] = {"internal_pressure_at_lay": lay}
    pipe["pipe_properties"][0]["internal_fluid"]["pressure"] = pressure
    section = pipe["crossection"][0]
    section["internal_fluid"]["pressure"]["pressure"] = pressure
    section["internal_fluid"]["density"] = density
    section["temperature"]["temperature"] = [dt, dt]
    result, df = solve(pipe)
    # S0 = -7200 dT - 40 dp. End friction reaches 96 kip at 48000 in.
    mid = df.loc[df.length_factor == 0.5].iloc[0]
    local = pressure + 12 * sum(depth) / 2 * density
    thrust = local * 100 - 12 * sum(depth) / 2 * 0.037 * 120
    assert mid.longitudinal_force_hot_end == pytest.approx(-200000 + thrust)
    # Relative to zero strain at full restraint, the two thrust terms cancel.
    assert mid.longitudinal_strain_hot_end == pytest.approx((-200000 + 1000 * kip) / 600e6)
    assert mid.effective_axial_force == pytest.approx(-1000 * kip)
    assert result["lateral_buckling_check"] == status
    if dt == 5:
        assert result["anchor_length"] == {"start": 1219.2, "end": 3860.8}


@pytest.mark.parametrize("radius", [-1500, math.nan, 0])
def test_invalid_radius(radius):
    pipe = pipeline()
    pipe["route"]["curve_radius"] = radius
    with pytest.raises(ValueError, match="curve_radius"):
        solve(pipe)


def test_trench_friction_below_vertical():
    pipe = pipeline()
    pipe["system_properties"]["mass"]["water"]["with_internal_fluid"] = 3
    trench = pipe["soil"]["trench"] = dict(
        friction_angle_of_burial_material=30, trench_angle=30,
        burial_depth_to_pipe_center_line=24, trench_depth_below_seabed=48,
        density_of_burial_material=0.035)
    model = UpheavalBuckling().get_trench_and_rock_burial_model
    load = model({"pipeline": pipe}, None)["burial_rock_weight"]["pipe_seabed"]
    assert load * 175.126835 == pytest.approx(3982.42, abs=0.01)
    trench["friction_angle_of_burial_material"] = 90
    with pytest.raises(ValueError):
        model({"pipeline": pipe}, None)


@pytest.mark.parametrize("direction", ["axial", "lateral"])
def test_breakout_direction(direction):
    pipe = pipeline()
    pipe["crossection"][0]["temperature"]["temperature"] = [20, 20]
    solver = LateralBuckling()
    for bad in (-0.4, True, np.bool_(False), np.ma.masked, None, np.nan, np.inf,
                np.timedelta64(1, "D"), np.datetime64("2026-01-01"), 1j, "bad"):
        pipe["soil"][f"{direction}_breakout_friction_coeff"] = bad
        with pytest.raises((TypeError, ValueError)):
            solver.get_friction_force({"pipeline": pipe})
    pipe["soil"][f"{direction}_breakout_friction_coeff"] = 0.4 if direction == "axial" else 0.6
    pipe["friction_force"] = solver.get_friction_force({"pipeline": pipe})
    result, _ = solve(pipe)
    assert result["peak_compression_kip"] == pytest.approx(144)
    assert result["lateral_buckling_check"] == "Fail"
    pipe["friction_force"][direction] = -2
    with pytest.raises(ValueError, match=direction):
        solve(pipe)


def test_force_profile_requires_real_columns():
    solver = LateralBuckling()
    cfg = {"pipeline": pipeline()}
    for column in ("length", "longitudinal_force_fully_restrained"):
        for values in ([np.nan, np.nan], [False, True], [0j, 1j], ["0", "1"], [None, None]):
            df = pd.DataFrame(dict(length=[0, 10], longitudinal_force_fully_restrained=[-5, -5]))
            df[column] = values
            with pytest.raises((TypeError, ValueError), match=column):
                solver._force_profile(cfg, df)
        with pytest.raises(ValueError, match=column):
            solver._force_profile(cfg, df.drop(columns=column))
    df = pd.DataFrame(dict(length=[0, 10], longitudinal_force_fully_restrained=[-5, -5]), dtype=np.int32)
    _, force, _, _ = solver._force_profile(cfg, df)
    assert force.min() == -5
