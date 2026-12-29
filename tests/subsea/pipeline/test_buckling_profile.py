"""Synthetic equilibrium checks in inches, lbf and psi unless noted."""

import math

import numpy as np
import pandas as pd
import pytest

from digitalmodel.subsea.pipeline.buckling_common import CommonBucklingCaculations
from digitalmodel.subsea.pipeline.lateral_buckling import LateralBuckling
from digitalmodel.subsea.pipeline.upheaval_buckling import UpheavalBuckling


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
