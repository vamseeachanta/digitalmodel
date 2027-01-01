"""Synthetic Hobbs and residual-curvature checks."""
import math
from dataclasses import replace

import numpy as np
import pytest

from digitalmodel.subsea.pipeline.global_buckling import (
    buckling_cases, hobbs_lateral as hobbs, m01_example_inputs as m01,
    residual_curvature as rc,
)
from digitalmodel.subsea.pipeline.global_buckling.models import PipeSection, SoilResistance

PIPE = PipeSection.from_dimensions(
    e_modulus_pa=207e9, od_m=.3239, wt_m=.0159, submerged_weight_N_m=900)
SOIL = SoilResistance(.5, .7)
ELASTIC = rc.SolverSettings(material="elastic")


def test_integer_buckle_length():
    # Hobbs periodic mode at L=60 m, P plus axial release (N).
    state = hobbs.lateral_equilibrium(PIPE, SOIL, np.int32(60), "infinite")
    assert type(state.buckle_length_m) is float
    assert state.far_field_force_N == pytest.approx(415234 + 1935288, abs=1)


def test_small_bore():
    with pytest.raises(ValueError, match="bore"):
        hobbs.effective_driving_force(
            PIPE, temperature_rise_K=15, internal_pressure_pa=10e6, internal_area_m2=.0067)


def test_impossible_inertia():
    with pytest.raises(ValueError, match="inertia"):
        replace(PIPE, inertia_m4=.001829216)


@pytest.mark.parametrize("call", [lambda: SoilResistance(.5, True),
                                  lambda: hobbs.screen_modes(PIPE, SOIL, True)])
def test_boolean_buckling(call):
    with pytest.raises((TypeError, ValueError)):
        call()


def test_duplicate_pipe_ids():
    pipe = dict(name="p324", od_m=.3239, wt_m=.0159, submerged_weight_n_per_m=900)
    with pytest.raises(ValueError, match="duplicate"):
        buckling_cases.expand_cases(
            pipes=[pipe, dict(pipe, wt_m=.0127, submerged_weight_n_per_m=1200)],
            temperature_rises_K=[22], internal_pressures_pa=[0],
            axial_frictions=[.5], lateral_frictions=[.7], e_modulus_pa=207e9,
            thermal_expansion_per_K=1.17e-5, poisson_ratio=.3, residual_lay_tension_N=0)


def test_branch_curvature():
    # Hobbs mode 3, moment proportional to length squared.
    a, b = hobbs.equilibria_at_temperature(PIPE, SOIL, 25, 3)
    # Independent roots at a 25 K rise, rounded to six decimal places.
    assert (a.buckle_length_m, b.buckle_length_m) == pytest.approx(
        (39.597969, 62.266207), abs=5e-7)
    assert b.max_moment_Nm / a.max_moment_Nm == pytest.approx((62.266 / 39.598)**2, rel=5e-5)
    assert "short, high-curvature" not in hobbs.__doc__


@pytest.mark.parametrize("key,value", [("id_m", .2), ("coating_thickness_m", -.01),
                                       ("steel_density_kg_m3", math.nan)])
def test_m01_geometry(key, value):
    row = m01.read_m01_inputs("walking")
    row["pipe"][key] = value
    with pytest.raises(ValueError):
        m01.m01_pipe(row, gravity_m_s2=9.81)


@pytest.mark.parametrize("rows", [[], [(0, 0, 1), (0, 0, 1)],
                                  [(0, 0, 1), (100, 0, 1.00106), (200, 0, math.nan)]])
def test_m01_table(rows):
    key = "ExpansionTableTemperature, ExpansionTablePressure, ExpansionTableExpansionFactor"
    with pytest.raises(ValueError):
        m01._expansion_coefficient({"ExpansionTables": [{"Name": "Expansion table steel", key: rows}]})


def test_straight_stability():
    # Pinned mode 2 on Winkler support. Compression exceeds the Rayleigh quotient.
    layout = rc.RCLayout(route_length_m=40, rc_length_m=0)
    result = rc.solve_rc_buckling(layout=layout, settings=ELASTIC)
    q = 2 * math.pi / 40
    assert -result.effective_force_N[0] > rc.RCPipe().ei_Nm2 * q**2 + 9600 / q**2
    assert not result.converged
    assert rc.solve_rc_buckling(layout=layout, settings=ELASTIC,
                                loads=rc.OperatingLoads(0, 0)).converged


def test_signed_mechanical_curvature():
    result = rc.solve_rc_buckling(layout=rc.RCLayout(route_length_m=60, rc_length_m=10),
                                  loads=rc.OperatingLoads(0, 0), settings=ELASTIC)
    i = np.argmin(abs(result.x_m - 30))
    assert result.mech_curvature_per_m[i] == pytest.approx(.00381839 - 1 / 150, abs=1e-8)
    assert result.strain[i] > 0


def test_duplicate_rc_names():
    with pytest.raises(ValueError, match="duplicate"):
        rc.rc_length_table([10], [("base", .6, .4, 90), ("base", .6, .4, 120)],
                           layout=rc.RCLayout(route_length_m=100), settings=ELASTIC)


@pytest.mark.parametrize("kw", [dict(gamma_eps=True), dict(p_min_pa=False)])
def test_boolean_rc(kw):
    with pytest.raises(ValueError):
        rc.DnvDisplacementControlled(**kw)


@pytest.mark.parametrize("flags", [[True, math.nan], [True, "False"], [True]])
@pytest.mark.parametrize("fn,values", [(rc.crossover_length, [1.2, .8]),
                                      (rc.location_switch_bracket, ["crown", "side_lobe"])])
def test_convergence_flags(fn, values, flags):
    with pytest.raises(ValueError):
        fn([10, 20], values, converged=flags)


@pytest.mark.parametrize("key", ["lay_steps", "pressure_steps", "temperature_steps", "hold_steps_max"])
def test_step_counts(key):
    with pytest.raises(ValueError, match=key):
        rc.SolverSettings(**{key: -1})


@pytest.mark.parametrize("count", [-1, True, 1.5])
def test_rc_count(count):
    with pytest.raises(ValueError, match="rc_count"):
        rc.RCLayout(rc_count=count)


@pytest.mark.parametrize("x,length", [(-100, 100), (101, 100), (math.nan, 100), (0, 0)])
def test_route_station(x, length):
    with pytest.raises(ValueError):
        rc.straight_pipe_axial_force(np.array([x]), rc.RCPipe(), rc.Seabed(), rc.OperatingLoads(), length)


@pytest.mark.parametrize("x", [np.ma.array([0., 50., 100.], mask=[False, True, False]),
                               np.ma.masked_all(3), [0, True], np.array([1], "m8[s]"),
                               np.array([1 + 0j]), ["1"]])
def test_hidden_station(x):
    with pytest.raises(ValueError, match="x_m"):
        rc.straight_pipe_axial_force(x, rc.RCPipe(), rc.Seabed(), rc.OperatingLoads(), 100)


@pytest.mark.parametrize("length", [True, np.timedelta64(100), None])
def test_route_length_type(length):
    with pytest.raises(TypeError, match="route_length_m"):
        rc.straight_pipe_axial_force([0.], rc.RCPipe(), rc.Seabed(), rc.OperatingLoads(), length)


def test_int32_stations():
    x = np.array([0, 50, 100], dtype=np.int32)
    force = rc.straight_pipe_axial_force(x, rc.RCPipe(), rc.Seabed(), rc.OperatingLoads(), np.int32(100))
    assert force == pytest.approx([50000, 34000, 50000])
