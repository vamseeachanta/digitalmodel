"""Fail-closed regressions for #4979 findings HY-12 and HY-15 to HY-21."""

import math

import numpy as np
import pytest

from digitalmodel.hydrodynamics import fender_design as fd
from digitalmodel.hydrodynamics import roll_damping_hull_library as rhl
from digitalmodel.hydrodynamics import sloshing
from digitalmodel.hydrodynamics.coefficient_database import CoefficientDatabase
from digitalmodel.hydrodynamics.models import VesselProperties
from digitalmodel.hydrodynamics.ocimf_loading import OCIMFLoading
from digitalmodel.hydrodynamics.roll_cfd_2d import ForcedRollDataError, read_moment_dat
from digitalmodel.hydrodynamics.wang_passing_ship import WangVessel, wang_passing_forces
from digitalmodel.passing_ship_forces.workflow import router as passing_router


# ---- HY-12: ROM 2.0-11 velocity outside the digitized table ----


def test_hy12_small_ship_is_refused_not_given_the_edge_velocity():
    with pytest.raises(ValueError, match="from 2,000 t.*displacement_t = 200"):
        fd.rom_velocity(200, "moderate")
    assert fd.rom_velocity(2_000, "moderate") == pytest.approx(0.45)


def test_hy12_edge_value_for_a_large_ship_is_flagged():
    berth = fd.Berth(water_depth_m=25.0, contact_x_from_bow_m=100.0)

    def flags(displacement, **kwargs):
        ship = fd.Ship(displacement, 300.0, 50.0, 18.0, dwt_t=0.8 * displacement)
        return fd.energy_by_method(ship, berth, "rom", citations="off", **kwargs).flags

    held = "velocity held at the 100,000 t table edge"
    assert held in flags(200_000)
    assert held not in flags(100_000)
    assert held not in flags(200_000, velocity_m_s=0.1)


# ---- HY-20: a method that cannot be evaluated ----


def test_hy20_skipped_method_is_not_silent():
    no_dwt = fd.Ship(60_000, 180.0, 32.0, 12.0)
    berth = fd.Berth(14.0, 45.0)
    with pytest.raises(ValueError, match="methods not evaluated.*pianc2002: .*DWT"):
        fd.compare_methods(no_dwt, berth, citations="off")
    kept = {r.method for r in fd.compare_methods(no_dwt, berth, citations="off", allow_skip=True)}
    skipped = set(fd.compare_methods_skipped(no_dwt, berth, citations="off"))
    assert kept and skipped and kept | skipped == set(fd.METHODS) and not kept & skipped


# ---- HY-15: coefficient database outside the stored range ----


@pytest.fixture
def database():
    db = CoefficientDatabase()
    for frequency, value in ((0.2, 10.0), (0.5, 20.0), (1.0, 30.0)):
        db.store("v", frequency, np.eye(6) * value, np.eye(6) * value)
    return db


@pytest.mark.parametrize("frequency, message", [
    (0.01, "outside the stored range"), (5.0, "outside the stored range"),
    (-1.0, "not negative"), (math.nan, "finite"), (math.inf, "finite")])
def test_hy15_frequency_outside_the_data_is_refused(database, frequency, message):
    with pytest.raises(ValueError, match=message):
        database.get_matrix("v", frequency, "damping")


def test_hy15_edges_and_interior_are_unchanged(database):
    values = [database.get_matrix("v", f, "damping")[0, 0] for f in (0.2, 0.35, 1.0)]
    assert values == pytest.approx([10.0, 15.0, 30.0])


# ---- HY-16: OCIMF current direction ----

VESSEL = VesselProperties("generic", 300.0, 45.0, 16.0, 150_000.0)


def _current(direction):
    load = OCIMFLoading().current_load(VESSEL, 1.0, direction)
    return np.array([load["Fx_surge_N"], load["Fy_sway_N"], load["Mz_yaw_Nm"]])


@pytest.mark.parametrize("direction", [0.0, 30.0, 60.0, 120.0, 200.0, 269.0, 300.0])
def test_hy16_whole_turns_do_not_change_the_load(direction):
    for turn in (-360.0, 360.0, 720.0):
        np.testing.assert_allclose(_current(direction + turn), _current(direction), rtol=1e-9)


@pytest.mark.parametrize("direction", [20.0, 80.0, 89.0, 100.0, 170.0])
def test_hy16_port_and_starboard_mirror(direction):
    """Surge keeps its sign, sway and yaw change sign."""
    np.testing.assert_allclose(
        _current(360.0 - direction), _current(direction) * [1.0, -1.0, -1.0], rtol=1e-9)


def test_hy16_no_component_across_the_current():
    for beam in (90.0, 270.0, -90.0):
        assert _current(beam)[0] == 0.0
    for along in (0.0, 180.0, 360.0):
        assert _current(along)[1] == 0.0
    # 60 deg, hand: 0.5 rho V^2 B T (0.45 + 0.1 cos 60) 0.3
    rho = OCIMFLoading().rho_water
    assert _current(60.0)[0] == pytest.approx(0.5 * rho * 45.0 * 16.0 * 0.50 * 0.3)


def test_hy16_nonfinite_direction_is_refused():
    with pytest.raises(ValueError, match="current_direction"):
        _current(math.nan)


# ---- HY-17: Wang passing-ship forces ----

WANG = dict(stagger=[0.0, 50.0], separation=60.0, moored=WangVessel(200.0, 300.0),
            passing=WangVessel(250.0, 400.0), velocity=5.0, density=1025.0)


def test_hy17_overlapping_hulls_are_refused_when_beams_are_given():
    with pytest.raises(ValueError, match="does not clear the hulls"):
        wang_passing_forces(**{**WANG, "separation": 36.0}, beams=(32.0, 40.0))
    clear = wang_passing_forces(**WANG, beams=(32.0, 40.0))
    np.testing.assert_array_equal(clear.sway, wang_passing_forces(**WANG).sway)


@pytest.mark.parametrize("change", [
    {"separation": math.inf}, {"separation": math.nan}, {"density": math.inf},
    {"stagger": [0.0, math.nan]}, {"beams": (32.0, math.nan)}])
def test_hy17_nonfinite_input_is_refused(change):
    with pytest.raises(ValueError, match="finite"):
        wang_passing_forces(**{**WANG, **change})


@pytest.mark.parametrize("length, area", [(math.inf, 300.0), (200.0, math.inf), (math.nan, 300.0)])
def test_hy17_nonfinite_vessel_is_refused(length, area):
    with pytest.raises(ValueError, match="finite"):
        WangVessel(length, area)


def _passing_case(tmp_path, separation, moored_beam=None, passing_beam=None):
    vessel = {"length": 200.0, "midship_area": 300.0}
    return {"passing_ship_forces": {
        "moored_vessel": {**vessel, "beam": moored_beam},
        "passing_vessel": {**vessel, "beam": passing_beam},
        "water_density": 1025.0, "passing_velocity": 5.0, "separation_distance": separation,
        "stagger": {"values": [0.0, 50.0]}, "output_dir": str(tmp_path)}}


def test_hy17_workflow_states_whether_overlap_was_checked(tmp_path):
    def status(*args):
        return passing_router(_passing_case(tmp_path, *args))["passing_ship_forces"]["hull_overlap_check"]

    assert status(60.0) == "not_evaluated"
    assert status(60.0, 32.0, 40.0) == "clear"
    with pytest.raises(ValueError, match="does not clear the hulls"):
        status(30.0, 32.0, 40.0)
    with pytest.raises(ValueError, match="passing_vessel.beam is required"):
        status(60.0, 32.0, None)


# ---- HY-18: moment.dat rows ----


@pytest.mark.parametrize("bad, message", [
    ("0.2 9e 0 0 0 0 0 0 0 0", "line 4"), ("0.2 nan 0 0 0 0 0 0 0 0", "line 4: nonfinite"),
    ("0.2 1 0 0", "line 4: expected at least 10 columns")])
def test_hy18_bad_row_is_named(tmp_path, bad, message):
    path = tmp_path / "moment.dat"
    rows = [f"{t} 1 0 0 1 0 0 0 0 0" for t in (0.0, 0.1, 0.3)]
    path.write_text("\n".join(["# Time total_x", *rows[:2], bad, rows[2]]) + "\n")
    with pytest.raises(ForcedRollDataError, match=message):
        read_moment_dat(path)


# ---- HY-19: oval tank fill ----


@pytest.mark.parametrize("fill", [0.001, 0.019, 0.981, 0.999, math.nan])
def test_hy19_fill_outside_the_method_is_refused(fill):
    with pytest.raises(ValueError, match="fill_fraction"):
        sloshing.oval_tank_periods(10.0, 10.0, fill)


def test_hy19_limits_are_accepted_and_unchanged():
    """The 0.02 value is the one the audit recorded on main."""
    assert sloshing.oval_tank_periods(10.0, 10.0, 0.02) == pytest.approx(
        [4.906, 1.683, 1.062], abs=1e-3)
    assert sloshing.oval_tank_periods(10.0, 10.0, 0.98)


# ---- HY-21: roll natural frequency iteration ----


def test_hy21_iteration_that_does_not_converge_raises(monkeypatch):
    """One iteration cannot meet the 1e-7 tolerance from the starting estimate."""
    hull = rhl.HullForm("box", "box", 100.0, 30.0, 5.0, 7.0)
    assert rhl.evaluate(hull, 0.1, panels=40)
    monkeypatch.setattr(rhl, "NATURAL_FREQUENCY_ITERATIONS", 1)
    with pytest.raises(rhl.rdc.RollDampingComponentError, match="did not converge"):
        rhl.evaluate(hull, 0.1, panels=40)
