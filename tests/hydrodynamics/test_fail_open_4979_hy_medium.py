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
    # At 60 degrees the surge is cos²(60°) = 1/4 of the head force.
    rho = OCIMFLoading().rho_water
    assert _current(60.0)[0] == pytest.approx(0.5 * rho * 45.0 * 16.0 * 0.55 / 4)


def test_current_worked_forces():
    # q = 1153.125 Pa. TU Delft (4.57, 4.59), scaled to head and beam.
    # For s = sin(theta), the sway series expands to s*(.395+1.124*s²-.528*s⁴).
    model = OCIMFLoading()
    for heading, surge, sway in [
        (0, 456637.5, 0),
        (1, 456498.414386, 46243.833260),
        (45, 228318.75, 3909886.653410),
        (90, 0, 6642000),
        (179, -456498.414386, 46243.833260),
    ]:
        load = model.current_load(VESSEL, 1.5, np.int32(heading), np.int32(1025))
        assert load["Fy_sway_N"] == pytest.approx(sway, abs=1e-6)
        assert load["Fx_surge_N"] == pytest.approx(surge, abs=1e-6)


def test_current_continuity_at_axes_and_old_surge_steps():
    for heading in (0, 45, 90, 135, 180):
        for side in (-1, 1):
            near = _current(heading + side * 1e-10)
            np.testing.assert_allclose(near[:2], _current(heading)[:2], rtol=1e-9, atol=1e-5)


def test_current_requires_real_scalars_and_positive_dimensions():
    model = OCIMFLoading()
    invalid = (True, np.bool_(False), np.ma.masked, np.nan, None, np.timedelta64(1, "s"),
               np.datetime64("2000"), 1j, "bad", np.array([np.nan, np.nan]))
    for bad in invalid:
        with pytest.raises((TypeError, ValueError)):
            model.current_load(VESSEL, 1, 0, bad)
        with pytest.raises((TypeError, ValueError)):
            model.current_load(VESSEL, bad)
        with pytest.raises((TypeError, ValueError)):
            model.current_load(VESSEL, 1, bad)
        with pytest.raises((TypeError, ValueError)):
            model.current_load(bad, 1)
    for density in (0, -1):
        with pytest.raises(ValueError):
            model.current_load(VESSEL, 1, 0, density)
    for field in ("beam", "draft", "length_overall"):
        vessel = VesselProperties("generic", 300, 45, 16, 150000)
        for bad in (*invalid, 0, -1):
            setattr(vessel, field, bad)
            with pytest.raises((TypeError, ValueError)):
                model.current_load(vessel, 1)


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


def test_database_asymmetric_coupling():
    db = CoefficientDatabase()
    mass = np.eye(6)
    mass[0, 1] = 3  # x=(1,-1,0,...) gives 1 - 3 + 1 = -1
    db.store("v", 1, mass, np.eye(6))
    assert not db.check_positive_definite("v", 1)["added_mass_positive_definite"]


@pytest.mark.parametrize("entry", [math.nan, None])
def test_invalid_import_preserves_database(tmp_path, database, entry):
    import json

    path = tmp_path / "db.json"
    database.save_to_file(path)
    data = json.loads(path.read_text())
    damping = data["v"]["damping"]
    if entry is None:
        damping["1.000000"] = [[1]]
    else:
        damping["1.000000"][0][0] = entry
    path.write_text(json.dumps(data))
    with pytest.raises(ValueError):
        database.load_from_file(path)
    np.testing.assert_array_equal(database.get_matrix("v", 1, "damping"), 30 * np.eye(6))


def test_atomic_save(tmp_path, database, monkeypatch):
    import json

    path = tmp_path / "db.json"
    database.save_to_file(path)
    database.store("v", np.float32(0.75), np.eye(6), np.eye(6))
    database.save_to_file(path)
    saved = path.read_bytes()
    assert json.loads(saved)["v"]["frequencies_rad_s"] == [0.2, 0.5, 0.75, 1]

    def interrupted(data, stream, **kwargs):
        stream.write("{")
        raise OSError("interrupted")

    monkeypatch.setattr(json, "dump", interrupted)
    with pytest.raises(OSError):
        database.save_to_file(path)
    assert path.read_bytes() == saved


def test_independent_grids():
    db = CoefficientDatabase()
    for f in (0.5, 1.5):
        db.store_matrix("v", f, 20 * f * np.eye(6), "added_mass")
        db.store_matrix("v", f + 0.5, np.eye(6), "damping")
    np.testing.assert_allclose(db.get_matrix("v", 1, "added_mass"), 20 * np.eye(6))
    np.testing.assert_allclose(db.get_infinite_frequency_added_mass("v"), 30 * np.eye(6))


def test_single_precision_heading():
    vessel = VesselProperties("Box", 100, 20, 5, 10250)
    assert OCIMFLoading().current_load(vessel, 2, np.float32(180))["Fy_sway_N"] == 0


def test_integer_wind():
    vessel = VesselProperties("Box", 100, 20, 5, 10250, freeboard=4)
    load = OCIMFLoading().wind_load(vessel, np.int8(20), 90)
    assert load["Fy_sway_N"] == pytest.approx(0.5 * 1.225 * 20**2 * 400 * 0.95)


@pytest.mark.parametrize("key", ["1.0", "1.250000", "nan", "bad"])
def test_import_requires_canonical_listed_matrix_keys(tmp_path, key):
    import json

    db = CoefficientDatabase()
    for f, value in [(0.5, 10), (1.0, 100), (1.5, 30)]:
        db.store("v", f, added_mass=value * np.eye(6))
    path = tmp_path / "matrix.json"
    db.save_to_file(path)
    data = json.loads(path.read_text(encoding="utf-8"))
    matrices = data["v"]["added_mass"]
    matrices[key] = matrices.pop("1.000000")
    path.write_text(json.dumps(data), encoding="utf-8")
    with pytest.raises(ValueError, match="key"):
        db.load_from_file(path)
    np.testing.assert_array_equal(db.get_matrix("v", np.int32(1), "added_mass"), 100 * np.eye(6))


def test_near_symmetric_coupling_uses_both_triangles():
    from digitalmodel.hydrodynamics.models import HydrodynamicMatrix

    matrix = 1e6 * np.eye(6)
    matrix[0, 1], matrix[1, 0] = 1000005, 999999
    x = np.array([1, -1, 0, 0, 0, 0])
    assert x @ matrix @ x == -4
    db = CoefficientDatabase()
    db.store("v", 1, matrix, matrix.T)
    checks = db.check_positive_definite("v", np.int32(1))
    assert not any(checks.values())
    assert not HydrodynamicMatrix(1, matrix, "added_mass").is_positive_definite


def test_matrix_and_query_refuse_hidden_inputs(database):
    from digitalmodel.hydrodynamics.models import HydrodynamicMatrix

    for bad in (True, np.bool_(True), np.ma.masked, np.timedelta64(1, "s"),
                np.datetime64("2026-01-01"), None, math.nan, 1j, "1"):
        with pytest.raises((ValueError, TypeError)):
            database.get_matrix("v", bad, "damping")
        with pytest.raises((ValueError, TypeError)):
            HydrodynamicMatrix(bad, np.eye(6), "damping")
        matrix = np.eye(6).tolist()
        matrix[0][0] = bad
        with pytest.raises((ValueError, TypeError)):
            HydrodynamicMatrix(1, matrix, "damping")
    with pytest.raises(ValueError):
        HydrodynamicMatrix(1, np.ma.masked_all((6, 6)), "damping")
