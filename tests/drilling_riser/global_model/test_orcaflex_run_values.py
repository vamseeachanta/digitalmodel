"""Hand values for the solver readers of ``orcaflex_run`` (no OrcaFlex: results come from ``fake_orcaflex``).

Units in: kN, kPa, m, deg. Units out: N, Pa, N.m, m, deg. The synthetic riser carries stress diameters from
arc 0 to 298 m (18 + 80 + 150 + 50 m); the last 1.5 m, the flex-joint body, has none.
"""

from __future__ import annotations

import hashlib
import math
from types import SimpleNamespace

import pytest

from digitalmodel.drilling_riser.global_model import orcaflex_run as orun

from .fake_orcaflex import OFX, FakeModel, FakeObject
from .test_open_water import ow  # noqa: F401 - fixture

MAIN = ("period", 1)


@pytest.fixture(autouse=True)
def _fake_api(monkeypatch):
    monkeypatch.setattr(orun, "_api", lambda: OFX)


def _winch(name, sheave, ring, tension, connection="TensionRing"):
    """A tensioner whose line runs from ``ring`` (point 2) up to ``sheave`` (point 1)."""
    static = {"Tension": tension}
    for i, axis in enumerate("XYZ"):
        static[axis] = {("winch", 1): sheave[i], ("winch", 2): ring[i]}
    return FakeObject(name, "Winch", static=static, data={"Connection": ["Vessel", connection]})


# ---------------------------------------------------------------- scalars and settings
@pytest.mark.parametrize("given, expected", [(None, None), ("~", None), (1.5e307, None), (-1.5e307, None), (2, 2.0)])
def test_defaulted_reals_read_as_none(given, expected):
    assert orun._value(given) == expected


def test_load_and_solve_statics_opens_the_file_and_solves_it(monkeypatch, tmp_path):
    calls = []

    class Model:
        def __init__(self, path):
            calls.append(path)

        def CalculateStatics(self):
            calls.append("statics")

    monkeypatch.setattr(orun, "_api", lambda: SimpleNamespace(Model=Model))
    assert isinstance(orun.load_and_solve_statics(tmp_path / "master.yml"), Model)
    assert calls == [str(tmp_path / "master.yml"), "statics"]


def test_time_step_and_log_interval_settings():
    m = FakeModel()
    orun.set_time_step(m, 0.05)
    orun.set_log_interval(m, 0.2)
    assert m.general.ImplicitUseVariableTimeStep == "No"
    assert (m.general.ImplicitConstantTimeStep, m.general.TargetLogSampleInterval) == (0.05, 0.2)


def test_rayleigh_damping_is_two_zeta_over_omega_on_every_line_type():
    """1 % of critical at T = 2 pi s (omega = 1 rad/s) gives beta = 2 x 0.01 / 1 = 0.02 s."""
    m = FakeModel(FakeObject("Joint", "Line type"), FakeObject("Riser", "Line"))
    orun.apply_rayleigh_damping(m, ratio_percent=1.0, period_s=2.0 * math.pi, name="D1")
    d = m["D1"]
    assert (d.Mode, d.MassCoefficient, d.ApplyToGeometricStiffness) == ("Coefficients (classical)", 0.0, "Yes")
    assert d.StiffnessCoefficient == pytest.approx(0.02)
    assert m["Joint"].RayleighDampingCoefficients == "D1"
    assert not hasattr(m["Riser"], "RayleighDampingCoefficients")


def test_main_period_is_stage_one_or_the_whole_run_after_a_disconnect(spec):
    m = FakeModel(stop_time=42.0)
    assert orun.main_period(m) == orun.main_period(m, spec) == MAIN
    assert orun.main_period(m, SimpleNamespace(recoil=object())) == ("span", 0.0, 42.0)


def test_run_dynamics_runs_the_simulation():
    ran = []
    orun.run_dynamics(SimpleNamespace(RunSimulation=lambda: ran.append(1)))
    assert ran == [1]


# ---------------------------------------------------------------- governing responses
#: stress along the riser: 200 MPa at arc 298 m is inside the stressed length, 900 MPa at 299.5 m is not
STRESS = ([0.0, 150.0, 298.0, 299.5], [10e3, 50e3, 200e3, 900e3])


def test_static_responses_use_the_stressed_arc_and_absolute_angles(spec):
    ib = FakeObject("InnerBarrel", static={"Ez-Angle": {"A": -1.25}})
    riser = FakeObject("Riser", static={"Ez-Angle": {"B": -0.5}, "Effective tension": {"A": 2500.0, "B": 900.0}},
                       ranges={"Max von Mises stress": STRESS})
    assert orun.static_responses(FakeModel(ib, riser), spec) == pytest.approx({
        "ufj_angle_deg": 1.25, "lfj_angle_deg": 0.5, "riser_von_mises_max_pa": 200e6,
        "te_top_n": 2.5e6, "te_bottom_n": 0.9e6})
    assert riser.periods == [("period", "static state")]


def test_governing_responses_take_the_largest_magnitude_over_the_main_stage(spec):
    ib = FakeObject("InnerBarrel", history={"Ez-Angle": {"A": [1.0, -2.5, 2.0]}})
    riser = FakeObject("Riser", history={"Ez-Angle": {"B": [0.1, 0.7, -0.6]},
                                         "Effective tension": {"A": [2500.0, 2700.0, 2300.0], "B": [900.0, 1000.0, -50.0]}},
                       ranges={"Max von Mises stress": (STRESS[0], [0.0] * 4, STRESS[1])})
    assert orun.governing_responses(FakeModel(ib, riser), spec) == pytest.approx({
        "ufj_angle_max_deg": 2.5, "lfj_angle_max_deg": 0.7, "riser_von_mises_max_pa": 200e6,
        "te_top_max_n": 2.7e6, "te_top_min_n": 2.3e6, "te_bottom_max_n": 1.0e6, "te_bottom_min_n": -0.05e6})
    assert set(ib.periods + riser.periods) == {MAIN}


def test_a_riser_without_stress_diameters_is_rejected(spec):
    bare = SimpleNamespace(riser=[spec.riser[-1]])
    with pytest.raises(ValueError, match="stress diameter"):
        orun._stressed_arc_ranges(bare)


def test_end_effective_tensions_and_ring_elevation():
    m = FakeModel(FakeObject("Riser", static={"Effective tension": {"A": 2500.0, "B": 900.0},
                                              "Wall tension": {"A": 2600.0, "B": 400.0}}),
                  FakeObject("Stack", static={"Effective tension": {"A": -120.0}}),
                  FakeObject("TensionRing", "6D buoy", static={"Z": 6.2}))
    assert orun.end_effective_tensions(m) == pytest.approx({
        "riser_top_n": 2.5e6, "riser_bottom_n": 0.9e6, "stack_bottom_n": -0.12e6,
        "riser_top_wall_n": 2.6e6, "riser_bottom_wall_n": 0.4e6})
    assert orun.ring_static_z_m(m) == 6.2


# ---------------------------------------------------------------- tension ring
def test_tensioner_vertical_is_the_tension_times_the_vertical_direction_cosine():
    """Two 3-4-5 lines of 625 kN give 2 x 625 x 4/5 = 1000 kN; a winch that ends elsewhere does not count."""
    m = FakeModel(_winch("Tensioner1", (3.0, 0.0, 10.0), (0.0, 0.0, 6.0), 625.0),
                  _winch("Tensioner2", (0.0, -3.0, 10.0), (0.0, 0.0, 6.0), 625.0),
                  _winch("TopTensioner", (0.0, 0.0, 10.0), (0.0, 0.0, 6.0), 999.0, connection="Frame"),
                  FakeObject("Riser", static={"Effective tension": {"A": 750.0}}),
                  FakeObject("InnerBarrel", static={"Effective tension": {"B": 40.0}}))
    assert orun.tensioner_vertical_sum_n(m) == pytest.approx(1.0e6)
    # 1000 (lines) + 40 (inner barrel) - 290 (ring weight) - 750 (riser) = 0
    assert orun.ring_vertical_residual_n(m, 290.0e3) == pytest.approx(0.0, abs=1e-6)


# ---------------------------------------------------------------- modes
def _modes(rows, owner=("Riser",) * 3 + ("Stack",)):
    """``rows``: (period, [x, y, z of the riser node, x of the stack node])."""
    details = [SimpleNamespace(modeNumber=i + 1, period=t, shapeWrtGlobal=shape) for i, (t, shape) in enumerate(rows)]
    return SimpleNamespace(dofCount=4, owner=[SimpleNamespace(name=n) for n in owner], dof=[1, 2, 3, 1],
                           modeCount=len(rows), modeDetails=details.__getitem__)


def test_modal_periods_keep_one_mode_per_transverse_pair_and_skip_axial_and_y_modes():
    m = FakeModel(modes=_modes([
        (100.0, [3.0, 1.0, 0.0, 50.0]),        # x share 9/10; the stack motion does not count
        (50.0, [0.1, 1.0, 0.0, 0.0]),          # a degenerate y/x pair: the x-dominated one is kept
        (50.0 * (1 - 5e-5), [1.0, 0.1, 0.0, 0.0]),
        (30.0, [0.0, 1.0, 0.0, 0.0]),          # y only
        (20.0, [0.0, 0.0, 1.0, 0.0]),          # axial
        (15.0, [0.0, 0.0, 0.0, 1.0]),          # the riser does not move
        (10.0, [1.0, 0.0, 0.0, 0.0]),
        (5.0, [1.0, 0.0, 0.0, 0.0])]))
    out = orun.riser_modal_periods(m, n_modes=3)
    assert [r["mode_number"] for r in out] == [1, 3, 7]
    assert out[0]["share_x"] == pytest.approx(0.9) and out[0]["share_y"] == pytest.approx(0.1)
    assert out[1]["paired_mode_number"] == 2 and "degenerate" in out[1]["classification"]
    assert out[2]["classification"] == "transverse x" and "paired_mode_number" not in out[2]


def test_a_transverse_mode_at_the_period_of_an_axial_mode_is_kept():
    """Only two transverse modes make a degenerate pair; an axial neighbour must not hide the x mode."""
    x, axial = [1.0, 0.0, 0.0, 0.0], [0.0, 0.0, 1.0, 0.0]
    for rows in ([(20.0, x), (20.0, axial)], [(20.0, axial), (20.0, x)]):
        out = orun.riser_modal_periods(FakeModel(modes=_modes(rows)), n_modes=5)
        assert [r["classification"] for r in out] == ["transverse x"]


# ---------------------------------------------------------------- as-analysed data
def test_as_analysed_section_row_by_hand():
    """OD 0.5 m, ID 0.4 m, 300 kg/m dry, contents 1200 kg/m3, sea water 1000 kg/m3:
    displacement pi/4 x 0.25 = 0.1963495 m2, contents 1200 x pi/4 x 0.16 = 150.7964 kg/m,
    wet mass 300 + 150.7964 - 196.3495 = 254.4469 kg/m, drag factor 0.5 x 1000 x 1.2 x 0.5 = 300."""
    default = 1.5e307
    joint = FakeObject("Joint", "Line type", data={
        "OD": 0.5, "ID": 0.4, "MassPerUnitLength": 0.3, "Cax": 1.5, "Caz": 0.1, "Cdx": 1.2, "Cdz": 0.02,
        "NormalDragLiftDiameter": default, "StressOD": 0.45, "StressID": default, "EA": 5.0e6, "EIx": 2.0e5, "GJ": 1.0e5})
    pup = FakeObject("Pup", "Line type", data={**joint._data, "NormalDragLiftDiameter": 0.8})
    line = FakeObject("Riser", static={"Z": lambda extra: 6.0 - extra[1]},
                      data={"ContentsDensity": 1.2, "LineType": ["Joint", "Pup"], "Length": [20.0, 5.0],
                            "TargetSegmentLength": [2.0, 1.0]})
    top, low = orun.as_analysed_sections(FakeModel(line, joint, pup), ("Riser",), rho_water_kg_m3=1000.0)
    expected = {"arc_top_m": 0.0, "length_m": 20.0, "z_top_m": 6.0, "z_bottom_m": -14.0, "target_segment_m": 2.0,
                "hydro_od_m": 0.5, "bore_id_m": 0.4, "drag_diameter_m": 0.5, "stress_od_m": 0.45,
                "mass_dry_kg_m": 300.0, "contents_kg_m": 150.79645, "mass_wet_kg_m": 254.44690,
                "ea_n": 5.0e9, "ei_nm2": 2.0e8, "gj_nm2": 1.0e8, "cd_normal": 1.2, "cd_axial": 0.02,
                "ca_normal": 1.5, "ca_axial": 0.1, "added_mass_kg_m": 1.5 * 196.34954, "drag_factor_n_s2_m3": 300.0}
    assert {k: top[k] for k in expected} == pytest.approx(expected, rel=1e-6)
    assert (top["line"], top["section"], top["stress_id_m"]) == ("Riser", "Joint", None)
    assert (low["arc_top_m"], low["z_top_m"], low["z_bottom_m"]) == (20.0, -14.0, -19.0)
    assert low["drag_factor_n_s2_m3"] == pytest.approx(480.0)


def test_model_digest_covers_the_master_and_every_include(tmp_path):
    (tmp_path / "includes").mkdir()
    (tmp_path / "master.yml").write_bytes(b"abc")
    (tmp_path / "includes" / "b.yml").write_bytes(b"")
    (tmp_path / "includes" / "notes.txt").write_bytes(b"not a model file")
    out = orun.model_files_sha256(tmp_path / "master.yml")
    abc = "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"  # FIPS 180-2, example B.1
    empty = "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855"
    assert out["files"] == {"master.yml": abc, "includes/b.yml": empty}
    assert out["combined"] == hashlib.sha256(f"master.yml:{abc}\nincludes/b.yml:{empty}\n".encode()).hexdigest()
    (tmp_path / "includes" / "b.yml").write_bytes(b"x")
    assert orun.model_files_sha256(tmp_path / "master.yml")["combined"] != out["combined"]


# ---------------------------------------------------------------- open-water riser
def _open_water_model(spec, *, rotary_kn=0.0, line_pull_kn=None):
    """A 3-4-5 top tensioner of 1500 kN: 1200 kN vertical, so the line pulls the frame down by 1200 - weight."""
    weight = spec.tension_frame.mass_kg * 9.80665 / 1000.0
    pull = 1200.0 - weight if line_pull_kn is None else line_pull_kn
    return FakeModel(
        _winch("TopTensioner", (3.0, 0.0, 28.0), (0.0, 0.0, 24.0), 1500.0, connection="TensionFrame"),
        FakeObject("Upper", static={"End GZ force": {"A": -pull}, "Effective tension": {"A": 905.0, "B": 890.0},
                                    "Wall tension": {"A": 950.0}}),
        FakeObject("Riser", static={"Effective tension": {"A": 890.0, "B": 300.0}, "Wall tension": {"B": 110.0},
                                    "Bend moment": {("arc", 292.0): -45.0}},
                   ranges={"Max von Mises stress": ([0.0, 292.0, 295.0], [10e3, 150e3, 700e3])}),
        FakeObject("Stack", static={"Effective tension": {"A": -60.0}}),
        FakeObject("Rotary", "Constraint", static={"In-frame connection GZ force": rotary_kn}),
        FakeObject("TensionFrame", "3D buoy", static={"Z": 24.1}))


def test_open_water_frame_balance(ow):  # noqa: F811
    """The tolerance is 1e-3 of the 1200 kN tension, 1.2 kN, on the frame balance and on the rotary reaction."""
    chk = orun.open_water_physical_checks(_open_water_model(ow), ow)
    assert chk["tensioner_vertical_n"] == pytest.approx(1.2e6)
    assert chk["frame_balance_n"] == pytest.approx(0.0, abs=1e-6) and chk["physical"] is True
    assert orun.open_water_physical_checks(_open_water_model(ow, rotary_kn=-1.1), ow)["physical"] is True
    assert orun.open_water_physical_checks(_open_water_model(ow, rotary_kn=-1.3), ow)["physical"] is False
    off = orun.open_water_physical_checks(_open_water_model(ow, line_pull_kn=800.0), ow)
    assert off["frame_balance_n"] == pytest.approx(1.2e6 - 30000.0 * 9.80665 - 0.8e6) and off["physical"] is False


def test_open_water_static_responses(ow):  # noqa: F811
    """The stress-joint base is the EDP top, arc 6 + 280 + 4 x 1.5 = 292 m; the stress beyond it is not used."""
    assert orun.open_water_static_responses(_open_water_model(ow), ow) == pytest.approx({
        "upper_top_n": 905e3, "upper_bottom_n": 890e3, "riser_top_n": 890e3, "edp_bottom_n": 300e3,
        "stack_bottom_n": -60e3, "upper_top_wall_n": 950e3, "edp_bottom_wall_n": 110e3,
        "sj_base_bending_moment_nm": 45e3, "riser_von_mises_max_pa": 150e6, "frame_z_m": 24.1})


def _open_water_dynamic_model():
    return FakeModel(
        FakeObject("Upper", history={"Effective tension": {"A": [900.0, 950.0, 870.0]}}),
        FakeObject("Riser", history={"Effective tension": {"B": [300.0, 310.0, 280.0]},
                                     "Bend moment": {("arc", 292.0): [20.0, -65.0, 40.0]},
                                     "Z": {"B": [-274.0, -273.0, -271.0]}, "GZ-Velocity": {"B": [0.0, 1.0, 2.0]}},
                   ranges={"Max von Mises stress": ([0.0, 292.0, 295.0], [0.0] * 3, [10e3, 180e3, 700e3])}),
        FakeObject("TensionFrame", "3D buoy", history={"Z": [24.0, 25.5, 22.5]}), times=(8.0, 8.5, 9.0))


def test_open_water_governing_responses(ow):  # noqa: F811
    assert orun.open_water_governing_responses(_open_water_dynamic_model(), ow) == pytest.approx({
        "te_top_max_n": 950e3, "te_top_min_n": 870e3, "te_edp_max_n": 310e3, "te_edp_min_n": 280e3,
        "sj_base_bending_moment_max_nm": 65e3, "riser_von_mises_max_pa": 180e6, "frame_z_max_m": 25.5,
        "frame_z_min_m": 22.5})


def test_edp_release_history_starts_at_the_release():
    assert orun.edp_release_history(_open_water_dynamic_model()) == {
        "t_s": [0.0, 0.5, 1.0], "edp_z_m": [-274.0, -273.0, -271.0], "edp_vz_m_s": [0.0, 1.0, 2.0],
        "frame_z_m": [24.0, 25.5, 22.5], "te_top_n": [900e3, 950e3, 870e3]}


def test_window_mean_includes_both_ends_of_the_window():
    t, y = [0.0, 1.0, 2.0, 3.0, 4.0], [100.0, 1.0, 2.0, 6.0, 100.0]
    assert orun.window_mean(t, y, 2.0, 1.0) == pytest.approx(3.0)
    with pytest.raises(ValueError, match="no samples"):
        orun.window_mean(t, y, 10.0, 1.0)

@pytest.mark.parametrize("dt", [float("nan"), float("inf"), None, True, "1", "", 0, -1])
def test_invalid_time_step_leaves_settings_untouched(dt):
    m = FakeModel()
    m.general.ImplicitUseVariableTimeStep = "Yes"
    with pytest.raises((ValueError, TypeError), match="dt_s"):
        orun.set_time_step(m, dt)
    assert m.general.ImplicitUseVariableTimeStep == "Yes"


@pytest.mark.parametrize("tol", [True, -1, math.inf, math.nan])
def test_frame_tolerance(ow, tol):
    with pytest.raises((ValueError, TypeError)):
        orun.open_water_physical_checks(_open_water_model(ow, line_pull_kn=800), ow, tol)


def _stress_model(values):
    ib = FakeObject("InnerBarrel", static={"Ez-Angle": {"A": 0}})
    r = FakeObject("Riser", static={"Ez-Angle": {"B": 0}, "Effective tension": {"A": 2500, "B": 900}},
                   ranges={"Max von Mises stress": ([10, 50, 120], values)})
    return FakeModel(ib, r)


def test_stress_gap(spec):
    spec.riser[1].stress_od_m = spec.riser[1].stress_id_m = None
    model = _stress_model([100000, 900000, 200000])
    assert orun.static_responses(model, spec)["riser_von_mises_max_pa"] == 200e6


def test_unknown_station(spec):
    with pytest.raises(ValueError):
        orun.static_responses(_stress_model([100000, math.nan, 200000]), spec)


def test_unknown_tension(ow):
    m = _open_water_dynamic_model()
    m["Upper"]._history["Effective tension"] = {"A": [500, math.nan, 600]}
    with pytest.raises(ValueError):
        orun.open_water_governing_responses(m, ow)
