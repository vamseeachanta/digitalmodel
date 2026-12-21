"""Hand values for the campaign adapter around a solved model (no OrcaFlex: ``fake_orcaflex`` gives the results)."""

from __future__ import annotations

from types import SimpleNamespace

import pytest

from digitalmodel.drilling_riser import campaign as cp
from digitalmodel.drilling_riser.global_model import fatigue_channels as fc
from digitalmodel.drilling_riser.global_model import orcaflex_run as orun
from digitalmodel.drilling_riser.global_model import w5_channels as w5
from digitalmodel.solvers.orcaflex.parallel_runner import CaseFailed

from .fake_orcaflex import OFX, FakeModel, FakeObject
from .test_hang_off import _case
from .test_open_water import _ow_case
from .test_orcaflex_run_values import _open_water_dynamic_model, _open_water_model, _winch, ow  # noqa: F401
from .test_w5_extraction_values import T, _hang_off_model

G = 9.80665
DYNAMICS = {"time_step_s": 0.1, "build_up_s": 10.0, "duration_s": 30.0}


@pytest.fixture(autouse=True)
def _fake_api(monkeypatch):
    monkeypatch.setattr(orun, "_api", lambda: OFX)


# ---------------------------------------------------------------- physical state of the ring
def _static_model(*, tension_kn=625.0, yaw=0.0, riser_gz=None, wetted_m3=2.0):
    """Six 3-4-5 tensioner lines: 625 kN each gives 6 x 500 = 3000 kN, the target. The ring weighs
    30 t x g = 294.2 kN and 2 m3 of it is wet (1025 x g x 2 = 20.1 kN), so the riser pulls it down by
    3000 - 294.2 + 20.1 - (-50) = 2775.9 kN with a 50 kN downward pull of the inner barrel on its own end."""
    lines = [_winch(f"Tensioner{i}", (3.0, 0.0, 10.0), (0.0, 0.0, 6.0), tension_kn) for i in range(6)]
    if riser_gz is None:
        riser_gz = -(3000.0 - 30.0 * G + 1.025 * G * wetted_m3 + 50.0)
    return FakeModel(*lines, FakeObject("TensionRing", static={"Rotation 3": yaw, "Wetted volume": wetted_m3}),
                     FakeObject("Riser", static={"End GZ force": {"A": riser_gz}}),
                     FakeObject("InnerBarrel", static={"End GZ force": {"B": -50.0}}))


def test_balanced_ring_passes_the_physical_checks(spec):
    out = cp.physical_state_checks(_static_model(yaw=359.5), spec)
    assert out["ring_yaw_deg"] == pytest.approx(-0.5)
    assert out["tensioner_vertical_n"] == pytest.approx(3.0e6)
    assert out["ring_buoyancy_n"] == pytest.approx(1025.0 * G * 2.0)
    assert out["ring_balance_n"] == pytest.approx(0.0, abs=1e-6)


@pytest.mark.parametrize("model, message", [
    (dict(yaw=180.0), "ring yaw -180.00 deg"),                       # crossed tensioner lines
    (dict(tension_kn=600.0), "tensioner vertical 2880.0 kN against 3000.0 kN"),  # 4 % low, the limit is 3 %
    (dict(riser_gz=-2700.0), "ring balance 75.9 kN"),                # the limit is 1e-3 x 3000 = 3 kN
])
def test_non_physical_ring_states_are_rejected(spec, model, message):
    with pytest.raises(CaseFailed, match=message) as err:
        cp.physical_state_checks(_static_model(**model), spec)
    assert err.value.status == "nonphysical_static"


def test_a_failed_tensioner_lowers_the_target_by_its_share(spec):
    """Five of six tensioners: 3.0 x 5 / 6 = 2.5 MN."""
    five = spec.model_copy(update={"tensioners": spec.tensioners.model_copy(update={"failed_count": 1})})
    assert cp.tensioner_vertical_target_n(five) == pytest.approx(2.5e6)


def test_a_vertical_force_tensioner_has_only_the_yaw_check(spec):
    force = spec.model_copy(update={"tensioners": spec.tensioners.model_copy(update={"representation": "vertical_force"})})
    ring = FakeModel(FakeObject("TensionRing", static={"Rotation 3": 0.2}))
    assert cp.physical_state_checks(ring, force) == {"ring_yaw_deg": pytest.approx(0.2)}


def test_open_water_imbalance_is_rejected(ow):  # noqa: F811
    assert cp.physical_state_checks(_open_water_model(ow), ow)["physical"]
    with pytest.raises(CaseFailed, match="rotary vertical 5.0 kN"):
        cp.physical_state_checks(_open_water_model(ow, rotary_kn=5.0), ow)


# ---------------------------------------------------------------- settings before the solve
def test_statics_settings_are_applied_and_recorded():
    m = FakeModel()
    assert cp.apply_statics_settings(m, {}) == {} and vars(m.general) == {}
    assert cp.apply_statics_settings(m, {"statics_max_iterations": 800.0, "statics_damping": [2, "20"]}) == {
        "statics_max_iterations": 800, "statics_damping": [2.0, 20.0]}
    assert (m.general.StaticsMaxIterations, m.general.StaticsMinDamping, m.general.StaticsMaxDamping) == (800, 2.0, 20.0)


def test_drift_off_proxy_prescribes_the_last_vessel_stage(tmp_path):
    vessel = FakeObject("Vessel", data={"PrescribedMotionMode": ["a", "b"], "PrescribedMotionSpeedValue": [0.0, 0.0],
                                        "PrescribedMotionDirectionValue": [0.0, 0.0]})
    case = _case(tmp_path, analysis="dynamics", dynamics=DYNAMICS, heading_deg=45.0,
                 proxy={"kind": "drift_off", "speed_change_m_s": 0.8})
    cp.RiserCampaignAdapter().prepare(FakeModel(vessel), case)
    assert vessel.PrimaryMotion == "Prescribed"
    assert vessel._data["PrescribedMotionSpeedValue"] == [0.0, 0.8]
    assert vessel._data["PrescribedMotionDirectionValue"] == [0.0, 45.0]


def _disconnect(tmp_path, spec, **proxy):
    winch = FakeObject("Tensioner1", "Winch", data={"StageValue": [500.0, 500.0]})
    riser = FakeObject("Riser", data={"ConnectionReleaseStage": [None, None]})
    case = _case(tmp_path, analysis="dynamics", dynamics=DYNAMICS, proxy={"kind": "disconnect", **proxy})
    cp.RiserCampaignAdapter().prepare(FakeModel(winch, riser), case)
    assert riser._data["ConnectionReleaseStage"] == [None, 1]
    return winch._data["StageValue"]


def test_disconnect_proxy_scales_the_tension_to_the_released_string(tmp_path, spec):
    """Default: 1.02 x (riser weight + ring weight) / (tension at the ring); an explicit zero is kept."""
    from digitalmodel.drilling_riser.global_model.hand_checks import tension_references

    ref = tension_references(spec)
    released = ref["riser_top_n"] - ref["riser_bottom_n"] + 30000.0 * G
    assert _disconnect(tmp_path, spec) == [500.0, pytest.approx(500.0 * 1.02 * released / 3.0e6)]
    assert _disconnect(tmp_path, spec, tension_factor=0.0) == [500.0, 0.0]


def test_unknown_proxy_is_rejected(tmp_path):
    with pytest.raises(ValueError, match="unknown proxy"):
        cp.RiserCampaignAdapter().prepare(FakeModel(), _case(tmp_path, proxy={"kind": "other"}))


# ---------------------------------------------------------------- case inputs that cannot be combined
@pytest.mark.parametrize("params, message", [
    ({"tensioners_failed": 1, "tensioner_representation": "vertical_force"}, "'lines' tensioner representation"),
    ({"rao_origin_dx_m": 1.0}, "vessel motion"),
    ({"wave_phase_deg": 90.0}, "regular wave"),
    ({"edp_release": {}}, "open-water riser specs only"),
    ({"stack_segment_m": -1.0}, "stack_segment_m"),
    ({"section_stiffness_factors": {"No such joint": 1.1}}, "No such joint"),
])
def test_case_inputs_that_do_not_apply_are_rejected(tmp_path, params, message):
    with pytest.raises(ValueError, match=message):
        cp.case_spec(_case(tmp_path, **params))


@pytest.mark.parametrize("params, message", [({"recoil": {"closure_s": 2.0}}, "edp_release"),
                                             ({"hang_off": {"mode": "hard"}}, "separate model")])
def test_drilling_events_are_rejected_on_the_open_water_riser(tmp_path, params, message):
    with pytest.raises(ValueError, match=message):
        cp.case_spec(_ow_case(tmp_path, **params))


# ---------------------------------------------------------------- results of one case
def test_population_statistics():
    """Mean 2.5; population variance (2.25 + 0.25 + 0.25 + 2.25) / 4 = 1.25."""
    assert cp._stats([1, 2, 3, 4]) == pytest.approx({"min": 1.0, "max": 4.0, "mean": 2.5, "std": 1.25**0.5})


@pytest.fixture
def channels(monkeypatch):
    """Replace the channel readers, which ``test_w5_extraction_values`` covers, by markers."""
    for name in ("extract", "extract_open_water"):
        monkeypatch.setattr(w5, name, lambda model, spec, analysis, ofx: {"analysis": analysis})
    monkeypatch.setattr(fc, "extract", lambda model, spec, ofx, spacing_m, n_bins: {"spacing_m": spacing_m, "n_bins": n_bins})
    monkeypatch.setattr(orun, "riser_modal_periods", lambda model, n_modes: [n_modes])


def test_static_extraction_joins_tensions_ring_and_modes(tmp_path, channels):
    ib = FakeObject("InnerBarrel", static={"Ez-Angle": {"A": -1.0}})
    riser = FakeObject("Riser", static={"Ez-Angle": {"B": 0.5}, "Effective tension": {"A": 2500.0, "B": 900.0},
                                        "Wall tension": {"A": 2600.0, "B": 400.0}},
                       ranges={"Max von Mises stress": ([0.0, 100.0], [10e3, 20e3])})
    m = FakeModel(ib, riser, FakeObject("Stack", static={"Effective tension": {"A": 60.0}}),
                  FakeObject("TensionRing", static={"Z": 6.1}))
    out = cp.RiserCampaignAdapter().extract(m, _case(tmp_path, modal_modes=3))
    assert (out["te_top_n"], out["riser_top_n"], out["stack_bottom_n"]) == (2.5e6, 2.5e6, 60e3)
    assert (out["ring_z_m"], out["w5"], out["modes"]) == (6.1, {"analysis": "statics"}, [3])
    assert "modes" not in cp.RiserCampaignAdapter().extract(m, _case(tmp_path))


def test_dynamic_extraction_summarises_the_main_stage(tmp_path, channels):
    ib = FakeObject("InnerBarrel", history={"Ez-Angle": {"A": [1.0, 2.0, 3.0, 4.0]}})
    riser = FakeObject("Riser", history={"Ez-Angle": {"B": [0.5] * 4}, "Effective tension": {"A": [2500.0] * 4, "B": [900.0] * 4}},
                       ranges={"Max von Mises stress": ([0.0, 100.0], [0.0, 0.0], [10e3, 20e3])})
    m = FakeModel(ib, riser, FakeObject("TensionRing", history={"Z": [6.0, 6.0, 8.0, 8.0]}),
                  FakeObject("Vessel", history={"X": [0.0, 0.0, 0.0, 4.0]}))
    case = _case(tmp_path, analysis="dynamics", dynamics=DYNAMICS, fatigue={"spacing_m": 10})
    out = cp.RiserCampaignAdapter().extract(m, case)
    assert out["series"]["ufj_angle_deg"] == pytest.approx({"min": 1.0, "max": 4.0, "mean": 2.5, "std": 1.25**0.5})
    assert out["series"]["ring_z_m"]["mean"] == 7.0 and out["series"]["vessel_x_m"]["max"] == 4.0
    assert (out["ufj_angle_max_deg"], out["riser_von_mises_max_pa"], out["sample_count"]) == (4.0, 20e6, 4)
    assert out["w5"] == {"analysis": "dynamics", "fatigue": {"spacing_m": 10.0, "n_bins": fc.DEFAULT_BINS}}


def test_open_water_extraction(tmp_path, channels, ow):  # noqa: F811
    static = cp.RiserCampaignAdapter().extract(_open_water_model(ow), _ow_case(tmp_path, modal_modes=2))
    assert static["edp_bottom_n"] == 300e3 and static["w5"] == {"analysis": "statics"} and static["modes"] == [2]
    m = _open_water_dynamic_model()
    m.objects.append(FakeObject("Vessel", history={"X": [0.0, 1.0, 2.0]}))
    case = _ow_case(tmp_path, analysis="dynamics", dynamics=DYNAMICS, fatigue={})
    del case["params"]["fatigue"]
    out = cp.RiserCampaignAdapter().extract(m, case)
    assert out["series"]["te_edp_kn"] == pytest.approx({"min": 280.0, "max": 310.0, "mean": 890.0 / 3, "std": 12.472191}, rel=1e-6)
    assert out["series"]["vessel_x_m"]["mean"] == 1.0 and out["sample_count"] == 3
    assert "fatigue" not in out["w5"]
    case["params"]["fatigue"] = {"n_bins": 20}
    assert cp.RiserCampaignAdapter().extract(m, case)["w5"]["fatigue"] == {"spacing_m": fc.DEFAULT_SPACING_M, "n_bins": 20}


def test_hang_off_extraction(tmp_path):
    out = cp.RiserCampaignAdapter().extract(_hang_off_model(), _case(tmp_path, hang_off={"mode": "hard"}))
    assert out["top_load_n"] == 1.5e6 and out["w5"]["riser_kind"] == "hang_off" and len(T) == 4


# ---------------------------------------------------------------- routes to a static state
def test_open_water_statics_reload_before_each_further_route(monkeypatch, ow):  # noqa: F811
    """The direct solve fails, the continuation lands 12 m off (the limit is 10 m), the half-step one is sound."""
    frame = FakeObject("TensionFrame", static={"Z": 24.0})
    m, calls = _open_water_model(ow), []
    m.objects[-1] = frame

    def direct():
        raise RuntimeError("not converged")

    def continuation(model, spec, *, start=None, step_pct):
        calls.append((start, step_pct))
        frame._static["Z"] = 36.0 if len(calls) == 1 else 24.0
        return {"method": "continuation"}

    m.CalculateStatics = direct
    monkeypatch.setattr(cp, "seeded_statics", continuation)
    reloads = []
    out = cp.open_water_statics(m, ow, {"statics_step_pct": 0.4}, reload=lambda: reloads.append(1))
    assert out["strategy"] == "frame_continuation_fine" and out["physical"] and len(reloads) == 2
    assert calls == [((0.0, 0.0), 0.4), ((0.0, 0.0), 0.2)]
    assert [a["strategy"] for a in out["attempts"]] == ["direct", "frame_continuation"]
    assert "collapsed branch" in out["attempts"][1]["error"]
    with pytest.raises(CaseFailed, match="no statics route converged: direct: not converged"):
        cp.open_water_statics(m, ow, {})


def test_licence_faults_are_not_taken_for_a_failed_route(ow, spec):  # noqa: F811
    def no_licence():
        raise RuntimeError("Licence not available")

    m = SimpleNamespace(CalculateStatics=no_licence)
    for solve, riser in ((cp.open_water_statics, ow), (cp.hang_off_statics, spec)):
        with pytest.raises(RuntimeError, match="Licence"):
            solve(m, riser, {}, reload=lambda: None)


def test_hang_off_statics_ramp_the_current_after_a_failed_direct_solve(tmp_path):
    case = _case(tmp_path, hang_off={"mode": "hard"}, current={"depth_speed_m_s": [[0.0, 1.0], [300.0, 0.2]]})
    h, m, seen = cp.case_spec(case), FakeModel(FakeObject("TensionRing", static={"Rotation 3": 3.0})), []
    m.environment, m.UseCalculatedPositions = SimpleNamespace(RefCurrentSpeed=2.0), lambda on: None

    def solve():
        seen.append(m.environment.RefCurrentSpeed)
        if len(seen) == 1:
            raise RuntimeError("not converged")

    m.CalculateStatics = solve
    out = cp.hang_off_statics(m, h, {}, reload=lambda: None)
    assert seen == [2.0, 0.5, 1.0, 1.5, 2.0]  # direct, then 25 % steps
    assert (out["strategy"], out["statics_calls"], out["ring_yaw_deg"]) == ("current_ramp", 4, 3.0)
