# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand-calculation oracle and delivery-integrity checks for the report (#7107)."""

import cmath
import hashlib
import importlib.util
import json
import math
import statistics
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_motion_forecast_module_report.py"
REPORT = ROOT / "docs/reports/modules/motion_forecast"
ARTIFACTS = ("index.html", "results.json", "changes.json", "README.md", "manifest.json")
G = 9.80665


def builder():
    spec = importlib.util.spec_from_file_location("motion_forecast_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def close(actual, expected, rel=1e-12):
    assert actual == pytest.approx(expected, rel=rel, abs=1e-12)


def assert_oracle(data):
    i = data["inputs"]
    assert (i["amplitude_m"], i["period_s"], i["asset_location_m"]) == (0.5, 10.0, [50.0, 0.0])
    assert (i["horizon_s"], i["dt_s"]) == (60.0, 0.2)
    w = 2.0 * math.pi / 10.0
    k = w * w / G
    close(data["omega_rad_s"], w)
    close(data["wavenumber_deep_per_m"], k)
    kh = data["wavenumber_finite_depth_per_m"]
    assert G * kh * math.tanh(kh * 20.0) == pytest.approx(w * w, rel=1e-9)
    assert data["wavenumber_finite_depth_per_m"] > k  # finite depth shortens the wave
    # Fixture RAO at 10 s, 0 deg: heave 0.80 at 30 deg, pitch 1.5 deg/m at 90 deg.
    close(data["rao_heave"]["amplitude"], 0.80)
    close(data["rao_heave"]["phase_deg"], 30.0)
    close(data["rao_pitch"]["amplitude_deg_per_m"], 1.5)
    close(data["rao_pitch"]["phase_deg"], 90.0)
    # Propagated 50 m down-wave: phase -k x 50.
    close(data["heave_at_t0_m"], 0.5 * 0.80 * math.cos(-k * 50.0 + math.radians(30.0)), rel=1e-9)
    close(data["pitch_at_t0_deg"], 0.5 * 1.5 * math.cos(-k * 50.0 + math.radians(90.0)), rel=1e-9)
    c = data["criterion"]
    assert (c["key"], c["caution"], c["limit"], c["poi_offset_m"]) == ("crane_lift", 0.35, 0.5, [55.0, 0.0, 0.0])
    # Crane tip: z = heave - 55 x pitch (rad); velocity amplitude w |Z|.
    Z = 0.5 * (0.80 * cmath.exp(1j * math.radians(30.0)) - 55.0 * math.radians(1.5) * 1j)
    v_amp = w * abs(Z)
    close(v_amp, 0.392559, rel=2e-6)
    assert 0.35 < v_amp < 0.50
    # The nearest sample is within half a time step of the continuous peak.
    peak = data["crane_tip_velocity_peak_ms"]
    assert v_amp * math.cos(w * 0.1) <= peak <= v_amp
    psi = cmath.phase(Z) - k * 50.0
    t_caution = (-math.pi + math.asin(0.35 / v_amp) - psi) / w
    close(t_caution, 1.5202, rel=1e-4)
    d = data["decision"]
    assert d["state_now"] == "GO" and d["lead_time_to_no_go_s"] is None
    assert t_caution <= d["lead_time_to_caution_s"] <= t_caution + 0.2  # first sample after
    assert d["n_samples"] == 301
    # Differentiate the complex tip displacement, including both endpoints.
    close(abs(v_amp * math.sin(psi)), 0.05698, rel=1e-3)
    first = abs(v_amp * math.sin(psi))
    close(d["current_value_ms"], first)
    close(data["crane_tip_velocity_at_t0_ms"], first)
    assert "outside the RAO grid" in data["rao_refusals"]["heading"]
    assert "outside the RAO grid" in data["rao_refusals"]["period"]
    sweep = {p["amplitude_m"]: p for p in data["amplitude_sweep"]}
    assert list(sweep) == [0.25, 0.4, 0.5, 0.6, 0.65, 0.8]
    angles = [w * j / 5 - 50 * k for j in range(301)]
    heave = [0.4 * math.cos(angle + math.pi / 6) for angle in angles]
    close(data["heave_significant_m"], 2 * statistics.pstdev(heave))
    speeds = [abs(v_amp * math.sin(psi + w * j / 5)) for j in range(301)]
    close(peak, max(speeds))
    for a, p in sweep.items():
        assert p["state_now"] == "GO"
        for field, level in (("lead_time_to_caution_s", 0.35), ("lead_time_to_no_go_s", 0.5)):
            crossing = next((j / 5 for j, v in enumerate(speeds) if v * a / 0.5 > level), None)
            if crossing is None:
                assert p[field] is None
            else:
                close(p[field], crossing)
        # Linear in amplitude; NO-GO is reached only above a = 0.5 / (v_amp / 0.5) = 0.637 m.
        close(p["peak_velocity_ms"], peak * a / 0.5, rel=1e-9)
        assert (p["lead_time_to_no_go_s"] is None) == (a < 0.5 / (v_amp / 0.5))
        assert (p["lead_time_to_caution_s"] is None) == (p["peak_velocity_ms"] <= 0.35)


def test_committed_results_match_hand_calculation():
    assert_oracle(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_api_replay_matches_hand_calculation():
    assert_oracle(builder().calculate())


def test_wrong_value_fails_oracle():
    data = builder().calculate()
    data["heave_at_t0_m"] *= 1.001
    with pytest.raises(AssertionError):
        assert_oracle(data)


def test_rebuild_is_byte_identical(tmp_path):
    builder().build(tmp_path)
    for name in ARTIFACTS:
        assert (tmp_path / name).read_bytes() == (REPORT / name).read_bytes(), name


def test_manifest_binds_artifacts_and_sources():
    manifest = json.loads((REPORT / "manifest.json").read_text(encoding="utf-8"))
    for name, digest in manifest["artifacts"].items():
        assert hashlib.sha256((REPORT / name).read_bytes()).hexdigest() == digest, name
    for path, digest in manifest["sources"].items():
        assert hashlib.sha256((ROOT / path).read_bytes()).hexdigest() == digest, path


def test_report_has_ten_sections_and_revision_table():
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    for k in range(1, 11):
        assert f'id="s{k}"' in text
    assert "F8, fixed" in text and "0.05698 m/s" in text
    assert "Revision history" in text and "changes-panel" in text


def assert_loop_oracle(data):
    """Hand values for the measured-motion loop (revision C, #7107).

    Two records of 11 samples: heave residual +0.5 m in one and -0.25 m in the
    other, yaw unrecorded (NaN) in both. Pooled bias (11 x 0.5 - 11 x 0.25) / 22
    = 0.125 m; pooled RMSE sqrt((0.25 + 0.0625) / 2) = 0.395285 m. States
    GO GO MARGINAL NO_GO GO GO GO MARGINAL: GO alone 5 / 8 = 0.625 operable with
    a longest run of 3; GO + MARGINAL 7 / 8 = 0.875 with a longest run of 4.
    """
    s = data["loop"]
    assert s["heave"]["n_samples"] == 22
    assert s["heave"]["bias_m"] == pytest.approx(0.125, rel=1e-12)
    assert s["heave"]["rmse_m"] == pytest.approx(math.sqrt(0.15625), rel=1e-12)
    assert s["heave"]["correlation_median"] is None  # both series are constant within each record
    assert s["yaw"] == {"n_samples": 0, "rmse": None, "bias": None,
                        "correlation_median": None}
    assert s["states"] == ["GO", "GO", "MARGINAL", "NO_GO", "GO", "GO", "GO", "MARGINAL"]
    assert (s["go_only"]["operable_fraction"], s["go_only"]["longest_operable_run"]) == (0.625, 3)
    assert (s["with_marginal"]["operable_fraction"], s["with_marginal"]["longest_operable_run"]) == (0.875, 4)
    assert "DecisionState" in s["text_state_refusal"]
    assert "n_bins" in s["zero_bins_refusal"]


def test_loop_correlation_depends_on_the_two_series():
    import numpy as np

    from digitalmodel.motion_forecast.measured import MeasuredMotion
    from digitalmodel.motion_forecast.models import DOF_NAMES, MotionForecast
    from digitalmodel.motion_forecast.skill import SkillRecord, aggregate_skill

    t = np.arange(3.0)
    forecast = MotionForecast(t=t, dof={k: t for k in DOF_NAMES}, origin_time=0.0, horizon=2.0)
    measured = MeasuredMotion(t=t, dof={k: t + 1 for k in DOF_NAMES})
    skill = aggregate_skill([SkillRecord(forecast, measured)])["heave"]
    assert skill.correlation_median == pytest.approx(1.0)  # constant residual of 1
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "forecast and measured heave are both constant within each record" in page


def test_committed_loop_results_match_hand_calculation():
    assert_loop_oracle(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_api_replay_matches_loop_hand_calculation():
    assert_loop_oracle(builder().calculate())


def test_wrong_loop_value_fails_oracle():
    data = builder().calculate()
    data["loop"]["heave"]["rmse_m"] *= 1.001
    with pytest.raises(AssertionError):
        assert_loop_oracle(data)


def test_wave_source_one_bin_hand_case_and_refusals():
    """Revision D: one bin holds Hs^2 / 16, so a = Hs / (2 sqrt 2); F12 and F13 refused."""
    ws = builder().calculate_wave_source()
    assert ws["one_bin"]["omega_rad_s"] == pytest.approx(0.75, abs=1e-12)
    assert ws["one_bin"]["amplitude_m"] == pytest.approx(2.0 / (2.0 * 2.0 ** 0.5), abs=1e-12)
    assert ws["default_bins"]["n_components"] == 48
    assert ws["default_bins"]["variance_m2"] == pytest.approx(9.0 / 16.0, rel=1e-12)
    assert "n_components" in ws["zero_components_refusal"]
    assert "heading" in ws["nan_heading_refusal"]


def test_wave_forecast_dpz_hand_case_and_refusals():
    """Revision E: cg = g / (2 omega), so two components at 0.5 and 1.0 rad/s over 1000 m give 1000 / g."""
    wf = builder().calculate_wave_forecast()
    assert wf["dpz_two_components"]["horizon_s"] == pytest.approx(1000.0 / 9.80665, rel=1e-12)
    assert "n_freq" in wf["zero_frequencies_refusal"]
    assert "mean_heading" in wf["nan_mean_heading_refusal"]
    assert "aperture" in wf["nan_aperture_refusal"]
    assert "energetic_fraction" in wf["zero_fraction_refusal"]


def test_committed_wave_forecast_results_match_hand_case():
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    assert data["wave_forecast"]["dpz_two_components"]["horizon_s"] == pytest.approx(
        101.971621, abs=5e-7)


def test_rao_mirror_hand_case_and_refusals():
    """Revision F (F7): the xz-plane mirror negates sway and yaw at -beta, keeps heave."""
    rm = builder().calculate_rao_mirror()
    assert rm["sway_270"]["amplitude"] == pytest.approx(0.6, rel=1e-12)
    assert rm["sway_270"]["phase_deg"] == pytest.approx(40.0 - 180.0, abs=1e-9)
    assert rm["yaw_270"]["amplitude"] == pytest.approx(0.2, rel=1e-12)
    assert rm["yaw_270"]["phase_deg"] == pytest.approx(100.0 - 180.0, abs=1e-9)
    assert rm["heave_270"]["amplitude"] == pytest.approx(1.0, rel=1e-12)
    assert rm["heave_270"]["phase_deg"] == pytest.approx(0.0, abs=1e-9)
    assert "outside the RAO grid" in rm["unmirrored_270_refusal"]
    assert "0 to 180" in rm["quarter_grid_refusal"]


def test_committed_rao_mirror_results_match_hand_case():
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    assert data["rao_mirror"]["yaw_270"]["phase_deg"] == pytest.approx(-80.0, abs=1e-9)


def test_measured_hand_cases_and_refusals():
    """Revision G: 20 s window keeps 160 - 140 + 1 = 21 samples; CSV now is the last row."""
    me = builder().calculate_measured()
    assert me["window"]["n_samples"] == 21
    assert me["window"]["first_t_s"] == 140.0 and me["window"]["now_s"] == 160.0
    assert me["window"]["heave_now_m"] == pytest.approx(1.6, abs=1e-12)
    assert (me["csv"]["now_s"], me["csv"]["heave_now_m"], me["csv"]["roll_now_deg"]) == (10.5, 0.75, 1.5)
    assert "finite" in me["infinite_time_refusal"]
    assert "window seconds" in me["nan_window_refusal"] and "window seconds" in me["bool_window_refusal"]
    assert "noise_std" in me["negative_noise_refusal"] and "noise_std" in me["nan_noise_refusal"]


def test_committed_measured_results_match_hand_case():
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    assert data["measured"]["window"]["n_samples"] == 21
    assert data["measured"]["csv"]["now_s"] == 10.5


def test_reference_compare_hand_cases_and_refusals():
    """Revision H: a reference of s x a 1 m cosine over whole periods gives nrmse = |1 - s|."""
    rc = builder().calculate_reference_compare()
    assert rc["count"] == [40, 40] and rc["lead_s"] == [10.0, 30.0]
    for case in rc["cases"].values():
        assert case["nrmse"] == pytest.approx([abs(1 - case["scale"])] * 2, abs=1e-12)
    assert "phase" in rc["nan_phase_refusal"] and "heading" in rc["nan_heading_refusal"]
    assert "amplitude" in rc["infinite_amplitude_refusal"] and "amplitude" in rc["bool_amplitude_refusal"]


@pytest.mark.parametrize("path", [
    REPORT / "README.md", ROOT / "changelog.d/7107-reference-compare-report-h.md",
])
def test_boolean_amplitude_history(path):
    if path.parent.name == "changelog.d" and not path.exists():
        path = ROOT / "CHANGELOG.md"  # Fragments are folded at release.
    summary = " ".join(path.read_text(encoding="utf-8").split())
    assert "`amplitude=True` was read as 1 m" in summary
    assert "infinite amplitude returned NaN" in summary


def test_committed_reference_compare_results_match_hand_case():
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    assert data["reference_compare"]["cases"]["negative"]["nrmse"] == pytest.approx([2.0, 2.0], abs=1e-12)


@pytest.mark.parametrize("amplitude, dt, sample", [(0.65, 1, 2), (0.638, 0.2, 11)])
def test_harmonic_velocity_exceeds_limit_at_sample(amplitude, dt, sample):
    from digitalmodel.motion_forecast import (
        GridRAO, WaveComponent, WaveForecast, load_criteria, reconstruct_motion, rolling_decision,
    )
    from digitalmodel.motion_forecast.conventions import RAOSource

    rao = GridRAO.from_file(str(ROOT / builder().FIXTURE), RAOSource.ORCAFLEX)
    w = math.pi / 5
    forecast = WaveForecast([WaveComponent(w, amplitude, 0, 0)], horizon=60)
    motion = reconstruct_motion(forecast, rao, asset_location=(50, 0), dt=dt)
    decision = rolling_decision(motion, load_criteria()["crane_lift"])
    # Differentiate the report's complex tip displacement at the actual sample.
    tip = 0.80 * cmath.exp(1j * math.pi / 6) - 55 * math.radians(1.5) * 1j
    phase = w * sample * dt - 50 * w**2 / 9.80665
    speed = amplitude * w * abs((tip * cmath.exp(1j * phase)).imag)
    assert decision.values[sample] == pytest.approx(speed)
    assert speed > 0.50
    assert decision.lead_time_to_no_go == pytest.approx(sample * dt)


def test_recalibrate_hand_cases_and_refusal():
    """Revision I: a measured heave of 2 x + 0.5 against the forecast x gives gain 2, bias 0.5."""
    rk = builder().calculate_recalibrate()
    assert rk["samples"] == 40
    assert rk["affine_heave"]["gain"] == pytest.approx(2.0, abs=1e-12)
    assert rk["affine_heave"]["bias"] == pytest.approx(0.5, abs=1e-12)
    assert rk["affine_surge"] == pytest.approx({"gain": 1.0, "bias": 0.0}, abs=1e-12)
    assert rk["constant_forecast_heave"]["gain"] == 1.0
    assert rk["constant_forecast_heave"]["bias"] == pytest.approx(1.0, abs=1e-12)
    assert "heave" in rk["no_finite_overlap_refusal"]


def test_committed_recalibrate_results_match_hand_case():
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    assert data["recalibrate"]["affine_heave"]["gain"] == pytest.approx(2.0, abs=1e-12)


def assert_reconcile_oracle(rr):
    """Revision J: heave 2t + 0.5 against t, roll t**2 on even forecast nodes, t = 2..8 s."""
    import math

    assert rr["overlap_samples"] == 7
    assert rr["seam_offset_heave"] == pytest.approx(8.5, abs=1e-12)
    assert rr["heave"]["bias"] == pytest.approx(5.5, abs=1e-12)
    assert rr["heave"]["rmse"] == pytest.approx(math.sqrt(239.75 / 7.0), abs=1e-12)
    assert rr["heave"]["correlation"] == pytest.approx(1.0, abs=1e-12)
    assert rr["roll"]["bias"] == pytest.approx(-3.0 / 7.0, abs=1e-12)
    assert rr["roll"]["rmse"] == pytest.approx(math.sqrt(3.0 / 7.0), abs=1e-12)
    assert rr["roll_forecast_at_3_s"] == pytest.approx(10.0, abs=1e-12)
    assert rr["surge"]["correlation"] is None
    for key in ("true", "zero", "nan", "text"):
        assert rr["min_overlap_refusals"][key].startswith("min_overlap_samples"), key
    assert "outside forecast range" in rr["seam_outside_refusal"]
    assert_measured_status_oracle(rr["measured_status"])


def assert_measured_status_oracle(ms):
    """Revision L: measured_status classifies the latest sample, t = 0..4 s at 1 s.

    Helideck inclination hypot(roll, pitch) against caution 3 and limit 4 deg:
    roll 0 1 2 3 3 and pitch 0 0 0 4 4 give 0 1 2 5 5 deg, NO_GO now. A latest
    value of exactly 3 deg stays GO (strict boundary); 3.5 deg is MARGINAL.
    Heave 0 0 0 0.6 1.4 m: the one-sided second-order derivative at 4 s is
    (3 x 1.4 - 4 x 0.6 + 0) / 2 = 0.9 m/s, MARGINAL against 0.5 and 1.0 m/s;
    interior values (0.6 - 0) / 2 = 0.3 and (1.4 - 0) / 2 = 0.7 m/s.
    """
    incl = ms["inclination_over_limit"]
    assert incl["values"] == pytest.approx([0.0, 1.0, 2.0, 5.0, 5.0], abs=1e-12)
    assert (incl["state"], incl["current_value"], incl["unit"]) == ("NO_GO", 5.0, "deg")
    assert incl["states"] == ["GO", "GO", "GO", "NO_GO", "NO_GO"]
    assert ms["inclination_at_caution"]["state"] == "GO"
    assert ms["inclination_in_band"]["state"] == "MARGINAL"
    vel = ms["heave_velocity"]
    assert vel["values"][2:] == pytest.approx([0.3, 0.7, 0.9], abs=1e-12)
    assert (vel["state"], vel["unit"]) == ("MARGINAL", "m/s")
    assert vel["current_value"] == pytest.approx(0.9, abs=1e-12)
    assert ms["latest_dropout"]["state"] == "NO_GO"
    assert ms["latest_dropout"]["current_value"] is None
    early = ms["earlier_dropout"]
    assert (early["state"], early["states"][1]) == ("GO", "NO_GO")
    assert ms["one_sample_refusal"].startswith("measured_status requires >= 2 samples")


def test_reconcile_hand_cases_and_refusals():
    assert_reconcile_oracle(builder().calculate_reconcile())


def test_committed_reconcile_results_match_hand_case():
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    assert_reconcile_oracle(data["reconcile"])


def test_backward_difference_fails_measured_status_oracle():
    # A first-order backward difference at 4 s gives (1.4 - 0.6) / 1 = 0.8 m/s, not 0.9.
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    ms = data["reconcile"]["measured_status"]
    ms["heave_velocity"]["current_value"] = 0.8
    ms["heave_velocity"]["values"][-1] = 0.8
    with pytest.raises(AssertionError):
        assert_measured_status_oracle(ms)


def assert_top_tension_oracle(tt):
    """Revision M: lumped SDOF top tension, m = 9000 + 1000 kg, EA/L = 4e6 / 100 N/m.

    k = 40 000 N/m and wn = sqrt(k / m) = 2 rad/s; c = 2 x 0.05 x sqrt(k m) =
    2000 N s/m. Base-excited transmissibility
    |X/Z| = sqrt((1 + (2 zeta r)^2) / ((1 - r^2)^2 + (2 zeta r)^2)):
    r = 0.5 gives sqrt(1.0025 / 0.565); r = 1 gives sqrt(101).
    Force per unit base displacement is m omega^2 |X/Z|.
    """
    assert (tt["m_kg"], tt["k_N_per_m"]) == (10000.0, 40000.0)
    assert tt["c_Ns_per_m"] == pytest.approx(2000.0, rel=1e-12)
    assert tt["wn_rad_s"] == pytest.approx(2.0, rel=1e-12)
    half = math.sqrt(1.0025 / 0.565)
    assert tt["displacement_transmissibility_r_0_5"] == pytest.approx(half, rel=1e-12)
    assert tt["force_transmissibility_r_0_5_N_per_m"] == pytest.approx(10000.0 * half, rel=1e-12)
    assert tt["displacement_transmissibility_r_1"] == pytest.approx(math.sqrt(101.0), rel=1e-12)
    assert tt["force_transmissibility_r_1_N_per_m"] == pytest.approx(40000.0 * math.sqrt(101.0), rel=1e-12)
    still = tt["still_water"]
    assert (still["daf"], still["min_tension_N"], still["snatch"]) == (1.0, 50000.0, False)
    # Heave 1 m at omega 1 rad/s: steady tension amplitude m omega^2 |X/Z| x 1 m.
    steady = tt["steady_r_0_5"]
    assert steady["tension_amplitude_N"] == pytest.approx(10000.0 * half, rel=1e-2)
    assert steady["snatch"] is False
    resonant = tt["resonant_2_m"]
    assert resonant["snatch"] is True and resonant["daf_valid"] is False
    assert resonant["min_tension_N"] <= 0.0


def test_top_tension_hand_case():
    assert_top_tension_oracle(builder().calculate_top_tension())


def test_committed_top_tension_results_match_hand_case():
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    assert_top_tension_oracle(data["top_tension"])


def test_displacement_in_place_of_force_fails_top_tension_oracle():
    # Reporting |X/Z| where m omega^2 |X/Z| is meant drops the inertia factor.
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    tt = data["top_tension"]
    tt["force_transmissibility_r_1_N_per_m"] = tt["displacement_transmissibility_r_1"]
    with pytest.raises(AssertionError):
        assert_top_tension_oracle(tt)


def assert_irf_oracle(ir):
    # Revision N: flat RAO H = 0.5 to omega_max = 6 rad/s gives
    # h(tau) = 0.5 sin(6 tau) / (pi tau); the trapezoid sum is exact at tau = 0.
    close(ir["h_0_per_s"], 3.0 / math.pi, rel=1e-11)
    assert ir["h_1_s_per_s"] == pytest.approx(0.5 * math.sin(6.0) / math.pi, rel=1e-6)
    # A 0.5 m, 10 s wave: a |H| cos(omega t) = 0.25 m at 60 s (six periods).
    assert ir["first_time_s"] == pytest.approx(60.0, abs=1e-9)
    assert ir["heave_at_60_s_m"] == pytest.approx(0.25 * math.cos(2 * math.pi / 10 * 60), rel=2e-3)
    assert ir["heave_peak_m"] == pytest.approx(0.25, rel=2e-3)
    assert 0.0 < ir["transfer_error"] <= 0.01
    assert ir["n_samples"] == round((200.0 - 2 * 60.0) / 0.2) + 1
    # Lightly damped resonance: exp(-zeta wn tau_max) = exp(-0.48), not decayed.
    assert math.exp(-0.01 * 0.8 * 60.0) > 0.6
    assert ir["resonance_refusal"].startswith("IRF for heave at heading 0.0 deg misses the RAO")
    assert ir["f25_repeated_dof_refusal"] == (
        "ValueError: dofs must be distinct, got ('heave', 'heave')")


def test_irf_hand_case():
    assert_irf_oracle(builder().calculate_irf())


def test_committed_irf_results_match_hand_case():
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    assert_irf_oracle(data["irf"])


def test_doubled_dof_fails_irf_oracle():
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    ir = dict(data["irf"], heave_peak_m=2 * data["irf"]["heave_peak_m"])
    with pytest.raises(AssertionError):
        assert_irf_oracle(ir)


def assert_cummins_oracle(cu):
    # Revision O, step load: a constant kernel kappa makes the memory integral
    # int_0^t kappa x'(s) ds = kappa x(t), an added stiffness. (1000 + 1000) x''
    # + (6000 + 2000) x = 8000 gives wn = 2 rad/s and x = 1 - cos(2 t) m.
    assert cu["wn_rad_s"] == pytest.approx(math.sqrt((6000.0 + 2000.0) / (1000.0 + 1000.0)))
    assert cu["step_peak_m"] == pytest.approx(2.0, abs=1e-5)
    assert cu["step_peak_time_s"] == pytest.approx(math.pi / 2.0, abs=0.01)
    # Trapezoid memory over Newmark velocities equals the displacement increment.
    assert cu["constant_kernel_vs_stiffness_within_1e_12_m"] is True
    # Newmark period elongation (wn dt)^2 / 12 over 4 periods: 8.4e-4 rad.
    assert cu["step_max_error_vs_closed_form_m"] <= 4 * 2 * math.pi * 0.02 ** 2 / 12
    # B = 500 on [0, 3] rad/s: K(t) = (2 b0 / pi) sin(3 t) / t, K(0) = 2 b0 W / pi.
    close(cu["kernel_0_s"], 2 * 500.0 * 3.0 / math.pi, rel=1e-12)
    assert cu["kernel_1_s"] == pytest.approx(1000.0 / math.pi * math.sin(3.0), rel=1e-6)
    assert cu["kernel_2_s"] == pytest.approx(1000.0 / math.pi * math.sin(6.0) / 2.0, rel=1e-6)
    # Ogilvie with A(w) = A_inf - (b0 / (pi w)) ln((W + w) / (W - w)), A_inf = 2000.
    assert cu["a_inf_ogilvie"] == pytest.approx(2000.0, rel=5e-4)
    assert cu["coupled_diagonal_vs_single_within_1e_12_m"] is True
    # Flat 1000 N/m force RAO and a 0.5 m wave: F(0) = 500 N, a quarter period on 0.
    assert cu["forecast_force_0_N"] == pytest.approx(500.0, rel=1e-12)
    assert cu["forecast_force_2_5_s_N"] == pytest.approx(0.0, abs=1e-9)
    assert cu["forecast_starts_at_rest"] is True


def test_cummins_hand_case():
    assert_cummins_oracle(builder().calculate_cummins())


def test_committed_cummins_results_match_hand_case():
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    assert_cummins_oracle(data["cummins"])


def test_kernel_dropped_fails_cummins_oracle():
    # Without the memory term the step peak is 2 x 8000 / 6000 = 2.667 m.
    data = json.loads((REPORT / "results.json").read_text(encoding="utf-8"))
    cu = dict(data["cummins"], step_peak_m=2 * 8000.0 / 6000.0)
    with pytest.raises(AssertionError):
        assert_cummins_oracle(cu)


def test_harmonic_grid_order_and_single_sample_report():
    import numpy as np

    from digitalmodel.motion_forecast import (
        GridRAO, WaveComponent, WaveForecast, load_criteria, reconstruct_motion, rolling_decision,
    )
    from digitalmodel.motion_forecast.conventions import RAOSource

    rao = GridRAO.from_file(str(ROOT / builder().FIXTURE), RAOSource.ORCAFLEX)
    w = math.pi / 5
    forecast = WaveForecast([WaveComponent(w, 0.8, 0)], horizon=60)
    for times in ([0, 3, 2], [0, 2, 2], [0, True], [0, np.bool_(True)],
                  np.ma.array([0, 2], mask=[0, 1]), [np.timedelta64(2, "s")],
                  [np.datetime64("1970-01-01")], [None], [math.nan], [1j], ["2"]):
        with pytest.raises(ValueError, match="t_grid"):
            reconstruct_motion(forecast, rao, asset_location=(50, 0), t_grid=times)
    motion = reconstruct_motion(forecast, rao, asset_location=(50, 0), t_grid=[np.int32(2)])
    decision = rolling_decision(motion, load_criteria()["crane_lift"])
    tip = 0.8 * cmath.exp(1j * math.pi / 6) - 55 * math.radians(1.5) * 1j
    expected = 0.8 * w * abs((tip * cmath.exp(1j * (2 * w - 50 * w**2 / G))).imag)
    assert decision.values == pytest.approx([expected])
    assert decision.lead_time_to_no_go == 0


def test_f5_distinguishes_harmonic_from_sample_only_velocity():
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "One harmonic sample gives both displacement and velocity" in page
    assert "Sample-only velocity requires at least two" in page


def test_group_arrival_spread_does_not_establish_a_prediction_horizon():
    from digitalmodel.motion_forecast.models import WaveComponent
    from digitalmodel.motion_forecast.wave_forecast import dpz_horizon

    # At the downstream edge the fastest group crosses the observed interval first.
    waves = [WaveComponent(w, 1.0, 0.0, 0.0) for w in (0.5, 1.25)]
    fastest_transit = 1000 * 2 * 0.5 / 9.80665
    assert dpz_horizon(waves, aperture=1000) == pytest.approx(fastest_transit)
    for name in ("index.html", "changes.json", "README.md"):
        text = (REPORT / name).read_text(encoding="utf-8")
        assert "group-arrival time spread" in text
        assert "predictable-zone width" not in text
    section = (REPORT / "index.html").read_text(encoding="utf-8").split("<h3>5.4")[1].split("</p>")[0]
    assert "upstream aperture ending at the target" in section
    assert "prediction horizon" in section and "NOT_EVALUATED" in section


def test_roll_correlation_compares_the_two_aligned_series():
    measured = [t**2 for t in range(2, 9)]
    resampled = [4, 10, 16, 26, 36, 50, 64]
    expected = statistics.correlation(measured, resampled)
    assert builder().calculate_reconcile()["roll"]["correlation"] == pytest.approx(expected)
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "Correlation compares measured and resampled forecast values" in page
    assert f"roll correlation is {expected:.6f}" in page


def test_f23_counts_only_nonfinite_aligned_pairs():
    import numpy as np

    from digitalmodel.motion_forecast.measured import MeasuredMotion
    from digitalmodel.motion_forecast.models import DOF_NAMES, MotionForecast
    from digitalmodel.motion_forecast.reconcile import overlap_error

    ft = np.arange(0., 11., 2.)
    values = np.where(ft == 4, np.nan, ft)
    forecast = MotionForecast(t=ft, dof=dict.fromkeys(DOF_NAMES, values),
                              origin_time=0., horizon=10.)
    for times, dropped in [([2., 6., 8.], 0), ([2., 4., 6., 8.], 1)]:
        mt = np.array(times)
        measured = MeasuredMotion(t=mt, dof=dict.fromkeys(DOF_NAMES, 2 * mt + 0.5))
        heave = overlap_error(measured, forecast)["heave"]
        assert heave.dropped_samples == dropped
        assert heave.rmse == pytest.approx(math.sqrt((2.5**2 + 6.5**2 + 8.5**2) / 3))
        assert heave.bias == pytest.approx(17.5 / 3)
    changes = json.loads((REPORT / "changes.json").read_text(encoding="utf-8"))
    for entry in changes:
        if entry["revision"] in ("J", "K"):
            assert "resampled forecast" in entry["change"]
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "NaN in a measured or resampled forecast value" in page
