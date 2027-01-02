"""VIV onset screen with the Leff frequencies of a single span on seabed (#7298).

DNV-RP-F105 (February 2006, https://rules.dnv.com/docs/pdf/dnvpm/codes/docs/2006-02/RP-F105.pdf):
in-line onset of Sec. 4.3.5 (p. 24), 1.0, 0.6 + Ksd or 2.2 over gamma_on,IL for
Ksd < 0.4, 0.4 to 1.6 and > 1.6; cross-flow onset of Sec. 4.4.4 (p. 26),
3 psi_proxi psi_trench / gamma_on,CF, with psi_proxi of Sec. 4.4.6,
(4 + 1.25 e/D) / 5 for e/D < 0.8 and 1 otherwise; psi_trench = 1 is assumed
(flat seabed, Sec. 4.4.7). Ur = (Uc + Uw) / (fn D) of Sec. 4.1.5 (p. 23), with fn
from ``seabed_span_frequency_for_case`` (Sec. 6.7.2, Table 6-1 single span on
seabed, Leff of Sec. 6.7.9).

Hand case (test_free_span_seabed_frequency_7298.py): bare pipe OD 0.3239 m,
WT 0.0159 m, empty, gap 0.5 m, firm clay; me = 205.229308 kg/m,
f_CF = 2.443316 Hz, f_IL = 2.331272 Hz. Case criteria gamma_k 1.15,
gamma_on_IL 1.1, gamma_on_CF 1.2; damping 0.005 + 0.010:
    Ks = 4 pi 205.229308 x 0.015 / (1025 x 0.3239^2) / 1.15 = 0.312822
    Ks < 0.4, so Vr_onset_IL = 1.0 / 1.1 = 0.909091
    e/D = 1.544 >= 0.8, so psi = 1 and Vr_onset_CF = 3.0 / 1.2 = 2.5
    Uc 0.5 m/s: Ur_IL = 0.5 / (2.331272 x 0.3239) = 0.662165, Ur_CF = 0.631800
    Uc 0.7 m/s: Ur_IL = 0.927031 (onset), Ur_CF = 0.884520 (no onset)
    Uc 2.0 m/s: Ur_IL = 2.648659, Ur_CF = 2.527199 (both onset)
"""
import pytest

from digitalmodel.subsea.pipeline.free_span.span_cases import (
    expand_cases,
    seabed_span_frequency_for_case,
    seabed_span_onset_for_case,
    soil_stiffness_for_case,
    with_soil_stiffness,
)

OD, WT, L = 0.3239, 0.0159, 20.0


def _case(current=0.5, **overrides):
    case = expand_cases(pipes=[{"name": "p1", "od_m": OD, "wt_m": WT}],
                        span_lengths_m=[L], gaps_m=[0.5], current_velocities_ms=[current],
                        water_depth_m=100.0, content_density_kgm3=0.0)[0]
    case = with_soil_stiffness(case, soil_stiffness_for_case(
        case, soil="clay", soil_class="firm", drainage="undrained"))
    for section, values in overrides.items():
        case = {**case, section: {**case[section], **values}}
    return case


def test_hand_onset_with_leff_frequencies():
    out = seabed_span_onset_for_case(_case())
    assert out["fn_CF_hz"] == pytest.approx(2.443316, rel=1e-6)
    assert out["fn_IL_hz"] == pytest.approx(2.331272, rel=1e-6)
    assert out["Ks"] == pytest.approx(0.312822, rel=1e-5)
    assert out["Ur_onset_IL"] == pytest.approx(1.0 / 1.1, rel=1e-12)
    assert out["Ur_onset_CF"] == pytest.approx(2.5, rel=1e-12)
    assert out["Ur_IL"] == pytest.approx(0.662165, rel=1e-5)
    assert out["Ur_CF"] == pytest.approx(0.631800, rel=1e-5)
    assert out["il_viv_onset"] is False and out["cf_viv_onset"] is False
    assert out["boundary_condition"] == "single span on seabed"
    assert out["status"] == "incomplete"
    assert "Sec. 4.3.5" in out["source"] and "Sec. 6.7.9" in out["source"]


@pytest.mark.parametrize("current, ur_il, ur_cf, il, cf", [
    (0.7, 0.927031, 0.884520, True, False),
    (2.0, 2.648659, 2.527199, True, True),
])
def test_onset_flags_follow_hand_reduced_velocities(current, ur_il, ur_cf, il, cf):
    out = seabed_span_onset_for_case(_case(current))
    assert out["Ur_IL"] == pytest.approx(ur_il, rel=1e-5)
    assert out["Ur_CF"] == pytest.approx(ur_cf, rel=1e-5)
    assert out["il_viv_onset"] is il and out["cf_viv_onset"] is cf


def test_uses_the_seabed_frequencies_not_the_caller_boundary_condition():
    case = _case(2.0)
    freq = seabed_span_frequency_for_case(case)
    for bc in ("pinned-pinned", "fixed-fixed"):
        out = seabed_span_onset_for_case(_case(2.0, geometry={"boundary_condition": bc}))
        assert out["fn_CF_hz"] == freq["fn_CF_hz"]
        assert out["fn_IL_hz"] == freq["fn_IL_hz"]


def test_wave_velocity_adds_to_current():
    out = seabed_span_onset_for_case(_case(0.5, environment={"wave_velocity_ms": 0.2}))
    assert out["Ur_IL"] == pytest.approx(0.927031, rel=1e-5)
    assert out["Ur_CF"] == pytest.approx(0.884520, rel=1e-5)
    assert "Sec. 4.3.5 (in-line onset, p. 24)" in out["source"]
    assert "Sec. 4.4.4 with the Sec. 4.4.6 proximity factor" in out["source"]
    assert "Uc + Uw" in out["source"] and "psi_trench = 1 assumed" in out["source"]


# Sec. 4.4.6 proximity factor, D 0.3239 m, gamma_on,CF 1.2:
#   gap 0.0 m: e/D 0, psi = 4 / 5 = 0.8, Vr_onset_CF = 3 x 0.8 / 1.2 = 2.0
#   gap 0.1 m: e/D 0.308737, psi = (4 + 0.385922) / 5 = 0.877184, Vr = 2.192961
#   gap 0.25912 m: e/D 0.8, psi = 1, Vr = 2.5
@pytest.mark.parametrize("gap, vr_cf", [(0.0, 2.0), (0.1, 2.192961), (0.25912, 2.5)])
def test_cross_flow_onset_follows_sec_4_4_6_proximity(gap, vr_cf):
    out = seabed_span_onset_for_case(_case(geometry={"seabed_gap_m": gap}))
    assert out["Ur_onset_CF"] == pytest.approx(vr_cf, rel=1e-6)


def test_gaps_keep_allowable_and_fatigue_open():
    gaps = " ".join(seabed_span_onset_for_case(_case())["gaps"])
    assert "evaluate_case and fatigue_screen_case still use the caller" in gaps
    assert "seabed_span_fatigue_screen_case" in gaps
    assert "static soil" in gaps


def test_sag_carries_over_from_the_frequency_function():
    # Sag is no longer refused: C3 0.4 enters the cross-flow frequency.
    sagged = seabed_span_onset_for_case(_case(geometry={"sag_m": 0.05}))
    assert sagged["fn_CF_hz"] > seabed_span_onset_for_case(_case())["fn_CF_hz"]
