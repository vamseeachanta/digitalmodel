"""F105 (2006) span screening criteria with the Leff seabed-span frequencies (#7298).

The modified in-line screen assumes Uc + Uw even below a current fraction
of 0.6. The cross-flow screen, onset and Leff references (Sec. 2.3.4,
4.4.5 and 6.7.9) are assumed pending edition verification.
The hand checks at span L use
    fn_IL / gamma_IL > (Uc + Uw) gamma_on_IL / (1.0 D) x (1 - (L/D)/250)
    fn_CF / gamma_CF > (Uc + Uw) / (VR_onset_CF D)

Hand case (test_free_span_seabed_frequency_7298.py): OD 0.3239 m, L 20 m,
firm clay, gap 0.5 m (e/D 1.544, psi 1, VR_onset_CF 3.0 / 1.2 = 2.5):
    fn_IL / 1.4 = 2.331272 / 1.4 = 1.665194 Hz
    fn_CF / 1.4 = 2.443316 / 1.4 = 1.745226 Hz
    1 - (20 / 0.3239) / 250 = 0.753010
    Uc 0.5: IL demand 0.5 x 1.1 / 0.3239 x 0.753010 = 1.278653 Hz (pass);
            CF demand 0.5 / (2.5 x 0.3239) = 0.617475 Hz (pass)
    Uc 1.0: IL 2.557305 Hz (fails), CF 1.234949 Hz (pass)
    Uc 2.0: IL 5.114611 Hz (fails), CF 2.469898 Hz (fails)
"""
import pytest

from digitalmodel.subsea.pipeline.free_span.span_cases import (
    expand_cases,
    seabed_span_frequency_for_case,
    seabed_span_screen_for_case,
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


@pytest.mark.parametrize("current, il_demand, cf_demand, il_ok, cf_ok", [
    (0.5, 1.278653, 0.617475, True, True),
    (1.0, 2.557305, 1.234949, False, True),
    (2.0, 5.114611, 2.469898, False, False),
])
def test_hand_screen_at_the_case_span(current, il_demand, cf_demand, il_ok, cf_ok):
    out = seabed_span_screen_for_case(_case(current))
    assert out["in_line"]["factored_frequency_hz"] == pytest.approx(1.665194, rel=1e-6)
    assert out["cross_flow"]["factored_frequency_hz"] == pytest.approx(1.745226, rel=1e-6)
    assert out["in_line"]["demand_hz"] == pytest.approx(il_demand, rel=1e-6)
    assert out["cross_flow"]["demand_hz"] == pytest.approx(cf_demand, rel=1e-6)
    assert out["in_line"]["meets_screen"] is il_ok
    assert out["cross_flow"]["meets_screen"] is cf_ok
    assert out["span_within_screen"] is (il_ok and cf_ok)
    assert out["status"] == "incomplete"
    assert "Sec. 2.3.3" in out["source"] and "Sec. 6.7.9" in out["source"]


def test_uses_seabed_frequencies_not_the_caller_boundary_condition():
    freq = seabed_span_frequency_for_case(_case())
    out = seabed_span_screen_for_case(_case(geometry={"boundary_condition": "fixed-fixed"}))
    assert out["in_line"]["factored_frequency_hz"] == pytest.approx(
        freq["fn_IL_hz"] / 1.4, rel=1e-12)


def test_no_flow_meets_both_screens():
    out = seabed_span_screen_for_case(_case(0.0))
    assert out["in_line"]["demand_hz"] == 0.0 and out["cross_flow"]["demand_hz"] == 0.0
    assert out["span_within_screen"] is True


def test_gaps_keep_the_allowable_length_and_fatigue_open():
    gaps = " ".join(seabed_span_screen_for_case(_case())["gaps"])
    assert "allowable span length" in gaps and "fatigue" in gaps


def test_sag_is_refused_as_in_the_frequency_function():
    with pytest.raises(ValueError, match="sag"):
        seabed_span_screen_for_case(_case(geometry={"sag_m": 0.05}))


def test_firm_clay_stiffness_reaches_both_wave_dominated_screens():
    case = _case(0.2, environment={"wave_velocity_ms": 0.6})
    stiffness = case["soil"]["dynamic_stiffness"]
    # Undrained firm clay in data/pipe_soil_dynamic_stiffness/data.json.
    # With rs = steel mass / displaced water mass, (2 rs + 1) sqrt(D) / 3
    # gives 0.732265091. KL uses 2600 x 1.5 and KV uses 3000 / 0.5.
    assert stiffness["kl_kn_m_m"] == pytest.approx(2855.833854, abs=1e-6)
    assert stiffness["kv_kn_m_m"] == pytest.approx(4393.590545, abs=1e-6)

    out = seabed_span_screen_for_case(case)
    il, cf = out["in_line"], out["cross_flow"]
    assert il["leff_m"] == pytest.approx(25.611064, abs=1e-6)
    assert cf["leff_m"] == pytest.approx(25.016944, abs=1e-6)
    assert il["factored_frequency_hz"] == pytest.approx(1.665194, abs=1e-6)
    assert cf["factored_frequency_hz"] == pytest.approx(1.745225, abs=1e-6)
    assert il["demand_hz"] == pytest.approx(2.045844, abs=1e-6)
    assert cf["demand_hz"] == pytest.approx(0.987959, abs=1e-6)
    assert il["meets_screen"] is False
    assert cf["meets_screen"] is True
    assert out["span_within_screen"] is False


def test_wave_dominated_screen_reports_its_assumption():
    case = _case(0.2, environment={"wave_velocity_ms": 0.6})
    out = seabed_span_screen_for_case(case)
    # Hand calculation with 0.8 m/s. Limiting the current fraction to 0.6
    # would use 0.2 / 0.6 m/s and give 0.852435 Hz instead.
    assert out["in_line"]["demand_hz"] == pytest.approx(2.045844, abs=1e-6)
    assert out["in_line"]["meets_screen"] is False
    source = out["source"]
    assert "modified" in source and "Uc + Uw" in source and "0.6" in source
    assert "2.3.3 assumed" in source and "2.3.4 assumed pending edition verification" in source
    assert "4.4.5 assumed" in source and "6.7.9 assumed" in source
