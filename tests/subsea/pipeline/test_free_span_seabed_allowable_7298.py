"""Allowable seabed span length with Leff, F105 (2006) Sec. 2.3 and 6.7.9 (#7298).

The allowable length is the shortest L at which the Sec. 2.3.3 (in-line) or
Sec. 2.3.4 (cross-flow) screen of ``seabed_span_screen_for_case`` fails. Leff/L
depends on L through beta, so L is searched only where beta lies inside
Figure 6-1 (2 to 6, p. 34) for both KV and KL:

    L(beta) = ((1 + CSF) EI 10^beta / K)^(1/4)

Hand case (test_free_span_seabed_screen_7298.py): OD 0.3239 m, WT 0.0159 m,
E 207 GPa, firm clay, gap 0.5 m, CSF 0.
    EI = 207e9 x pi/64 x (0.3239^4 - 0.2921^4) = 37 864 772.2 N m2
    KL = 2 855.834 kN/m/m: L(beta 2) = (37 864 772.2 x 100 / 2 855 833.9)^(1/4) = 6.034282 m
    KV = 4 393.591 kN/m/m: L(beta 6) = (37 864 772.2 x 1e6 / 4 393 590.5)^(1/4) = 54.181864 m
The searched range is the overlap, 6.034282 m to 54.181864 m.

At Uc 0.5 m/s the in-line margin fn_IL / 1.4 - demand is +0.3865 Hz at 20 m
and -0.0037 Hz at 25 m (seabed_span_screen_for_case), so the allowable length
lies between them; the cross-flow margin is +0.6003 Hz at 25 m.
"""
import numpy as np
import pytest

from digitalmodel.subsea.pipeline.free_span.span_cases import (
    expand_cases,
    seabed_span_allowable_for_case,
    seabed_span_screen_for_case,
    soil_stiffness_for_case,
    with_soil_stiffness,
)

OD, WT, L = 0.3239, 0.0159, 20.0
L_LOW, L_HIGH = 6.034282, 54.181864


def _case(current=0.5, span=L, *, od=OD, wt=WT, **overrides):
    case = expand_cases(pipes=[{"name": "p1", "od_m": od, "wt_m": wt}],
                        span_lengths_m=[span], gaps_m=[0.5], current_velocities_ms=[current],
                        water_depth_m=100.0, content_density_kgm3=0.0)[0]
    case = with_soil_stiffness(case, soil_stiffness_for_case(
        case, soil="clay", soil_class="firm", drainage="undrained"))
    for section, values in overrides.items():
        case = {**case, section: {**case[section], **values}}
    return case


def _screen_at(current, span):
    return seabed_span_screen_for_case(_case(current, span))


def test_search_range_is_the_figure_6_1_overlap_of_kv_and_kl():
    out = seabed_span_allowable_for_case(_case())
    low, high = out["span_range_m"]
    assert low == pytest.approx(L_LOW, rel=1e-6)
    assert high == pytest.approx(L_HIGH, rel=1e-6)
    assert out["beta_range"] == [2.0, 6.0]


def test_hand_case_allowable_is_where_the_in_line_screen_turns():
    out = seabed_span_allowable_for_case(_case(0.5))
    allowable = out["allowable_span_m"]
    assert out["bound"] == "solved"
    assert 20.0 < allowable < 25.0
    assert out["governing_criterion"] == "in_line"
    below, above = _screen_at(0.5, allowable * (1 - 1e-6)), _screen_at(0.5, allowable * (1 + 1e-6))
    assert below["span_within_screen"] is True
    assert above["in_line"]["meets_screen"] is False
    assert above["cross_flow"]["meets_screen"] is True
    at = _screen_at(0.5, allowable)["in_line"]
    assert at["factored_frequency_hz"] == pytest.approx(at["demand_hz"], rel=1e-6)
    assert out["span_length_m"] == L and out["span_within_screen"] is True
    assert out["status"] == "incomplete"
    assert "Sec. 2.3.3" in out["source"] and "Sec. 6.7.9" in out["source"]


def test_faster_current_shortens_the_allowable_below_the_case_span():
    out = seabed_span_allowable_for_case(_case(1.0))
    assert 10.0 < out["allowable_span_m"] < 15.0
    assert out["span_within_screen"] is False


def test_screen_failing_at_the_shortest_figure_span_is_not_established():
    out = seabed_span_allowable_for_case(_case(4.0))
    assert out["bound"] == "below_figure_6_1"
    assert out["allowable_span_m"] is None
    assert out["span_within_screen"] is None
    assert any("below" in gap and "not established" in gap for gap in out["gaps"])


def test_no_flow_meets_the_screen_over_the_whole_figure_range():
    out = seabed_span_allowable_for_case(_case(0.0))
    assert out["bound"] == "above_figure_6_1"
    assert out["allowable_span_m"] is None
    assert out["allowable_span_at_least_m"] == pytest.approx(L_HIGH, rel=1e-6)
    assert out["span_within_screen"] is True


def test_sag_and_missing_stiffness_are_refused():
    with pytest.raises(ValueError, match="sag"):
        seabed_span_allowable_for_case(_case(geometry={"sag_m": 0.05}))
    bare = expand_cases(pipes=[{"name": "p1", "od_m": OD, "wt_m": WT}],
                        span_lengths_m=[L], gaps_m=[0.5], current_velocities_ms=[0.5],
                        water_depth_m=100.0, content_density_kgm3=0.0)[0]
    with pytest.raises(ValueError, match="soil stiffness"):
        seabed_span_allowable_for_case(bare)


def test_gaps_keep_fatigue_open():
    gaps = " ".join(seabed_span_allowable_for_case(_case())["gaps"])
    assert "fatigue" in gaps


def test_case_span_outside_the_figure_still_gets_the_allowable():
    out = seabed_span_allowable_for_case(_case(0.5, span=60.0))
    assert out["bound"] == "solved" and out["span_within_screen"] is False
    assert out["allowable_span_m"] == pytest.approx(
        seabed_span_allowable_for_case(_case(0.5))["allowable_span_m"], rel=1e-9)


@pytest.mark.parametrize("current", [0.0, 0.5])
def test_case_span_below_the_figure_is_not_screened(current):
    out = seabed_span_allowable_for_case(_case(current, span=5.0))
    assert out["span_within_screen"] is None
    assert any("5.000 m" in gap and "not screened" in gap for gap in out["gaps"])


def test_in_line_failure_between_samples_precedes_cross_flow():
    # Hand case above with 65 kN tension. The in-line margin is negative
    # between 50.281891 and 51.174043 m, before cross-flow fails at 52.164752 m.
    case = _case(0.2946, 50.7, load_case={"effective_axial_force_n": 65_000.0})
    direct = seabed_span_screen_for_case(case)
    assert direct["span_within_screen"] is False
    out = seabed_span_allowable_for_case(case)
    assert out["allowable_span_m"] == pytest.approx(50.281891, abs=1e-6)
    assert out["governing_criterion"] == "in_line"
    assert out["span_within_screen"] is False


@pytest.mark.parametrize("force", [float("nan"), float("inf"), -float("inf")])
def test_nonfinite_axial_force_cannot_pass(force):
    case = _case(1.0, load_case={"effective_axial_force_n": force})
    with pytest.raises(ValueError, match="effective_axial_force_n"):
        seabed_span_allowable_for_case(case)


def test_buckling_still_limits_the_span_without_flow():
    case = _case(0.0, 50.0, load_case={"effective_axial_force_n": -1e6})
    out = seabed_span_allowable_for_case(case)
    assert out["governing_criterion"] == "axial_buckling"
    assert out["span_within_screen"] is False


def test_in_line_failure_and_recovery_in_final_interval():
    # Empty pipe, firm clay. With EI = 157972541.04 N m², me = 422.658977 kg/m
    # and KL = 3536.591169 kN/m/m, the in-line margin changes sign twice
    # between the last march sample (72.196822 m) and the cap (73.405318 m).
    case = _case(0.2863, 72.8, od=0.4572, wt=0.0238,
                 load_case={"effective_axial_force_n": np.int32(38_800)})
    for span, passes in ((72.502963, True), (72.502965, False), (72.8, False),
                         (73.319467, False), (73.319469, True)):
        trial = {**case, "geometry": {**case["geometry"], "span_length_m": span}}
        assert seabed_span_screen_for_case(trial)["span_within_screen"] is passes

    out = seabed_span_allowable_for_case(case)
    assert out["span_within_screen"] is False
    assert out["bound"] == "solved"
    assert out["allowable_span_m"] == pytest.approx(72.502964, abs=1e-6)
    assert out["allowable_span_at_least_m"] is None
    assert out["governing_criterion"] == "in_line"


@pytest.mark.parametrize("span", [
    True, np.bool_(False), np.ma.masked, float("nan"), None, np.timedelta64(2, "s"),
    np.datetime64("2026-01-01"), 20 + 0j, "20 metres", 0, -1,
])
def test_invalid_case_span_is_refused_before_trial_spans_replace_it(span):
    case = _case(geometry={"span_length_m": span})
    with pytest.raises((TypeError, ValueError), match="span_length_m"):
        seabed_span_allowable_for_case(case)


def test_invalid_case_quantities_cannot_enter_the_search():
    case = _case()
    for section, key, bad in (
        (case["geometry"], "sag_m", False),
        (case["material"], "steel_density_kgm3", True),
        (case["environment"], "wave_velocity_ms", None),
        (case["load_case"], "content_density_kgm3", np.bool_(False)),
        (case["criteria"]["gamma_IL"], "value", True),
        (case["soil"]["dynamic_stiffness"], "kl_kn_m_m", True),
    ):
        original = section[key]
        section[key] = bad
        with pytest.raises((TypeError, ValueError), match="gamma_IL" if key == "value" else key):
            seabed_span_allowable_for_case(case)
        section[key] = original
