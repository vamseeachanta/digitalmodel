"""Fatigue factors without a source are reported as assumptions (#4949, PRO-130).

Each factor in ``environmental_correction.py`` and ``_scf_details.py`` whose
value has no held source is named in the result, and a fatigue location whose
result rests on one is not reported as PASS. The ISO 19902 seawater-with-CP
knee finding is pinned with hand values; the curve itself is not changed
because the edition is not held.
"""

from __future__ import annotations

import json
import math

import pytest

from digitalmodel.fatigue.environmental_correction import (
    EnvironmentInput,
    apply_environment_to_sn,
    environment_correction,
)
from digitalmodel.fatigue.fatigue_reporting import (
    FatigueCheckLocation,
    generate_report,
    report_to_markdown,
)
from digitalmodel.fatigue.scf_library import (
    scf_butt_weld_misalignment,
    scf_circumferential_groove,
    scf_cruciform_joint,
    scf_fillet_weld_toe,
    scf_shoulder_fillet,
)
from digitalmodel.fatigue.sn_library import UnconfirmedSNCurveError, get_catalog, get_library_curve


def _named(assumptions, *words):
    return [a for a in assumptions if all(w in a for w in words)]


# ------------------------------------------------ environmental correction
def test_splash_zone_factor_is_reported_as_an_assumption():
    """Main returned life factor 0.7 for the splash zone with no flag.
    DNV-RP-C203 (October 2011) gives no splash-zone life factor."""
    result = environment_correction(EnvironmentInput(environment="air", zone="splash"))
    assert result.life_factor == pytest.approx(0.7)
    assert len(_named(result.assumptions, "splash", "0.7")) == 1


def test_air_submerged_has_no_assumption():
    result = environment_correction(EnvironmentInput(environment="air", zone="submerged"))
    assert result.assumptions == []


def test_seawater_cp_endurance_and_estimate_are_assumptions():
    result = environment_correction(EnvironmentInput(environment="seawater_cp"))
    assert result.endurance_limit_factor == pytest.approx(0.9)
    assert len(_named(result.assumptions, "endurance", "0.9")) == 1
    assert len(_named(result.assumptions, "class-independent", "-0.2")) == 1
    assert _named(result.assumptions, "potential") == []


def test_marginal_potential_penalty_is_an_assumption():
    """Potential -700 mV (above -750 mV): life x0.8 and log a -0.1, no source."""
    result = environment_correction(
        EnvironmentInput(environment="seawater_cp", cp_potential=-700.0)
    )
    assert result.life_factor == pytest.approx(0.63 * 0.8)
    assert len(_named(result.assumptions, "potential", "0.8", "-750")) == 1


def test_free_corrosion_estimate_is_an_assumption():
    result = environment_correction(EnvironmentInput(environment="free_corrosion"))
    assert len(_named(result.assumptions, "free-corrosion", "0.33")) == 1


def test_temperature_life_cube_above_100_c_is_an_assumption():
    """Air at 150 C: DNV-RP-C203 R_T = 1.0376 - 0.03585 - 0.03087 = 0.97088;
    life x0.97088^3 = 0.9152. The cube (m = 3) is the stated assumption (#5787)."""
    result = environment_correction(EnvironmentInput(environment="air", temperature=150.0))
    assert result.life_factor == pytest.approx(0.97088**3, abs=1e-4)
    assert len(_named(result.assumptions, "temperature", "m = 3")) == 1
    assert _named(result.assumptions, "0.0007") == []


def test_temperature_with_a_slope_has_no_assumption():
    result = environment_correction(EnvironmentInput(environment="air", temperature=150.0), m=3)
    assert _named(result.assumptions, "temperature") == []


def test_free_corrosion_temperature_uses_the_dnv_equation_without_assumption():
    result = environment_correction(
        EnvironmentInput(environment="free_corrosion", temperature=150.0)
    )
    assert _named(result.assumptions, "temperature") == []


def test_apply_to_sn_reports_only_the_assumptions_it_uses():
    """Seawater CP, m = 3: the tabulated -0.4 shift replaces the estimate, and
    the 0.9 endurance factor is still applied to the limit (52.63 -> 47.367)."""
    curve = apply_environment_to_sn(
        12.164, 3.0, 52.63, EnvironmentInput(environment="seawater_cp")
    )
    assert curve["log_a"] == pytest.approx(11.764)
    assert curve["endurance_limit"] == pytest.approx(52.63 * 0.9)  # 47.367, unrounded
    assert len(_named(curve["assumptions"], "endurance", "0.9")) == 1
    assert _named(curve["assumptions"], "class-independent") == []


def test_apply_to_sn_without_endurance_limit_drops_the_endurance_assumption():
    curve = apply_environment_to_sn(
        12.164, 3.0, None, EnvironmentInput(environment="seawater_cp")
    )
    assert _named(curve["assumptions"], "endurance") == []


def test_apply_to_sn_in_air_has_no_assumption():
    curve = apply_environment_to_sn(12.164, 3.0, 52.63, EnvironmentInput())
    assert curve["assumptions"] == []


# ----------------------------------------------------------- SCF details
def test_cruciform_scf_is_reported_as_an_assumption():
    """kw = 1 + 0.5 sqrt(25/10 - 1) = 1.6124; the value is unchanged."""
    scf = scf_cruciform_joint(t=25.0, a_weld=10.0, e=0.0)
    assert scf == pytest.approx(1.6124, abs=1e-4)
    assert len(_named(scf.assumptions, "cruciform", "3.1.3")) == 1


def test_fillet_toe_scf_is_reported_as_an_assumption():
    """1 + 0.27 (pi/4)^0.37 (25/1)^0.25 = 1.5521."""
    scf = scf_fillet_weld_toe(t=25.0, theta=45.0, r=1.0)
    assert scf == pytest.approx(1.5521, abs=1e-4)
    assert len(_named(scf.assumptions, "fillet", "IIW")) == 1
    assert _named(scf.assumptions, "0.5 mm") == []


def test_sharp_fillet_toe_radius_is_an_assumption():
    scf = scf_fillet_weld_toe(t=25.0, theta=45.0, r=0.0)
    assert scf == scf_fillet_weld_toe(t=25.0, theta=45.0, r=0.5)
    assert len(_named(scf.assumptions, "0.5 mm")) == 1


def test_groove_scf_is_reported_as_an_assumption():
    """1 + 2 sqrt(5/2) = 4.1623."""
    scf = scf_circumferential_groove(D=50.0, d=40.0, r=2.0)
    assert scf == pytest.approx(4.1623, abs=1e-4)
    assert len(_named(scf.assumptions, "Peterson")) == 1


def test_assumed_scf_still_serialises_as_a_number():
    scf = scf_cruciform_joint(t=25.0, a_weld=10.0)
    assert json.loads(json.dumps({"scf": scf})) == {"scf": 1.6124}
    assert isinstance(scf * 100.0, float)


def test_sourced_scfs_carry_no_assumption():
    assert getattr(scf_butt_weld_misalignment(25.0, 25.0, 3.0), "assumptions", ()) == ()
    assert getattr(scf_shoulder_fillet(50.0, 30.0, 5.0), "assumptions", ()) == ()


def test_connection_result_carries_the_scf_assumptions():
    from digitalmodel.structural.structural_analysis.connection_scf import (
        assess_connection,
        bracket_toe_scf,
    )

    result = assess_connection("bracket toe attachment", 100.0, bracket_toe_scf(20.0))
    assert result.assumptions
    assert _named(result.assumptions, "fillet")


# ------------------------------------------------- no PASS on assumptions
def test_location_resting_on_an_assumption_is_not_a_pass():
    """Main gave PASS at utilisation 0.5 whatever factors produced it."""
    loc = FatigueCheckLocation(
        location_id="J1", utilisation=0.5,
        assumptions=["splash-zone life factor 0.7: source not established"],
    )
    assert loc.pass_fail == "NOT_EVALUATED"


def test_explicit_pass_resting_on_an_assumption_is_refused():
    with pytest.raises(ValueError, match="assumption"):
        FatigueCheckLocation(
            location_id="J1", utilisation=0.5, pass_fail="PASS",
            assumptions=["endurance factor 0.9: source not established"],
        )


def test_fail_with_an_assumption_stays_fail():
    loc = FatigueCheckLocation(location_id="J1", utilisation=1.2, assumptions=["x"])
    assert loc.pass_fail == "FAIL"


def test_report_lists_the_assumptions_and_is_not_a_pass():
    assumption = "splash-zone life factor 0.7: source not established"
    report = generate_report([
        FatigueCheckLocation(location_id="J1", utilisation=0.2),
        FatigueCheckLocation(location_id="J2", utilisation=0.5, assumptions=[assumption]),
    ])
    assert report.summary["overall_status"] == "NOT_EVALUATED"
    text = report_to_markdown(report)
    assert "## Assumptions" in text
    assert f"J2: {assumption}" in text


def test_location_without_assumption_still_passes():
    assert FatigueCheckLocation(location_id="J1", utilisation=0.5).pass_fail == "PASS"


# ------------------------------------------------------ ISO 19902 CP knee
def test_iso19902_cp_knee_jump_prevents_use():
    """T1 with CP: log a1 = 12.48 - 0.2, log a2 = 16.13 - 0.2, knee 1e7.
    Segment 1 at 1e7 cycles: S = 10^((12.28 - 7)/3) = 57.54 MPa.
    Segment 2 at that stress: N = 10^(15.93 - 5 log10 57.54) = 1.349e7.
    Life jumps x1.349 across the switch; the segments meet at 66.83 MPa,
    6.38e6 cycles. In air the same class jumps x0.992 (rounding)."""
    curve = get_catalog().filter(standard="ISO 19902", environment="seawater_cp", curve_class="T1")[0]
    assert (curve.log_a1, curve.log_a2, curve.n_transition) == pytest.approx(
        (12.28, 15.93, 1e7)
    )
    s_knee = 10 ** ((12.28 - 7.0) / 3.0)
    assert s_knee == pytest.approx(57.54, abs=0.01)
    above = 10**curve.log_a1 / curve.switch_stress**curve.m1
    below = 10**curve.log_a2 / curve.switch_stress**curve.m2
    with pytest.raises(UnconfirmedSNCurveError, match="4949"):
        curve.cycles(curve.switch_stress)
    assert above == pytest.approx(1.0e7, rel=1e-3)
    assert below / above == pytest.approx(1.349, abs=1e-3)
    assert "not held" in curve.note
    assert "1.349" in curve.note


@pytest.mark.parametrize("cls", ["T1", "T2", "T3", "T4", "T5", "T6", "T7", "T8"])
def test_every_iso19902_cp_record_states_the_jump(cls):
    with pytest.raises(UnconfirmedSNCurveError, match="4949"):
        get_library_curve(f"ISO19902:{cls}:seawater_cp")
    curve = get_catalog().filter(standard="ISO 19902", environment="seawater_cp", curve_class=cls)[0]
    ratio = 10 ** (curve.log_a2 - 5 * math.log10(curve.switch_stress)) / 10 ** (
        curve.log_a1 - 3 * math.log10(curve.switch_stress)
    )
    assert 1.34 < ratio < 1.38
    assert "not held" in curve.note
