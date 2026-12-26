"""Independent pinned-beam and onset arithmetic; no source outputs used as oracles."""
import math

import pytest

from digitalmodel.code_sensitivity import code_sensitivity
from digitalmodel.code_sensitivity.viv import C205, F105


CASE = dict(direction="cross_flow", od_m=0.5, wt_m=0.05, span_length_m=20.0,
            e_modulus_pa=200e9, steel_density_kgm3=7800.0, content_density_kgm3=1000.0,
            water_density_kgm3=1000.0, current_velocity_ms=3.5, seabed_gap_m=0.5,
            structural_damping=0.015, gamma_on_IL=1.1, gamma_on_CF=1.2, gamma_k=1.15)


@pytest.mark.parametrize("direction", ["in_line", "cross_flow"])
def test_hand_worked_span(direction):
    # D=.5, d=.4: I=pi(.0625-.0256)/64 = .001811324514335365 m4.
    # m=pi/4[7800*.09+1000*.16+1000*.25]=278*pi=873.362757698 kg/m.
    # Ca=1 at e/D=1: F105 (2006) 6.9.1. Pinned beam f=pi/(2L²)*sqrt(EI/m).
    # F105 implementation retains C1=9.87 (Table 6-1), rather than exact pi².
    # f=2.529257747303 Hz; exact beam=2.529156372267 Hz (0.004% difference).
    # m*=4.448; Ks=pi²*4.448*.015=.658500005641 (C205 2010 9.1.8).
    # Ksd=Ks/1.15=.572608700557; F105 IL=(.6+Ksd)/1.1=1.066007909597.
    # F105 CF=3/1.2=2.5; C205-based IL=1, CF=3. U/(fD)=2.767610381925.
    result = code_sensitivity("viv_screening", {**CASE, "direction": direction}, F105)
    f105, c205 = result["codes"]
    s = f105["steps"]
    assert s["effective mass"]["value"] == pytest.approx(873.362757698)
    assert s["bending stiffness"]["value"] == pytest.approx(362264902.867073)
    assert s["natural frequency"]["value"] == pytest.approx(2.529257747303)
    assert s["characteristic stability parameter"]["value"] == pytest.approx(.658500005641)
    assert s["design stability parameter"]["value"] == pytest.approx(.572608700557)
    assert s["reduced velocity"]["value"] == pytest.approx(2.767610381925)
    threshold = 2.5 if direction == "cross_flow" else 1.066007909597
    other = 3 if direction == "cross_flow" else 1
    assert s["onset Vr"]["value"] == pytest.approx(threshold)
    assert s["onset current"]["value"] == pytest.approx(threshold * 2.529257747303 * .5)
    assert f105["value"] == pytest.approx(2.767610381925 / threshold)
    assert c205["value"] == pytest.approx(2.767610381925 / other)
    assert c205["ratio_to_chosen"] == pytest.approx(threshold / other)
    assert f105["verdict"] is False
    assert c205["verdict"] is (direction == "cross_flow")
    assert result["verdict_changes"] is (direction == "cross_flow")
    reverse = code_sensitivity("viv_screening", {**CASE, "direction": direction}, C205)
    assert reverse["codes"][0]["ratio_to_chosen"] == pytest.approx(other / threshold)


@pytest.mark.parametrize("damping,expected", [(0.0, 1/1.1), (.015, 1.066007909597), (.1, 2.2/1.1)])
def test_stability_branches(damping, expected):
    r = code_sensitivity("viv_screening", {**CASE, "direction": "in_line", "structural_damping": damping}, F105)
    assert r["codes"][0]["steps"]["onset Vr"]["value"] == pytest.approx(expected)


def test_proximity_and_unfactored_comparison():
    r = code_sensitivity("viv_screening", {**CASE, "seabed_gap_m": .1}, F105)
    # e/D=.2: psi=.85, onset=3*.85/1.2=2.125; added mass rises in both rows.
    assert r["codes"][0]["steps"]["onset Vr"]["value"] == pytest.approx(2.125)
    assert r["codes"][0]["steps"]["effective mass"] == r["codes"][1]["steps"]["effective mass"]
    r = code_sensitivity("viv_screening", {**CASE, "gamma_on_CF": 1., "gamma_k": 1.}, C205)
    assert r["spread_ratio"] == pytest.approx(1.)


@pytest.mark.parametrize("code", [F105, C205])
def test_onset_boundary_and_no_high_velocity_recovery(code):
    baseline = code_sensitivity("viv_screening", CASE, code)
    onset = next(r for r in baseline["codes"] if r["code"] == code)["steps"]["onset current"]["value"]
    for multiplier, expected in [(0., True), (.999, True), (1., False), (1.001, False), (100., False)]:
        r = code_sensitivity("viv_screening", {**CASE, "current_velocity_ms": onset * multiplier}, code)
        row = next(r for r in r["codes"] if r["code"] == code)
        assert row["verdict"] is expected


@pytest.mark.parametrize("key,value", [("direction", "axial"), ("wt_m", .25), ("od_m", 0),
    ("span_length_m", -1), ("structural_damping", -.1), ("gamma_k", 0),
    ("current_velocity_ms", math.nan), ("current_velocity_ms", True)])
def test_invalid_inputs(key, value):
    with pytest.raises(ValueError):
        code_sensitivity("viv_screening", {**CASE, key: value}, F105)


def test_missing_and_unknown_inputs():
    with pytest.raises(ValueError, match="missing inputs"):
        code_sensitivity("viv_screening", {}, F105)
    with pytest.raises(ValueError, match="unknown inputs"):
        code_sensitivity("viv_screening", {**CASE, "wave_velocity_ms": 1.}, F105)


def test_report_preserves_scope_and_values():
    from digitalmodel.code_sensitivity.report import render_report
    result = code_sensitivity("viv_screening", CASE, F105)
    html = render_report(result)
    assert "IL onset 1.0: Sec. 9.6.3.2, p. 94 (steady current)" in html
    assert "no recovery above the finite lock-in band" in html
    assert "Shear7" in html
    assert "coverage not established" in html


@pytest.mark.parametrize("damping", [1., 1.5])
def test_oscillatory_damping_fraction(damping):
    with pytest.raises(ValueError, match="fraction"):
        code_sensitivity("viv_screening", dict(CASE, structural_damping=damping), F105)


def test_c205_inline_stability_cutoff():
    case = dict(CASE, direction="in_line", current_velocity_ms=2., structural_damping=.05)
    f105, c205 = code_sensitivity("viv_screening", case, F105)["codes"]
    assert f105["steps"]["characteristic stability parameter"]["value"] == pytest.approx(2.195)
    assert not c205["available"] and "1.8" in c205["reason"]
