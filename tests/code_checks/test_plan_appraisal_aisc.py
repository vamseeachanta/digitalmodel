"""AISC 360-22 W-shape checks through the plan-appraisal runner (#5945).

Comparator class: closed-form. The W14x90 strengths were worked by hand in
``tests/structural/test_aisc_360_w_shape.py`` (Fy 50 ksi, Lc = Lb = 240 in,
Cb 1, LRFD): phi Pn = 876.119765 kip (E3-2) and phi Mn = 0.9 x 7179.969804 =
6461.972824 kip-in (F2-2).
"""

import copy

import pytest

from digitalmodel.code_checks.plan_appraisal import run_appraisal
from digitalmodel.code_checks.plan_appraisal_report import appraisal_markdown

SHAPE = dict(d=14.0, bf=14.520, tf=0.710, tw=0.440, k_des=1.310, A=26.5,
             Ix=999.0, Iy=362.0, Sx=143.0, Zx=157.0, J=4.06, Cw=16000.0)  # fmt: skip
MEMBER = {"shape": SHAPE, "Fy": 50.0, "Lcx": 240.0, "Lcy": 240.0, "Lcz": 240.0,
          "Lb": 240.0}  # fmt: skip
PC = 876.119765
MCX = 0.9 * 7179.969804


def packet(member=None, **case):
    base = {"name": "beam-column", "Pr": 400.0, "Mrx": 3000.0}
    return {"code": "AISC-360-22", "member": {**MEMBER, **(member or {})},
            "load_cases": [{**base, **case}]}  # fmt: skip


def rows(result):
    return {r["check"]: r for r in result["checks"]}


def test_hand_worked_beam_column():
    result = run_appraisal(packet())
    by = rows(result)
    assert set(by) == {"compression", "flexure_x", "combined"}
    assert by["compression"]["capacity"] == pytest.approx(PC, rel=1e-6)
    assert by["flexure_x"]["capacity"] == pytest.approx(MCX, rel=1e-6)
    # Pr/Pc = 0.456559 >= 0.2, so H1-1a: 0.456559 + 8/9 x 0.464255.
    expected = 400.0 / PC + 8.0 / 9.0 * 3000.0 / MCX
    assert by["combined"]["utilization"] == pytest.approx(expected, rel=1e-6)
    assert "H1-1a" in by["combined"]["reference"]
    assert result["governing"]["check"] == "combined"
    assert result["passes"] is True
    # Tension, shear and second-order effects are not run: no code pass.
    assert result["code_pass"] is None
    assert result["calculation_basis"]["clauses_verified"] is False
    assert "not assessed" in appraisal_markdown(result)


def test_small_axial_uses_h1_1b_and_fail_is_a_code_fail():
    result = run_appraisal(packet(Pr=50.0, Mrx=7000.0))
    combined = rows(result)["combined"]
    assert "H1-1b" in combined["reference"]
    assert combined["utilization"] == pytest.approx(50.0 / PC / 2 + 7000.0 / MCX)
    assert result["passes"] is False
    assert result["code_pass"] is False


def test_submitted_ratios_are_compared():
    good = 400.0 / PC
    result = run_appraisal(packet(submitted={"compression": good, "flexure_x": 0.40}))
    by = rows(result)
    assert by["compression"]["discrepancy"] is False
    assert by["flexure_x"]["discrepancy"] is True
    assert result["discrepancies"] == 1
    assert result["submission_agrees"] is False


def test_weak_axis_needs_zy_sy():
    with pytest.raises(ValueError, match="Zy"):
        run_appraisal(packet(Mry=100.0))
    shape = {**SHAPE, "Zy": 75.0, "Sy": 49.9}  # illustrative, not catalogue values
    result = run_appraisal(packet(member={"shape": shape}, Mry=100.0))
    assert "flexure_y" in rows(result)


def test_asd_method():
    result = run_appraisal(packet(member={"method": "ASD"}))
    assert rows(result)["compression"]["capacity"] == pytest.approx(
        973.466406 / 1.67, rel=1e-6
    )


@pytest.mark.parametrize(
    "mutate",
    [
        lambda p: p["member"].pop("Lb"),
        lambda p: p["member"]["shape"].pop("J"),
        lambda p: p["member"].update(method="WSD"),
        lambda p: p["member"].update(unknown=1),
        lambda p: p["load_cases"][0].update(Pr=-1.0),
        lambda p: p["load_cases"][0].update(submitted={"shear": 0.5}),
        lambda p: p["load_cases"][0].update(submitted={"flexure_y": 0.5}),
        lambda p: p.update(load_cases=[]),
        lambda p: p["member"].update(Fy=True),
    ],
)
def test_refuses_bad_packets(mutate):
    bad = copy.deepcopy(packet())
    mutate(bad)
    with pytest.raises((ValueError, TypeError)):
        run_appraisal(bad)


def test_both_routes_use_h1_1a_at_decimal_boundary(monkeypatch):
    # Isolate dispatch and H1 from the W-shape strength calculations.
    from digitalmodel.code_checks import plan_appraisal_aisc as w_shape

    def fixed_strength(*args, **kwargs):
        return dict(
            available=1.5, reference="", warnings=[], Lcz=MEMBER["Lcz"], governing_mode="test"
        )

    def fixed_moment(*args, **kwargs):
        return dict(available=1.0, reference="", warnings=[], governing_limit_state="test")

    monkeypatch.setattr(w_shape, "compression_strength", fixed_strength)
    monkeypatch.setattr(w_shape, "strong_axis_flexure", fixed_moment)
    case = {"Pr": 0.3, "Mrx": 0.5}
    submitted = {"code": "AISC-360", "load_cases": [{**case, "Pc": 1.5, "Mcx": 1.0}]}
    for request in (submitted, packet(**case)):
        combined = rows(run_appraisal(request))["combined"]
        # 0.3 / 1.5 + (8/9)(0.5 / 1) = 1/5 + 4/9 = 29/45.
        assert combined["utilization"] == pytest.approx(29 / 45, rel=1e-12)
        assert "Eq. H1-1a" in combined["reference"]


@pytest.mark.parametrize("member", [{"Lcz": None}, {"shape": {**SHAPE, "Zy": None, "Sy": None}}])
def test_optional_member_numbers_must_be_omitted_or_positive(member):
    with pytest.raises((TypeError, ValueError)):
        run_appraisal(packet(member=member))
