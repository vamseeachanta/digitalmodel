"""Closed-form weir and hydraulic-jump references for #5619.

Comparator classes: the Belanger depth is checked against the momentum
function and the specific energy (``conservation``), not against its own
formula; the weir value is a hand calculation of the Rehbock form
(``closed-form``, with the source locator recorded as not verified).
"""

import math

import pytest

from digitalmodel.solvers.openfoam.validation import free_surface_closed_form as fs


# --- Belanger --------------------------------------------------------------


def test_belanger_ratio_at_froude_three_hand_value():
    # (sqrt(1 + 8*9) - 1)/2 = (sqrt(73) - 1)/2 = 3.772002 (hand calculation)
    assert fs.belanger_depth_ratio(3.0) == pytest.approx(3.772002, abs=1e-6)


@pytest.mark.parametrize("q,y1", [(1.0, 0.2), (0.05, 0.01), (3.0, 0.4)])
def test_sequent_depth_conserves_the_momentum_function(q, y1):
    y2 = fs.belanger_sequent_depth(q, y1)
    assert y2 > y1
    assert fs.momentum_function(q, y2) == pytest.approx(fs.momentum_function(q, y1), rel=1e-12)
    # The depth after the jump is subcritical.
    assert fs.froude_number(q, y2) < 1.0


def test_head_loss_matches_specific_energy_difference():
    q, y1 = 1.0, 0.2
    y2 = fs.belanger_sequent_depth(q, y1)

    def energy(y):
        return y + q * q / (2 * fs.GRAVITY * y * y)

    assert fs.jump_head_loss(y1, y2) == pytest.approx(energy(y1) - energy(y2), rel=1e-10)


def test_subcritical_inflow_has_no_jump():
    with pytest.raises(ValueError, match="Fr1 > 1"):
        fs.belanger_depth_ratio(0.8)
    with pytest.raises(ValueError):
        fs.belanger_depth_ratio(float("nan"))


def test_compare_jump_verdicts():
    q, y1 = 1.0, 0.2
    ref = fs.belanger_sequent_depth(q, y1)
    assert fs.compare_jump(q, y1, ref * 1.015).verdict == fs.PASS
    miss = fs.compare_jump(q, y1, ref * 1.025)
    assert miss.verdict == fs.FAIL and miss.deviation == pytest.approx(0.025)
    absent = fs.compare_jump(q, y1, None)
    assert absent.verdict == fs.NOT_EVALUATED and absent.deviation is None


# --- Rehbock weir ----------------------------------------------------------


def test_rehbock_hand_value():
    # H = 0.1 m, P = 0.5 m: Cd = 0.611 + 0.08*0.2 = 0.627;
    # q = (2/3)*0.627*sqrt(2*9.81)*0.1**1.5 = 0.058550 m^2/s (hand calculation)
    assert fs.rehbock_discharge_coefficient(0.1, 0.5) == pytest.approx(0.627)
    assert fs.weir_discharge_per_width(0.1, 0.5) == pytest.approx(0.058550, abs=1e-6)


def test_weir_discharge_scales_with_head_to_three_halves_at_fixed_cd():
    # With the H/P term removed (P very large) Q ~ H**1.5.
    p = 1e9
    ratio = fs.weir_discharge_per_width(0.2, p) / fs.weir_discharge_per_width(0.1, p)
    assert ratio == pytest.approx(2 ** 1.5, rel=1e-9)


def _rehbock(heads, p, factor=1.0):
    return [fs.weir_discharge_per_width(h, p) * factor for h in heads]


def test_compare_weir_pass_fail_and_short_sweep():
    p, heads = 0.5, [0.05, 0.1, 0.15, 0.2]
    ok = fs.compare_weir(heads, _rehbock(heads, p, 1.02), p)
    assert ok.verdict == fs.PASS
    assert ok.locator_verified is False  # reported on every comparison
    solved = _rehbock(heads, p)
    solved[2] *= 1.04
    bad = fs.compare_weir(heads, solved, p)
    assert bad.verdict == fs.FAIL and "0.15" in bad.reason
    short = fs.compare_weir(heads[:3], _rehbock(heads[:3], p), p)
    assert short.verdict == fs.NOT_EVALUATED


def test_compare_weir_rejects_bad_input():
    with pytest.raises(ValueError):
        fs.compare_weir([0.1, 0.1, 0.2, 0.3], [0.05] * 4, 0.5)
    with pytest.raises(ValueError):
        fs.compare_weir([0.1, 0.2], [0.05], 0.5)
    with pytest.raises(ValueError):
        fs.compare_weir([0.1, 0.2, 0.3, 0.4], [0.05, -1.0, 0.1, 0.2], 0.5)


# --- limits fixed before the run -------------------------------------------


def test_pass_limits_are_the_pre_run_values():
    assert fs.WEIR_DISCHARGE_TOLERANCE == 0.03
    assert fs.JUMP_DEPTH_TOLERANCE == 0.02
    assert fs.MIN_WEIR_HEADS == 4


# --- mesh study ------------------------------------------------------------


def test_mesh_study_reports_gci_and_toe_shift():
    # Second-order convergence onto 1.0: f = 1 + h**2.
    h = [0.01, 0.02, 0.04]
    out = fs.mesh_study(h, [1 + x * x for x in h], toe_positions=[2.00, 2.03, 2.10])
    assert out["gci_status"] == "evaluated"
    assert out["gci"]["p"] == pytest.approx(2.0, rel=1e-6)
    assert out["gci"]["f_ext"] == pytest.approx(1.0, abs=1e-9)
    assert out["toe_shift_fine_medium"] == pytest.approx(0.03)
    assert out["toe_shift_medium_coarse"] == pytest.approx(0.07)


def test_mesh_study_keeps_a_failed_gci_as_not_evaluated():
    out = fs.mesh_study([0.01, 0.02, 0.04], [1.0, 1.0, 1.1])
    assert out["gci_status"] == fs.NOT_EVALUATED and out["gci"] is None
    assert out["gci_reason"]
    with pytest.raises(ValueError):
        fs.mesh_study([0.01, 0.02, 0.04], [1.0, 1.1, 1.3], toe_positions=[1.0, math.nan, 1.0])


# --- shared relative_error operator (#8266) --------------------------------

SHARED_IMPORT = "digitalmodel.infrastructure.analysis_criteria"


def _criterion_rule(record):
    rule = record["criterion"]
    return rule["operator"], rule["comparator"], rule["response_unit"], rule["limit"]


def test_jump_verdict_comes_from_the_shared_relative_error_operator():
    q, y1 = 1.0, 0.2
    ref = fs.belanger_sequent_depth(q, y1)
    ok = fs.compare_jump(q, y1, ref * 1.015)
    assert ok.criterion["status"] == "PASS" and ok.verdict == fs.PASS
    assert _criterion_rule(ok.criterion) == (
        "relative_error", "<=", "m", {"value": "0.02", "unit": "1"})
    assert ok.to_dict()["criterion"] == ok.criterion
    miss = fs.compare_jump(q, y1, ref * 1.025)
    assert miss.criterion["status"] == "FAIL" and miss.verdict == fs.FAIL
    # The signed local deviation is still reported beside the shared record.
    assert miss.deviation == pytest.approx(0.025)
    absent = fs.compare_jump(q, y1, None)
    assert absent.verdict == fs.NOT_EVALUATED
    assert absent.criterion["status"] == "NOT_EVALUATED"
    assert absent.criterion["reason"] == "Missing evidence"


def test_jump_caller_tolerance_is_the_recorded_limit():
    q, y1 = 1.0, 0.2
    ref = fs.belanger_sequent_depth(q, y1)
    out = fs.compare_jump(q, y1, ref * 1.04, tolerance=0.05)
    assert out.verdict == fs.PASS
    assert out.criterion["criterion"]["limit"] == {"value": "0.05", "unit": "1"}


def test_weir_point_verdicts_come_from_the_shared_relative_error_operator():
    p, heads = 0.5, [0.05, 0.1, 0.15, 0.2]
    solved = _rehbock(heads, p, 1.02)
    solved[2] = fs.weir_discharge_per_width(0.15, p) * 0.96
    out = fs.compare_weir(heads, solved, p)
    statuses = [pt.criterion["status"] for pt in out.points]
    assert statuses == ["PASS", "PASS", "FAIL", "PASS"]
    assert [pt.verdict for pt in out.points] == [fs.PASS, fs.PASS, fs.FAIL, fs.PASS]
    for pt in out.points:
        assert _criterion_rule(pt.criterion) == (
            "relative_error", "<=", "m^2/s", {"value": "0.03", "unit": "1"})
    assert out.to_dict()["points"][2]["criterion"]["status"] == "FAIL"


def test_coverage_register_lists_the_module_as_shared_operator():
    import yaml
    from pathlib import Path

    root = Path(__file__).resolve().parents[3]
    module = "src/digitalmodel/solvers/openfoam/validation/free_surface_closed_form.py"
    register = yaml.safe_load(
        (root / "docs/standards/analysis-criteria-operator-coverage.yml").read_text(encoding="utf-8"))
    row = {r["module"]: r for r in register["rows"]}[module]
    assert row["class"] == "shared-operator", row
    text = (root / module).read_text(encoding="utf-8")
    assert SHARED_IMPORT in text
    assert ".evaluate(" in text.splitlines()[row["line"] - 1]
