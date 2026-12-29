"""Tests for the VoF phase-volume conservation gate (#2041).

The start and end fractions in the two run-shaped fixtures are the values
recorded in the #2041 correction comment (first and last log lines of a
``waveVelocity``/shallowWaterAbsorption outlet run and an
``outletPhaseMeanVelocity`` outlet run). The intermediate steps are
synthetic.
"""

from __future__ import annotations

import json

import pytest

from digitalmodel.solvers.openfoam.phase_volume_gate import (
    FAIL,
    NOT_EVALUATED,
    PASS,
    PhaseVolumeLogError,
    check_log,
    evaluate_phase_volume,
    main,
    parse_phase_volume_history,
)


def _log(fractions, *, times=None, label="Phase-1", field="alpha.water", correctors=1):
    times = times if times is not None else list(range(1, len(fractions) + 1))
    lines = ["Starting time loop", ""]
    for t, f in zip(times, fractions):
        lines += ["Courant Number mean: 0.01 max: 0.4", "deltaT = 1", f"Time = {t}", ""]
        for k in range(correctors):
            # Earlier correctors print a deliberately different value: the
            # gate must keep the last print of the step.
            value = f if k == correctors - 1 else f * 2
            lines.append(
                f"{label} volume fraction = {value}  Min({field}) = 0  Max({field}) = 1"
            )
        lines += ["ExecutionTime = 1 s  ClockTime = 1 s", ""]
    lines.append("End")
    return "\n".join(lines) + "\n"


FLOODING = [0.813428, 0.83, 0.86, 0.88, 0.89796]
HELD = [0.813729, 0.813731, 0.813735, 0.813738]


def test_parse_keeps_last_print_per_step():
    samples, label, field = parse_phase_volume_history(_log(HELD, correctors=3))
    assert [s.fraction for s in samples] == HELD
    assert [s.time for s in samples] == [1.0, 2.0, 3.0, 4.0]
    assert label == "Phase-1" and field == "alpha.water"
    assert samples[0].alpha_min == 0.0 and samples[0].alpha_max == 1.0


def test_flooding_outlet_fails():
    samples, label, field = parse_phase_volume_history(_log(FLOODING))
    res = evaluate_phase_volume(samples, 0.1, label=label, field=field)
    assert res.status == FAIL
    assert res.max_drift_pct == pytest.approx((0.89796 - 0.813428) / 0.813428 * 100)
    assert res.max_drift_pct == pytest.approx(10.39, abs=0.01)
    assert res.max_drift_time == 5.0
    assert res.final_drift_pct == res.max_drift_pct


def test_held_outlet_passes():
    samples, _, _ = parse_phase_volume_history(_log(HELD))
    res = evaluate_phase_volume(samples, 0.1)
    assert res.status == PASS
    assert res.final_drift_pct == pytest.approx((0.813738 - 0.813729) / 0.813729 * 100)
    assert res.max_drift_pct < 0.002


def test_max_drift_not_only_final_value():
    # A transient excursion that recovers still fails: the gate uses the max.
    samples, _, _ = parse_phase_volume_history(_log([0.5, 0.6, 0.5]))
    res = evaluate_phase_volume(samples, 1.0)
    assert res.status == FAIL
    assert res.final_drift_pct == 0.0
    assert res.max_drift_time == 2.0


def test_start_time_sets_reference_and_window():
    samples, _, _ = parse_phase_volume_history(_log([0.5, 0.6, 0.6, 0.6006]))
    assert evaluate_phase_volume(samples, 1.0).status == FAIL
    res = evaluate_phase_volume(samples, 1.0, start_time=2)
    assert res.status == PASS
    assert res.reference_time == 2.0 and res.n_steps == 3


@pytest.mark.parametrize("fractions", [[], [0.5]])
def test_too_few_steps_is_not_evaluated(fractions):
    samples, _, _ = parse_phase_volume_history(_log(fractions))
    res = evaluate_phase_volume(samples, 0.1)
    assert res.status == NOT_EVALUATED
    assert res.max_drift_pct is None


def test_no_phase_prints_is_not_evaluated():
    text = "Time = 1\nExecutionTime = 1 s\nTime = 2\nEnd\n"
    samples, label, _ = parse_phase_volume_history(text)
    assert samples == [] and label is None
    assert evaluate_phase_volume(samples, 0.1).status == NOT_EVALUATED


def test_zero_reference_is_not_evaluated():
    samples, _, _ = parse_phase_volume_history(_log([0.0, 0.1]))
    assert evaluate_phase_volume(samples, 0.1).status == NOT_EVALUATED


@pytest.mark.parametrize("tol", [0, -1, float("nan"), float("inf"), "x", None])
def test_tolerance_must_be_positive_finite(tol):
    samples, _, _ = parse_phase_volume_history(_log(HELD))
    with pytest.raises(ValueError):
        evaluate_phase_volume(samples, tol)


def test_non_increasing_time_raises():
    text = _log([0.5, 0.5], times=[1, 2]) + _log([0.5], times=[2])
    with pytest.raises(PhaseVolumeLogError, match="does not increase"):
        parse_phase_volume_history(text)


def test_non_finite_fraction_raises():
    with pytest.raises(PhaseVolumeLogError, match="non-finite"):
        parse_phase_volume_history(_log([0.5, "nan"]))


def test_label_change_raises():
    text = _log([0.5]) + _log([0.5], times=[2], label="alpha.oil")
    with pytest.raises(PhaseVolumeLogError, match="label changed"):
        parse_phase_volume_history(text)


def test_field_name_label_and_no_minmax():
    text = "Time = 0.1\nalpha.water volume fraction = 0.25\nTime = 0.2\nalpha.water volume fraction = 0.25\n"
    samples, label, field = parse_phase_volume_history(text)
    assert label == "alpha.water" and field is None
    assert samples[0].alpha_min is None
    assert evaluate_phase_volume(samples, 0.1).alpha_min is None


def test_prints_before_first_time_are_ignored():
    text = (
        "Phase-1 volume fraction = 0.9  Min(alpha.water) = 0  Max(alpha.water) = 1\n"
        + _log(HELD)
    )
    samples, _, _ = parse_phase_volume_history(text)
    assert samples[0].fraction == HELD[0]


def test_check_log_and_cli(tmp_path, capsys):
    log = tmp_path / "log.interFoam"
    log.write_text(_log(FLOODING), encoding="utf-8")
    assert check_log(log, 0.1).status == FAIL
    out = tmp_path / "gate.json"
    assert main([str(log), "--tolerance-pct", "0.1", "--json", str(out)]) == 1
    assert json.loads(out.read_text())["status"] == FAIL
    assert "FAIL" in capsys.readouterr().out
    log.write_text(_log(HELD), encoding="utf-8")
    assert main([str(log), "--tolerance-pct", "0.1"]) == 0
    log.write_text("Time = 1\n", encoding="utf-8")
    assert main([str(log), "--tolerance-pct", "0.1"]) == 2
    assert main([str(tmp_path / "missing"), "--tolerance-pct", "0.1"]) == 2


def test_cli_requires_tolerance(tmp_path):
    with pytest.raises(SystemExit):
        main([str(tmp_path / "log")])


# --- shared relative_error operator (#8981) ---------------------------------


def test_drift_uses_shared_relative_error_record():
    samples, label, field = parse_phase_volume_history(_log(FLOODING))
    res = evaluate_phase_volume(samples, 0.1, label=label, field=field)
    rec = res.criterion
    assert rec["criterion"]["operator"] == "relative_error"
    assert rec["criterion"]["comparator"] == "<="
    assert rec["criterion"]["response_unit"] == "1"
    assert rec["criterion"]["limit"] == {"value": "1/1000", "unit": "1"}
    assert rec["criterion"]["source"]
    assert rec["status"] == FAIL == res.status
    # Exact metric on the printed decimals: (0.89796 - 0.813428) / 0.813428.
    assert rec["value"] == {"value": "0.89796", "unit": "1"}
    assert rec["reference"] == {"value": "0.813428", "unit": "1"}
    assert (rec["metric"]["numerator"], rec["metric"]["denominator"]) == ("3019", "29051")


def test_pass_is_inclusive_at_the_written_tolerance():
    # Drift is exactly 0.1 % on the written decimals. Binary float division
    # gives 0.09999999999998899 % for 1.0 -> 1.001 and 0.10000000000000486 %
    # for 0.7 -> 0.7007; the second failed the former local float check. The
    # exact operator decides the boundary as written: both pass (inclusive).
    samples, _, _ = parse_phase_volume_history(_log([1.0, 1.001]))
    res = evaluate_phase_volume(samples, 0.1)
    assert res.status == PASS
    assert res.max_drift_pct == pytest.approx(0.1)
    samples, _, _ = parse_phase_volume_history(_log([0.7, 0.7007]))
    res = evaluate_phase_volume(samples, 0.1)
    assert res.status == PASS
    samples, _, _ = parse_phase_volume_history(_log([0.7, 0.70071]))
    assert evaluate_phase_volume(samples, 0.1).status == FAIL


def test_tolerance_source_is_recorded_and_required(tmp_path):
    samples, _, _ = parse_phase_volume_history(_log(HELD))
    res = evaluate_phase_volume(samples, 0.1, tolerance_source="case-class table, row 3")
    assert res.criterion["criterion"]["source"] == "case-class table, row 3"
    with pytest.raises(ValueError):
        evaluate_phase_volume(samples, 0.1, tolerance_source="  ")
    with pytest.raises(ValueError):
        evaluate_phase_volume(samples, 0.1, tolerance_source=None)
    log = tmp_path / "log.interFoam"
    log.write_text(_log(HELD), encoding="utf-8")
    out = tmp_path / "out.json"
    rc = main([str(log), "--tolerance-pct", "0.1", "--tolerance-source", "run note 7",
               "--json", str(out)])
    assert rc == 0
    assert json.loads(out.read_text())["criterion"]["criterion"]["source"] == "run note 7"


def test_not_evaluated_results_carry_no_criterion_record():
    samples, _, _ = parse_phase_volume_history(_log([0.0, 0.1]))
    res = evaluate_phase_volume(samples, 0.1)
    assert res.status == NOT_EVALUATED and res.criterion is None
