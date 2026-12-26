"""#7149: the warm-start log checks refuse a log of a layout they do not know."""
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.solvers.openfoam.warm_start.checks import evaluate_checkpoint
from .test_warm_start import _write_checkpoint_history

REFERENCE = {"first_cycle_amplitude_pressure": 100.0, "settled_viscous": -100.0}
# Line format observed in the interFoam v2312 log excerpt
# docs/reports/issue-1528-outlet-vent/log.interFoam.baseline_full_height_outlet.excerpt
ALPHA = "Phase-1 volume fraction = {}  Min(alpha.water) = 0  Max(alpha.water) = 1\n"


def _case(tmp_path: Path, log: str | None, iterations=800) -> Path:
    case = tmp_path / "case"
    _write_checkpoint_history(case, [0.0] * iterations, log=False)
    if log is not None:
        (case / "log.interFoam").write_text(log)
    return case


def _check(case, **kw):
    args = {"n_cold": 5000, "n_abort": 1600, "checkpoint": 400, **kw}
    return evaluate_checkpoint(case, REFERENCE, **args)


def test_recognised_log_passes(tmp_path):
    case = _case(tmp_path, "Time = 0.01\n" + ALPHA.format(0.5) * 2)
    assert _check(case).verdict == "OK"


@pytest.mark.parametrize("log", [None, "", "Time = 0.01\nsmoothSolver: Solving for Ux\n",
                                 "Phase-1 volume fraction 0.5\n"])
def test_log_without_alpha_line_is_not_established(tmp_path, log):
    result = _check(_case(tmp_path, log))
    assert (result.verdict, result.reason) == ("ABORT", "log_unrecognised")
    assert any("not established" in item for item in result.details)


def test_malformed_alpha_number_is_unrecognised_not_a_crash(tmp_path):
    case = _case(tmp_path, ALPHA.format(0.5) + ALPHA.format("0.5e"))
    assert _check(case).reason == "log_unrecognised"


@pytest.mark.parametrize("value", ["nan", "inf", "-nan"])
def test_non_finite_volume_fraction_aborts(tmp_path, value):
    case = _case(tmp_path, ALPHA.format(0.5) + ALPHA.format(value))
    assert (_check(case).verdict, _check(case).reason) == ("ABORT", "alpha_not_finite")


def test_unknown_log_before_checkpoint_continues_and_at_checkpoint_aborts(tmp_path):
    before = _check(_case(tmp_path / "a", None, iterations=400))  # last iteration 399
    assert before.verdict == "CONTINUE"
    at = _check(_case(tmp_path / "b", None, iterations=401))  # last iteration 400
    assert at.reason == "log_unrecognised"


@pytest.mark.parametrize(("last", "verdict"), [("0.4975", "OK"), ("0.5025", "OK"),
                                             ("0.49749", "ABORT")])
def test_mass_drift_limit_counts_a_value_on_it_as_on_it(tmp_path, last, verdict):
    # |0.4975 - 0.5| / 0.5 = 0.005 in decimals but 0.0050000000000000044 in floats.
    case = _case(tmp_path, ALPHA.format(0.5) + ALPHA.format(last))
    assert _check(case).verdict == verdict


@pytest.mark.parametrize(("name", "value"), [
    ("n_cold", True), ("n_cold", np.bool_(True)), ("n_cold", float("nan")), ("n_cold", None),
    ("n_cold", 0), ("n_cold", "5000"), ("n_cold", 1 + 0j), ("checkpoint", -400),
    ("checkpoint", np.ma.masked), ("n_abort", -1), ("n_abort", False),
])
def test_bad_limits_are_refused(tmp_path, name, value):
    case = _case(tmp_path, ALPHA.format(0.5))
    with pytest.raises((TypeError, ValueError)):
        _check(case, **{name: value})


@pytest.mark.parametrize("amplitude", [True, float("nan"), 0.0, None, "100"])
def test_bad_reference_amplitude_is_refused(tmp_path, amplitude):
    case = _case(tmp_path, ALPHA.format(0.5))
    with pytest.raises((TypeError, ValueError)):
        evaluate_checkpoint(case, {**REFERENCE, "first_cycle_amplitude_pressure": amplitude},
                            n_cold=5000, n_abort=1600)


def test_numpy_integer_limits_are_accepted(tmp_path):
    case = _case(tmp_path, ALPHA.format(0.5))
    result = _check(case, n_cold=np.int32(5000), n_abort=np.int64(0), checkpoint=np.int32(400))
    assert result.verdict == "OK"


@pytest.mark.parametrize(("viscous", "reason"), [(-72.1, None), (-67.9, None), (-72.2, "viscous_off")])
def test_viscous_limit_counts_a_value_on_it_as_on_it(tmp_path, viscous, reason):
    # |-72.1 + 70| / 70 = 0.03 in decimals but 0.030000000000000325 in floats.
    case = tmp_path / "case"
    _write_checkpoint_history(case, [0.0] * 800, viscous=viscous)
    reference = {**REFERENCE, "settled_viscous": -70.0}
    assert evaluate_checkpoint(case, reference, n_cold=5000, n_abort=1600).reason == reason


def test_check_command_reports_a_text_record_value_in_one_line(tmp_path, capsys):
    from digitalmodel.solvers.openfoam.warm_start.cli import main

    target = tmp_path / "target"
    _write_checkpoint_history(target, [0.0] * 20)
    record = tmp_path / "records"
    record.mkdir()
    (record / "level_r3.yml").write_text(
        "n_cold: 5000\nfirst_cycle_amplitude_pressure: '100'\n"
        "settled_viscous: -100\ncold_settling_iteration: 2000\n")
    rc = main(["check", "--target", str(target), "--mesh-level", "r3",
               "--record", str(record)])
    captured = capsys.readouterr()
    assert rc == 2 and captured.out == ""
    assert captured.err.count("\n") == 1 and "first_cycle_amplitude_pressure" in captured.err
