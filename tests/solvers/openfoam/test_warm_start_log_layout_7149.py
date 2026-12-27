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


@pytest.mark.parametrize("version", ["2406", "2412", "2606"])
def test_matching_layout_is_independent_of_version(tmp_path, version):
    header = f"| Version: {version} |\nBuild  : OPENFOAM={version} version={version}\nExec   : interFoam\n"
    assert _check(_case(tmp_path, header + ALPHA.format(0.5) * 2)).verdict == "OK"


def test_completed_v2312_run_allows_local_overshoot(tmp_path):
    path = (Path(__file__).resolve().parents[3] / "docs/reports/issue-1959-solver-start"
            / "log.interFoam.fixed")
    # Max(alpha.water) reaches 1.00155 without a bounding warning.
    # The volume fraction changes by (0.50012 - 0.5) / 0.5 = 0.024%.
    assert _check(_case(tmp_path, path.read_text())).verdict == "OK"


def test_local_extrema_are_not_bounding_warnings(tmp_path):
    line = ALPHA.format(0.5).replace("= 0  Max", "= -0.002  Max").replace("= 1\n", "= 1.002\n")
    assert _check(_case(tmp_path, line * 2)).verdict == "OK"


def test_v2312_excerpt_endpoint_drift(tmp_path):
    excerpt = (Path(__file__).resolve().parents[3] / "docs/reports/issue-1528-outlet-vent"
               / "log.interFoam.baseline_full_height_outlet.excerpt")
    # Omit the archive summary, which mentions fatal errors even at zero.
    log = "\n".join(line for line in excerpt.read_text().splitlines()
                    if not line.startswith("###"))
    # |0.0941843 - 0.5| / 0.5 = 81.16314%, above the warm-start limit.
    assert _check(_case(tmp_path, log)).reason == "mass_drift"


@pytest.mark.parametrize(("line", "reason"), [
    (ALPHA.format("0.5_0"), "log_unrecognised"),
    (ALPHA.format(0.5).replace("= 0  Max", "= bad  Max"), "log_unrecognised"),
    (ALPHA.format(0.5).replace("= 1\n", "= nan\n"), "alpha_not_finite"),
    (ALPHA.format(-1), "bounding"),
    (ALPHA.format(-0.0001).replace("= 0  Max", "= -0.0002  Max"), "bounding"),
    (ALPHA.format(1.0001).replace("= 1\n", "= 1.0002\n"), "bounding"),
    (ALPHA.format("1e300"), "bounding"),
    ("bounding alpha.water, min: 0 max: 0.1 average: 0.5\n", "log_unrecognised"),
    ("bounding alpha.water, min: -0.0011 max: 1 average: 0.5\n", "bounding"),
    ("bounding alpha.water, min: -0.0001 max: 1.002 average: 0.5\n", "bounding"),
    ("bounding alpha.water, min: bad max: 1\n", "log_unrecognised"),
    ("Exec   : otherFoam\n", "log_unrecognised"),
])
def test_unknown_or_invalid_alpha_data_cannot_pass(tmp_path, line, reason):
    case = _case(tmp_path, ALPHA.format(0.5) + line + ALPHA.format(0.5))
    result = _check(case)
    assert (result.verdict, result.reason) == ("ABORT", reason)


def test_bounding_limits_are_inclusive(tmp_path):
    bounds = "bounding alpha.water, min: -1e-3 max: 1.001 average: 0.5\n"
    assert _check(_case(tmp_path, bounds + ALPHA.format(0.5) * 2)).verdict == "OK"


def test_old_log_cannot_supply_missing_current_evidence(tmp_path):
    case = _case(tmp_path, "Time = 0.01\n")
    (case / "log.interFoam.old").write_text(ALPHA.format(0.5) * 2)
    assert _check(case).reason == "log_unrecognised"


def test_rotated_fatal_error_does_not_abort_current_run(tmp_path):
    case = _case(tmp_path, ALPHA.format(0.5) * 2)
    (case / "log.interFoam.old").write_text("FOAM FATAL ERROR")
    assert _check(case).verdict == "OK"
    (case / "log.interFoam").write_text("FOAM FATAL ERROR")
    assert _check(case).reason == "fatal"


def test_rotated_log_alone_cannot_establish_current_drift(tmp_path):
    case = _case(tmp_path, None)
    (case / "log.interFoam.old").write_text(ALPHA.format(0.5) * 2)
    assert _check(case).reason == "log_unrecognised"


@pytest.mark.parametrize(("first", "last", "reason"), [
    ("0", "0", "log_unrecognised"),  # relative drift is undefined
    ("1e-16", "2e-16", "mass_drift"),  # 100% drift
])
def test_relative_drift_needs_the_actual_initial_volume(tmp_path, first, last, reason):
    case = _case(tmp_path, ALPHA.format(first) + ALPHA.format(last))
    assert _check(case).reason == reason


def test_single_sample_cannot_establish_endpoint_drift(tmp_path):
    assert _check(_case(tmp_path, ALPHA.format(0.5))).verdict == "ABORT"


def test_power_gate_cannot_pass_before_pressure_and_viscous_checks(tmp_path):
    case = _case(tmp_path, ALPHA.format(0.5) * 2)
    assert _check(case, checkpoint=800).verdict == "CONTINUE"
    assert _check(case, checkpoint=799).verdict == "OK"


def test_unknown_log_does_not_disable_cold_cap(tmp_path):
    case = _case(tmp_path, None)
    assert _check(case, checkpoint=800, n_cold=799).reason == "cap"


def test_empty_force_file_is_an_input_error(tmp_path):
    case = _case(tmp_path, ALPHA.format(0.5) * 2, iterations=0)
    with pytest.raises(ValueError, match="force"):
        _check(case)


@pytest.mark.parametrize("time", ["nan", "inf", "-1"])
def test_bad_force_time_cannot_certify_convergence(tmp_path, time):
    case = _case(tmp_path, ALPHA.format(0.5) * 2)
    path = next(case.rglob("force.dat"))
    path.write_text(time + path.read_text()[1:])
    with pytest.raises(ValueError, match="force"):
        _check(case)


@pytest.mark.parametrize("value", [None, {}, {"5": -100}])
def test_unresolved_viscous_reference_cannot_skip_r2(tmp_path, value):
    case = _case(tmp_path, ALPHA.format(0.5) * 2)
    with pytest.raises((TypeError, ValueError), match="settled_viscous"):
        evaluate_checkpoint(case, {**REFERENCE, "settled_viscous": value},
                            n_cold=5000, n_abort=1600)


@pytest.mark.parametrize("column", [1, 4, 7])
def test_nonfinite_force_cannot_pass(tmp_path, column):
    case = _case(tmp_path, ALPHA.format(0.5) * 2)
    path = next(case.rglob("force.dat"))
    lines = path.read_text().splitlines()
    index = 0 if column == 4 else -1
    row = lines[index].split()
    row[column] = "nan"
    lines[index] = " ".join(row)
    path.write_text("\n".join(lines))
    assert _check(case).verdict == "ABORT"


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
    ("n_cold", 5000.5), ("checkpoint", 0.5), ("n_abort", 0.5),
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
    case = _case(tmp_path, ALPHA.format(0.5) * 2)
    result = _check(case, n_cold=np.int32(5000), n_abort=np.int64(0), checkpoint=np.int32(400))
    assert result.verdict == "OK"


@pytest.mark.parametrize("baseline", [-1e-16, 0.0])
def test_small_viscous_reference_does_not_hide_excess_error(tmp_path, baseline):
    _write_checkpoint_history(tmp_path, [0.0] * 800, viscous=-2e-16)
    reference = {**REFERENCE, "settled_viscous": baseline}
    result = evaluate_checkpoint(tmp_path, reference, n_cold=5000, n_abort=1600)
    assert result.reason == "viscous_off"


@pytest.mark.parametrize(("viscous", "reason"), [(-72.1, None), (-67.9, None), (-72.2, "viscous_off")])
def test_viscous_limit_counts_a_value_on_it_as_on_it(tmp_path, viscous, reason):
    # |mean(100 copies of -72.1) + 70| / 70 = 0.03, or 0.030000000000000325 with NumPy.
    case = tmp_path / "case"
    _write_checkpoint_history(case, [0.0] * 800, viscous=viscous)
    reference = {**REFERENCE, "settled_viscous": -70.0}
    assert evaluate_checkpoint(case, reference, n_cold=5000, n_abort=1600).reason == reason


@pytest.mark.parametrize(("cold", "amplitude", "options", "field"), [
    ("5000", "'100'", [], "first_cycle_amplitude_pressure"),
    ("'5000'", "100", [], "n_cold"),
    ("true", "100", [], "n_cold"),
    ("null", "100", [], "n_cold"),
    (".inf", "100", [], "n_cold"),
    ("5000", "100", ["--n-cold", "0"], "n_cold"),
    ("5000", "100", ["--checkpoint", "0"], "checkpoint"),
])
def test_check_command_reports_invalid_input_in_one_line(
        tmp_path, capsys, cold, amplitude, options, field):
    from digitalmodel.solvers.openfoam.warm_start.cli import main

    target = tmp_path / "target"
    _write_checkpoint_history(target, [0.0] * 20)
    record = tmp_path / "records"
    record.mkdir()
    (record / "level_r3.yml").write_text(
        f"n_cold: {cold}\nfirst_cycle_amplitude_pressure: {amplitude}\n"
        "settled_viscous: -100\ncold_settling_iteration: 2000\n")
    rc = main(["check", "--target", str(target), "--mesh-level", "r3",
               "--record", str(record), *options])
    captured = capsys.readouterr()
    assert rc == 2 and captured.out == ""
    assert captured.err.count("\n") == 1 and field in captured.err


def test_check_honours_explicit_zero_abort_iteration(tmp_path, capsys):
    from digitalmodel.solvers.openfoam.warm_start.cli import main

    case = _case(tmp_path, ALPHA.format(0.5) * 2, iterations=401)
    (tmp_path / "level_default.yml").write_text(
        "n_cold: 5000\nfirst_cycle_amplitude_pressure: 100\n"
        "settled_viscous: -100\ncold_settling_iteration: 2000\n")
    assert main(["check", "--target", str(case), "--record", str(tmp_path),
                 "--n-abort", "0"]) == 3
    assert "no_asymptote" in capsys.readouterr().out


def test_empty_reference_record_is_an_input_error(tmp_path, capsys):
    from digitalmodel.solvers.openfoam.warm_start.cli import main

    (tmp_path / "level_default.yml").write_text("")
    assert main(["check", "--target", str(tmp_path), "--record", str(tmp_path)]) == 2
    assert "cold reference" in capsys.readouterr().err
