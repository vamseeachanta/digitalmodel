# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""Heat-transfer run monitor and stop rule (#4833) on hand-written replay fixtures.

The fixtures (``fixtures/heat_monitor``, see its README) follow the documented
text formats of the solver log and of ``postProcessing`` tables. Hand-worked
values used below:

* good, last window: heater +50.0 W, inlet +120.0 W, outlet -169.6 W, casing
  -0.2 W. Net = 50.0 + 120.0 - 169.6 - 0.2 = 0.2 W; incoming = 170.0 W;
  imbalance = 0.2 / 170.0 = 0.1176 %, within the 1 % of programme rule 4.
* good, residual ``coolant/h`` = 10^(-0.4 k), k = 0..11: first-window max
  1.0, last-window max 10^(-3.6), drop 3.6 orders >= 3.
* drifting, last step: outlet 155.0 W, net 14.8 W, imbalance 8.706 %.
* diverging, last step: outlet 132.0 W, net 37.8 W, imbalance 22.24 %; the
  ``p_rgh`` window maxima 0.15, 1.2, 10.0 rise above the first-window 1.0.
* mass boundary (#8984): inlet 101, outlet 99.99, so |net| / incoming =
  1.01 / 101 = 1/100 exactly, at a 1 % tolerance; outlet 99.9899 gives
  1.0101 / 101 = 1.0001 %.
"""

from __future__ import annotations

import math
from pathlib import Path
import shutil

import pytest
import yaml

from digitalmodel.solvers.openfoam.foam_monitor_files import (
    MonitorFileError,
    read_dat_series,
    read_log,
)
from digitalmodel.solvers.openfoam.heat_run_monitor import (
    THRESHOLD_SOURCES,
    main,
    monitor_run,
)

FIX = Path(__file__).parent / "fixtures" / "heat_monitor"
SPEC = yaml.safe_load((FIX / "spec.yaml").read_text())


def _copy(tmp_path: Path, name: str) -> Path:
    dst = tmp_path / name
    shutil.copytree(FIX / name, dst)
    return dst


def _check(report, name):
    return next(c for c in report.checks if c.name == name)


# ------------------------------------------------------------ the issue's three replays


def test_good_run_is_converged_with_hand_worked_balance():
    report = monitor_run(FIX / "good", SPEC)
    assert report.verdict == "converged", report.reasons
    heat = _check(report, "heat")
    assert heat.detail["imbalance_pct_last_window_max"] == pytest.approx(100 * 0.2 / 170.0)
    assert heat.detail["net_last"] == pytest.approx(0.2)
    assert heat.detail["incoming_last"] == pytest.approx(170.0)
    assert heat.detail["tolerance_pct"] == 1.0
    assert heat.detail["tolerance_source"] == THRESHOLD_SOURCES["heat_balance_pct"]
    h = _check(report, "coolant/h")
    assert h.detail["drop_orders"] == pytest.approx(3.6)
    assert report.solver_version == "v2606"
    assert report.solver_build.startswith("_fixture-20260626")
    assert report.log_ended is True


def test_drifting_run_continues():
    report = monitor_run(FIX / "drifting", SPEC)
    assert report.verdict == "continue"
    heat = _check(report, "heat")
    assert heat.status == "fail" and heat.diverging is False and heat.stalled is False
    assert heat.detail["net_last"] == pytest.approx(14.8)
    assert heat.detail["imbalance_pct_last_window_max"] == pytest.approx(100 * 24.8 / 170.0)
    assert _check(report, "chip_Tmax").status == "fail"
    assert _check(report, "coolant/h").detail["drop_orders"] == pytest.approx(1.8)


def test_diverging_run_stops():
    report = monitor_run(FIX / "diverging", SPEC)
    assert report.verdict == "stop_diverging"
    p = _check(report, "coolant/p_rgh")
    assert p.diverging is True
    assert p.detail["window_maxima"] == pytest.approx([0.15, 1.2, 10.0])
    heat = _check(report, "heat")
    assert heat.diverging is True
    assert heat.detail["net_last"] == pytest.approx(37.8)
    assert any("coolant/p_rgh" in r for r in report.reasons)


def test_stalled_residual_stops():
    report = monitor_run(FIX / "stalled", SPEC)
    assert report.verdict == "stop_stalled"
    h = _check(report, "coolant/h")
    assert h.stalled is True and h.status == "fail"
    assert h.detail["drop_orders"] == pytest.approx(-math.log10(0.012))


def test_settled_imbalance_outside_tolerance_is_stalled(tmp_path):
    case = _copy(tmp_path, "stalled")
    f = case / "postProcessing/outletEnthalpy/coolant/0/surfaceFieldValue.dat"
    f.write_text(f.read_text().replace("1.696000e+02", "1.600000e+02"))
    log = case / "log.chtMultiRegionFoam"
    good = (FIX / "good" / "log.chtMultiRegionFoam").read_text()
    log.write_text(good)
    report = monitor_run(case, SPEC)
    heat = _check(report, "heat")
    # 50 + 120 - 160 - 0.2 = 9.8 W of 170 W: 5.765 %, every term settled.
    assert heat.detail["imbalance_pct_last_window_max"] == pytest.approx(100 * 9.8 / 170.0)
    assert heat.stalled is True
    assert report.verdict == "stop_stalled"


def test_component_judged_not_only_the_total(tmp_path):
    """Two settled totals can hide a moving part: a drifting chip mean blocks 'converged'."""
    case = _copy(tmp_path, "good")
    f = case / "postProcessing/chipT/chip/6/volFieldValue.dat"
    lines = f.read_text().splitlines()
    out = [ln if ln.startswith("#") else "\t".join(ln.split("\t")[:2] + [f"{340.0 + 3 * i:.6e}"])
           for i, ln in enumerate(lines)]
    f.write_text("\n".join(out) + "\n")
    report = monitor_run(case, SPEC)
    assert _check(report, "chip_Tmax").status == "pass"
    assert _check(report, "chip_Tmean").status == "fail"
    assert report.verdict == "continue"


# ------------------------------------------------------------ never 'converged' on missing data


def _mutate_good(tmp_path, fn):
    case = _copy(tmp_path, "good")
    fn(case)
    return monitor_run(case, SPEC)


@pytest.mark.parametrize("mutation, reason", [
    (lambda c: (c / "log.chtMultiRegionFoam").unlink(), "log not found"),
    (lambda c: shutil.rmtree(c / "postProcessing/chipT"), "not found"),
    (lambda c: shutil.rmtree(c / "postProcessing/wallHeatFlux"), "term casing"),
])
def test_missing_file_is_not_evaluated(tmp_path, mutation, reason):
    report = _mutate_good(tmp_path, mutation)
    assert report.verdict == "not_evaluated"
    assert any(reason in r for r in report.reasons)


def test_nan_in_a_component_is_not_evaluated(tmp_path):
    def nan(case):
        f = case / "postProcessing/pressureDrop/coolant/0/fieldValueDelta.dat"
        f.write_text(f.read_text().replace("1.249900e+03", "nan"))
    report = _mutate_good(tmp_path, nan)
    assert report.verdict == "not_evaluated"
    assert _check(report, "coolant_dp").reason == "NaN or infinite value"


def test_nan_residual_is_not_evaluated(tmp_path):
    def nan(case):
        f = case / "log.chtMultiRegionFoam"
        f.write_text(f.read_text().replace("Initial residual = 5.000000e-01", "Initial residual = nan"))
    report = _mutate_good(tmp_path, nan)
    assert report.verdict == "not_evaluated"
    assert _check(report, "chip/h").status == "not_evaluated"


def test_missing_field_and_missing_component(tmp_path):
    spec = dict(SPEC, residuals=dict(SPEC["residuals"], fields=[*SPEC["residuals"]["fields"], "coolant/k"]))
    report = monitor_run(FIX / "good", spec)
    assert report.verdict == "not_evaluated"
    assert _check(report, "coolant/k").reason == "field not in log"
    spec = dict(SPEC, components=[*SPEC["components"], dict(SPEC["components"][0], name="rack", column="max(Tinlet)")])
    report = monitor_run(FIX / "good", spec)
    assert report.verdict == "not_evaluated"
    assert "no column 'max(Tinlet)'" in _check(report, "rack").reason


def test_too_few_samples_is_not_evaluated():
    report = monitor_run(FIX / "good", dict(SPEC, window=7))
    assert report.verdict == "not_evaluated"
    assert all(c.status == "not_evaluated" for c in report.checks if c.kind != "log")


def test_converged_checks_without_abort_windows_still_converge():
    # 12 samples: 2 windows of 4 are enough to converge; 4 abort windows of 4 are not.
    report = monitor_run(FIX / "good", dict(SPEC, window=4, abort_windows=4))
    assert report.verdict == "converged"
    assert _check(report, "coolant/h").diverging is None


def test_drifting_with_too_few_abort_windows_is_not_continue():
    report = monitor_run(FIX / "drifting", dict(SPEC, window=5))
    assert report.verdict == "not_evaluated"
    assert any("abort_windows" in r for r in report.reasons)


def test_fatal_error_in_log_blocks_converged(tmp_path):
    def fatal(case):
        with (case / "log.chtMultiRegionFoam").open("a") as f:
            f.write("\n--> FOAM FATAL ERROR: (openfoam-2606)\n")
    report = _mutate_good(tmp_path, fatal)
    assert report.verdict == "not_evaluated"
    assert any("fatal error" in r for r in report.reasons)


def test_no_balance_declared_is_not_evaluated():
    spec = {k: v for k, v in SPEC.items() if k != "balances"}
    assert monitor_run(FIX / "good", spec).verdict == "not_evaluated"


# ------------------------------------------------------------ thresholds without a source are inputs


@pytest.mark.parametrize("drop", ["window", "abort_windows"])
def test_window_inputs_have_no_default(drop):
    with pytest.raises(ValueError, match=drop):
        monitor_run(FIX / "good", {k: v for k, v in SPEC.items() if k != drop})


def test_component_tolerance_has_no_default():
    comp = {k: v for k, v in SPEC["components"][0].items() if k != "tolerance"}
    with pytest.raises(ValueError, match="tolerance"):
        monitor_run(FIX / "good", dict(SPEC, components=[comp]))


def test_mass_balance_tolerance_has_no_default():
    mass = {k: v for k, v in SPEC["balances"][1].items() if k != "tolerance_pct"}
    with pytest.raises(ValueError, match="tolerance_pct"):
        monitor_run(FIX / "good", dict(SPEC, balances=[SPEC["balances"][0], mass]))


def test_defaults_name_their_source_and_overrides_are_inputs():
    report = monitor_run(FIX / "good", SPEC)
    assert "rule 4" in report.thresholds["drop_orders_source"]
    spec = dict(SPEC, residuals=dict(SPEC["residuals"], drop_orders=4))
    report = monitor_run(FIX / "good", spec)
    assert report.thresholds["drop_orders_source"] == "input"
    assert report.verdict == "continue"  # 3.6 orders < 4, still falling


def test_paths_must_stay_inside_the_case():
    spec = dict(SPEC, residuals=dict(SPEC["residuals"], log="../log"))
    with pytest.raises(ValueError, match="inside"):
        monitor_run(FIX / "good", spec)


# ------------------------------------------------------------ readers and CLI


def test_log_keeps_first_corrector_residual_per_region():
    log = read_log(FIX / "good" / "log.chtMultiRegionFoam")
    assert len(log.times) == 12
    assert log.residuals["coolant/p_rgh"][0] == (1.0, 0.8)  # not the 0.08 of corrector 2
    assert "chip/h" in log.residuals and "h" not in log.residuals
    assert "coolant/rho" in log.residuals


def test_restart_directory_replaces_stale_rows():
    series = read_dat_series(FIX / "good/postProcessing/chipT/chip", "volFieldValue.dat", "max(T)")
    assert [t for t, _ in series] == [float(t) for t in range(1, 13)]
    assert max(v for _, v in series) == pytest.approx(357.6)


def test_rows_per_patch_need_a_filter():
    with pytest.raises(MonitorFileError, match="where"):
        read_dat_series(FIX / "good/postProcessing/wallHeatFlux/coolant", "wallHeatFlux.dat", "Q")
    series = read_dat_series(FIX / "good/postProcessing/wallHeatFlux/coolant", "wallHeatFlux.dat",
                             "Q", {"patch": "heaterWall"})
    assert series[0] == (1.0, 50.0)


def test_cli_exit_codes(tmp_path, capsys):
    spec = tmp_path / "spec.yaml"
    spec.write_text((FIX / "spec.yaml").read_text())
    out = tmp_path / "r.json"
    assert main([str(FIX / "diverging"), "--spec", str(spec), "--exit-code", "--json", str(out)]) == 20
    assert "verdict: stop_diverging" in capsys.readouterr().out
    assert out.is_file()
    assert main([str(FIX / "good"), "--spec", str(spec), "--exit-code"]) == 0
    assert main([str(FIX / "drifting"), "--spec", str(spec)]) == 0


# ------------------------------------------------------------ shared operator (#8984)


def _flat_mass(case: Path, inlet: str, outlet: str) -> None:
    """Write every row of the fixture's mass tables with one inlet and one outlet value."""
    for term, value in (("inletMass", inlet), ("outletMass", outlet)):
        f = case / f"postProcessing/{term}/coolant/0/surfaceFieldValue.dat"
        f.write_text("\n".join(ln if ln.startswith("#") else f"{ln.split()[0]}\t{value}"
                               for ln in f.read_text().splitlines()) + "\n")


def _mass_spec(tolerance_pct):
    mass = dict(SPEC["balances"][1], tolerance_pct=tolerance_pct)
    return dict(SPEC, balances=[SPEC["balances"][0], mass])


def test_balance_closure_is_the_shared_relative_error_criterion(tmp_path):
    """|net| / incoming is relative_error(outgoing, incoming); its record is returned."""
    report = monitor_run(FIX / "good", SPEC)
    heat = _check(report, "heat")
    record = heat.detail["criterion"]
    assert record["status"] == "PASS"
    assert record["criterion"]["operator"] == "relative_error"
    assert record["criterion"]["comparator"] == "<="
    assert record["criterion"]["limit"] == {"value": "1/100", "unit": "1"}
    assert record["criterion"]["source"] == THRESHOLD_SOURCES["heat_balance_pct"]
    # incoming is the sum of the positive signed terms, outgoing the magnitude of
    # the negative ones, so |incoming - outgoing| / incoming = |net| / incoming.
    metric = record["metric"]
    assert int(metric["numerator"]) / int(metric["denominator"]) == pytest.approx(
        heat.detail["imbalance_pct_last_window_max"] / 100)


def test_balance_at_exactly_the_tolerance_passes_in_exact_arithmetic(tmp_path):
    """inlet 101, outlet 99.99: |net| / incoming is exactly 1/100.

    Binary floats give 100 * (101 - 99.99) / 101 = 1.000000000000005 %, which the
    old ``last <= tol`` comparison failed; the shared operator compares the
    decimal values as written in the table, exactly (DLMF eq. 3.1.9).
    """
    case = _copy(tmp_path, "good")
    _flat_mass(case, "1.010000e+02", "9.999000e+01")
    report = monitor_run(case, _mass_spec(1))
    mass = _check(report, "mass")
    assert mass.status == "pass", mass
    metric = mass.detail["criterion"]["metric"]
    assert (metric["numerator"], metric["denominator"]) == ("1", "100")
    assert mass.detail["criterion"]["criterion"]["source"] == "input"


def test_balance_just_outside_the_tolerance_fails(tmp_path):
    case = _copy(tmp_path, "good")
    _flat_mass(case, "1.010000e+02", "9.998990e+01")  # 1.0101 / 101 = 1.0001 %
    report = monitor_run(case, _mass_spec(1))
    mass = _check(report, "mass")
    assert mass.status == "fail"
    assert mass.detail["criterion"]["status"] == "FAIL"


def test_balance_with_no_outgoing_term_fails_without_raising(tmp_path):
    """Outlet 0 in every sample: outgoing is an exact zero, the imbalance is 100 %."""
    case = _copy(tmp_path, "good")
    _flat_mass(case, "1.010000e+02", "0.000000e+00")
    report = monitor_run(case, _mass_spec(1))
    mass = _check(report, "mass")
    assert mass.status == "fail"
    metric = mass.detail["criterion"]["metric"]
    assert (metric["numerator"], metric["denominator"]) == ("1", "1")
