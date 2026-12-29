# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""Residual-history report (#9052, slice 2 of #154).

Hand-worked check case (issue #9052): Ux initial residual 1e-1, 1e-2, 1e-3,
1e-4 at t = 1..4. Last half = t 3, 4; log10 values -3, -4; slope = -1.0
decade per unit time. First tenth of 4 steps = ceil(0.4) = 1 step: 1e-1;
last: 1e-4; 1e-4 < 10 * 1e-1, so not diverging. p: 1e-3 .. 1 gives +1.0 and
1 >= 10 * 1e-3, so diverging at a factor of 10.

Fixture ``heat_monitor/diverging``, field ``coolant/p_rgh`` (12 steps, tenth
= 2 steps): first mean (1 + 0.3) / 2 = 0.65, last mean (5 + 10) / 2 = 7.5,
ratio 11.5 >= 10.
"""

from __future__ import annotations

import math
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.solvers.openfoam.foam_monitor_files import MonitorFileError
from digitalmodel.solvers.openfoam.residual_report import (
    summarize_residuals,
    write_residual_report,
)

_FIX = Path(__file__).parent / "fixtures" / "heat_monitor"


def _log(tmp_path: Path, rows: dict[str, list[str]], times: list[str]) -> Path:
    lines = []
    for i, t in enumerate(times):
        lines.append(f"Time = {t}")
        for field, values in rows.items():
            lines.append(
                f"smoothSolver:  Solving for {field}, Initial residual = {values[i]},"
                " Final residual = 1e-9, No Iterations 1"
            )
    path = tmp_path / "log.simpleFoam"
    path.write_text("\n".join(lines) + "\nEnd\n")
    return path


@pytest.fixture
def two_field(tmp_path):
    return _log(
        tmp_path,
        {"Ux": ["1e-1", "1e-2", "1e-3", "1e-4"], "p": ["1e-3", "1e-2", "1e-1", "1"]},
        ["1", "2", "3", "4"],
    )


def test_worked_case(two_field):
    out = summarize_residuals(two_field, 10)
    assert out["Ux"]["first"] == 0.1 and out["Ux"]["last"] == 1e-4
    assert math.isclose(out["Ux"]["rate"], -1.0, rel_tol=1e-9)
    assert out["Ux"]["diverging"] is False
    assert math.isclose(out["p"]["rate"], 1.0, rel_tol=1e-9)
    assert out["p"]["diverging"] is True


def test_factor_on_the_edge_counts_as_diverging(tmp_path):
    # last / first = 1e-2 / 1e-3 = 10 up to rounding; reaching the factor flags it.
    path = _log(tmp_path, {"p": ["0.001", "0.002", "0.004", "0.01"]}, ["0.1", "0.2", "0.3", "0.4"])
    assert summarize_residuals(path, 10)["p"]["diverging"] is True
    assert summarize_residuals(path, 10.000001)["p"]["diverging"] is False


@pytest.mark.parametrize("factor", [np.int32(10), np.float64(10.0), 10])
def test_numpy_factor_accepted(two_field, factor):
    assert summarize_residuals(two_field, factor)["p"]["diverging"] is True


@pytest.mark.parametrize(
    "factor", [True, np.bool_(True), None, "10", math.nan, math.inf, 0, -2, 0.5, 3 + 0j]
)
def test_bad_factor_refused(two_field, factor):
    with pytest.raises((TypeError, ValueError)):
        summarize_residuals(two_field, factor)


@pytest.mark.parametrize("fields", ["Ux", ["Uz"], [1], [None], []])
def test_bad_fields_refused(two_field, fields):
    with pytest.raises((TypeError, ValueError)):
        summarize_residuals(two_field, 10, fields)


def test_field_selection(two_field):
    assert list(summarize_residuals(two_field, 10, ["p"])) == ["p"]


def test_nan_zero_and_single_step(tmp_path):
    path = _log(tmp_path, {"a": ["nan", "nan", "nan"], "b": ["0", "0", "0"]}, ["1", "2", "3"])
    out = summarize_residuals(path, 10)
    assert out["a"]["diverging"] is None and math.isnan(out["a"]["rate"])
    assert out["b"]["diverging"] is False and math.isnan(out["b"]["rate"])
    one = _log(tmp_path, {"c": ["0.5"]}, ["1"])
    res = summarize_residuals(one, 10)["c"]
    assert res["first"] == res["last"] == 0.5 and math.isnan(res["rate"])


def test_missing_log_refused(tmp_path):
    with pytest.raises(MonitorFileError):
        summarize_residuals(tmp_path / "log.none", 10)


def test_fixtures_good_and_diverging():
    good = summarize_residuals(_FIX / "good" / "log.chtMultiRegionFoam", 10)
    assert not any(r["diverging"] for r in good.values())
    bad = summarize_residuals(_FIX / "diverging" / "log.chtMultiRegionFoam", 10)
    assert bad["coolant/p_rgh"]["diverging"] is True
    assert [k for k, r in bad.items() if r["diverging"]] == ["coolant/p_rgh"]
    # Window is ceil(12 / 10) = 2 steps: ratio 11.5 (a 1-step window gives 10).
    assert summarize_residuals(bad_log := _FIX / "diverging" / "log.chtMultiRegionFoam",
                               11)["coolant/p_rgh"]["diverging"] is True
    assert summarize_residuals(bad_log, 11.6)["coolant/p_rgh"]["diverging"] is False


def test_rate_uses_last_half_only(tmp_path):
    # Last half t = 3, 4 is flat at 1e-3: slope 0, although the run fell 2 decades.
    path = _log(tmp_path, {"k": ["1e-1", "1e-3", "1e-3", "1e-3"]}, ["1", "2", "3", "4"])
    assert summarize_residuals(path, 10)["k"]["rate"] == 0.0


def test_html_is_offline_with_svg_per_field(tmp_path):
    log = _FIX / "diverging" / "log.chtMultiRegionFoam"
    html_path = tmp_path / "residuals.html"
    out = write_residual_report(log, html_path, 10)
    text = html_path.read_text()
    assert text.count("<svg") == len(out) == 6
    assert "http" not in text
    assert "coolant/p_rgh" in text and "diverging" in text


@pytest.mark.parametrize("alias", ["same", "symlink", "hardlink"])
def test_report_preserves_input_log(two_field, alias):
    original = two_field.read_bytes()
    dest = two_field.with_suffix(".html")
    if alias == "same":
        dest = two_field
    elif alias == "symlink":
        dest.symlink_to(two_field)
    else:
        dest.hardlink_to(two_field)
    with pytest.raises(ValueError, match="html_path"):
        write_residual_report(two_field, dest, 10)
    assert two_field.read_bytes() == original


def test_single_decimal_time_in_fitted_half_has_no_rate(tmp_path):
    path = _log(tmp_path, {"p": ["1", "0.5", "0.3", "0.2", "0.1"]},
                ["0.01", "0.05", "0.1", "0.1", "0.1"])
    assert math.isnan(summarize_residuals(path, 10)["p"]["rate"])


@pytest.mark.parametrize("rate", [-0.0006, 0.0004])
def test_html_retains_small_rates(tmp_path, rate):
    # log10(r) = -1 + rate * i, so the fitted slope is exactly rate.
    steps = range(5001)
    path = _log(tmp_path, {"p": [str(0.1 * 10**(rate * i)) for i in steps]},
                [str(i) for i in steps])
    html = tmp_path / "residuals.html"
    out = write_residual_report(path, html, 10)
    assert out["p"]["rate"] == pytest.approx(rate)
    assert f"<td>{rate}</td>" in html.read_text()


def test_steady_iterations_are_not_seconds(tmp_path):
    html = tmp_path / "residuals.html"
    out = write_residual_report(_FIX / "good" / "log.chtMultiRegionFoam", html, 10)
    text = html.read_text()
    assert "time (s)" not in text
    assert text.count(">Time or iteration</text>") == len(out) == 6
