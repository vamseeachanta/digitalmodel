"""Free-decay sloshing gate on the shared relative_error operator (#8282).

Comparator class: closed-form. The expected relative errors are hand ratios of
the decimal inputs (for example |0.630 - 0.6| / 0.6 = 0.05 exactly); the
end-to-end case feeds a pure cosine at the analytical tanh-dispersion frequency.
"""

from __future__ import annotations

import math
from pathlib import Path

import pytest

from digitalmodel.solvers.openfoam.validation.sloshing_2d_analysis import (
    analyze_free_decay,
    free_decay_frequency_criterion,
    score_free_decay_frequency,
)
from digitalmodel.solvers.openfoam.validation.sloshing_2d_config import (
    SLOSHING_FREQ_TOLERANCE,
    SloshingFreeDecayConfig,
)


def test_criterion_record_names_operator_comparator_and_limit():
    record = free_decay_frequency_criterion().to_record()
    assert record["operator"] == "relative_error"
    assert record["comparator"] == "<="
    assert record["response_unit"] == "Hz"
    assert record["limit"] == {"value": "0.05", "unit": "1"}
    assert SLOSHING_FREQ_TOLERANCE == 0.05  # no tolerance change in #8282
    assert record["reference_floor"] is None
    assert "#639" in record["source"]


def test_exact_boundary_passes_where_binary_float_failed():
    # |0.630 - 0.6| / 0.6 = 0.05 exactly; the former float expression gave
    # 0.050000000000000044 and so recorded 0.0 (fail) at the stated limit.
    assert abs(0.630 - 0.6) / 0.6 > SLOSHING_FREQ_TOLERANCE
    score = score_free_decay_frequency(0.630, 0.6)
    assert score["status"] == "PASS"
    assert score["within_tolerance"] is True
    assert score["relative_error"] == pytest.approx(0.05, rel=0, abs=1e-15)
    metric = score["criterion"]["metric"]
    assert (metric["numerator"], metric["denominator"]) == ("1", "20")


def test_above_limit_fails_with_a_bool_verdict():
    score = score_free_decay_frequency(0.631, 0.6)  # 0.031 / 0.6 = 0.051667
    assert score["status"] == "FAIL"
    assert score["within_tolerance"] is False
    assert score["relative_error"] == pytest.approx(0.031 / 0.6, rel=1e-12)


def test_low_measurement_uses_the_magnitude():
    score = score_free_decay_frequency(0.57, 0.6)  # 0.03 / 0.6 = 0.05
    assert score["status"] == "PASS"
    score = score_free_decay_frequency(0.569, 0.6)  # 0.031 / 0.6
    assert score["status"] == "FAIL"


def test_zero_analytical_frequency_is_not_evaluated():
    score = score_free_decay_frequency(0.1, 0.0)
    assert score["status"] == "NOT_EVALUATED"
    assert score["within_tolerance"] is False
    assert score["relative_error"] is None
    assert "denominator floor" in score["criterion"]["reason"]


@pytest.mark.parametrize("bad", [math.nan, math.inf, -math.inf, True, "0.6", None])
def test_non_finite_or_boolean_input_is_refused(bad):
    with pytest.raises(ValueError):
        score_free_decay_frequency(bad, 0.6)
    with pytest.raises(ValueError):
        score_free_decay_frequency(0.6, bad)


def _write_height_dat(case_dir: Path, frequency: float, fill: float) -> None:
    out = case_dir / "postProcessing" / "interfaceHeight1" / "0"
    out.mkdir(parents=True)
    dt, n = 0.01, 12000  # 120 s record, about 91 periods at 0.758 Hz
    rows = ["# Time height distance"]
    for i in range(n):
        t = i * dt
        h = fill + 0.01 * math.cos(2.0 * math.pi * frequency * t)
        rows.append(f"{t:.4f} {h:.9f} {1.0 - h:.9f}")
    (out / "height.dat").write_text("\n".join(rows) + "\n", encoding="utf-8")


def test_analyze_free_decay_returns_shared_record_and_bool(tmp_path):
    config = SloshingFreeDecayConfig()
    analytical = config.analytical_frequency()
    _write_height_dat(tmp_path, analytical, config.fill_depth)

    result = analyze_free_decay(tmp_path, config)

    assert result["within_tolerance"] is True
    assert result["status"] == "PASS"
    assert result["criterion"]["criterion"]["operator"] == "relative_error"
    assert result["analytical_frequency"] == pytest.approx(analytical, rel=1e-12)
    # One FFT bin is 1/120 Hz; the refined peak lands well inside that.
    assert result["relative_error"] < (1.0 / 120.0) / analytical
    expected = abs(result["measured_frequency"] - analytical) / analytical
    assert result["relative_error"] == pytest.approx(expected, rel=1e-9)
