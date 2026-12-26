"""FatigueAnalysisEngine.generate_report shows what the result holds (#5438).

A missing damage reads "not evaluated" (never nan, inf or a crash), a damage
just over 1.0 never prints as 1.000000 beside CRITICAL, and a life fraction
that the result does not hold is never printed as 0.0 %.
"""

from __future__ import annotations

from dataclasses import replace
from decimal import Decimal

import numpy as np
import pandas as pd
import pytest

from digitalmodel.structural.fatigue.analysis import (
    FatigueAnalysisConfig,
    FatigueAnalysisEngine,
)


@pytest.fixture(scope="module")
def engine_and_result():
    engine = FatigueAnalysisEngine(
        FatigueAnalysisConfig(sn_standard="DNV", sn_curve_class="D")
    )
    hz = np.linspace(0.01, 1.0, 200)
    psd = 2000.0 * np.exp(-(((hz - 0.2) / 0.05) ** 2))
    return engine, engine.analyze_psd(psd, hz, duration=3.15e8)


def _lines(engine, result, total_damage, safety_factor="from_damage"):
    damage = dict(result["damage_results"])
    damage["total_damage"] = total_damage
    if safety_factor == "from_damage":
        # The value analyze_psd stores: 1/D, and inf for D <= 0 or NaN.
        d = float("nan") if total_damage is None else float(total_damage)
        safety_factor = 1.0 / d if d > 0 else np.inf
    damage["safety_factor"] = safety_factor
    report = engine.generate_report({**result, "damage_results": damage})
    keys = ("Total Damage:", "Safety Factor:", "Life Fraction Used:", "Assessment:")
    return {k: line.split(k, 1)[1].strip() for line in report.splitlines() for k in keys if k in line}


def test_frequency_domain_life_fraction_is_not_shown_as_zero(engine_and_result):
    engine, result = engine_and_result
    # The frequency-domain result holds no life fraction; its damage is 2.5.
    assert "life_fraction_used" not in result["damage_results"]
    assert result["damage_results"]["total_damage"] > 1.0
    lines = _lines(engine, result, result["damage_results"]["total_damage"])
    assert lines["Life Fraction Used:"] == "not evaluated"


def test_damage_just_over_one_gains_digits(engine_and_result):
    engine, result = engine_and_result
    lines = _lines(engine, result, 1.0000004)
    assert lines["Assessment:"].startswith("CRITICAL")
    assert lines["Total Damage:"] == "1.0000004"
    # Safety factor 1/1.0000004 = 0.9999996 must not read as the limit 1.00.
    assert lines["Safety Factor:"] == "0.9999996"


def test_safety_factor_just_below_target_gains_digits(engine_and_result):
    engine, result = engine_and_result
    target = engine.config.safety_factor_target  # 2.0
    lines = _lines(engine, result, 0.3, safety_factor=target - 4e-7)
    assert lines["Safety Factor:"] == "1.9999996"


@pytest.mark.parametrize(
    ("target", "sf", "shown"),
    [
        # 1.0049996: 1.00 reads as the limit 1.0, 1.005 as the target 1.005.
        (1.005, 1.005 - 4e-7, "1.0049996"),
        # 1.00451 rounds to 1.005, past the target 1.0047 that it fails.
        (1.0047, 1.00451, "1.0045"),
    ],
)
def test_safety_factor_keeps_its_side_of_both_limits(engine_and_result, target, sf, shown):
    _, result = engine_and_result
    config = replace(result["configuration"], safety_factor_target=target)
    result = {**result, "configuration": config}
    # The result's target decides; a writer with the default target 2.0 agrees.
    for engine in (FatigueAnalysisEngine(config), FatigueAnalysisEngine()):
        assert _lines(engine, result, 1 / sf, safety_factor=sf)["Safety Factor:"] == shown


@pytest.mark.parametrize("target_type", [float, np.float64, np.float32])
def test_any_writer_uses_the_results_target(target_type):
    # The second reader's repro: a real result, calculated with target 1.005,
    # so that its safety factor is 1.005 - 4e-7. No edits to the result.
    target = target_type(1.005)
    calc = FatigueAnalysisEngine(FatigueAnalysisConfig(safety_factor_target=target))
    hz = np.linspace(0.01, 1.0, 200)
    psd = 2000.0 * np.exp(-(((hz - 0.2) / 0.05) ** 2))
    rate = calc.analyze_psd(psd, hz)["damage_results"]["damage_rate"]
    sf = float(target) - 4e-7
    result = calc.analyze_psd(psd, hz, duration=(1 / sf) / rate)
    assert result["damage_results"]["safety_factor"] == pytest.approx(sf, abs=1e-12)
    for writer in (calc, FatigueAnalysisEngine()):
        lines = _lines(writer, result, result["damage_results"]["total_damage"])
        assert lines["Safety Factor:"] == f"{sf:.7f}"


def test_reusing_the_calculator_keeps_an_earlier_results_target():
    # The second reader's round-4 repro: changing the calculator's target for
    # a later run must not change the target an earlier result reports with.
    calc = FatigueAnalysisEngine(FatigueAnalysisConfig(safety_factor_target=1.0047))
    writer = FatigueAnalysisEngine(FatigueAnalysisConfig(safety_factor_target=1.0047))
    hz = np.linspace(0.01, 1.0, 200)
    psd = 2000.0 * np.exp(-(((hz - 0.2) / 0.05) ** 2))
    rate = calc.analyze_psd(psd, hz)["damage_results"]["damage_rate"]
    result = calc.analyze_psd(psd, hz, duration=(1 / 1.00451) / rate)

    def line():
        return next(s for s in writer.generate_report(result).splitlines()
                    if s.startswith("Safety Factor:"))

    # 1.00451 fails 1.0047; 1.005 would pass it, so 4 decimals are needed.
    assert line() == "Safety Factor: 1.0045"
    calc.config.safety_factor_target = 2.0
    calc.analyze_psd(psd, hz)
    assert result["configuration"] is not calc.config
    assert result["configuration"].safety_factor_target == 1.0047
    assert line() == "Safety Factor: 1.0045"


def test_time_domain_result_holds_its_own_configuration():
    calc = FatigueAnalysisEngine(FatigueAnalysisConfig(safety_factor_target=1.0047))
    t = np.linspace(0.0, 10.0, 1001)
    result = calc.analyze_time_series(50.0 * np.sin(2 * np.pi * t), t)
    calc.config.safety_factor_target = 2.0
    assert result["configuration"] is not calc.config
    assert result["configuration"].safety_factor_target == 1.0047


def test_nan_target_on_the_result_does_not_crash(engine_and_result):
    engine, result = engine_and_result
    config = replace(result["configuration"], safety_factor_target=float("nan"))
    lines = _lines(engine, {**result, "configuration": config}, 0.4)
    # No target to compare with; the 1.0 limit alone sets the digits: 1/0.4 = 2.50.
    assert lines["Safety Factor:"] == "2.50"


def test_validation_message_safety_factor_gains_digits(engine_and_result):
    engine, _ = engine_and_result
    validation = engine._perform_engineering_validation(
        np.zeros(3), pd.DataFrame({"range": [], "count": []}),
        {"total_damage": 0.3, "safety_factor": 2.0 - 4e-7},
    )
    assert validation.errors == ["Safety factor 1.9999996 below target 2.0"]


def test_int32_life_fraction_is_scaled_as_float(engine_and_result):
    engine, result = engine_and_result
    v = np.int32(2**30)
    damage = dict(result["damage_results"], total_damage=v,
                  safety_factor=1 / v, life_fraction_used=v)
    report = engine.generate_report({**result, "damage_results": damage})
    # 100 * 2**30 = 107374182400; in int32 it wraps to 0 (25 * 2**32).
    assert "Life Fraction Used: 107374182400.0%" in report
    assert "Assessment: CRITICAL" in report


def test_life_fraction_just_over_one_gains_digits(engine_and_result):
    engine, result = engine_and_result
    damage = dict(result["damage_results"], total_damage=1.0000004,
                  safety_factor=1 / 1.0000004, life_fraction_used=1.0000004)
    report = engine.generate_report({**result, "damage_results": damage})
    assert "Life Fraction Used: 100.00004%" in report


@pytest.mark.parametrize(
    "missing", [None, float("nan"), np.float64("nan"), np.float32("nan"), Decimal("NaN")]
)
def test_missing_damage_reads_not_evaluated(engine_and_result, missing):
    engine, result = engine_and_result
    lines = _lines(engine, result, missing)
    assert lines["Total Damage:"] == "not evaluated"
    # analyze_psd stores inf for a NaN damage; inf must not read as a safety factor.
    assert lines["Safety Factor:"] == "not evaluated"
    assert lines["Life Fraction Used:"] == "not evaluated"
    assert lines["Assessment:"].startswith("NOT EVALUATED")


def test_absent_damage_key_reads_not_evaluated(engine_and_result):
    engine, result = engine_and_result
    damage = {k: v for k, v in result["damage_results"].items()
              if k not in ("total_damage", "safety_factor")}
    report = engine.generate_report({**result, "damage_results": damage})
    assert "Total Damage: not evaluated" in report
    assert "Assessment: NOT EVALUATED" in report


@pytest.mark.parametrize("value", [np.int32(0), np.float32(0.05), np.int64(2)])
def test_numpy_scalar_damage(engine_and_result, value):
    engine, result = engine_and_result
    lines = _lines(engine, result, value)
    expected = "ACCEPTABLE" if value < 0.1 else "CRITICAL"
    assert lines["Assessment:"].startswith(expected)
    assert lines["Total Damage:"] == f"{float(value):.6f}"
