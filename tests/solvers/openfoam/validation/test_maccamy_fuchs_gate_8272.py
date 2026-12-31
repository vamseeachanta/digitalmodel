"""The #1171 MacCamy-Fuchs gates through the shared criterion operators (#8272).

No OpenFOAM: ``cylinder_loading_gate`` is a pure function of the measured force
amplitude, the closed-form reference, the wrapped phase-lead error and the
force period. Each expected verdict below is the pre-#8272 local rule applied
by hand in decimal arithmetic (``|F - F_mf| / F_mf <= 0.15``,
``|err| <= 15 deg``, ``|T_F - T| / T <= 0.05``), so the comparator is the
earlier inline gate, not the new code. One difference is deliberate and
asserted: at an exact decimal boundary such as T_F = 2.1 s for T = 2.0 s the
binary-float ratio exceeds 0.05 by 4.4e-17 and the old gate failed; the shared
operator evaluates the decimal text and passes the inclusive limit.
"""
from __future__ import annotations

import math

import pytest

from digitalmodel.solvers.openfoam.validation.maccamy_fuchs import (
    LOADING_PERIOD_TOLERANCE,
    MACCAMY_FUCHS_FORCE_TOLERANCE,
    PHASE_TOLERANCE_DEG,
    cylinder_loading_gate,
)

F_REF = 100.0  # N, synthetic reference amplitude
T = 2.0        # s, synthetic wave period


def _gate(amp=F_REF, err=0.0, period=T):
    return cylinder_loading_gate(amp, F_REF, err, period, T)


def test_tolerances_unchanged() -> None:
    assert (MACCAMY_FUCHS_FORCE_TOLERANCE, PHASE_TOLERANCE_DEG, LOADING_PERIOD_TOLERANCE) == (
        0.15, 15.0, 0.05)


@pytest.mark.parametrize(
    ("amp", "expected"),
    [(100.0, True), (115.0, True), (85.0, True), (115.1, False), (84.9, False)],
)
def test_force_gate_is_inclusive_relative_error(amp, expected) -> None:
    result = _gate(amp=amp)
    assert result["within_force_gate"] is expected
    assert result["within_force_gate"] is (abs(amp - F_REF) / F_REF <= 0.15 + 1e-12)
    record = result["criteria"]["force"]
    assert record["criterion"]["operator"] == "relative_error"
    assert record["criterion"]["comparator"] == "<="
    assert record["criterion"]["response_unit"] == "N"
    assert record["criterion"]["limit"] == {"value": "0.15", "unit": "1"}
    assert record["status"] == ("PASS" if expected else "FAIL")


def test_force_boundary_is_exact_not_float() -> None:
    # In binary floats abs(115 - 100) / 100 is exactly 0.15 here, but the
    # shared operator works on decimal text, so the boundary is unambiguous.
    record = _gate(amp=115.0)["criteria"]["force"]
    assert record["metric"] == {"numerator": "3", "denominator": "20"}


@pytest.mark.parametrize(
    ("err", "expected"),
    [(0.0, True), (15.0, True), (-15.0, True), (15.01, False), (-179.0, False)],
)
def test_phase_gate_is_inclusive_absolute_residual(err, expected) -> None:
    result = _gate(err=err)
    assert result["within_phase_gate"] is expected
    assert result["within_phase_gate"] is (abs(err) <= 15.0)
    record = result["criteria"]["phase"]
    assert record["criterion"]["operator"] == "absolute_residual"
    assert record["criterion"]["response_unit"] == "deg"
    assert record["reference"] == {"value": "0", "unit": "deg"}
    assert result["phase_lead_error_deg"] == err


@pytest.mark.parametrize(
    ("period", "expected"),
    [(2.0, True), (2.1, True), (1.9, True), (2.11, False), (1.89, False)],
)
def test_period_gate_is_inclusive_relative_error(period, expected) -> None:
    result = _gate(period=period)
    assert result["within_period_gate"] is expected
    assert math.isclose(result["period_error"], abs(period - T) / T)
    assert result["criteria"]["period"]["criterion"]["response_unit"] == "s"


def test_period_2p1_passes_although_float_ratio_exceeds_limit() -> None:
    # abs(2.1 - 2.0) / 2.0 is 0.050000000000000044 in floats; the exact
    # decimal metric is 1/20, so the inclusive limit holds.
    assert abs(2.1 - 2.0) / 2.0 > 0.05
    assert _gate(period=2.1)["criteria"]["period"]["metric"] == {
        "numerator": "1", "denominator": "20"}


@pytest.mark.parametrize("bad", [float("nan"), float("inf")])
def test_nonfinite_period_is_not_evaluated_and_fails_the_gate(bad) -> None:
    result = _gate(period=bad)
    assert result["within_period_gate"] is False
    assert result["criteria"]["period"]["status"] == "NOT_EVALUATED"
    assert result["criteria"]["period"]["reason"] == "Missing evidence"
    assert math.isnan(result["period_error"])


def test_nonfinite_force_is_not_evaluated() -> None:
    result = _gate(amp=float("nan"))
    assert result["within_force_gate"] is False
    assert result["criteria"]["force"]["status"] == "NOT_EVALUATED"


def test_records_carry_sources() -> None:
    criteria = _gate()["criteria"]
    for name in ("force", "phase", "period"):
        assert "#1171" in criteria[name]["criterion"]["source"]
