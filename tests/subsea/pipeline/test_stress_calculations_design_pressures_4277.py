"""Hydrotest pressure uses the uncorroded burst resistance (#4277 item 34)."""

import importlib.util
import math
from pathlib import Path

import pytest

# The package ``__init__`` imports modules that no longer exist, so the
# module is loaded from its file, as tests/test_riser_case_screening.py does.
_SRC = (
    Path(__file__).resolve().parents[3]
    / "src" / "digitalmodel" / "subsea" / "pipeline" / "calculations" / "stress_calculations.py"
)
_spec = importlib.util.spec_from_file_location("stress_calculations_4277", _SRC)
_module = importlib.util.module_from_spec(_spec)
_spec.loader.exec_module(_module)
calc = _module.APISTD2RDCalculations

# OD/ID 12/11 in, CA 0.1 in, SMYS/SMUS 65/77 ksi, unit factors.
OD, ID, CA, SMYS, SMUS = 12.0, 11.0, 0.1, 65000.0, 77000.0
FACTORS = {"internalPressure": {"design": 1.0, "incidentalPressure": 1.0, "hydroStaticTest": 1.0}}


def test_test_pressure_uses_uncorroded_burst_and_design_uses_corroded():
    corroded = calc.calculate_burst_pressure(OD, ID, SMYS, SMUS, CA)
    uncorroded = calc.calculate_burst_pressure(OD, ID, SMYS, SMUS, 0.0, include_corrosion=False)
    # Independent: 0.45*(65000+77000)*ln(12/11.2) and ln(12/11).
    assert corroded == pytest.approx(63900.0 * math.log(12.0 / 11.2), rel=1e-12)
    assert uncorroded == pytest.approx(63900.0 * math.log(12.0 / 11.0), rel=1e-12)

    pressures = calc.calculate_design_pressures(corroded, FACTORS, test_burst_pressure=uncorroded)
    assert pressures["test"] == pytest.approx(5560.03, abs=0.01)
    assert pressures["design"] == pytest.approx(4408.64, abs=0.01)
    assert pressures["accidental"] == pytest.approx(4408.64, abs=0.01)


def test_hydrotest_factor_without_test_burst_is_rejected():
    corroded = calc.calculate_burst_pressure(OD, ID, SMYS, SMUS, CA)
    with pytest.raises(ValueError, match="test_burst_pressure"):
        calc.calculate_design_pressures(corroded, FACTORS)


def test_design_only_factors_need_no_test_burst():
    pressures = calc.calculate_design_pressures(4000.0, {"internalPressure": {"design": 0.6}})
    assert pressures == {"design": pytest.approx(2400.0, rel=1e-12)}
