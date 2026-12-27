"""Issue 8571 item 4: the legacy phase 2 surge reference uses L x T.

The active phase 2 case (marine_analysis/validation/validate_phase2.py)
refers the surge current force to L x T = 330 m x 22 m = 7260 m^2
(Fxc = 0.5 C_Xc rho V^2 L_BP T; Oh, Ham & Ku, J. Mar. Sci. Eng. 8(11) 898,
2020, Eq. 7). The legacy copy used 1320 m^2 = B x T (60 m x 22 m).
Coefficients are the scripts' synthetic patterns, not OCIMF data.
"""

import importlib.util
from pathlib import Path

import pytest

LEGACY = (Path(__file__).resolve().parents[4]
          / "scripts/python/digitalmodel/legacy/validate_phase2.py")


def _legacy_module():
    spec = importlib.util.spec_from_file_location("legacy_validate_phase2_8571", LEGACY)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


@pytest.fixture
def legacy_reference(tmp_path):
    validator = _legacy_module().Phase2Validator(str(tmp_path / "legacy"))
    return validator.generate_excel_reference_data()["ocimf"]


def test_legacy_signed_surge_current_force_uses_length_times_draft(legacy_reference):
    # q = 0.5 x 1025 x 1.5^2 = 1153.125 Pa; q x 7260 m^2 = 8371.6875 kN.
    # Signed C_Xc is +1.05 at 0 deg and -0.95 at 180 deg. OCIMF MEG3/MEG4
    # Annex A: 0 deg is flow from stern to bow (stern current), 180 deg is
    # head current (marine_engineering/visualization/_convention.py).
    fx_kn = legacy_reference["current"]["Fx"]
    assert legacy_reference["current"]["CXc"][0] == pytest.approx(1.05, rel=1e-9)
    assert legacy_reference["current"]["CXc"][-1] == pytest.approx(-0.95, rel=1e-9)
    assert (fx_kn[0], fx_kn[-1]) == pytest.approx((8790.271875, -7953.103125), rel=1e-9)
    assert fx_kn[0] > 0 > fx_kn[-1]


def test_legacy_current_reference_matches_active_phase2_case(legacy_reference, tmp_path):
    from digitalmodel.marine_ops.marine_analysis.validation.validate_phase2 import (
        Phase2Validator,
    )

    active = Phase2Validator(str(tmp_path / "active")).generate_excel_reference_data()["ocimf"]
    for key in ("Fx", "Fy", "Mz"):
        assert legacy_reference["current"][key] == pytest.approx(
            active["current"][key], rel=1e-9, abs=1e-9
        ), key
