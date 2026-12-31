"""Issue 5973: the default longitudinal current area is L x T, not B x T.

OCIMF form (values only): Fxc = 0.5 C_Xc rho V^2 L_BP T
(Oh, Ham & Ku, J. Mar. Sci. Eng. 8(11) 898, 2020, Eq. 7;
Islam et al., Scientia Iranica B 17(1) 53, 2010).
Coefficients below are a synthetic table, not OCIMF data.
"""

import csv
import doctest
from io import StringIO
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.marine_ops.marine_engineering import environmental_loading
from digitalmodel.marine_ops.marine_engineering.environmental_loading.ocimf import (
    EnvironmentalConditions,
    EnvironmentalForces,
    OCIMFDatabase,
    VesselGeometry,
)
from digitalmodel.marine_ops.marine_engineering.mooring_analysis.fpso_full_workflow import (
    FPSOMooringFullWorkflow,
)

COLUMNS = ("heading", "displacement", "CXw", "CYw", "CMw", "CXc", "CYc", "CMc")


def _database(rows, columns=COLUMNS):
    stream = StringIO()
    writer = csv.writer(stream)
    writer.writerow(columns)
    writer.writerows(rows)
    stream.seek(0)
    return OCIMFDatabase(stream)


@pytest.fixture
def synthetic_database():
    # C_Xc 1.0 at 0 deg, 0.5 at 45 deg (synthetic).
    return _database([
        (0, 1000, 0, 0, 0, 1.0, 0, 0),
        (45, 1000, 0, 0, 0, 0.5, 0, 0),
        (90, 1000, 0, 0, 0, 0.0, 0, 0),
    ])


def _current_fx(database, geometry, speed, heading):
    conditions = EnvironmentalConditions(
        wind_speed=0.0, wind_direction=0.0,
        current_speed=speed, current_direction=heading, water_density=1025.0,
    )
    fx, _, _ = EnvironmentalForces(database).calculate_current_forces(
        conditions, geometry, 1000,
    )
    return fx


@pytest.mark.parametrize("speed, heading, expected", [
    (1.0, 0.0, 3_280_000.0),   # 0.5 x 1025 x 1^2 x 320 x 20 x 1.0
    (1.5, 45.0, 3_690_000.0),  # 0.5 x 1025 x 1.5^2 x 320 x 20 x 0.5
])
def test_default_surge_current_force_uses_length_times_draft(
    synthetic_database, speed, heading, expected,
):
    geometry = VesselGeometry(loa=320, beam=58, draft=20)
    fx = _current_fx(synthetic_database, geometry, speed, heading)
    assert fx == pytest.approx(expected, rel=1e-9)


def test_default_area_matches_explicit_length_times_draft(synthetic_database):
    default = VesselGeometry(loa=320, beam=58, draft=20)
    explicit = VesselGeometry(
        loa=320, beam=58, draft=20, frontal_area_current=320 * 20,
    )
    assert default.frontal_area_current == pytest.approx(6400.0)
    assert _current_fx(synthetic_database, default, 1.0, 0.0) == pytest.approx(
        _current_fx(synthetic_database, explicit, 1.0, 0.0)
    )


def test_numpy_int32_dimensions():
    geometry = VesselGeometry(
        loa=np.int32(320), beam=np.int32(58), draft=np.int32(20),
    )
    assert float(geometry.frontal_area_current) == 6400.0


@pytest.mark.parametrize("area", [None, 6400.0])
def test_nan_length_is_rejected_even_with_surge_area_override(area):
    with pytest.raises(ValueError, match="loa"):
        VesselGeometry(loa=float("nan"), beam=58, draft=20, frontal_area_current=area)


def test_missing_current_column_is_rejected():
    columns = tuple(c for c in COLUMNS if c != "CXc")
    with pytest.raises(ValueError, match="CXc"):
        _database([(0, 1000, 0, 0, 0, 0, 0)], columns=columns)


def test_fpso_workflow_geometry_uses_length_times_draft():
    geometry = FPSOMooringFullWorkflow()._vessel_geometry(
        {"loa": 320, "beam": 58, "draft": 20}
    )
    assert geometry.frontal_area_current == pytest.approx(6400.0)


def test_phase2_reference_uses_length_times_draft_for_surge(tmp_path):
    from digitalmodel.marine_ops.marine_analysis.validation.validate_phase2 import (
        Phase2Validator,
    )

    reference = Phase2Validator(str(tmp_path)).generate_excel_reference_data()["ocimf"]
    # Synthetic phase 2 case, Eq. 7 above. At 0° and 180° the signed
    # coefficients are +1.05 and -0.95. Pressure is 1025 × 1.5² / 2 Pa.
    fx_kn = reference["current"]["Fx"]
    assert (fx_kn[0], fx_kn[-1]) == pytest.approx((8790.271875, -7953.103125), rel=1e-9)


def test_coefficient_guide_area_example():
    guide = Path(environmental_loading.__file__).parent / "docs" / "coefficient-load-method.md"
    result = doctest.testfile(str(guide), module_relative=False, encoding="utf-8")
    assert result.attempted > 0
    assert result.failed == 0


def test_module_guide_surge_reference_area():
    guide = Path(__file__).resolve().parents[4] / "docs/domains/mooring/ocimf_module_readme.md"
    result = doctest.testfile(str(guide), module_relative=False, encoding="utf-8")
    assert result.attempted > 0
    assert result.failed == 0
    formula = next(line for line in guide.read_text(encoding="utf-8").splitlines()
                   if line.startswith("Fx_current ="))
    assert "A_surge" in formula and "A_frontal" not in formula
