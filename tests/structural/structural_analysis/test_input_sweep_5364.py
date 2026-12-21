"""Input sweep #5364 (PRO-58): shear sign and NaN in bulkhead and girder checks."""

import math

import pytest

from digitalmodel.structural.structural_analysis.corrugated_bulkhead import (
    CorrugatedBulkheadGeometry,
    check_corrugated_bulkhead,
)
from digitalmodel.structural.structural_analysis.girder_web_frame import (
    WebPanel,
    check_girder_tripping,
    check_web_frame_shear,
)
from digitalmodel.structural.structural_analysis.models import STEEL_AH36
from digitalmodel.structural.structural_analysis.panel_buckling import (
    StiffenedPanelGeometry,
    StiffenerGeometry,
)

WEB = WebPanel(1000.0, 12.0, 2000.0)


def _bulkhead():
    return CorrugatedBulkheadGeometry(
        flange_width_mm=300.0, web_width_mm=200.0, thickness_mm=10.0,
        corrugation_angle_deg=30.0, span_mm=3000.0,
    )


def _girder():
    return StiffenedPanelGeometry(
        plate_length=2400.0, plate_thickness=12.0,
        stiffener=StiffenerGeometry(
            web_height=250.0, web_thickness=10.0, flange_width=90.0,
            flange_thickness=12.0, spacing=800.0, section_type="tee"),
    )


def test_web_shear_sign_does_not_change_the_verdict():
    positive = check_web_frame_shear(WEB, STEEL_AH36, applied_shear_mpa=300.0)
    negative = check_web_frame_shear(WEB, STEEL_AH36, applied_shear_mpa=-300.0)
    assert positive.passes is False
    # Main: -300 MPa gave a negative utilisation and passed.
    assert negative.passes is False
    assert negative.utilization == pytest.approx(positive.utilization)
    assert negative.applied_shear_stress_mpa == -300.0


def test_bulkhead_shear_sign_does_not_change_the_verdict():
    positive = check_corrugated_bulkhead(
        _bulkhead(), STEEL_AH36, axial_stress_mpa=0.0, shear_stress_mpa=400.0)
    negative = check_corrugated_bulkhead(
        _bulkhead(), STEEL_AH36, axial_stress_mpa=0.0, shear_stress_mpa=-400.0)
    assert positive.shear_buckling_util > 1.0
    assert positive.passes is False
    # Main: -400 MPa gave a negative shear-buckling utilisation.
    assert negative.shear_buckling_util == pytest.approx(positive.shear_buckling_util)
    assert negative.web_buckling_util == pytest.approx(positive.web_buckling_util)
    assert negative.passes is False


@pytest.mark.parametrize(
    "kwargs",
    [
        {"axial_stress_mpa": math.nan},
        {"axial_stress_mpa": 60.0, "shear_stress_mpa": math.nan},
        {"axial_stress_mpa": 60.0, "gamma_m": -1.15},
        {"axial_stress_mpa": 60.0, "gamma_m": math.nan},
    ],
)
def test_bulkhead_refuses_nan_and_bad_factor(kwargs):
    with pytest.raises(ValueError, match="must be finite"):
        check_corrugated_bulkhead(_bulkhead(), STEEL_AH36, **kwargs)


@pytest.mark.parametrize(
    "check, kwargs",
    [
        (lambda **k: check_web_frame_shear(WEB, STEEL_AH36, **k),
         {"applied_shear_mpa": math.nan}),
        (lambda **k: check_web_frame_shear(WEB, STEEL_AH36, **k),
         {"applied_shear_mpa": 50.0, "gamma_m": -1.15}),
        (lambda **k: check_girder_tripping(_girder(), STEEL_AH36, **k),
         {"sigma_x": math.nan}),
        (lambda **k: check_girder_tripping(_girder(), STEEL_AH36, **k),
         {"sigma_x": 150.0, "gamma_m": 0.0}),
    ],
)
def test_girder_checks_refuse_nan_and_bad_factor(check, kwargs):
    with pytest.raises(ValueError, match="must be finite"):
        check(**kwargs)
