"""Synthetic hand checks for wall thickness audit 589. SI units throughout."""

import math

import numpy as np
import pytest
from click.testing import CliRunner

from digitalmodel.structural.analysis.cli import cli
from digitalmodel.structural.analysis.wall_thickness import (
    DesignCode, DesignFactors, DesignLoads, PipeGeometry, PipeMaterial,
    WallThicknessAnalyzer,
)
from digitalmodel.structural.analysis.wall_thickness_codes.api_std_2rd import (
    ApiStd2rdStrategy,
)
from digitalmodel.structural.analysis.wall_thickness_compare_workflow import (
    build_compare_note,
)
from digitalmodel.structural.analysis.wall_thickness_comparison import (
    CodeComparisonResult,
)


@pytest.fixture
def pipe():
    return WallThicknessAnalyzer(
        PipeGeometry(0.5, 0.020), PipeMaterial("synthetic", 450e6, 530e6),
        DesignLoads(30e6), DesignFactors(), DesignCode.API_STD_2RD,
    )


def test_inverted_sweep_cannot_omit_the_failing_thin_wall():
    # At 20 MPa, D = 500 mm, Barlow hoop is 416.67 MPa at 12 mm
    # and 166.67 MPa at 30 mm, on opposite sides of 0.72 SMYS for X65.
    result = CliRunner().invoke(cli, (
        "sweep --code ASME --od .5 --pi 20e6 --wt-min .030 --wt-max .012 --wt-steps 1"
    ).split())
    assert result.exit_code == 2 and "wt-min" in result.output
    assert "Results (" not in result.output


def test_decimal_deductions_consume_the_whole_wall():
    # 17.000 mm x 7/8 - 14.875 mm = 0 exactly.
    geometry = PipeGeometry(0.5, 0.017, 0.014875)
    with pytest.raises(ValueError, match="t1"):
        WallThicknessAnalyzer(
            geometry, PipeMaterial("synthetic", 450e6, 530e6), DesignLoads(),
            DesignFactors(),
        ).perform_analysis()


@pytest.mark.parametrize("direct", [False, True])
@pytest.mark.parametrize("object_name, field, value, message", [
    ("geometry", "corrosion_allowance", -0.002, "Corrosion"),
    ("material", "smys", 600e6, "SMTS"),
    ("material", "poissons_ratio", 1.0, "Poisson"),
])
def test_recheck_updated_section(pipe, direct, object_name, field, value, message):
    # Implemented burst screen, MPa. An invalid update cannot rescue this pipe.
    limit = 0.8 * 0.45 * (450 + 530) * math.log(500 / 460)
    result = pipe.perform_analysis()
    assert result.checks["burst"] == pytest.approx(30 / limit)
    assert not result.is_safe
    setattr(getattr(pipe, object_name), field, value)
    with pytest.raises(ValueError, match=message):
        if direct:
            ApiStd2rdStrategy().run_checks(pipe.geometry, pipe.material, pipe.loads, pipe.factors)
        else:
            pipe.perform_analysis()


@pytest.mark.parametrize("method", [
    "check_pressure_containment", "check_collapse", "check_propagation_buckling",
    "check_combined_loading", "check_api_burst", "check_api_collapse", "check_api_propagation",
])
def test_direct_checks_refuse_updated_negative_absolute_pressure(pipe, method):
    pipe.loads.internal_pressure = 0
    pipe.loads.external_pressure = -1e6
    with pytest.raises(ValueError, match="external_pressure"):
        getattr(pipe, method)()


@pytest.mark.parametrize("direct", [True, False])
def test_method1_signed_minimum_has_positive_magnitude(pipe, direct):
    pipe.loads.internal_pressure = 0
    pipe.loads.effective_tension = np.int32(-(2**31))
    strategy = ApiStd2rdStrategy()
    if direct:
        utilisation = strategy._check_combined(pipe.geometry, pipe.material, pipe.loads)[0]
    else:
        checks = strategy.run_checks(pipe.geometry, pipe.material, pipe.loads, pipe.factors)
        utilisation = checks["combined"][0]
    # Zero pressure and moment. T_y = SMYS times annulus area.
    assert utilisation == pytest.approx(2**31 / (0.8 * 450e6 * math.pi * .48 * .02))


@pytest.mark.parametrize("factor", [True, 0, -1, math.nan, math.inf, "0.8"])
def test_method1_override_requires_positive_finite_number(pipe, factor):
    strategy = ApiStd2rdStrategy()
    loads = DesignLoads(effective_tension=12e6)
    # T_y = 13.57168 MN, so 12 MN exceeds the default 0.8 T_y.
    assert strategy._check_combined(pipe.geometry, pipe.material, loads)[0] == pytest.approx(
        12 / (0.8 * 450 * math.pi * .48 * .02)
    )
    with pytest.raises((TypeError, ValueError), match="f_d"):
        strategy._check_combined(pipe.geometry, pipe.material, loads, f_d=factor)


@pytest.mark.parametrize("flag", ["False", math.nan])
def test_comparison_requires_boolean_verdict(pipe, flag):
    # A pressure-only row can fail even with 0.8 < 1, e.g. an unevaluated moment.
    row = CodeComparisonResult(
        DesignCode.ASME_B31_8, "B31.8", {"burst": 0.8},
        governing_check="burst", max_utilisation=0.8, is_safe=flag,
    )
    with pytest.raises((TypeError, ValueError), match="is_safe"):
        build_compare_note(pipe.geometry, pipe.material, pipe.loads, [row], "Burst")
