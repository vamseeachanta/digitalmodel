# ABOUTME: #6739 -- check_plate_buckling does not evaluate sigma_y; the result
# ABOUTME: and the CLI now say so, and every stress input is domain-checked.
"""check_plate_buckling marks a nonzero sigma_y as not evaluated (#6739).

The utilisation is ``sigma_x / (sigma_cr / gamma_m) + (tau / (tau_cr / gamma_m))**2``.
No biaxial interaction is implemented, so a nonzero ``sigma_y`` cannot change
the utilisation; the result names it in ``not_evaluated`` instead of reading as
a full check. Numbers are unchanged.
"""

import json
import math

import numpy as np
import pytest
from click.testing import CliRunner

from digitalmodel.structural.structural_analysis.buckling import PlateBucklingAnalyzer
from digitalmodel.structural.structural_analysis.cli import cli
from digitalmodel.structural.structural_analysis.models import (
    STEEL_S355,
    PlateGeometry,
)

# Issue #6739 reproduction: S355, a 2400 mm, b 800 mm, t 12 mm,
# sigma_x 100 MPa, tau 30 MPa, gamma_M 1.15 -> utilisation 0.7183280261855.
PLATE = PlateGeometry(length=2400.0, width=800.0, thickness=12.0)
UTIL_ISSUE = 0.7183280261855


@pytest.fixture
def analyzer():
    return PlateBucklingAnalyzer(STEEL_S355)


def _check(analyzer, **kw):
    args = dict(sigma_x=100.0, sigma_y=0.0, tau=30.0, gamma_m=1.15)
    args.update(kw)
    return analyzer.check_plate_buckling(PLATE, **args)


def test_zero_sigma_y_is_a_full_check(analyzer):
    res = _check(analyzer)
    assert res.not_evaluated == ()
    assert res.utilization == pytest.approx(UTIL_ISSUE, rel=1e-12)


@pytest.mark.parametrize("sigma_y", [150.0, -20.0, np.int32(150), np.float64(1e-9)])
def test_nonzero_sigma_y_is_marked_not_evaluated(analyzer, sigma_y):
    res = _check(analyzer, sigma_y=sigma_y)
    assert res.not_evaluated == ("sigma_y",)
    # Numbers unchanged: sigma_y does not enter the utilisation.
    assert res.utilization == pytest.approx(UTIL_ISSUE, rel=1e-12)


def test_zero_valued_numpy_sigma_y_is_a_full_check(analyzer):
    assert _check(analyzer, sigma_y=np.int32(0)).not_evaluated == ()
    assert _check(analyzer, sigma_y=-0.0).not_evaluated == ()


BAD_SCALARS = [
    float("nan"),
    float("inf"),
    -float("inf"),
    True,
    np.bool_(False),
    None,
    "100",
    1 + 0j,
    np.ma.masked,
]


@pytest.mark.parametrize("name", ["sigma_x", "sigma_y", "tau"])
@pytest.mark.parametrize("bad", BAD_SCALARS, ids=repr)
def test_stress_inputs_refuse_non_finite_and_non_real(analyzer, name, bad):
    with pytest.raises((TypeError, ValueError)):
        _check(analyzer, **{name: bad})


@pytest.mark.parametrize("field", ["length", "width", "thickness"])
@pytest.mark.parametrize("bad", [True, np.bool_(True), None, "800", 1 + 0j, math.nan])
def test_plate_geometry_refuses_non_real(field, bad):
    dims = dict(length=2400.0, width=800.0, thickness=12.0)
    dims[field] = bad
    with pytest.raises((TypeError, ValueError)):
        PlateGeometry(**dims)


def test_plate_geometry_accepts_numpy_integers():
    plate = PlateGeometry(np.int32(2400), np.int64(800), np.float32(12))
    assert plate.width == 800


def _cli(*extra):
    return CliRunner().invoke(
        cli,
        [
            "buckling-plate", "--length", "2400", "--width", "800",
            "--thickness", "12", "--sigma-x", "100", "--tau", "30",
            "--gamma-m", "1.15", *extra,
        ],
    )


def test_cli_reports_sigma_y_not_evaluated(tmp_path):
    out = tmp_path / "r.json"
    result = _cli("--sigma-y", "150", "--output", str(out))
    assert result.exit_code == 0, result.output
    data = json.loads(out.read_text())
    assert data["not_evaluated"] == ["sigma_y"]
    assert data["status"] == "NOT ESTABLISHED"
    assert "Not evaluated:        sigma_y (no biaxial interaction" in result.output


def test_cli_without_sigma_y_keeps_pass(tmp_path):
    out = tmp_path / "r.json"
    result = _cli("--output", str(out))
    assert result.exit_code == 0, result.output
    data = json.loads(out.read_text())
    assert data["not_evaluated"] == []
    assert data["status"] == "PASS"
