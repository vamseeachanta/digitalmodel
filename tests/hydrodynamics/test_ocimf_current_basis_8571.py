"""#8571 item 3: reference area of the OCIMFLoading.current_load surge coefficient.

The signed surge coefficient acts on the frontal underwater area B x T.
Sway and yaw use the lateral area L x T. All inputs are synthetic.
"""

import math
from copy import copy
from datetime import datetime, timedelta

import numpy as np
import pytest

from digitalmodel.hydrodynamics.models import VesselProperties
from digitalmodel.hydrodynamics.ocimf_loading import OCIMFLoading

# Generic vessel: L = 300 m, B = 45 m, T = 16 m
VESSEL = VesselProperties("generic", 300.0, 45.0, 16.0, 150_000.0)


def _load(*args, **kwargs):
    return OCIMFLoading().current_load(VESSEL, *args, **kwargs)


def test_stern_and_head_surge_use_beam_times_draft():
    # B x T = 45 x 16 = 720 m2; Cx = 0.55 on the axis; 1,153.125 x 720 x 0.55 = 456,637.5 N
    assert _load(1.5, 0.0)["Fx_surge_N"] == pytest.approx(456_637.5, rel=1e-12)
    assert _load(1.5, 180.0)["Fx_surge_N"] == pytest.approx(-456_637.5, rel=1e-12)
    # L x T would give 1,153.125 x 4,800 x 0.55 = 3,044,250 N
    assert _load(1.5, 0.0)["Fx_surge_N"] != pytest.approx(3_044_250.0)


def test_beam_current_sway_uses_length_times_draft():
    # L x T = 4,800 m2; Cy = 1.2 at 90 deg; 1,153.125 x 4,800 x 1.2 = 6,642,000 N
    assert _load(1.5, 90.0)["Fy_sway_N"] == pytest.approx(6_642_000.0, rel=1e-12)


def test_result_reports_reference_areas():
    load = _load(1.5, 0.0)
    assert load["reference_areas_m2"] == {
        "Fx_surge_N": pytest.approx(720.0),
        "Fy_sway_N": pytest.approx(4_800.0),
    }
    assert load["coefficient_basis"] == "Fx: B x T; Fy: L x T; Mz: L x T x L"


@pytest.mark.parametrize("direction, sign", [(45, 1), (135, -1), (225, -1), (315, 1)])
def test_oblique_surge_uses_signed_frontal_projection(direction, sign):
    # TU Delft §4.9.1, Eq. 4.57 heading factor. cos²(45°) = 1/2.
    # 1,153.125 Pa × 720 m² × 0.55 / 2 = 228,318.75 N.
    assert _load(1.5, direction)["Fx_surge_N"] == pytest.approx(sign * 228_318.75, rel=1e-12)


def test_numpy_scalars_and_zero_speed_are_accepted():
    assert _load(np.float32(1.5), np.int32(0))["Fx_surge_N"] == pytest.approx(456_637.5, rel=1e-6)
    assert _load(0.0, 0.0)["Fx_surge_N"] == 0.0
    load = _load(1.5, 0.0, np.int64(1025))
    assert load["Fx_surge_N"] == pytest.approx(456_637.5)


BAD = [True, np.bool_(False), math.nan, math.inf, None, 1 + 0j, "1.5",
       timedelta(seconds=1), datetime(2026, 1, 1), np.ma.masked,
       np.timedelta64(1, "s"), np.datetime64("2026-01-01"), "invalid",
       np.full((2, 1), np.nan), np.ma.masked_all((2, 1))]


@pytest.mark.parametrize("value", BAD + [-0.1])
def test_bad_current_speed_is_refused(value):
    with pytest.raises((TypeError, ValueError), match="current_speed"):
        _load(value, 0.0)


@pytest.mark.parametrize("value", BAD)
def test_bad_current_direction_is_refused(value):
    with pytest.raises((TypeError, ValueError), match="current_direction"):
        _load(1.5, value)


@pytest.mark.parametrize("value", BAD + [0.0, -1025.0])
def test_bad_water_density_is_refused(value):
    with pytest.raises((TypeError, ValueError), match="water_density"):
        _load(1.5, 0.0, value)


@pytest.mark.parametrize("value", BAD)
def test_bad_vessel_is_refused(value):
    with pytest.raises(TypeError, match="vessel"):
        OCIMFLoading().current_load(value, 1.5)


@pytest.mark.parametrize("field", ["length_overall", "beam", "draft"])
@pytest.mark.parametrize("value", BAD + [0.0, -1.0])
def test_bad_reference_dimension_is_refused(field, value):
    vessel = copy(VESSEL)
    setattr(vessel, field, value)
    with pytest.raises((TypeError, ValueError), match=field):
        OCIMFLoading().current_load(vessel, 1.5)


def test_omitted_density_uses_configured_value_but_none_is_invalid():
    model = OCIMFLoading()
    model.rho_water = np.int32(1000)
    # 0.5 × 1000 × 1² × 720 × 0.55 = 198,000 N
    load = model.current_load(VESSEL, np.int32(1), np.int32(0))
    assert load["Fx_surge_N"] == pytest.approx(198_000.0)
    with pytest.raises(TypeError, match="water_density"):
        model.current_load(VESSEL, 1, 0, None)


def test_docstring_identifies_signed_coefficients_and_density_default():
    doc = OCIMFLoading.current_load.__doc__
    assert "Fx = q · (B · T) · Cx" in doc
    assert "Cx = 0.55 · c · |c|" in doc
    assert "Fy = q · (L · T) · Cy" in doc
    assert "Cy = 1.2 · (0.908 · s" in doc
    assert "at most 1e-12" in doc
    assert "self.rho_water" in doc
    assert "Explicit None raises TypeError" in doc


@pytest.mark.parametrize("direction, fx, fy", [
    (0.0, 456_637.5, 0.0),
    (90.0, 0.0, 6_642_000.0),
    (180.0, -456_637.5, 0.0),
    (270.0, 0.0, -6_642_000.0),
])
def test_axis_headings_have_signed_and_zero_components(direction, fx, fy):
    load = _load(1.5, direction)
    assert load["Fx_surge_N"] == pytest.approx(fx, rel=1e-12, abs=1e-6)
    assert load["Fy_sway_N"] == pytest.approx(fy, rel=1e-12, abs=1e-6)
