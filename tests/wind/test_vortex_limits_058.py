"""Lock-in, load and stress checks at the edges of the input domain."""

import math

import pytest

from digitalmodel.wind import tubular_vortex as tv
from digitalmodel.wind.averaging import FroyaTypeModel
from digitalmodel.wind.sources import load_register
from digitalmodel.wind.vortex import vortex_check

CYLINDER = dict(speed=10, diameter=0.5, natural_frequency=4, mass_per_length=50, rho=1.25,
                strouhal=0.2, log_decrement=0.01, lock_in_band=(4, 8), scruton_limit=25)
# DNV 1977 Appendix B screening endpoints, assumed pending verification (#8838 read, point 6)
BANDS = dict(in_line_band=(1.7, 3.2), in_line_max_stability=1.8,
             cross_flow_band=(4.7, 8), cross_flow_max_stability=25)


def test_inclusive_onset():
    result = vortex_check(**dict(CYLINDER, speed=4.8, diameter=0.2, natural_frequency=6))
    assert result.scruton == pytest.approx(20)
    assert result.lock_in


def test_tubular_onset():
    assert tv.screen_vortex_bands(5.64 / (6 * 0.2), 20, **BANDS) == "cross-flow"
    assert tv.screen_vortex_bands(math.nextafter(1.7, 0), 1, **BANDS) == "in-line"
    assert tv.screen_vortex_bands(8, 20, **BANDS) is None


@pytest.mark.parametrize("band", [(8, 4.7), (5, 5), (0, 8)])
def test_ordered_band(band):
    with pytest.raises(ValueError, match="cross_flow_band"):
        tv.screen_vortex_bands(5, 3.2, **dict(BANDS, cross_flow_band=band))


@pytest.mark.parametrize("key", ["scruton_limit", "scruton_limit_min_reynolds", "log_decrement", "diameter"])
def test_exemption_inputs(key):
    args = dict(CYLINDER, kinematic_viscosity=1.5e-5)
    args[key] = -1 if key.startswith("scruton") else True
    with pytest.raises(ValueError, match=key):
        vortex_check(**args)


def test_boolean_lift():
    with pytest.raises(ValueError):
        tv.lift_load_per_length(1.25, False, 0.5, 10)


def test_restricted_intensity():
    model = FroyaTypeModel.from_mapping("ISO", load_register()["froya.iso.coefficients"])
    assert tv.froya_turbulence_intensity(model, 30, 10) == pytest.approx(0.1374)
    with pytest.raises(ValueError, match="height"):
        tv.froya_turbulence_intensity(model, 30, 100)


def test_negative_speed():
    with pytest.raises(ValueError, match="speed"):
        tv.reynolds_number(-10, 0.5, 1.5e-5)


def test_negative_velocity():
    with pytest.raises(ValueError, match="reduced_velocity"):
        tv.screen_vortex_bands(-5, 3.2, **BANDS)


@pytest.mark.parametrize("bad", [math.nan, math.inf])
def test_finite_bending(bad):
    assert tv.span_moment(100, 12, 8) == 1800
    assert tv.tube_bending_stress(1800, 0.5, 0.0005) == pytest.approx(900000)
    with pytest.raises(ValueError):
        tv.span_moment(bad, 12, 8)
    with pytest.raises(ValueError):
        tv.tube_bending_stress(bad, 0.5, 0.0005)
