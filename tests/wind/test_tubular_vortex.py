"""Hand-worked checks of the tubular member wind vortex-shedding screen."""
import math

import pytest

from digitalmodel.wind import tubular_vortex as T
from digitalmodel.wind.averaging import FroyaTypeModel


def test_tube_properties():
    assert T.tube_area(0.2, 0.01) == pytest.approx(math.pi * (0.04 - 0.0324) / 4)
    assert T.tube_second_moment(0.2, 0.01) == pytest.approx(math.pi * (0.2**4 - 0.18**4) / 64)
    assert T.tube_mass_per_length(0.2, 0.01, 7850.0) == pytest.approx(7850 * T.tube_area(0.2, 0.01))
    assert T.tube_weight_per_length(0.2, 0.01, 7850.0, 10.0) == pytest.approx(78500 * T.tube_area(0.2, 0.01))


def test_frequency_and_froya():
    # pinned-pinned: lambda = pi^2
    f = T.beam_natural_frequency(math.pi**2, 10.0, 1.0e6, 100.0)
    assert f == pytest.approx(math.pi / 2 / 100 * 100)
    model = FroyaTypeModel(name="t", z_ref=10.0, t_ref=3600.0, a=0.0, c0=0.0573, c1=0.15, c2=0.5,
                           i0=0.06, i1=0.043, i2=0.22)
    assert T.froya_profile_coefficient(model, 10.0) == pytest.approx(0.0573 * math.sqrt(2.5))
    assert T.froya_turbulence_intensity(model, 10.0, 10.0) == pytest.approx(0.06 * 1.43)
    # away from z_ref the exponent -0.22 matters: (40/10)^-0.22 = 0.73713
    assert T.froya_turbulence_intensity(model, 10.0, 40.0) == pytest.approx(0.06 * 1.43 * 4.0**-0.22)
    assert T.froya_turbulence_intensity(model, 10.0, 40.0) == pytest.approx(0.0632461, abs=1e-6)


def test_bands_loads_and_stress():
    kw = dict(in_line_band=(1.7, 3.2), in_line_max_stability=1.8, cross_flow_band=(4.7, 8.0), cross_flow_max_stability=25.0)
    assert T.screen_vortex_bands(2.0, 1.0, **kw) == "in-line"
    assert T.screen_vortex_bands(2.0, 2.0, **kw) is None
    assert T.screen_vortex_bands(5.0, 10.0, **kw) == "cross-flow"
    assert T.screen_vortex_bands(9.0, 1.0, **kw) is None
    assert T.reynolds_number(10.0, 0.3, 1.5e-5) == pytest.approx(2.0e5)
    w = T.lift_load_per_length(1.25, 0.7, 0.2, 10.0, 1.2)
    assert w == pytest.approx(1.2 * 0.5 * 1.25 * 0.7 * 0.2 * 100)
    assert T.span_moment(10.0, 4.0, 8.0) == pytest.approx(20.0)
    assert T.tube_bending_stress(20.0, 0.2, 1.0e-5) == pytest.approx(2.0e5)
