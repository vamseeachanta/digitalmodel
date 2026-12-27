"""Synthetic significant-amplitude crossings from rigid geometry and PM moments."""
import numpy as np
import pytest

from digitalmodel.marine_ops.w2w_gangway import (
    LandingPoint, RelativeMotionRAO, compute_relative_rao, gangway_operability_table,
)
from digitalmodel.orcaflex.weather_window import ScatterDiagram


POINT = LandingPoint(sov_xyz_m=(20, 0, 0), floater_xyz_m=(0, 0, 0))


def table(sov_spar, rao, hs, tp=12, gamma=3.3, **limits):
    scatter = ScatterDiagram(hs_bins=[hs], tp_bins=[tp], occurrences=[[1]])
    envelope = sov_spar[1].model_copy(update={"max_velocity_mps": 3, **limits})
    return gangway_operability_table(scatter, envelope, rao, gamma=gamma,
                                     hs_timeseries=[hs], tp_timeseries=[tp])


def test_translated_phase(sov_spar, make_rao):
    # Both headings have a nonzero projection of the translation.
    rao = compute_relative_rao(make_rao(heave=1), make_rao(), POINT,
                               sov_origin_xy_m=(100, 100), floater_origin_xy_m=(125, 100))
    result = table(sov_spar, rao, 1.15, 10)
    assert result.limits[0].hs_limit_m == pytest.approx(.55 / .5)
    assert not result.operable.any()


def test_acceleration_tail(sov_spar):
    # PM shape integrated independently to x=13 in x=omega/wp.
    from scipy.integrate import quad

    wp = 2 * np.pi / 18
    x = np.array([.001, 1, 12, 13, 14])
    xyz = np.zeros((5, 1, 3))
    xyz[:3, 0, 2] = .4
    rao = RelativeMotionRAO(x * wp, np.array([0]), xyz, np.zeros((5, 1)))
    result = table(sov_spar, rao, 1.9, 18, gamma=1, max_acceleration_mps2=.15)
    integral = quad(lambda u: (.4 * min(1, 13 - u))**2 * np.exp(-1.25/u**4) / u,
                    0, 13, points=[1, 12])[0]
    assert result.limits[0].hs_limit_m == pytest.approx(.15 / (2 * np.sqrt(5/16 * wp**4 * integral)), rel=1e-4)
    assert not result.operable.any()


def test_transverse_reach(sov_spar, make_rao):
    rao = compute_relative_rao(make_rao(sway=4), make_rao(), POINT)
    # Isolate reach from the bandwidth-dependent acceleration of a flat RAO.
    result = table(sov_spar, rao, 2, telescope_max_m=20.3, slew_deg=15, max_acceleration_mps2=5)
    assert result.limits[0].criterion == "telescope"
    assert result.limits[0].hs_limit_m == pytest.approx(np.sqrt(20.3**2 - 20**2) / 2)


@pytest.mark.parametrize("axis", ["sway", "heave"])
def test_retraction(sov_spar, make_rao, axis):
    rao = compute_relative_rao(make_rao(surge=1.5, **{axis: 1.68}), make_rao(), POINT)
    result = table(sov_spar, rao, 2, inclination_deg=5, heave_comp_m=2)
    tangent = np.tan(np.deg2rad(5))
    assert result.limits[0].hs_limit_m == pytest.approx(40 * tangent / (1.68 + 1.5 * tangent))


def test_strict_stop(sov_spar, make_rao):
    rao = compute_relative_rao(make_rao(surge=2), make_rao(), POINT)
    result = table(sov_spar, rao, 2, 6.4, max_acceleration_mps2=5)
    assert not result.operable.any()
    assert result.persistence.total_hours_below == 0


def test_boolean_phase(make_rao):
    body = make_rao(heave=1)
    body.heave.phase = np.ones_like(body.heave.phase, dtype=bool)
    with pytest.raises((TypeError, ValueError)):
        compute_relative_rao(body, make_rao(heave=1), POINT)


def test_boolean_relative():
    with pytest.raises(ValueError):
        RelativeMotionRAO(np.array([.1, 1]), np.array([0]), np.zeros((2, 1, 3), bool), np.zeros((2, 1)))
