"""Analytic load cases for the free-standing riser screen."""

from dataclasses import replace
import math

import pytest

from digitalmodel.subsea.riser.free_standing_riser import Limits, Riser, jumper_catenary, screen


@pytest.fixture
def slor():
    # Assume SI units. A 50 m scale and endpoint parameters -ln(2), ln(3)
    # give sinh magnitudes 3/4 and 4/3, and cosh values 5/4 and 5/3.
    return Riser(
        variant="slor", riser_count=1, water_depth_m=1050, tower_length_m=1000,
        line_weight_n_m=120, drag_diameter_m=0.2, drag_coefficient=1.2,
        current_speed_m_s=0.5, water_density_kg_m3=1000, gravity_m_s2=10,
        can_diameter_m=2, can_height_m=10, can_mass_kg=10_000 * math.pi - 25_000,
        compartments=5, hang_off_depth_m=50 - 50 * (5/3 - 5/4),
        jumper_span_m=50 * math.log(6), jumper_length_m=50 * (3/4 + 4/3),
        jumper_weight_n_m=80,
    )


def test_archimedes_and_flooding(slor):
    for flooded in range(6):
        assert slor.net_uplift_n(flooded) == pytest.approx(250_000 - flooded * 20_000 * math.pi)
    assert slor.net_uplift_n(5) == pytest.approx(-10 * slor.can_mass_kg)


def test_closed_form_loads_and_weight_chain(slor):
    case = screen(slor, 0)
    assert case.jumper_horizontal_n == pytest.approx(4000)
    assert case.jumper_downward_n == pytest.approx(3000)
    assert case.minimum_radius_m == pytest.approx(50)
    assert case.can_top_depth_m == 40
    assert case.submerged_weight_n == 120_000
    for fraction in (0, 0.25, 0.5, 1):
        assert case.tension_at(fraction) == pytest.approx(247_000 - fraction * 120_000)
    assert case.base_tension_factor == pytest.approx(127 / 120)
    with pytest.raises(ValueError, match="fraction_down"):
        case.tension_at(1.01)


def test_minimum_radius_on_monotone_jumper_is_at_can():
    # Both endpoint parameters are positive, ln(2) and ln(3).
    cable = jumper_catenary(50 * math.log(1.5), 50 * (5/3 - 5/4), 50 * (4/3 - 3/4), 80)
    assert cable.vertex_x_m == pytest.approx(-50 * math.log(2))
    assert cable.downward_n == pytest.approx(-3000)
    assert cable.minimum_radius_m == pytest.approx(50 * (5/4)**2)
    assert cable.elevation_m(50 * math.log(1.5)) == pytest.approx(50 * (5/3 - 5/4))


def test_level_endpoints_and_taut_chord():
    cable = jumper_catenary(100, 0, 120, 80)
    assert cable.downward_n == pytest.approx(4800)
    assert cable.vertex_x_m == pytest.approx(50)
    assert cable.elevation_m(100) == pytest.approx(0)
    assert cable.elevation_m(50) < 0
    with pytest.raises(ValueError, match="chord"):
        jumper_catenary(30, 40, 50, 80)


def test_current_and_restoring_moments(slor):
    still = screen(replace(slor, current_speed_m_s=0), 0)
    assert still.drag_n == 0
    assert still.inclination_deg == pytest.approx(math.degrees(math.atan(4 / 187)))
    moving = screen(slor, 0)
    assert moving.drag_n == pytest.approx(30_000)
    assert moving.inclination_deg == pytest.approx(math.degrees(math.atan(19 / 187)))
    assert screen(slor, 1).inclination_deg > moving.inclination_deg
    assert screen(replace(slor, current_speed_m_s=1), 0).drag_n == pytest.approx(120_000)


def test_bundle_scales_only_per_line_weight(slor):
    bundle = screen(replace(slor, variant="bundle", riser_count=2), 0)
    assert bundle.submerged_weight_n == 240_000
    assert bundle.tension_at(1) == pytest.approx(7000)
    assert bundle.base_tension_factor == pytest.approx(7 / 240)
    assert bundle.inclination_deg == pytest.approx(math.degrees(math.atan(19 / 127)))


def test_inclusive_limits_and_strict_positive_tension(slor):
    case = screen(slor, 0)
    limits = Limits(case.base_tension_factor, case.inclination_deg, case.minimum_radius_m, 40)
    assert all(limits.evaluate(case).values())
    assert Limits(2, 1, 60, 41).evaluate(case) == {
        "base_tension_n": True, "base_tension_factor": False, "inclination_deg": False,
        "minimum_radius_m": False, "can_top_depth_m": False,
    }
    zero = replace(case, net_uplift_n=120_000, jumper_downward_n=0)
    checks = Limits(0, 90, 1, 0).evaluate(zero)
    assert checks["base_tension_factor"] and not checks["base_tension_n"]
    lost = screen(slor, 5)
    assert lost.tension_at(1) < 0
    assert lost.inclination_deg is None
    assert limits.evaluate(lost)["inclination_deg"] is None


@pytest.mark.parametrize("count", [-1, 6, 0.5, True])
def test_invalid_flood_count(slor, count):
    with pytest.raises(ValueError, match="flooded_compartments"):
        screen(slor, count)


@pytest.mark.parametrize("change", [
    {"variant": "bundle"}, {"variant": "other"}, {"riser_count": 2}, {"riser_count": 1.5},
    {"current_speed_m_s": -1}, {"line_weight_n_m": 0}, {"can_mass_kg": math.nan},
    {"compartments": 0}, {"can_height_m": 51}, {"jumper_span_m": math.inf},
    {"jumper_length_m": 80}, {"jumper_length_m": 3000},
])
def test_invalid_or_grounded_geometry(slor, change):
    with pytest.raises(ValueError):
        screen(replace(slor, **change), 0)
