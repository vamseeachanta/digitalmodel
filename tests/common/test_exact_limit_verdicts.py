"""Verdicts at the exact limit: 1 + rounding passes, 1 + 1e-6 does not.

Each sweep reaches its limit through an equivalent closed form, so that the
floating-point utilisation lands a few units in the last place either side of 1.
"""

import itertools
import math

import numpy as np
import pytest

from digitalmodel.common.limits import within_limit
from digitalmodel.fatigue.weld_fatigue_quickcheck import StressBin, weld_fatigue_quickcheck
from digitalmodel.geotechnical.mudmat import mudmat_bearing_capacity
from digitalmodel.marine_operations.towing.design_checks import TowEquipment, check_towing_gear
from digitalmodel.marine_ops.installation.models import OperabilityResult
from digitalmodel.marine_ops.installation.operability import weather_window_operability
from digitalmodel.process_piping.b31_wall_thickness import (
    B31WallCase, GasPipeline, LiquidPipeline, PowerPiping, compare_b31_wall_thickness,
)
from digitalmodel.process_piping.pressure import PressureDesign, pressure_thickness
from digitalmodel.subsea.on_bottom_stability.dnv_rp_f109 import absolute_stability_check
from digitalmodel.subsea.pipeline.api_rp_1111_installation import (
    slay_allowable_bending_strain, slay_bending_check,
)
from digitalmodel.subsea.pipeline.pipeline_pressure import (
    MATERIAL_LIBRARY, api_collapse_pressure, api_combined_loading_external_check,
    api_combined_loading_internal_check, api_external_collapse_check,
)
from digitalmodel.subsea.pipeline.pipeline_pressure_workflow import (
    api_burst_pressure, api_internal_pressure_check,
)
from digitalmodel.tug.fendering import berthing_energy
from digitalmodel.weather_window.forecast import _first_viable_start
from digitalmodel.weather_window.workflow import assess_weather_window

BEYOND = 1.0 + 1e-6
X65 = MATERIAL_LIBRARY["X65"]
WALLS = [0.010 + 0.0005 * i for i in range(20)]


def _internal(k):
    for t in WALLS:
        limit = 0.72 * api_burst_pressure(0.5, t, X65)
        for p_e in (0.3, 3.7):
            yield api_internal_pressure_check(limit * k + p_e, p_e, 0.5, t, X65)["pass"]


def _collapse(k):
    for t in WALLS:
        depth = 0.7 * api_collapse_pressure(0.5, t, X65.SMYS) * 1e6 / (1025.0 * 9.81)
        yield api_external_collapse_check(depth * k, 0.5, t, X65.SMYS)["pass"]


def _combined_internal(k):
    for t in WALLS:
        tension = 0.9 * X65.SMYS * 1e6 * math.pi * (0.5 - t) * t
        yield api_combined_loading_internal_check(5.0, 5.0, tension * k, 0.0, 0.5, t, X65)["pass"]


def _combined_external(k):
    for t, share in itertools.product(WALLS, (0.2, 0.3, 0.6, 0.9)):
        p_e = share * 0.7 * api_collapse_pressure(0.5, t, X65.SMYS)
        strain = (1 - share) * (t / (2 * 0.5)) / 3.33
        yield api_combined_loading_external_check(strain * k, p_e * k, 0.0, 0.5, t, X65.SMYS)["pass"]


def _slay(k):
    for t in WALLS:
        allowable = slay_allowable_bending_strain(0.5, t, X65.SMYS, 0.0, 0.005, "seamless", 2.0)
        radius = 0.5 / (2 * allowable["allowable_strain"] * k / 1.1)
        yield slay_bending_check(
            0.5, 1e6, radius, t=t, SMYS=X65.SMYS, sagbend_depth=0.0, overbend_depth=0.0,
            ovality=0.005, manufacturing="seamless", strain_amplification=1.1,
            bending_safety_factor=2.0)["pass"]


def _on_bottom(k):
    for i in range(20):
        h, z, mu, gamma = 100.0 + 7.3 * i, 50.0 + 3.1 * i, 0.6, 1.4
        yield absolute_stability_check(gamma * (h / mu + z) / k, h, z, mu, gamma).is_stable


def _berthing(k):
    for i in range(20):
        mass, speed = 400.0 + 33.0 * i, 0.15 + 0.01 * i
        rated = 0.5 * mass * speed * speed * 1.5 * 0.7
        yield berthing_energy(mass, speed, rated / k).adequate


def _gear(k):
    for i in range(20):
        newton = 1000 * 9.80665
        bollard = 20.0 + 0.7 * i  # tf; Table 11-18 factor 3, then 1.25 on the leg
        gear = check_towing_gear(TowEquipment(
            bollard * newton, 0.8, 3 * bollard * newton / k, 3.75 * bollard * newton / k))
        yield gear.towline_ok
        yield gear.bridle_ok


def _weld(k):
    for i in range(20):
        cycles = 1.1e4 + 700.0 * i
        # The same cycles as one 25-year block give the same damage.
        whole = weld_fatigue_quickcheck(
            [StressBin(90.0, 25 * cycles), StressBin(60.0, 75 * cycles)], "F",
            design_life_years=25.0, block_years=25.0)
        yield weld_fatigue_quickcheck(
            [StressBin(90.0, cycles), StressBin(60.0, 3 * cycles)], "F",
            design_life_years=25.0, block_years=1.0,
            allowable_damage=whole.total_damage / k).passed


def _wave_height(k):
    for i in range(1, 20):  # i steps of 0.1 m against the limit i / 10
        result = assess_weather_window([i * 0.1 * k] * 4, i / 10, 12.0)
        assert result["num_windows"] == result["num_viable_windows"]
        yield result["screening_status"] == "pass"


def _window_duration(k):
    for i in range(2, 40):
        yield assess_weather_window([1.0] * i, 1.5, i * 7 / 10 * k, 0.7)["operation_fits_window"]


def _forecast_start(k):
    for i in range(1, 20):
        times = list(range(4))
        yield _first_viable_start(times, [i * 0.1 * k] * 4, i / 10, 4 * 0.1 / 0.1) == 0


def _workability(k):
    for total in range(2, 40):
        for calm in range(1, total):
            yield assess_weather_window(
                [1.0] * calm + [9.0] * (total - calm), 1.5, 0.1, 0.7,
                required_workability_pct=calm / total * 100 * k)["screening_status"] == "pass"


def _scatter(k):
    for i in range(1, 40):
        limit = OperabilityResult(i * 0.1 * 0.7, np.array([i * 0.1 * 0.7] * 2), "", 0.0,
                                  {"tp_range_s": np.array([5.0, 10.0])})
        yield weather_window_operability(
            limit, np.array([i * 7 / 100 * k]), np.array([7.0]), np.array([[3.0]])) == 100.0


def _sliding(k):
    for phi, i in itertools.product((20.0, 25.0, 32.0), range(1, 30)):
        load, slope = 100.0 + 41.0 * i, math.sin(math.radians(phi)) / math.cos(math.radians(phi))
        result = mudmat_bearing_capacity(
            4.0, 8.0, 0.0, "drained", 8.0, load, friction_angle_deg=phi,
            horizontal_load_kn=load * slope * k)
        yield result.vertical_capacity_kn > 0.0


def _design(pressure, stress, y=0.0, diameter=0.2):
    return PressureDesign(pressure, diameter, stress, 0.8, 1.0, y, 0.0, 0.0, 0.0)


def _accepted(call, match):
    try:
        call()
    except ValueError as exc:
        assert match in str(exc)
        return False
    return True


# Y = 1 keeps the wall below D/6 at P/(SE) = 0.385.
def _high_pressure_b31_3(k):
    for i in range(20):
        stress = 100e6 + 3.3e6 * i
        yield _accepted(lambda: pressure_thickness(
            _design(stress * (0.385 * 0.8) * k, stress, y=1.0)), "304.1.2(b)")


def _high_pressure_b31_1(k):
    for i in range(20):
        stress = 100e6 + 3.3e6 * i
        case = B31WallCase(stress * (0.385 * 0.8) * k, 0.2, 0.0, 0.0, smts_pa=900e6,
                           b31_1=PowerPiping(stress, 0.8, 1.0, 1.0))
        yield _accepted(lambda: compare_b31_wall_thickness(case), "special consideration")


SWEEPS = [
    _internal, _collapse, _combined_internal, _combined_external, _slay, _on_bottom, _berthing,
    _gear, _weld, _wave_height, _window_duration, _forecast_start, _workability, _scatter, _sliding,
    _high_pressure_b31_3, _high_pressure_b31_1,
]


@pytest.mark.parametrize("sweep", SWEEPS, ids=lambda f: f.__name__.strip("_"))
def test_exact_limit_passes_and_one_part_per_million_beyond_fails(sweep):
    at_limit, beyond = list(sweep(1.0)), list(sweep(BEYOND))
    assert at_limit and at_limit == [True] * len(at_limit)
    assert beyond == [False] * len(beyond)


def _wall_b31_3(ratio, i):
    stress = 100e6 + 3.3e6 * i
    # t = P D / (2 (S E + P Y)) = r D / 6 at P = r S E / (3 - r Y)
    pressure = ratio * 0.8 * stress / (3 - ratio * 0.4)
    return lambda: pressure_thickness(_design(pressure, stress, y=0.4, diameter=0.2 + 0.013 * i))


def _wall_b31_4(ratio, i):
    smys = 241e6 + 7.7e6 * i
    case = B31WallCase(ratio * 0.72 * smys / 3, 0.2 + 0.013 * i, 0.0, 0.0, smys_pa=smys,
                       b31_4=LiquidPipeline(0.72, 1.0))
    return lambda: compare_b31_wall_thickness(case)


def _wall_b31_8(ratio, i):
    smys = 241e6 + 7.7e6 * i
    case = B31WallCase(ratio * 0.6 * smys / 3, 0.2 + 0.013 * i, 0.0, 0.0, smys_pa=smys,
                       b31_8=GasPipeline(0.6, 1.0, 1.0))
    return lambda: compare_b31_wall_thickness(case)


@pytest.mark.parametrize("wall", [_wall_b31_3, _wall_b31_4, _wall_b31_8])
def test_wall_of_exactly_one_sixth_diameter_stays_outside_the_screen(wall):
    """B31.3 304.1.2 gives the equation for t < D/6, so equality is refused."""
    for i in range(30):
        assert not _accepted(wall(1.0, i), "D/6")
        assert not _accepted(wall(BEYOND, i), "D/6")
        assert _accepted(wall(1.0 - 1e-6, i), "D/6")


def test_within_limit_covers_rounding_only():
    assert within_limit(1.0000000000000002, 1.0) and within_limit(0.0, 0.0)
    assert not within_limit(1.000001, 1.0)
    assert not within_limit(1e-30, 0.0)  # no absolute tolerance
    assert not within_limit(math.nan, 1.0) and not within_limit(math.inf, 1.0)
    assert within_limit(np.float64(0.5), 1.0) is True
