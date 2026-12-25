"""Unit and error-contract consistency of tug_push_alongside (issue 7718, item 5).

The Deckhand tool ``tug_push_alongside`` reports forces in tonne-force, as
``bollard_pull_required`` does, and takes ship mass in tonnes nowhere, so its
link to ``berthing_energy`` is the tonne: 1 t = 1000 kg and 1 tf = 9.80665 kN.
Comparators are the two existing functions, run on the same load, not new
values.
"""

import math

import pytest

from digitalmodel.tug import constants
from digitalmodel.tug import push_alongside as pa
from digitalmodel.tug.bollard_pull import WindPart, required_bollard_pull
from digitalmodel.tug.fendering import berthing_energy

RHO_AIR = constants.AIR_DENSITY_T_M3 * 1000.0
RHO_WATER = constants.SEAWATER_DENSITY_T_M3 * 1000.0

BASE = {
    "ship_length_m": 200.0,
    "wind_speed_m_s": 0.0,
    "wind_lateral_area_m2": 0.0,
    "wind_lateral_coefficient": 0.0,
    "wind_yaw_moment_coefficient": 0.0,
    "current_speed_m_s": 0.0,
    "current_lateral_area_m2": 0.0,
    "current_lateral_coefficient": 0.0,
    "current_yaw_moment_coefficient": 0.0,
    "tug_forward_position_m": 60.0,
    "tug_aft_position_m": -60.0,
    "tug_bollard_pull_tf": 50.0,
    "push_fraction_of_bollard_pull": 1.0,
    "air_density_kg_per_m3": RHO_AIR,
    "water_density_kg_per_m3": RHO_WATER,
}
BP_ZERO = {
    "wind_parts": [],
    "wind_speed_m_s": 0.0,
    "current_speed_m_s": 0.0,
    "bow_area_m2": 0.0,
    "drag_coefficient": 0.0,
    "beam_m": 30.0,
    "hs_m": 0.0,
    "reflection_coefficient": 0.0,
    "tug_efficiency": 1.0,
}


def total_push_tf(result):
    return sum(p["push_required_tf"] for p in result["positions"].values())


def test_tf_and_gravity_match_bollard_pull_constants():
    assert pa.G == constants.GRAVITY_M_S2
    assert pa.TF_N == pytest.approx(1000.0 * constants.GRAVITY_M_S2, rel=0, abs=0)


def test_current_drag_in_tf_matches_required_bollard_pull():
    push = pa.tug_push_alongside(**{
        **BASE, "current_speed_m_s": 0.8,
        "current_lateral_area_m2": 2400.0, "current_lateral_coefficient": 0.7,
    })
    bp = required_bollard_pull(**{
        **BP_ZERO, "current_speed_m_s": 0.8,
        "bow_area_m2": 2400.0, "drag_coefficient": 0.7,
    })
    assert total_push_tf(push) == pytest.approx(bp.current_t, rel=1e-12)
    assert push["current_force_kn"] == pytest.approx(
        bp.current_t * constants.GRAVITY_M_S2, rel=1e-12)


def test_wind_drag_in_tf_matches_required_bollard_pull():
    # One wind part with Ch = 1 is the drag form 1/2 rho V^2 A Cs.
    push = pa.tug_push_alongside(**{
        **BASE, "wind_speed_m_s": 25.0,
        "wind_lateral_area_m2": 3000.0, "wind_lateral_coefficient": 0.9,
    })
    bp = required_bollard_pull(**{
        **BP_ZERO, "wind_speed_m_s": 25.0,
        "wind_parts": [WindPart(3000.0, 0.9, 1.0)],
    })
    assert total_push_tf(push) == pytest.approx(bp.wind_t, rel=1e-12)


def test_tonne_links_push_force_to_berthing_energy_mass():
    # berthing_energy takes mass in t (1000 kg): 1 t at 1 m/s with all
    # coefficients 1 carries 0.5 kJ. The push screen's tf is the weight of
    # that same tonne under standard gravity.
    e = berthing_energy(1.0, 1.0, 1.0, 1.0, 1.0, 1.0)
    assert e.berthing_energy_kj == pytest.approx(0.5, rel=1e-12)
    assert pa.TF_N / constants.GRAVITY_M_S2 == pytest.approx(1000.0, rel=1e-12)


@pytest.mark.parametrize("overrides", [
    {"wind_speed_m_s": 1e200, "wind_lateral_area_m2": 3000.0,
     "wind_lateral_coefficient": 0.9},
    {"current_speed_m_s": 1e200, "current_lateral_area_m2": 2000.0,
     "current_lateral_coefficient": 0.6},
    {"wind_speed_m_s": 1e150, "wind_lateral_area_m2": 1e300,
     "wind_lateral_coefficient": 0.9},
])
def test_overflow_raises_value_error_like_required_bollard_pull(overrides):
    # required_bollard_pull refuses a non-finite result with ValueError (#6400).
    with pytest.raises(ValueError, match="not finite"):
        required_bollard_pull(**{
            **BP_ZERO, "current_speed_m_s": 1e200,
            "bow_area_m2": 2000.0, "drag_coefficient": 0.6,
        })
    with pytest.raises(ValueError, match="not finite"):
        pa.tug_push_alongside(**{**BASE, **overrides})


def test_finite_results_stay_finite():
    out = pa.tug_push_alongside(**{
        **BASE, "wind_speed_m_s": 20.0, "wind_lateral_area_m2": 3000.0,
        "wind_lateral_coefficient": 0.9, "tugs_forward": 1, "tugs_aft": 1,
    })
    assert math.isfinite(out["lateral_force_kn"])
    assert math.isfinite(out["limiting_wind_speed_m_s"])
