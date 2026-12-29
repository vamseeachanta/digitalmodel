"""Extreme-cycle velocity U* of each on-bottom stability hydrodynamic set (#7297).

``U* = k_U Us`` with ``k_U = 0.5 (sqrt(2 ln tau) + 0.5772 / sqrt(2 ln tau))``,
``tau = T / Tu``, ``T = 3 h``: DNV-RP-F109 (October 2010) Eq. (3.15), the form
already used for ``digitalmodel.lookup.f109`` (``docs/lookup/f109/README.md``,
basis table row "k_U").

Comparators (tolerances fixed before the run):

- ``closed-form``: ``k_U`` is recomputed in this file from the printed form, to
  1e-12 relative.
- ``cross-solver``: Eq. (3.15) is the Gumbel approximation of the expected
  largest of ``tau`` Rayleigh amplitudes with ``Us = 2 sigma``. The exact
  expected maximum, integrated numerically here as ``int (1 - F(x)^tau) dx``,
  agrees within 1 % at the Buchan Deep sea state.
- ``conservation``: ``U*`` rises with the sea-state duration at a fixed ``Us``
  and ``Tu`` (more cycles, larger expected maximum).

Sea-state input: Hywind Buchan Deep Metocean Design Basis RE2014-002 Rev 2
Table 3.8, 100-year Hs 13.8 m with associated mean Tp 16.5 s (basis
``assumed``), the cited row of ``data/regional_metocean``.
"""

import math

import pytest
from scipy.integrate import quad

from digitalmodel.subsea.on_bottom_stability.stability_cases import (
    NOT_ESTABLISHED,
    SEA_STATE_DURATION_S,
    evaluate_case,
    expand_cases,
    extreme_cycle_velocity,
    hydrodynamic_input_sets,
    seabed_wave_velocity,
)

PIPES = [{"name": "p324", "od_m": 0.3239, "wt_m": 0.0127}]
DENSITIES = {"steel_density_kgm3": 7850.0, "coating_density_kgm3": 3040.0,
             "content_density_kgm3": 0.0, "water_density_kgm3": 1025.0}
LOADS = [{"name": "l1", "peak_horizontal_n_per_m": 500.0, "peak_lift_n_per_m": 200.0}]


def _buchan(depth):
    return hydrodynamic_input_sets(["north_sea_buchan_deep"], return_periods_years=[100],
                                   water_depths_m=[depth])[0]


def _exact_expected_max_over_us(n):
    """E[max of n Rayleigh amplitudes] / Us with Us = 2 sigma (no shared code)."""
    sigma = 0.5  # Us = 1

    def cdf(x):
        return 1.0 - math.exp(-x * x / (2 * sigma * sigma))

    return quad(lambda x: 1.0 - cdf(x) ** n, 0.0, 12 * sigma, limit=400)[0]


def test_buchan_deep_u_star_from_eq_3_15():
    s = _buchan(120)
    seabed, v = s["seabed_wave_velocity_m_s"], s["extreme_cycle_velocity_m_s"]
    us, tu = seabed["value"], seabed["tu_s"]
    assert SEA_STATE_DURATION_S == 10800.0
    tau = 10800.0 / tu
    r = math.sqrt(2 * math.log(tau))
    k_u = 0.5 * (r + 0.5772 / r)
    assert v["tau"] == pytest.approx(tau, rel=1e-12)
    assert v["k_U"] == pytest.approx(k_u, rel=1e-12)
    assert v["value"] == pytest.approx(k_u * us, rel=1e-12)
    assert v["unit"] == "m/s"
    assert v["inputs"] == {"us_m_s": us, "tu_s": tu, "sea_state_duration_s": 10800.0}
    assert "Eq. (3.15)" in v["method"]
    # Us 0.712 m/s and Tu 17.17 s give tau 629 and k_U 1.875.
    assert v["value"] == pytest.approx(1.335, abs=5e-4)


def test_eq_3_15_within_one_percent_of_the_exact_expected_maximum():
    v = _buchan(120)["extreme_cycle_velocity_m_s"]
    exact = _exact_expected_max_over_us(v["tau"])
    assert v["k_U"] == pytest.approx(exact, rel=0.01)


def test_u_star_rises_with_sea_state_duration():
    seabed = _buchan(120)["seabed_wave_velocity_m_s"]
    values = [extreme_cycle_velocity(seabed, sea_state_duration_s=t)["value"]
              for t in (1800.0, 3600.0, 10800.0, 21600.0)]
    assert values == sorted(values)
    assert len(set(values)) == 4


def test_missing_seabed_velocity_keeps_the_gap_with_its_reason():
    s = hydrodynamic_input_sets(["gom_west"], return_periods_years=[100],
                                water_depths_m=[200])[0]
    v = s["extreme_cycle_velocity_m_s"]
    assert v["value"] == NOT_ESTABLISHED
    assert v["reason"].startswith(f"{NOT_ESTABLISHED}: extreme-cycle velocity U*; Us")
    assert "1000" in v["reason"]  # the region's water-depth gate travels with it
    assert "k_U" not in v


def test_no_seabed_velocity_gives_zero_u_star():
    seabed = seabed_wave_velocity({"value": 0.0}, {"value": 8.0}, 50.0)
    v = extreme_cycle_velocity(seabed)
    assert v["value"] == 0.0
    assert v["k_U"].startswith(NOT_ESTABLISHED)
    assert v["tau"].startswith(NOT_ESTABLISHED)


def test_numeric_us_without_tu_is_a_gap():
    v = extreme_cycle_velocity({"value": 0.5, "tu_s": f"{NOT_ESTABLISHED}: no Tu"})
    assert v["value"] == NOT_ESTABLISHED
    assert "Tu not established (not established: no Tu)" in v["reason"]


@pytest.mark.parametrize("bad", [0.0, -10800.0, float("nan"), True, "3 h"])
def test_bad_sea_state_duration_is_refused(bad):
    seabed = _buchan(120)["seabed_wave_velocity_m_s"]
    with pytest.raises((TypeError, ValueError), match="sea_state_duration_s"):
        extreme_cycle_velocity(seabed, sea_state_duration_s=bad)


def test_u_star_travels_into_the_case_and_t_star_stays_a_gap():
    cases = expand_cases(
        pipes=PIPES, coating_thicknesses_m=[0.04], soils=["sand_rock"], peak_load_sets=LOADS,
        friction_coefficients={"sand_rock": 0.6}, table="3-6", hydrodynamic_sets=[_buchan(120)],
        **DENSITIES,
    )
    hset = cases[0]["environment"]["hydrodynamic_set"]
    assert hset["extreme_cycle_velocity_m_s"]["value"] == pytest.approx(1.335, abs=5e-4)
    result = evaluate_case(cases[0])
    assert result["status"] == "incomplete"
    assert any("T* (F109 Eq. (3.16)" in gap for gap in result["gaps"])
    assert any("U* is k_U times" in gap for gap in result["gaps"])
