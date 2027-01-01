"""Near-bed current at the F109 reference height per hydrodynamic set (#7297).

The surface current is carried down to ``z_r`` above the seabed by one of the
two DNV-RP-C205 (October 2010) profiles held in ``digitalmodel.current_loads``
(register ``current_loads/data/current_basis_register.yml``, both rows
``confirmed``):

- tidal current, Sec. 4.1.4.1: ``v(z) = v(0) ((d + z)/d)^alpha``, alpha = 1/7;
- wind-generated current, Sec. 4.1.4.2-4.1.4.3: ``v(z) = v(0) (d0 + z)/d0`` for
  ``-d0 <= z <= 0``, d0 = 50 m, zero below.

Comparators (tolerances fixed before the run):

- ``closed-form``: each value is recomputed in this file from the printed
  profile, to 1e-12 relative.
- ``conservation``: at ``z_r = d`` (the surface) both profiles return the
  surface current unchanged; the near-bed current never exceeds it.

Surface-current input: API Bulletin 2INT-MET (May 2007), West Gulf of Mexico,
100-year surface current 2.0 m/s for water depth >= 150 m, the cited row of
``data/regional_metocean``.
"""

import pytest

from digitalmodel.subsea.on_bottom_stability.stability_cases import (
    NOT_ESTABLISHED,
    evaluate_case,
    expand_cases,
    hydrodynamic_input_sets,
    near_bed_current,
)

PIPES = [{"name": "p324", "od_m": 0.3239, "wt_m": 0.0127}]
DENSITIES = {"steel_density_kgm3": 7850.0, "coating_density_kgm3": 3040.0,
             "content_density_kgm3": 0.0, "water_density_kgm3": 1025.0}
LOADS = [{"name": "l1", "peak_horizontal_n_per_m": 500.0, "peak_lift_n_per_m": 200.0}]


def _tidal(v0, d, zr):
    return v0 * (zr / d) ** (1.0 / 7.0)


def _wind(v0, d, zr, d0=50.0):
    depth_below_surface = d - zr
    return 0.0 if depth_below_surface >= d0 else v0 * (d0 - depth_below_surface) / d0


def _gom_west(**kwargs):
    return hydrodynamic_input_sets(["gom_west"], return_periods_years=[100],
                                   water_depths_m=[1500], **kwargs)[0]


def test_gom_west_100_year_tidal_profile_at_3_m():
    hset = _gom_west(reference_height_m=3.0, current_profile="power_1_7")
    assert hset["surface_current_m_s"]["value"] == 2.0
    v = hset["near_bed_current_m_s"]
    assert v["value"] == pytest.approx(_tidal(2.0, 1500.0, 3.0), rel=1e-12)
    assert v["value"] == pytest.approx(0.823, abs=5e-4)
    assert v["unit"] == "m/s" and v["height_above_seabed_m"] == 3.0
    assert "Sec. 4.1.4.1" in v["profile_basis"] and "[confirmed]" in v["profile_basis"]
    assert hset["status"] == "incomplete"


def test_gom_west_wind_profile_gives_zero_below_50_m():
    hset = _gom_west(reference_height_m=3.0, current_profile="dnv_wind_linear_d0")
    v = hset["near_bed_current_m_s"]
    assert v["value"] == 0.0
    assert "Sec. 4.1.4.2-4.1.4.3" in v["profile_basis"]
    # The spread between the two profiles is reported whichever is chosen.
    assert v["profile_spread"]["power_1_7"] == pytest.approx(0.823, abs=5e-4)
    assert v["profile_spread"]["dnv_wind_linear_d0"] == 0.0


@pytest.mark.parametrize("d, zr", [(40.0, 3.0), (40.0, 1.0), (120.0, 80.0), (30.0, 0.5)])
def test_both_profiles_match_closed_form(d, zr):
    v = near_bed_current({"value": 1.3}, d, reference_height_m=zr, current_profile="power_1_7")
    assert v["profile_spread"]["power_1_7"] == pytest.approx(_tidal(1.3, d, zr), rel=1e-12)
    assert v["profile_spread"]["dnv_wind_linear_d0"] == pytest.approx(
        _wind(1.3, d, zr), rel=1e-12, abs=1e-15)
    assert all(0.0 <= x <= 1.3 for x in v["profile_spread"].values())


@pytest.mark.parametrize("profile", ["power_1_7", "dnv_wind_linear_d0"])
def test_reference_height_at_surface_returns_surface_current(profile):
    v = near_bed_current({"value": 1.3}, 40.0, reference_height_m=40.0, current_profile=profile)
    assert v["value"] == pytest.approx(1.3, rel=1e-12)


def test_without_reference_height_the_gap_stays():
    v = _gom_west()["near_bed_current_m_s"]
    assert v["value"] == NOT_ESTABLISHED
    assert "reference_height_m" in v["reason"]


def test_surface_current_not_established_carries_its_reason():
    hset = hydrodynamic_input_sets(["north_sea_buchan_deep"], return_periods_years=[100],
                                   water_depths_m=[120], reference_height_m=3.0,
                                   current_profile="power_1_7")[0]
    v = hset["near_bed_current_m_s"]
    assert v["value"] == NOT_ESTABLISHED
    assert "lists no surface current" in v["reason"]


@pytest.mark.parametrize("kwargs", [{"reference_height_m": 3.0},
                                    {"current_profile": "power_1_7"}])
def test_height_and_profile_are_given_together(kwargs):
    with pytest.raises(ValueError, match="together"):
        _gom_west(**kwargs)


@pytest.mark.parametrize("zr", [0.0, -1.0, 1500.5, float("nan"), True, "3"])
def test_bad_reference_height_is_refused(zr):
    with pytest.raises((TypeError, ValueError), match="reference_height_m"):
        near_bed_current({"value": 1.0}, 1500.0, reference_height_m=zr,
                         current_profile="power_1_7")


def test_unknown_profile_is_refused():
    with pytest.raises(ValueError, match="current_profile"):
        near_bed_current({"value": 1.0}, 100.0, reference_height_m=3.0, current_profile="slab")


def test_cases_carry_the_near_bed_current_and_its_limitation():
    hset = _gom_west(reference_height_m=3.0, current_profile="power_1_7")
    cases = expand_cases(
        pipes=PIPES, coating_thicknesses_m=[0.04], soils=["sand_rock"],
        peak_load_sets=LOADS, friction_coefficients={"sand_rock": 0.6}, table="3-6",
        hydrodynamic_sets=[hset], **DENSITIES,
    )
    env_set = cases[0]["environment"]["hydrodynamic_set"]
    assert env_set["near_bed_current_m_s"]["value"] == pytest.approx(0.823, abs=5e-4)
    result = evaluate_case(cases[0])
    assert result["status"] == "incomplete"
    assert hset["near_bed_current_m_s"]["reason"] in result["gaps"]
