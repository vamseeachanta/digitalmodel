# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""DTMB 5415 particulars from the SIMMAN 2008 geometry page (issue 7715).

Comparators, all independent of the code under test:
- geometric similarity: each model value against the full-scale value over
  the scale lambda = Lpp_full / Lpp_model (lengths / lambda, areas /
  lambda^2, volume / lambda^3);
- Froude number Fn = U / sqrt(g Lpp) against the stated Fn, g = 9.80665 m/s^2
  and 1 kn = 1852/3600 m/s;
- block coefficient CB = displacement / (Lpp B T) against the stated CB.
"""

import math

import pytest

from digitalmodel.naval_architecture import dtmb5415_particulars as dp

G = 9.80665
KN = 1852.0 / 3600.0


def test_full_scale_stated_values():
    full = dp.condition("full_scale")
    assert full["lpp_m"] == 142.00
    assert full["lwl_m"] == 142.18
    assert full["bwl_m"] == 19.06
    assert full["t_m"] == 6.15
    assert full["displacement_m3"] == 8424.4
    assert full["wetted_surface_no_rudder_m2"] == 2972.6
    assert full["cb"] == 0.507
    assert full["cm"] == 0.821
    assert full["lcb_pct_lpp_fwd_positive"] == -0.683


def test_every_value_has_provenance():
    for row in dp.load()["conditions"].values():
        for key, field in row["values"].items():
            assert field["provenance"] in ("stated", "not_established"), key
            if field["provenance"] == "not_established":
                assert field["value"] is None, key


@pytest.mark.parametrize("cid", ["marin_free", "force_pmm_appended",
                                 "force_pmm_bare", "insean_pmm_bare",
                                 "iihr_pmm_bare"])
def test_models_are_geometrically_similar(cid):
    full = dp.condition("full_scale")
    mod = dp.condition(cid)
    lam = full["lpp_m"] / mod["lpp_m"]
    assert mod["lwl_m"] == pytest.approx(full["lwl_m"] / lam, rel=2e-3)
    assert mod["bwl_m"] == pytest.approx(full["bwl_m"] / lam, rel=3e-3)
    assert mod["displacement_m3"] == pytest.approx(
        full["displacement_m3"] / lam ** 3, rel=1.5e-2)


def test_marin_scale_and_wetted_surface():
    full = dp.condition("full_scale")
    marin = dp.condition("marin_free")
    assert full["lpp_m"] / marin["lpp_m"] == pytest.approx(35.480, rel=2e-4)
    assert marin["wetted_surface_no_rudder_m2"] == pytest.approx(
        full["wetted_surface_no_rudder_m2"] / 35.480 ** 2, rel=1e-3)


def test_full_scale_froude_numbers_from_knots():
    full = dp.condition("full_scale")
    for u_kn, fn in zip(full["speeds_kn"], full["froude_numbers"]):
        assert u_kn * KN / math.sqrt(G * full["lpp_m"]) == pytest.approx(
            fn, abs=1e-3)


@pytest.mark.parametrize("cid", ["marin_free", "force_pmm_appended",
                                 "force_pmm_bare"])
def test_model_froude_numbers_match_stated_speeds(cid):
    mod = dp.condition(cid)
    for u, fn in zip(mod["speeds_m_s"], mod["froude_numbers"]):
        assert u / math.sqrt(G * mod["lpp_m"]) == pytest.approx(fn, abs=2e-3)


@pytest.mark.parametrize("cid", ["insean_pmm_bare", "iihr_pmm_bare"])
def test_insean_iihr_speed_column_is_inconsistent_with_stated_fn(cid):
    """Preserved counterexample: the page repeats the FORCE speeds for the
    INSEAN and IIHR models, so U and Fn on Lpp cannot both hold."""
    mod = dp.condition(cid)
    assert dp.speed_fn_consistent(cid) is False
    speeds = dp.speeds_from_froude(cid)
    for fn, u in zip(mod["froude_numbers"], speeds):
        assert u == pytest.approx(fn * math.sqrt(G * mod["lpp_m"]), rel=1e-12)


def test_block_coefficient_from_displacement():
    full = dp.condition("full_scale")
    cb = full["displacement_m3"] / (full["lpp_m"] * full["bwl_m"] * full["t_m"])
    assert cb == pytest.approx(full["cb"], abs=1.5e-3)


def test_holtrop_gaps_are_named():
    gaps = dp.holtrop_input_gaps()
    for name in ("cwp", "abt_m2", "hb_m", "at_m2", "cstern"):
        assert name in gaps
    assert dp.prismatic_coefficient() == pytest.approx(0.507 / 0.821, rel=1e-12)


@pytest.mark.parametrize("cid", ["insean_pmm_bare", "iihr_pmm_bare"])
def test_unestablished_prismatic_coefficient(cid):
    assert dp.prismatic_coefficient(cid) is None


def test_gravity_is_an_assumption():
    # The rounded published value alone does not establish the gravity used.
    assert round(30 * KN / math.sqrt(dp.G * 142), 3) == 0.414
    assert dp.condition("full_scale")["froude_numbers"][-1] == 0.413
    assert "standard gravity is assumed" in dp.__doc__.lower()
