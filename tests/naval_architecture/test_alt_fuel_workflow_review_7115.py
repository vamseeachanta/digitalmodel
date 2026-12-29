# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Review of ``alt_fuel_ship_sizing.workflow`` (#7115, report revision H).

F14: ``economics.fuel_price_per_kg`` bypassed the workflow's numeric parser:
the text "nan" gave a NaN fuel cost, ``True`` a price of 1, a negative price a
negative cost, and the text "4750" was accepted where every other input refuses
it. F15: a non-mapping ``fuel``, ``economics``, ``trade_study`` or ``tonnage``
section raised AttributeError instead of naming the section.
"""
import copy

import pytest

from digitalmodel.alt_fuel_ship_sizing.workflow import router

BASE = {
    "basename": "alt_fuel_ship_sizing",
    "alt_fuel_ship_sizing": {
        "route": {"distance_nm": 200.0, "service_speed_kn": 10.0},
        "powering": {"shaft_power_kw": 950.0, "hotel_load_kw": 100.0},
        "efficiency": {"fuel_cell_lhv": 0.5, "electric_drivetrain": 0.95},
        "fuel": {"margin_fraction": 0.10},
        "tank": {"ullage_fraction": 0.08, "length_to_diameter": 5.0,
                 "insulation_heat_flux_w_per_m2": 5.0},
    },
}


def _cfg(tmp_path, **sections):
    cfg = copy.deepcopy(BASE)
    cfg["_config_dir_path"] = str(tmp_path)
    cfg["alt_fuel_ship_sizing"].update(sections)
    return cfg


@pytest.mark.parametrize("price", ["nan", "inf", True, -6.0, "4750"])
def test_f14_fuel_price_is_refused(tmp_path, price):
    with pytest.raises((ValueError, TypeError), match="fuel_price_per_kg"):
        router(_cfg(tmp_path, economics={"fuel_price_per_kg": price}))


@pytest.mark.parametrize("price, expected", [(6.0, 6.0), ("6e0", 6.0), (0.0, 0.0)])
def test_f14_fuel_cost_is_price_times_required_mass(tmp_path, price, expected):
    out = router(_cfg(tmp_path, economics={"fuel_price_per_kg": price}))["alt_fuel_ship_sizing"]
    summary = out["summary"]
    assert summary["fuel_cost"] == pytest.approx(expected * summary["required_fuel_mass_kg"], rel=1e-12)


@pytest.mark.parametrize("section", ["fuel", "economics", "trade_study", "tonnage"])
def test_f15_non_mapping_section_is_named(tmp_path, section):
    with pytest.raises(ValueError, match=f"alt_fuel_ship_sizing {section} must be a mapping"):
        router(_cfg(tmp_path, **{section: [1.0]}))
