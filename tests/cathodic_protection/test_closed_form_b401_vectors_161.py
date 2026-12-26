"""Run the cathodic protection engines against closed-form DNV-RP-B401 and F103 vectors (#161).

The vectors in ``tests/fixtures/test_vectors/cathodic_protection/closed_form_b401.yaml`` are the
B401 design relations (current demand, coating breakdown, net anode mass, Table 10-7 anode
resistance, equivalent radius, anode count) and the F103 protected length, evaluated at chosen
inputs with Python ``math`` outside digitalmodel. Each assertion compares the engine with an
outside formula (comparator class: closed-form).
"""

from __future__ import annotations

import math
from pathlib import Path

import pytest
import yaml

from digitalmodel.cathodic_protection import _kernels as kernel
from digitalmodel.cathodic_protection import dnv_rp_b401 as b401
from digitalmodel.cathodic_protection import dnv_rp_f103 as f103
from digitalmodel.cathodic_protection.anode_sizing import AnodeType, calculate_anode_resistance

FIXTURE = (Path(__file__).resolve().parents[1]
           / "fixtures/test_vectors/cathodic_protection/closed_form_b401.yaml")
DATA = yaml.safe_load(FIXTURE.read_text(encoding="utf-8"))
VECTORS = {v["id"]: v for v in DATA["worked_examples"]}
ED = "2021"


def _close(actual: float, vector: dict, key: str) -> None:
    expected = vector["outputs"][key]
    assert vector["tolerance_kind"] == "relative"
    ok = math.isclose(actual, expected, rel_tol=vector["tolerance"], abs_tol=0.0)
    assert ok, f"{vector['id']} {key}: engine {actual!r}, formula {expected!r}"


def test_fixture_holds_ten_traceable_records():
    assert DATA["source_type"] == "standard"
    assert len(DATA["worked_examples"]) == 10
    assert len(VECTORS) == 10
    for v in VECTORS.values():
        assert v["use_as_test"] is True
        for field in ("source", "source_version", "source_section", "formula", "inputs",
                      "input_units", "outputs", "output_units", "tolerance", "tolerance_basis"):
            assert v.get(field), f"{v['id']} lacks {field}"
        assert set(v["outputs"]) == set(v["output_units"]), v["id"]
        assert set(v["inputs"]) == set(v["input_units"]), v["id"]


def test_current_demand_mean_and_final():
    v = VECTORS["current_demand_mean_final_1"]
    i = v["inputs"]
    f_cm = kernel.coating_breakdown_mean(i["a"], i["b"], i["design_life"])
    f_cf = kernel.coating_breakdown_final(i["a"], i["b"], i["design_life"])
    _close(f_cm, v, "f_cm")
    _close(f_cf, v, "f_cf")
    _close(b401.current_demand(i["area"], i["i_mean"], f_cm, edition=ED), v, "I_cm")
    _close(b401.current_demand(i["area"], i["i_final"], f_cf, edition=ED), v, "I_cf")


def test_coating_breakdown_is_capped_at_bare_steel():
    v = VECTORS["coating_breakdown_cap_1"]
    i = v["inputs"]
    _close(b401.coating_breakdown_factor(i["a"], i["b"], i["t_early"], edition=ED), v, "f_c_early")
    late = b401.coating_breakdown_factor(i["a"], i["b"], i["t_late"], edition=ED)
    _close(late, v, "f_c_late")
    # The uncapped linear value exceeds 1, so the cap is what the late case tests.
    assert v["outputs"]["f_c_late_uncapped"] > 1.0
    assert late == 1.0


def test_anode_mass_requirement():
    v = VECTORS["anode_mass_requirement_1"]
    i = v["inputs"]
    mass = b401.anode_mass_requirement(i["I_cm"], i["design_life"], i["capacity"],
                                       i["utilisation"], edition=ED)
    _close(mass, v, "net_mass")


def test_long_slender_standoff_resistance_and_output():
    v = VECTORS["long_slender_standoff_resistance_1"]
    i = v["inputs"]
    rho, length, radius = i["resistivity"], i["length"], i["radius"]
    assert length >= 4.0 * radius  # validity of the long form
    _close(b401.anode_resistance_slender_standoff(rho, length, radius, edition=ED), v, "R_free")
    _close(b401.anode_resistance_slender_standoff(rho, length, radius, i["proximity_factor"],
                                                  edition=ED), v, "R_close")
    _close(calculate_anode_resistance(AnodeType.STAND_OFF, length, radius, rho), v, "R_free")
    _close(b401.anode_current_output(rho, length, radius, i["driving_voltage"], edition=ED),
           v, "I_free")
    _close(b401.anode_current_output(rho, length, radius, i["driving_voltage"],
                                     i["proximity_factor"], edition=ED), v, "I_close")
    # Table 10-7 note 1 gives 1.3 for a 0.15-0.30 m stand-off; the engine's lookup agrees.
    assert kernel.resistance_proximity_factor(0.20) == i["proximity_factor"]


def test_short_slender_standoff_resistance():
    v = VECTORS["short_slender_standoff_resistance_1"]
    i = v["inputs"]
    assert i["length"] < 4.0 * i["radius"]  # the long form would be outside its range
    _close(b401.anode_resistance_slender_standoff(i["resistivity"], i["length"], i["radius"],
                                                  edition=ED), v, "resistance")


def test_long_flush_resistance():
    v = VECTORS["long_flush_resistance_1"]
    i = v["inputs"]
    assert i["length"] >= 4.0 * i["width"] and i["length"] >= 4.0 * i["thickness"]
    r = calculate_anode_resistance(AnodeType.FLUSH_MOUNT, i["length"], i["width"] / 2.0,
                                   i["resistivity"], width_m=i["width"],
                                   thickness_m=i["thickness"])
    _close(r, v, "resistance")


def test_short_flush_resistance():
    v = VECTORS["short_flush_resistance_1"]
    i = v["inputs"]
    assert i["length"] < 4.0 * i["width"]
    r = calculate_anode_resistance(AnodeType.FLUSH_MOUNT, i["length"], i["width"] / 2.0,
                                   i["resistivity"], width_m=i["width"],
                                   thickness_m=i["thickness"])
    _close(r, v, "resistance")
    _close(i["length"] * i["width"], v, "exposed_area")


def test_equivalent_radius():
    v = VECTORS["equivalent_radius_1"]
    i = v["inputs"]
    _close(kernel.equivalent_radius_from_periphery(i["periphery"]), v, "radius_from_periphery")
    _close(b401.equivalent_radius_from_mass(i["net_mass"], i["length"], i["alloy_density"],
                                            edition=ED), v, "radius_from_mass")


def test_anode_count_by_mass_and_by_current():
    v = VECTORS["anode_count_mass_and_current_1"]
    i, o = v["inputs"], v["outputs"]
    _close(i["total_mass"] / i["anode_net_mass"], v, "mass_ratio")
    _close(i["I_cf"] / i["I_af"], v, "current_ratio")
    assert b401.number_of_anodes(i["total_mass"], i["anode_net_mass"], edition=ED) == o["n_mass"]
    assert b401.number_of_anodes(i["total_mass"], i["anode_net_mass"], round_to_even=True,
                                 edition=ED) == o["n_mass_even"]
    assert kernel.anodes_for_current(i["I_cf"], i["I_af"]) == o["n_current"]


@pytest.mark.parametrize("edition", ["2010", "2019"])
def test_f103_protected_length(edition):
    v = VECTORS["f103_protected_length_1"]
    i = v["inputs"]
    pl = f103.protected_length(i["metallic_drop"], i["wall_thickness"], i["outer_diameter"],
                               i["steel_resistivity"], i["f_cf"], i["i_cm"], edition=edition)
    _close(pl, v, "protected_length")
