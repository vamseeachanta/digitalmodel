"""Anode design checks at geometry, exposure and verification limits."""

import math

import numpy as np
import pytest

from digitalmodel.cathodic_protection import anode_depletion as depletion
from digitalmodel.cathodic_protection import anode_sizing as sizing
from digitalmodel.cathodic_protection import api_651_tank_bottom as tank
from digitalmodel.cathodic_protection import api_rp_1632 as rods
from digitalmodel.cathodic_protection import b401_anode_families as families
from digitalmodel.cathodic_protection import iccp_design as iccp
from digitalmodel.cathodic_protection._experimental import ExperimentalModelError
from digitalmodel.cathodic_protection.anode_selection import CatalogEntry
from digitalmodel.cathodic_protection.astm_g95 import check_disbondment_limit
from digitalmodel.cathodic_protection.b401_component_report import COMPONENT_COLUMNS, COMPONENT_UNITS


def test_explicit_experimental_opt_in():
    with pytest.raises(ExperimentalModelError):
        iccp.iccp_anode_life(10, 4, iccp.AnodeMaterial.GRAPHITE, anode_mass_kg=20, experimental="false")


def sizing_input(**changes):
    data = dict(surface_area_m2=1000, coating_breakdown_factor=.1, final_breakdown_factor=.2,
                current_density_mA_m2=100, design_life_years=10, anode_length_m=1,
                anode_radius_m=.08, anode_net_mass_kg=50, anode_density_kg_m3=2700,
                resistivity_ohm_m=.3, driving_voltage_V=.25)
    return sizing.AnodeSizingInput(**(data | changes))


def test_proximity():
    # 1.3 proximity factor: attribution to B401 2005 Table 10-7 note 1 is
    # ASSUMED, pending confirmation from the authorised edition. The adapter
    # on main already applies this factor. 20 A at end of life.
    inputs = sizing_input(stand_off_clearance_m=.2, stand_off_resistance_factor=1.3)
    result = sizing.design_cp_system(inputs, "2005")
    assert result.number_of_anodes == math.ceil(20 * .209363 * 1.3 / .25)
    assert result.final_anode_resistance_ohm == pytest.approx(.209363 * 1.3, abs=.000002)
    assert result.anode_resistance_ohm == pytest.approx(
        1.3 * sizing.design_cp_system(sizing_input(), "2005").anode_resistance_ohm, abs=.000002)


def test_unsupported_proximity_factor_lists_supported_values():
    with pytest.raises(ValueError, match=r"^stand_off_resistance_factor must be 1\.0 or 1\.3$"):
        sizing.design_cp_system(sizing_input(stand_off_resistance_factor=1.2), "2005")


def test_proximity_inputs_are_real_before_conversion():
    for name in ("stand_off_resistance_factor", "stand_off_clearance_m"):
        for bad in (None, np.bool_(True), True, np.ma.masked, math.nan, math.inf, 1j,
                    np.timedelta64(1, "s"), np.datetime64("2026-01-01"), "bad"):
            with pytest.raises((TypeError, ValueError)):
                sizing_input(**{name: bad})
        assert getattr(sizing_input(**{name: np.int32(1)}), name) == 1.0


def test_bracelet_growth():
    with pytest.raises(ValueError):
        sizing.design_cp_system(sizing_input(
            anode_type="bracelet", anode_length_m=.3, anode_radius_m=.25,
            bracelet_inner_radius_m=.2, anode_exposed_area_m2=.48,
            anode_final_exposed_area_m2=1.5), "2010")


def test_sizing_refuses_non_real_inputs_before_conversion():
    for bad in (None, np.bool_(True), True, np.ma.masked, math.nan, math.inf, 1j,
                np.timedelta64(1, "s"), np.datetime64("2026-01-01"), "bad"):
        for key in sizing.AnodeSizingInput.model_fields:
            with pytest.raises((TypeError, ValueError), match=key):
                sizing_input(**{key: bad})
        with pytest.raises((TypeError, ValueError), match="edition"):
            sizing.design_cp_system(sizing_input(), bad)
        with pytest.raises((TypeError, ValueError), match="input_params"):
            sizing.design_cp_system(bad, "2010")
    assert sizing_input(anode_exposed_area_m2=np.int32(1)).anode_exposed_area_m2 == 1.0


def test_bracelet_length_preserves_inner_face():
    geom = sizing.final_anode_geometry("bracelet", .3, .25, 50, .8, 2700,
                                       inner_radius_m=.2, final_length_m=.3)
    assert geom.resistance(sizing.AnodeType.BRACELET, .3) == pytest.approx(
        .315 * .3 / math.sqrt(2 * math.pi * .2 * .3))


def test_boolean_density():
    with pytest.raises(ValueError, match="density_kg_m3"):
        CatalogEntry(id="A", material="Al-based", net_mass_kg=50, length_m=1,
                     density_kg_m3=True, unit_cost=1)


def test_boolean_current():
    with pytest.raises(ValueError, match="current_density"):
        sizing_input(current_density_mA_m2=True)


def remaining(original, measured, elapsed, current, utilization):
    return depletion.calculate_remaining_life(depletion.AnodeStatus(
        anode_id="A", original_mass_kg=original, current_mass_kg=measured,
        elapsed_years=elapsed, mean_current_A=current, utilization_factor=utilization,
        anode_capacity_Ah_kg=2000))


def test_charge_equals_reserve():
    # Faraday charge balance, 87,600 Ah drawn and available.
    result = remaining(54.75, 11.45, 25, .4, .8)
    assert result.is_depleted
    assert depletion.recommend_inspection_interval(result, 30, 25).urgency == "critical"


def test_life_shortfall():
    result = remaining(100, 78.1, 1, 5, .9)
    assert result.remaining_life_years == pytest.approx(3.11, abs=.01)
    rec = depletion.recommend_inspection_interval(result, 20, 1)
    assert rec.urgency != "routine"
    assert "19" in rec.notes


@pytest.mark.parametrize("design_life,elapsed", [
    (math.nan, 1), (20, math.nan), (None, 1), (20, None), (True, 1), (20, False),
    (math.inf, 1), (0, 0), (20, -1), (20, "1"), (20, 1j),
    (np.timedelta64(20, "Y"), 1), (20, np.bool_(True)),
])
def test_lifetime_inputs_refused(design_life, elapsed):
    # 3.11 years remaining is short of any realistic remaining design life;
    # an invalid lifetime input must not turn the shortfall into "routine".
    result = remaining(100, 78.1, 1, 5, .9)
    with pytest.raises((TypeError, ValueError)):
        depletion.recommend_inspection_interval(result, design_life, elapsed)


def test_lifetime_numpy_integers_accepted():
    result = remaining(100, 78.1, 1, 5, .9)
    rec = depletion.recommend_inspection_interval(result, np.int32(20), np.int64(1))
    assert rec.urgency == "urgent"


@pytest.mark.parametrize("design_life,elapsed", [(None, 1), (math.nan, None)])
def test_critical_needs_no_lifetime(design_life, elapsed):
    # 90 of 100 kg lost: depletion evidence alone establishes "critical".
    result = remaining(100, 10, 1, 5, .9)
    rec = depletion.recommend_inspection_interval(result, design_life, elapsed)
    assert rec.urgency == "critical"


def design_family(mean=.8, years=20, exposure=None, **changes):
    params = dict(name="F", individual_mass_kg=50, length_m=1, electrolyte_resistivity_ohm_m=.3,
                  installed_count=1)
    return families.design_anode_family(
        families.AnodeFamily(**(params | changes)),
        families.FamilyDemand(initial=1, mean=mean, final=1), years, "2021",
        mean_current_years_A_year=exposure)


def test_zinc_density():
    # Royal Society of Chemistry, Zinc (element 30), 7.134 g/cm3.
    result = design_family(.2, 10, material="Zn-based")
    assert result["equivalent_radius_final_m"] == pytest.approx(math.sqrt(5 / (math.pi * .9 * 7134)))
    assert result["current_output_final_A"] == pytest.approx(.97816, abs=.00001)
    assert result["recommended_anode_count"] == 2


@pytest.mark.parametrize("years,exposure", [(20, 0), (20, False), (False, None), (0, None)])
def test_positive_exposure(years, exposure):
    with pytest.raises((TypeError, ValueError)):
        design_family(years=years, exposure=exposure)


def test_short_plate_sides():
    plate = families.AnodeFamily(
        name="P", individual_mass_kg=10, length_m=.5, width_m=.2, thickness_m=.05,
        final_length_m=.5, final_width_m=.2, final_thickness_m=.01,
        electrolyte_resistivity_ohm_m=.3, anode_type="flush_mount")
    demand = families.FamilyDemand(initial=1, mean=.4, final=.75)
    result = families.design_anode_family(plate, demand, 4, "2010")
    assert result["resistance_initial_ohm"] == pytest.approx(.315 * .3 / math.sqrt(.17))
    assert result["recommended_anode_count"] == 1


@pytest.mark.parametrize("checks,ratio", [({}, .9), (dict(mass=True, initial=True, final="False"), .9),
                                           (dict(mass=True, initial=True, final=True), 1.5)])
def test_family_proof(checks, ratio):
    row = dict(checks=checks, governing_ratio=ratio, governing_case="final")
    assert families.overall_family_status({"F": row})["result"] == "FAIL"


@pytest.mark.parametrize("layout", [False, "True", 1, np.bool_(True), None, np.ma.masked])
def test_family_requires_all_supplied_checks(layout):
    checks = dict(mass=True, initial=True, final=True, layout=layout)
    row = dict(checks=checks, governing_case="final", governing_ratio=.9)
    status = families.overall_family_status({"F": row})
    assert status["result"] == "FAIL"
    assert status["checks"]["F"]["layout"] is layout
    row["checks"]["layout"] = True
    row["governing_ratio"] = np.int32(1)
    assert families.overall_family_status({"F": row})["result"] == "PASS"


@pytest.mark.parametrize("ratio", [
    -1, math.nan, math.inf, None, False, np.bool_(True), np.ma.masked,
    np.timedelta64(1, "D"), np.datetime64("2026-01-01"), 1j, "bad",
])
def test_family_invalid_ratio_cannot_pass(ratio):
    checks = dict(mass=True, initial=True, final=True)
    row = dict(checks=checks, governing_case="mass", governing_ratio=ratio)
    assert families.overall_family_status({"F": row})["result"] == "FAIL"


def test_family_missing_ratio_prevents_ranking():
    checks = dict(mass=True, initial=True, final=True)
    row = dict(checks=checks, governing_case="final")
    status = families.overall_family_status({"A": dict(row, governing_ratio=.9), "B": row})
    assert status["result"] == "FAIL"
    assert status["governing_family"] == "B"
    assert status["governing_ratio"] is None


def test_integral_pitch():
    grid = tank.ribbon_grid(21, 1.4)
    assert len(grid.offsets_m) == 15
    assert grid.total_length_m == pytest.approx(248.709, abs=.001)
    assert grid.total_length_m * .034 < math.pi * 10.5**2 * .025


@pytest.mark.parametrize("length,diameter", [(.15, .5), (1, 0), (1, math.nan), (-1, .1)])
def test_rod_dimensions(length, diameter):
    with pytest.raises(ValueError):
        rods.anode_resistance_vertical_rod(10, length, diameter)


@pytest.mark.parametrize("check", [
    lambda: check_disbondment_limit(False, 5),
    lambda: rods.check_protection_potential(False, reference_electrode="zinc", zinc_potential_she_V=-.76),
    lambda: tank.check_center_edge_polarization(False, .2, criterion_V=-.85,
                                                reference_electrode="zinc", zinc_potential_she_V=-.76),
])
def test_measurement_required(check):
    with pytest.raises((TypeError, ValueError)):
        check()


def test_component_units():
    units = dict(zip(COMPONENT_COLUMNS, COMPONENT_UNITS, strict=True))
    assert units["Final"] == "A"
    assert units["Component governing family"] == units["Component governing ratio"] == "-"
