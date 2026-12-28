"""Hand checks for corrosion, reference scales, coating and fuel-system decisions."""

import math

import numpy as np
import pytest

from digitalmodel.cathodic_protection import (
    coating,
    cp_comparison,
    f103_tables,
)
from digitalmodel.cathodic_protection import (
    corrosion_rate as rates,
)
from digitalmodel.cathodic_protection import (
    cp_monitoring as monitor,
)
from digitalmodel.cathodic_protection import (
    dnv_rp_f106 as f106,
)
from digitalmodel.cathodic_protection import (
    fuel_system_cp as fuel,
)

INVALID = (TypeError, ValueError)
OFFSHORE = monitor.MonitoringEnvironment.OFFSHORE_SUBMERGED


def test_original_co2_model():
    # Sun (2003), Ohio University, Eq. 2-13. No added pH or pressure multiplier.
    for pressure in (1, 10):
        data = rates.CO2CorrosionInput(
            temperature_c=60, co2_partial_pressure_bar=pressure, ph=6
        )
        result = rates.de_waard_milliams_co2(data)
        expected = 10 ** (5.8 - 1710 / 333.15) * pressure**0.67
        assert result.corrosion_rate_mm_yr == pytest.approx(expected, abs=0.00005)
        assert result.fugacity_correction == 1


@pytest.mark.parametrize("flag", ["false", "true", float("nan"), None, 0, 1, np.int32(1)])
def test_ph_flag_requires_boolean(flag):
    data = rates.CO2CorrosionInput(temperature_c=60, co2_partial_pressure_bar=1, ph=6)
    with pytest.raises(TypeError, match="apply_ph_correction"):
        rates.de_waard_milliams_co2(data, apply_ph_correction=flag)


def test_ph_flag_booleans():
    data = rates.CO2CorrosionInput(temperature_c=60, co2_partial_pressure_bar=1, ph=6)
    base = 10 ** (5.8 - 1710 / 333.15)  # 4.647046 mm/year
    for flag, expected in ((False, base), (np.bool_(True), base / 10 ** 0.64)):
        rate = rates.de_waard_milliams_co2(data, apply_ph_correction=flag)
        assert rate.corrosion_rate_mm_yr == pytest.approx(expected, abs=0.00005)


@pytest.mark.parametrize(
    "field, value",
    [
        ("temperature_c", True),
        ("temperature_c", np.timedelta64(60)),
        ("temperature_c", "60"),
        ("co2_partial_pressure_bar", float("inf")),
        ("co2_partial_pressure_bar", np.bool_(True)),
        ("co2_partial_pressure_bar", 1 + 0j),
        ("ph", True),
        ("ph", None),
    ],
)
def test_co2_inputs_refused(field, value):
    fields = {"temperature_c": 60, "co2_partial_pressure_bar": 1, "ph": 6}
    fields[field] = value
    with pytest.raises(INVALID):
        rates.CO2CorrosionInput(**fields)


def test_co2_numpy_integer_inputs():
    data = rates.CO2CorrosionInput(
        temperature_c=np.int32(60), co2_partial_pressure_bar=np.int64(1), ph=np.int32(6)
    )
    assert rates.de_waard_milliams_co2(data).corrosion_rate_mm_yr == pytest.approx(
        4.647, abs=0.00005
    )


def test_diffusion_limit_voltage_balance():
    data = rates.GalvanicCorrosionInput(
        anode_material="zinc",
        anode_corrosion_potential_V=-1.05,
        cathode_corrosion_potential_V=0,
        anode_tafel_slope_V=0.06,
        cathode_tafel_slope_V=0.06,
        anode_corrosion_current_density_A_m2=0.01,
        cathode_corrosion_current_density_A_m2=0.001,
        cathode_limiting_current_density_A_m2=0.1,
        anode_area_m2=1,
        cathode_area_m2=1,
        solution_resistance_ohm=0,
    )
    result = rates.galvanic_corrosion(data, experimental=True)
    assert result.converged
    assert result.anode_potential_V == pytest.approx(-0.987752, abs=1e-6)
    assert abs(result.cathode_potential_V - result.anode_potential_V) < 1e-10


def test_buried_zinc_scale():
    result = monitor.set_alarm_thresholds(
        monitor.ReferenceElectrodeType.ZN,
        monitor.MonitoringEnvironment.ONSHORE_BURIED,
        zinc_potential_she_V=-0.8,
    )
    assert result.underprotection_V == pytest.approx(-0.85 + 0.316 + 0.8)
    assert result.overprotection_V == pytest.approx(-1.2 + 0.316 + 0.8)


@pytest.mark.parametrize("temperature", [90, math.nan])
def test_no_electrode(temperature):
    with pytest.raises(INVALID):
        monitor.select_reference_electrode(OFFSHORE, 25, temperature)


@pytest.mark.parametrize("life", [15, 20])
def test_replacement_interval(life):
    result = monitor.select_reference_electrode(OFFSHORE, life, 20)
    assert result.replacement_interval_years == 10
    assert "1 replacement" in result.notes


@pytest.mark.parametrize("threshold", [50, True, math.nan])
def test_breakdown_threshold(threshold):
    with pytest.raises(INVALID):
        coating.coating_life_estimate("paint_ii", threshold, edition="2021")
    assert (
        coating.coating_life_estimate(
            "paint_ii", 0.5, edition="2021"
        ).estimated_life_years
        == 18
    )


@pytest.mark.parametrize("area", [-100, True, math.inf])
def test_bare_area(area):
    with pytest.raises(INVALID):
        coating.effective_bare_area_coated(area, "paint_ii", 10, edition="2021")


@pytest.mark.parametrize("field", ["installed_mass_kg", "initial_cost"])
def test_numpy_boolean(field):
    data = dict(
        currency="USD",
        annual_costs=(),
        provenance="Synthetic",
        initial_cost=0,
        installed_mass_kg=70,
        mass_provenance="Synthetic",
    )
    data[field] = np.bool_(True)
    with pytest.raises(ValueError, match=field):
        cp_comparison.AlternativeInput(**data)


def test_project_minimum():
    result = f106.validate_thickness("3LPE", 2.1, project_min_thickness_mm=3.0)
    assert result.minimum_thickness_mm == 3
    assert not result.is_valid


@pytest.mark.parametrize("kind", ["ASPHALT", "COAL_TAR"])
def test_enamel_limit(kind):
    # DNV-RP-F106 (October 2003), Annex 1, CDS 5 and 6, §3.2.2,
    # pp. 26 and 28. Both total thickness limits are inclusive.
    # https://rules.dnv.com/docs/pdf/dnvpm/codes/docs/2003-10/Rp-F106.pdf#page=26
    for mm in (5.000, 9.000):
        assert f106.validate_thickness(kind, mm).is_valid
    for mm in (4.900, 4.999, 9.001, 10.000):
        assert not f106.validate_thickness(kind, mm).is_valid


@pytest.mark.parametrize(
    "call,args",
    [
        (f106.select_coating, (40, False, True)),
        (f106.validate_thickness, ("3LPE", math.inf)),
        (f106.holiday_detection_voltage, ("3LPE", math.inf)),
        (f106.select_coating, (40, "false", 20)),
    ],
)
def test_f106_inputs(call, args):
    with pytest.raises(INVALID):
        call(*args)


def test_rod_dimensions():
    with pytest.raises(ValueError):
        fuel.design_ground_bed(4, 50, 0.075, 1.5)
    assert fuel.design_ground_bed(4, 50).ground_bed_resistance_ohm == pytest.approx(
        11.289945
    )


def _pipe(length=100, kind=fuel.CoatingType.FBE):
    return fuel.FuelPipeSegment("S", length, 0.1, kind, 50)


@pytest.mark.parametrize("years", [-2, True, 1.5, math.inf])
def test_exposure_years(years):
    with pytest.raises(INVALID):
        fuel.current_demand_segment(_pipe(), years)


@pytest.mark.parametrize("resistance", [-0.5, math.nan])
def test_supplied_bed(resistance):
    bed = fuel.design_ground_bed(4, 50)
    bed.ground_bed_resistance_ohm = resistance
    with pytest.raises(INVALID):
        fuel.design_rectifier(4, bed)


@pytest.mark.parametrize("length", [True, math.nan])
def test_segment_dimensions(length):
    with pytest.raises(INVALID):
        _pipe(length)


def test_serialized_fbe():
    assert fuel.current_demand_segment(_pipe(kind="fbe")) == pytest.approx(
        math.pi * 10 * 0.22 * 0.0215
    )
    with pytest.raises(ValueError):
        _pipe(kind="unknown")


@pytest.mark.parametrize("temperature", [-999, True])
def test_fluid_temperature(temperature):
    with pytest.raises(INVALID):
        f103_tables.mean_current_density("Non-Buried", temperature, "2019")


@pytest.mark.parametrize("temperature", [-999, True])
@pytest.mark.parametrize("edition", ["2010", "2019"])
@pytest.mark.parametrize(
    "lookup",
    [
        f103_tables.anode_capacity,
        f103_tables.anode_closed_circuit_potential,
        f103_tables.design_driving_voltage,
    ],
)
def test_anode_temperature(lookup, edition, temperature):
    with pytest.raises(INVALID):
        lookup(
            "Al-based",
            environment="sediments",
            edition=edition,
            anode_surface_temperature_c=temperature,
        )


@pytest.mark.parametrize("args", [(None,), ("3A", False)])
def test_joint_identifier(args):
    with pytest.raises(ValueError):
        f103_tables.resolve_field_joint_coating_2019(*args)


@pytest.mark.parametrize("environment", [None, "", float("nan"), True, "seabed"])
def test_alarm_environment_required(environment):
    with pytest.raises(INVALID):
        monitor.set_alarm_thresholds(
            monitor.ReferenceElectrodeType.CU_CUSO4, environment
        )


@pytest.mark.parametrize("electrode", [None, "", float("nan"), "calomel"])
def test_alarm_electrode_required(electrode):
    with pytest.raises(INVALID):
        monitor.set_alarm_thresholds(electrode, OFFSHORE)


@pytest.mark.parametrize("zinc", [True, np.bool_(False), float("nan"), "0.8", 1j])
def test_alarm_zinc_potential(zinc):
    with pytest.raises(INVALID):
        monitor.set_alarm_thresholds(
            monitor.ReferenceElectrodeType.ZN, OFFSHORE, zinc_potential_she_V=zinc
        )


def test_alarm_environment_text():
    # Buried CSE criteria stay in their native basis: -0.850 / -1.200 V.
    result = monitor.set_alarm_thresholds("cu_cuso4", "onshore_buried")
    assert (result.underprotection_V, result.overprotection_V) == (-0.850, -1.200)
