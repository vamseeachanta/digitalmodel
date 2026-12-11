"""Tests for pipeline cathodic protection design."""

import math
from decimal import Decimal

import numpy as np
import pytest

from digitalmodel.cathodic_protection import dnv_rp_f106
from digitalmodel.cathodic_protection.pipeline_cp import (
    PipelineEnvironment,
    PipelineCPInput,
    anode_spacing,
    holiday_detection_voltage,
    pipeline_current_demand,
)


def test_buried_soil_pipeline_current_demand():
    """12-inch pipeline, 10 km, buried in soil with 3% coating breakdown."""
    params = PipelineCPInput(
        outer_diameter_m=0.3048,  # 12 inch
        wall_thickness_m=0.0127,  # 0.5 inch
        length_m=10000.0,
        environment=PipelineEnvironment.BURIED_SOIL,
        coating_breakdown_factor=0.03,
        soil_resistivity_ohm_m=50.0,
    )
    result = pipeline_current_demand(params)

    # Surface area = pi * 0.3048 * 10000 = ~9576 m²
    expected_area = math.pi * 0.3048 * 10000.0
    assert result.total_surface_area_m2 == pytest.approx(expected_area, rel=0.01)

    # Effective bare area = 9576 * 0.03 = ~287 m²
    assert result.effective_bare_area_m2 == pytest.approx(expected_area * 0.03, rel=0.01)

    # Current demand = 287 * 10 / 1000 = ~2.87 A (buried soil = 10 mA/m²)
    assert result.current_demand_A == pytest.approx(2.87, rel=0.05)
    assert result.current_density_mA_m2 == 10.0


def test_seawater_pipeline_higher_current():
    """Submerged seawater pipeline needs much higher current density."""
    soil_params = PipelineCPInput(
        outer_diameter_m=0.3048,
        wall_thickness_m=0.0127,
        length_m=1000.0,
        environment=PipelineEnvironment.BURIED_SOIL,
        coating_breakdown_factor=0.03,
    )
    sea_params = PipelineCPInput(
        outer_diameter_m=0.3048,
        wall_thickness_m=0.0127,
        length_m=1000.0,
        environment=PipelineEnvironment.SUBMERGED_SEAWATER,
        coating_breakdown_factor=0.03,
    )
    soil_result = pipeline_current_demand(soil_params)
    sea_result = pipeline_current_demand(sea_params)

    # Seawater (100 mA/m²) should be 10x soil (10 mA/m²)
    assert sea_result.current_demand_A > soil_result.current_demand_A * 5


def test_anode_spacing_calculation():
    """Anode spacing for a 10 km pipeline with 2.87 A demand and 0.5 A per anode."""
    result = anode_spacing(
        pipeline_length_m=10000.0,
        current_demand_A=2.87,
        anode_current_output_A=0.5,
    )
    # Need ~6 anodes (2.87 / 0.5 = 5.74, ceil = 6)
    assert result.number_of_anodes >= 6
    assert result.anode_spacing_m > 0
    assert result.current_per_anode_A > 0
    # Spacing = 10000 / 6 ≈ 1667 m
    assert result.anode_spacing_m <= 2000.0


@pytest.mark.parametrize(
    "length, demand, output, min_pitch, count",
    [(10000.0, 100.0, 0.5, 50.0, 200), (700.0, 4.2, 0.6, 100.0, 7)],
)
def test_anode_spacing_at_minimum_supplies_demand(length, demand, output, min_pitch, count):
    result = anode_spacing(
        pipeline_length_m=length,
        current_demand_A=demand,
        anode_current_output_A=output,
        min_spacing_m=min_pitch,
    )
    assert result.anode_spacing_m == min_pitch
    assert result.number_of_anodes == count
    assert result.number_of_anodes * output >= demand


@pytest.mark.parametrize(
    "length, demand, output, min_pitch",
    [(300.0, 0.9, 0.3, 100.0), (301.2, 3.0, 1.0, 100.4)],
)
def test_anode_spacing_accepts_decimal_equality(length, demand, output, min_pitch):
    result = anode_spacing(length, demand, output, min_pitch)
    assert result.number_of_anodes == 3
    assert result.anode_spacing_m == min_pitch


def test_anode_spacing_accepts_exact_decimal_maximum():
    result = anode_spacing(500.1, 1.0, 1.0, min_spacing_m=100.0, max_spacing_m=100.02)
    assert result.number_of_anodes == 5
    assert result.anode_spacing_m == 100.02


def test_anode_spacing_rejects_nan_minimum():
    with pytest.raises(ValueError, match="minimum spacing"):
        anode_spacing(1000.0, 1.0, 1.0, min_spacing_m=math.nan)


@pytest.mark.parametrize(
    "length, demand, min_pitch, max_pitch",
    [
        (1000.0, 100.0, 100.0, 2000.0),  # Current requires 10 m pitch.
        (250.0, 1.0, 90.0, 100.0),  # Maximum pitch requires 3 anodes at 83.33 m.
    ],
)
def test_anode_spacing_rejects_infeasible_minimum(length, demand, min_pitch, max_pitch):
    with pytest.raises(ValueError, match="minimum spacing"):
        anode_spacing(length, demand, 1.0, min_pitch, max_pitch)


def test_anode_spacing_reports_installed_pitch_when_maximum_governs():
    demand, output = 1.0, 1.0
    result = anode_spacing(250.0, demand, output, min_spacing_m=80.0, max_spacing_m=100.0)
    assert result.number_of_anodes == 3
    assert result.anode_spacing_m == pytest.approx(250.0 / 3)
    assert 80.0 <= result.anode_spacing_m <= 100.0
    assert result.number_of_anodes * output >= demand


def test_anode_spacing_when_current_demand_governs():
    demand, output = 2.87, 0.5
    result = anode_spacing(1000.0, demand, output, max_spacing_m=250.0)
    assert result.number_of_anodes * output >= demand
    assert result.number_of_anodes == 6


def test_anode_spacing_on_short_line_with_one_anode():
    result = anode_spacing(50.0, 0.1, 0.5)
    assert result.number_of_anodes == 1
    assert result.anode_spacing_m == 100.0
    assert result.current_per_anode_A == pytest.approx(0.1)


@pytest.mark.parametrize("demand", [0.1])
def test_anode_spacing_rejects_conflicting_bounds(demand):
    with pytest.raises(ValueError, match="min_spacing_m.*max_spacing_m"):
        anode_spacing(50.0, demand, 0.5, max_spacing_m=75.0)


@pytest.mark.parametrize(
    "length, demand, rejects",
    [
        (300.0, 0.1 + 0.2, True),  # Supplied demand exceeds decimal capacity.
        (math.nextafter(300.0, math.inf), 0.1, True),  # Length exceeds coverage.
        (math.nextafter(300.0, 0.0), 0.3, False),  # Pre-existing minimum tolerance.
    ],
)
def test_anode_spacing_accepts_roundoff_at_sizing_boundaries(length, demand, rejects):
    if rejects:
        assert Decimal(str(demand)) > 3 * Decimal("0.1") or Decimal(str(length)) > 3 * Decimal("100")
        with pytest.raises(ValueError, match="minimum spacing"):
            anode_spacing(length, demand, 0.1, min_spacing_m=100.0, max_spacing_m=100.0)
        return
    result = anode_spacing(length, demand, 0.1, min_spacing_m=100.0, max_spacing_m=100.0)
    assert result.number_of_anodes == 3
    assert result.anode_spacing_m == 100.0


@pytest.mark.parametrize("integer_type", [np.uint8, np.int8])
def test_anode_spacing_promotes_integer_inputs_before_division(integer_type):
    # Both inputs fit their dtypes, but the count exceeds the float16 range.
    max_pitch = np.float16(1 / 1024)
    with np.errstate(over="raise"):
        result = anode_spacing(integer_type(64), 1.0, 1.0, 0.0, max_pitch)
    assert result.number_of_anodes == 65536
    assert result.anode_spacing_m == max_pitch


@pytest.mark.parametrize("length", [0.0, -1.0])
def test_anode_spacing_rejects_nonpositive_length(length):
    with pytest.raises(ValueError, match="length must be positive"):
        anode_spacing(length, 0.1, 0.5)


@pytest.mark.parametrize("output", [0.0, -1.0])
def test_anode_spacing_rejects_nonpositive_output_for_positive_demand(output):
    with pytest.raises(ValueError, match="output"):
        anode_spacing(1000.0, 10.0, output)


def test_anode_spacing_preserves_genuine_current_shortfall():
    demand, output = 3.000000000002, 1.0
    result = anode_spacing(900.0, demand, output)
    expected_count = math.ceil(Decimal(str(demand)) / Decimal(str(output)))
    assert result.number_of_anodes == expected_count == 4
    assert result.number_of_anodes * output >= demand
    assert result.current_per_anode_A <= output


def test_anode_spacing_preserves_genuine_maximum_pitch_shortfall():
    length, maximum = 300.0000000002, 100.0
    result = anode_spacing(length, 1.0, 1.0, 0.0, maximum)
    expected_count = math.ceil(Decimal(str(length)) / Decimal(str(maximum)))
    assert result.number_of_anodes == expected_count == 4
    assert result.number_of_anodes * Decimal(str(maximum)) >= Decimal(str(length))
    assert result.anode_spacing_m == length / expected_count


def test_anode_spacing_decimal_current_stays_within_rating():
    demand, output = 2.1, 0.7
    result = anode_spacing(900.0, demand, output)
    assert result.number_of_anodes == 3
    expected_current = Decimal(str(demand)) / result.number_of_anodes
    assert Decimal(str(result.current_per_anode_A)) == expected_current
    assert result.current_per_anode_A <= output
    assert result.number_of_anodes * Decimal(str(output)) == Decimal(str(demand))


@pytest.mark.parametrize("demand", [0.0, -1.0])
def test_anode_spacing_no_demand_precedes_conflicting_bounds(demand):
    result = anode_spacing(50.0, demand, 0.5, 100.0, 75.0)
    assert result.number_of_anodes == 1
    assert result.anode_spacing_m == 75.0
    assert result.current_per_anode_A == 0.0


@pytest.mark.parametrize("field", [
    "pipeline_length_m", "current_demand_A", "anode_current_output_A",
    "min_spacing_m", "max_spacing_m",
])
@pytest.mark.parametrize("value", [math.nan, math.inf, -math.inf, "", None, []])
def test_anode_spacing_rejects_nonfinite_and_empty_scalars(field, value):
    kwargs = dict(pipeline_length_m=900.0, current_demand_A=2.0,
                  anode_current_output_A=1.0, min_spacing_m=0.0, max_spacing_m=2000.0)
    kwargs[field] = value
    with pytest.raises(ValueError, match=field):
        anode_spacing(**kwargs)


@pytest.mark.parametrize("minimum", [0.0, -1.0])
def test_anode_spacing_nonpositive_minimum_is_inactive(minimum):
    result = anode_spacing(900.0, 2.0, 1.0, minimum)
    assert result.number_of_anodes == 2
    assert result.anode_spacing_m == 900.0 / 2


@pytest.mark.parametrize("maximum", [0.0, -1.0])
def test_anode_spacing_rejects_nonpositive_maximum(maximum):
    with pytest.raises(ValueError, match="Maximum spacing"):
        anode_spacing(900.0, 1.0, 1.0, -2.0, maximum)


def test_anode_spacing_rejects_overflowed_sizing_ratio():
    with pytest.raises(ValueError, match="sizing ratio"):
        anode_spacing(900.0, 1e308, 1e-308, 0.0)


def test_holiday_detection_voltage_fbe_order_of_magnitude():
    """0.4 mm FBE per NACE SP0490: V = 525 * sqrt(15.75 mil) = 2083 V (~2 kV).

    The old 5 * sqrt(t_um) body gave 100 V, twenty times too low (#2209).
    """
    voltage = holiday_detection_voltage(
        coating_thickness_mm=0.4,
        coating_type="FBE",
    )
    t_mil = 0.4 / 0.0254
    assert voltage == pytest.approx(525.0 * math.sqrt(t_mil), rel=1e-6)
    assert voltage == pytest.approx(2083.0, rel=0.01)
    assert voltage > 1000.0


@pytest.mark.parametrize(
    "coating_type,thickness_mm,f106_type",
    [
        ("PE", 3.0, dnv_rp_f106.CoatingType.THREE_LAYER_PE),
        ("3LPE", 2.0, dnv_rp_f106.CoatingType.THREE_LAYER_PE),
        ("PP", 3.0, dnv_rp_f106.CoatingType.THREE_LAYER_PP),
        ("ASPHALT", 5.0, dnv_rp_f106.CoatingType.ASPHALT_ENAMEL),
        ("coal_tar", 6.0, dnv_rp_f106.CoatingType.COAL_TAR_ENAMEL),
    ],
)
def test_holiday_detection_voltage_agrees_with_f106(
    coating_type, thickness_mm, f106_type
):
    """Non-FBE families delegate to dnv_rp_f106.holiday_detection_voltage."""
    voltage = holiday_detection_voltage(thickness_mm, coating_type)
    expected = dnv_rp_f106.holiday_detection_voltage(f106_type, thickness_mm)
    assert voltage == pytest.approx(expected, rel=1e-9)


def test_holiday_detection_voltage_pe_hand_value():
    """3LPE at 2.0 mm: F106 CDS No.2 rule 10 kV/mm -> 20 kV (cap 25 kV)."""
    assert holiday_detection_voltage(2.0, "PE") == pytest.approx(20000.0)
    assert holiday_detection_voltage(3.0, "PE") == pytest.approx(25000.0)


def test_holiday_detection_voltage_deprecated_wall_thickness_keyword():
    """wall_thickness_mm still works but warns; result equals the new keyword."""
    with pytest.warns(DeprecationWarning, match="coating_thickness_mm"):
        old = holiday_detection_voltage(wall_thickness_mm=0.4, coating_type="FBE")
    assert old == pytest.approx(
        holiday_detection_voltage(coating_thickness_mm=0.4, coating_type="FBE")
    )


def test_holiday_detection_voltage_rejects_bad_inputs():
    with pytest.raises(ValueError, match="required"):
        holiday_detection_voltage(coating_type="FBE")
    with pytest.raises(ValueError, match="positive"):
        holiday_detection_voltage(0.0, "FBE")
    with pytest.warns(DeprecationWarning):
        with pytest.raises(ValueError, match="not both"):
            holiday_detection_voltage(0.4, "FBE", wall_thickness_mm=0.4)
    # F106 has no tabulated rule for polychloroprene (project-specific).
    with pytest.raises(ValueError, match="project-specific"):
        holiday_detection_voltage(1.0, "neoprene")
