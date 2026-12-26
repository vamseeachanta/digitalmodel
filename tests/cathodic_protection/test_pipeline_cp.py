"""Tests for pipeline cathodic protection design."""

import math
from pathlib import Path

import pytest

from digitalmodel.cathodic_protection import dnv_rp_f106
from digitalmodel.cathodic_protection.pipeline_cp import (
    PipelineEnvironment,
    PipelineCPInput,
    anode_spacing,
    holiday_detection_voltage,
    pipeline_current_demand,
)


REPO_ROOT = Path(__file__).resolve().parents[2]


@pytest.fixture(autouse=True)
def f106_citation_page(monkeypatch):
    """Resolve F106 citations against this checkout's committed resolver page.

    The page lives at knowledge/wikis/engineering-standards/wiki/standards/
    dnv-rp-f106.md. Without this, a runner's own wiki configuration (for
    example ~/.config/digitalmodel/paths.json) can select a different
    knowledge base that lacks the page.
    """
    monkeypatch.setenv("LLM_WIKI_PATH", str(REPO_ROOT))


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


def test_anode_spacing_clamp_to_minimum():
    """Very high current demand should respect minimum spacing."""
    result = anode_spacing(
        pipeline_length_m=10000.0,
        current_demand_A=100.0,
        anode_current_output_A=0.5,
        min_spacing_m=50.0,
    )
    assert result.anode_spacing_m >= 50.0


def test_anode_spacing_minimum_pitch_cannot_drop_below_demand():
    """#4276 item 32: 1,000 m, 100 A, 1 A per anode needs 100 anodes; a 100 m
    minimum pitch allows at most 1,000/100 = 10, i.e. 10 A < 100 A."""
    with pytest.raises(ValueError, match="infeasible"):
        anode_spacing(
            pipeline_length_m=1000.0,
            current_demand_A=100.0,
            anode_current_output_A=1.0,
            min_spacing_m=100.0,
        )


def test_anode_spacing_clamp_that_stays_feasible_keeps_demand():
    """Raw pitch 10,000/250 = 40 m is strictly below the 50 m minimum.
    250 anodes are needed (100/0.4); 50 m pitch allows 200 -> infeasible;
    with 0.5 A per anode 200 anodes at exactly 50 m supply 100 A."""
    with pytest.raises(ValueError, match="infeasible"):
        anode_spacing(10000.0, 100.0, 0.4, min_spacing_m=50.0)
    result = anode_spacing(10000.0, 100.0, 0.5, min_spacing_m=50.0)
    assert result.number_of_anodes == 200
    assert result.number_of_anodes * 0.5 >= 100.0


def test_anode_spacing_rejects_nonpositive_output():
    with pytest.raises(ValueError, match="anode_current_output_A"):
        anode_spacing(1000.0, 10.0, 0.0)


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


@pytest.mark.parametrize("length,demand", [(50, 0.1), (300, 1.0), (300, 0)])
def test_conflicting_spacing_bounds_are_refused(length, demand):
    with pytest.raises(ValueError, match="min_spacing_m"):
        anode_spacing(length, demand, 0.5, min_spacing_m=100, max_spacing_m=75)


def test_short_line_has_no_inter_anode_pitch():
    # #4346: one anode covers 50 m. Two would have 50/2 = 25 m pitch.
    result = anode_spacing(50, 0.1, 0.5)
    assert (result.number_of_anodes, result.anode_spacing_m) == (1, 50)
    with pytest.raises(ValueError, match="infeasible"):
        anode_spacing(50, 0.6, 0.5)


def test_spacing_count_preserves_input_precision():
    import numpy as np

    # Review #4346. Three outputs of 0.5 A fall short by 1e-12 A.
    result = anode_spacing(400, 1.500000000001, 0.5)
    assert (result.number_of_anodes, result.anode_spacing_m) == (4, 100)
    # At 300 m a fourth anode cannot fit. Do not round the current down.
    with pytest.raises(ValueError, match="infeasible"):
        anode_spacing(300, 1.500000000001, 0.5)
    # Three outputs of 0.1 A meet 0.3 A at the supplied precision.
    result = anode_spacing(300, np.float32(0.3), np.float32(0.1))
    assert (result.number_of_anodes, result.anode_spacing_m) == (3, 100)


def test_spacing_cap_requires_an_integer_layout():
    # 250/120 requires three segments, but 250/3 < 100 m.
    with pytest.raises(ValueError, match="infeasible"):
        anode_spacing(250, 0.5, 0.5, max_spacing_m=120)
    result = anode_spacing(250, 0.5, 0.5, max_spacing_m=150)
    assert (result.number_of_anodes, result.anode_spacing_m) == (2, 125)


@pytest.mark.parametrize("length", [0, -1, math.inf, math.nan])
def test_invalid_spacing_length(length):
    with pytest.raises(ValueError, match="pipeline_length_m"):
        anode_spacing(length, 0.5, 0.5)


@pytest.mark.parametrize("coating_type", ["FBE", "PE", "ASPHALT"])
@pytest.mark.parametrize("bad", [math.nan, math.inf, -math.inf])
def test_holiday_detection_voltage_refuses_non_finite_thickness(coating_type, bad):
    """Issue #6420: NaN FBE thickness returned nan; NaN PE raised pydantic's error."""
    with pytest.raises(ValueError, match="coating_thickness_mm must be finite"):
        holiday_detection_voltage(bad, coating_type)


@pytest.mark.parametrize("bad", [True, False, "0.4", [0.4], b"0.4"])
def test_holiday_detection_voltage_refuses_non_numeric_thickness(bad):
    with pytest.raises(TypeError, match="coating_thickness_mm must be a real scalar"):
        holiday_detection_voltage(bad, "FBE")


@pytest.mark.parametrize("bad", [None, 1, b"FBE"])
def test_holiday_detection_voltage_refuses_non_text_coating_type(bad):
    with pytest.raises(TypeError, match="coating_type must be a str"):
        holiday_detection_voltage(0.4, bad)


def test_holiday_detection_voltage_numpy_scalars():
    """NumPy scalars give the float result; a NumPy NaN is refused like a float NaN."""
    import numpy as np

    assert holiday_detection_voltage(np.int32(2), "PE") == pytest.approx(20000.0)
    assert holiday_detection_voltage(np.float32(0.4), "FBE") == pytest.approx(
        holiday_detection_voltage(0.4, "FBE"), rel=1e-6
    )
    with pytest.raises(ValueError, match="coating_thickness_mm must be finite"):
        holiday_detection_voltage(np.float64("nan"), "FBE")


def test_spacing_large_capacity_and_tiny_demand():
    # Two 2000 m pitches. The sum of the outputs need not fit a float.
    result = anode_spacing(4000, 1, 1e308)
    assert (result.number_of_anodes, result.current_per_anode_A) == (2, 0.5)
    with pytest.raises(ValueError, match="current_per_anode"):
        anode_spacing(4000, math.ulp(0.0), 1)


@pytest.mark.parametrize("bad", [True, None, "1", [], 10**400], ids=["bool", "none", "text", "empty", "huge"])
def test_spacing_rejects_unusable_scalars_by_name(bad):
    with pytest.raises(ValueError, match="current_demand_A"):
        anode_spacing(300, bad, 0.5)
