"""Issue #3843 item 5: interior-drain current handed to rectifier sizing.

All circuit values are synthetic arithmetic inputs, not design criteria.
"""

import json
import math

import pytest

from digitalmodel.cathodic_protection import pipeline_attenuation as pa
from digitalmodel.cathodic_protection import pipeline_rectifier as pr
from digitalmodel.cathodic_protection._experimental import ExperimentalModelError
from digitalmodel.cathodic_protection.iccp_design import (
    RectifierSizingInput,
    rectifier_sizing,
)

LINE = dict(pipeline_od_m=0.6096, wall_thickness_m=0.0127,
            steel_resistivity_ohm_m=1.7e-7, coating_resistance_ohm_m2=10000.0,
            coating_resistance_basis="Illustrative area-specific resistance")
EA, EMIN = 0.65, 0.30
CIRCUIT = dict(ground_bed_resistance_ohm=2.0, structure_coating_resistance_ohm=0.5,
               cable_resistance_ohm=0.3, back_emf_V=2.0, safety_factor=1.25)


@pytest.fixture
def spacing():
    line = pa.line_parameters(**LINE, experimental=True)
    return pa.drain_point_spacing(line, EA, EMIN)


def test_hand_off_matches_hand_check(spacing):
    result = pr.size_interior_drain_rectifier(spacing, **CIRCUIT)
    # Independent transmission-line current: 2 (E_A / Z0) tanh(arccosh(E_A / E_min)).
    r = 1.7e-7 / (math.pi * 0.0127 * (0.6096 - 0.0127))
    g = math.pi * 0.6096 / 10000.0
    current = 2 * EA / math.sqrt(r / g) * math.tanh(math.acosh(EA / EMIN))
    assert current == pytest.approx(5.97, rel=0.005)
    assert result.sizing_input.total_current_A == spacing.interior_drain_current_A
    assert result.sizing.dc_current_A == pytest.approx(current, rel=1e-9)
    # V_dc = (I (R_gb + R_struct + R_cable) + V_emf) x SF = (5.973 x 2.8 + 2) x 1.25 = 23.41 V.
    voltage = (current * (2.0 + 0.5 + 0.3) + 2.0) * 1.25
    assert result.sizing.dc_voltage_V == pytest.approx(23.41, abs=0.01)
    assert result.sizing.dc_voltage_V == pytest.approx(voltage, abs=0.005)
    assert result.sizing.power_W == pytest.approx(voltage * current, abs=0.005)
    assert (result.sizing.recommended_rating_V, result.sizing.recommended_rating_A) == (24.0, 10.0)
    assert result.sizing.exceeds_standard_range is False
    assert result.spacing is spacing


def test_sizing_is_the_existing_calculation(spacing):
    result = pr.size_interior_drain_rectifier(spacing, **CIRCUIT)
    expected_input = RectifierSizingInput(
        total_current_A=spacing.interior_drain_current_A, **CIRCUIT)
    assert result.sizing_input == expected_input
    assert result.sizing == rectifier_sizing(expected_input)


def test_end_to_end_requires_experimental_opt_in():
    with pytest.raises(ExperimentalModelError) as error:
        pa.line_parameters(**LINE)
    assert error.value.model == "stray_current.pipe_attenuation_constant"


@pytest.mark.parametrize("missing", sorted(CIRCUIT))
def test_every_circuit_and_margin_input_is_required(spacing, missing):
    circuit = {key: value for key, value in CIRCUIT.items() if key != missing}
    with pytest.raises(TypeError):
        pr.size_interior_drain_rectifier(spacing, **circuit)


@pytest.mark.parametrize("key", sorted(CIRCUIT))
@pytest.mark.parametrize("value", [-1.0, math.nan, math.inf])
def test_invalid_circuit_inputs(spacing, key, value):
    with pytest.raises(pa.AttenuationValidationError):
        pr.size_interior_drain_rectifier(spacing, **(CIRCUIT | {key: value}))


@pytest.mark.parametrize("update", [dict(ground_bed_resistance_ohm=0.0),
                                    dict(safety_factor=1.0)])
def test_existing_sizing_bounds_are_kept(spacing, update):
    with pytest.raises(pa.AttenuationValidationError):
        pr.size_interior_drain_rectifier(spacing, **(CIRCUIT | update))


def test_only_an_interior_drain_spacing_result_is_accepted(spacing):
    one_sided = pa.insulated_end_profile(spacing.line, EA, 0, spacing.spacing_m / 2)
    for wrong in (one_sided, spacing.interior_drain_current_A):
        with pytest.raises(pa.AttenuationValidationError):
            pr.size_interior_drain_rectifier(wrong, **CIRCUIT)
    degenerate = pa.drain_point_spacing(spacing.line, EA, EA)
    with pytest.raises(pa.AttenuationValidationError):
        pr.size_interior_drain_rectifier(degenerate, **CIRCUIT)


def test_screening_context_is_serialized(spacing):
    data = json.loads(json.dumps(
        pr.size_interior_drain_rectifier(spacing, **CIRCUIT).to_dict(), allow_nan=False))
    assert data["status"] == "screening_only"
    assert data["assumptions"][:3] == ["uniform coating", "constant linear leakage",
                                       "remote earth"]
    assert any("interior drain" in item for item in data["assumptions"])
    assert "#3843" in data["equation_basis"]
    assert data["spacing"]["interior_drain_current_A"] == spacing.interior_drain_current_A
    assert data["sizing_input"]["total_current_A"] == spacing.interior_drain_current_A
    assert data["sizing"]["recommended_rating_V"] == 24.0
    assert "passes" not in data
