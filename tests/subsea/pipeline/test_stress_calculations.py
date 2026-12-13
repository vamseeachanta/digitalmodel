"""Burst wall bases and Method 2 checks for the stress calculations module."""

import importlib.util
import math
from pathlib import Path

import pytest


# The legacy package initializer imports a moved module. Exercise the source
# used by the riser screening cross-check without substituting a calculation.
_source = Path(__file__).resolve().parents[3] / (
    "src/digitalmodel/subsea/pipeline/calculations/stress_calculations.py"
)
_spec = importlib.util.spec_from_file_location("stress_calculations", _source)
stress = importlib.util.module_from_spec(_spec)
_spec.loader.exec_module(stress)
calc = stress.APISTD2RDCalculations

PIPE = dict(outer_diameter=12, inner_diameter=11, yield_strength=65000,
            ultimate_strength=77000, corrosion_allowance=0.1)
FACTORS = {"internalPressure": {"design": 1, "incidentalPressure": 1, "hydroStaticTest": 1}}


def test_pressure_cases_use_their_own_walls():
    burst = calc.calculate_burst_pressure(**PIPE)
    pressures = calc.calculate_design_pressures(burst, FACTORS)
    assert round(burst, 2) == 4408.64
    assert round(pressures["design"], 2) == round(pressures["accidental"], 2) == 4408.64
    assert round(pressures["test"], 2) == 5560.03


def test_separately_supplied_burst_capacities():
    design = float(calc.calculate_burst_pressure(**PIPE))
    nominal = calc.calculate_burst_pressure(**PIPE, include_corrosion=False)
    pressures = calc.calculate_design_pressures(design, FACTORS, uncorroded_burst_pressure=nominal)
    assert pressures == {"design": design, "accidental": design, "test": nominal}


def test_zero_allowance_has_one_capacity():
    burst = calc.calculate_burst_pressure(**(PIPE | {"corrosion_allowance": 0}))
    nominal = calc.calculate_burst_pressure(**PIPE, include_corrosion=False)
    assert calc.calculate_design_pressures(float(burst), FACTORS) == dict.fromkeys(
        ("design", "accidental", "test"), nominal
    )


def test_scalar_with_only_a_test_factor():
    # Same-wall scalar and hydrotest factor from the demo's factor table.
    nominal = calc.calculate_burst_pressure(**PIPE, include_corrosion=False)
    factors = {"internalPressure": {"hydroStaticTest": 1.25}}
    assert calc.calculate_design_pressures(nominal, factors) == {"test": 1.25 * nominal}


@pytest.mark.parametrize("allowance", [(12 - 11) / 2, (12 - 11) / 2 + 0.1])
def test_no_remaining_design_wall(allowance):
    with pytest.raises(ValueError, match="Corrosion allowance too large"):
        calc.calculate_burst_pressure(**(PIPE | {"corrosion_allowance": allowance}))


def test_zero_tension_and_moment():
    assert stress.calculate_utilization(0, 0, 1, 1, 1, "method2") == 0


class BoundaryDisagreement(AssertionError):
    """Only a reproduced disagreement qualifies as the expected failure."""


@pytest.mark.xfail(strict=True, raises=BoundaryDisagreement,
                   reason="The applicable edition's Method 2 equation is not established")
def test_method2_plot_and_check_agree_at_audit_point():
    ty = my = factor = 1
    mp = 4 * my / math.pi
    tension, moment = 0.9 * ty, 0.20 * mp
    # Uniform increments of 0.1 Ty between -Ty and +Ty include the audit point.
    curves = calc.generate_interaction_curves(ty, my, mp, factor, tension_steps=21)
    row = curves.loc[(curves.tension - tension).abs().idxmin()]
    assert row.tension == pytest.approx(tension)
    limit = row.moment_positive_method2
    utilization = stress.calculate_utilization(tension, moment, ty, my, factor, "method2")
    assert math.isfinite(limit) and math.isfinite(utilization)
    if (utilization <= 1) != (moment <= limit):
        assert round(utilization, 4) == 0.9353
        assert round(limit / mp, 5) == 0.15643
        raise BoundaryDisagreement(f"Utilization {utilization:.4f}, plotted limit {limit/mp:.5f} Mp")


# The pipe and unit factors come from audit items 34 and 35. Elastic constants
# come from the stress calculation demo. Each case changes just one input.
COLLAPSE = dict(outer_diameter=12, inner_diameter=11, wall_thickness=(12 - 11) / 2,
                yield_strength=65000, elastic_modulus=30e6, poisson_ratio=0.3,
                fabrication_factor=1)
LIMITS = dict(outer_diameter=12, inner_diameter=11, wall_thickness=(12 - 11) / 2,
              yield_strength=65000, burst_pressure=4408.64, internal_pressure=0,
              external_pressure=0)
CURVES = dict(yield_tension=1, yield_moment=1, plastic_moment=4 / math.pi,
              pressure_corrected_factor=1, tension_steps=21)
CHECK = dict(applied_tension=0, applied_moment=0, yield_tension=1, yield_moment=1,
             pressure_corrected_factor=1)


@pytest.mark.parametrize(("function", "inputs", "field", "options"), [
    pytest.param(function, inputs, field, options, id=f"{function.__name__}-{field}")
    for function, inputs, options in [
        (calc.calculate_burst_pressure, PIPE, {}),
        (calc.calculate_burst_pressure, {"include_corrosion": True}, PIPE),
        (calc.calculate_design_pressures, {"burst_pressure": 4408.64}, {"design_factors": FACTORS}),
        (calc.calculate_design_pressures, {"uncorroded_burst_pressure": 5560.03},
         {"burst_pressure": 4408.64, "design_factors": FACTORS}),
        (calc.calculate_collapse_pressure, COLLAPSE, {}),
        (calc.calculate_method1_limits, LIMITS, {"design_factors": FACTORS, "limit_state": "design"}),
        (calc.generate_interaction_curves, CURVES, {}),
        (stress.calculate_utilization, CHECK, {"method": "method2"}),
        (stress.apply_temperature_derating,
         {"yield_strength": 65000, "ultimate_strength": 77000, "temperature_celsius": 50}, {}),
    ]
    for field in inputs
])
def test_nan_numeric_input(function, inputs, field, options):
    with pytest.raises(ValueError, match=field):
        function(**(inputs | {field: math.nan}), **options)


@pytest.mark.parametrize("field", FACTORS["internalPressure"])
def test_nan_pressure_factor(field):
    with pytest.raises(ValueError, match=field):
        calc.calculate_design_pressures(4408.64, {"internalPressure": {field: math.nan}})


def test_nan_selected_limit_state_factor():
    with pytest.raises(ValueError, match="design"):
        calc.calculate_method1_limits(
            **LIMITS, design_factors={"internalPressure": {"design": math.nan}}, limit_state="design"
        )
