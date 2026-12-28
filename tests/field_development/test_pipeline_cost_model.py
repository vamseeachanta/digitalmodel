# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Independent synthetic arithmetic for issue #1740; no market price basis.

Hand calculation for the synthetic inputs below (all rates chosen for testing):
L = 24 m, OD = 1 m, wall = 0.1 m, density = 1000 kg/m^3.
ID = 1 - 2(0.1) = 0.8 m. Annulus = pi/4 (1^2 - 0.8^2) = 0.09 pi m^2.
Mass = 24(1000)(0.09 pi) = 2160 pi kg; at 2 USD/kg, steel = 4320 pi USD.
External area = pi(1)(24) = 24 pi m^2; at 3 USD/m^2, coating = 72 pi USD.
Two 12 m sections have one connecting weld; at 100 USD/weld, weld/NDT = 100 USD.
Evaluated subtotal = 4392 pi + 100 USD; per metre = 183 pi + 100/24 USD/m.
These expressions derive the oracles independently of the calculator.
Other numeric cases below are synthetic boundary, scaling or rejection probes.
"""

from dataclasses import FrozenInstanceError, asdict
from fractions import Fraction
from math import ceil, nextafter, pi

import numpy as np
import pytest

from digitalmodel.economics.pipeline_cost_model import estimate_pipeline_cost


@pytest.fixture
def inputs():
    """Return the explicitly priced synthetic case derived above."""
    return {
        "length_m": 24.0,
        "outer_diameter_m": 1.0,
        "wall_thickness_m": 0.1,
        "steel_density_kg_m3": 1000.0,
        "steel_rate_per_kg": 2.0,
        "coating_rate_per_m2": 3.0,
        "joint_length_m": 12.0,
        "weld_ndt_rate_per_weld": 100.0,
        "currency": "USD",
        "input_provenance": "Synthetic geometry, density and rates for issue #1740",
    }


def test_annulus_mass_and_explicit_costs(inputs):
    result = estimate_pipeline_cost(**inputs)
    assert result.steel_mass_kg == pytest.approx(2160 * pi)
    assert result.steel_cost == pytest.approx(4320 * pi)
    assert result.coating_area_m2 == pytest.approx(24 * pi)
    assert result.coating_cost == pytest.approx(72 * pi)
    assert result.weld_count == 1
    assert result.weld_ndt_cost == pytest.approx(100)
    assert result.total_cost == pytest.approx(4392 * pi + 100)


def test_length_scaling(inputs):
    """Doubling length doubles material; four sections need three welds."""
    result = estimate_pipeline_cost(**{**inputs, "length_m": 48.0})
    assert result.steel_mass_kg == pytest.approx(4320 * pi)
    assert result.steel_cost == pytest.approx(8640 * pi)
    assert result.coating_cost == pytest.approx(144 * pi)
    assert result.weld_count == 3
    assert result.weld_ndt_cost == pytest.approx(300)
    assert result.total_cost == pytest.approx(8784 * pi + 300)


def test_cost_per_length(inputs):
    result = estimate_pipeline_cost(**inputs)
    assert result.cost_per_m == pytest.approx(183 * pi + 100 / 24)


@pytest.mark.parametrize(
    ("length", "welds"),
    [
        (6.0, 0),
        (12.0, 0),
        (nextafter(12.0, float("inf")), 1),
        (24.0, 1),
        (25.0, 2),
    ],
)
def test_weld_count_excludes_end_connections(inputs, length, welds):
    result = estimate_pipeline_cost(**{**inputs, "length_m": length})
    assert result.weld_count == welds
    assert result.weld_ndt_cost == pytest.approx(welds * 100)


@pytest.mark.parametrize(
    ("joint_length", "direction", "welds"),
    [
        (12.2, 0.0, 16),
        (12.2, None, 16),
        (12.2, float("inf"), 16),
        (0.1, 0.0, 16),
        (0.1, None, 17),
        (0.1, float("inf"), 17),
    ],
)
def test_weld_count_at_noninteger_joint_boundaries(
    inputs, joint_length, direction, welds
):
    """Count sections from exact supplied lengths, before quotient rounding."""
    length = 17 * joint_length
    if direction is not None:
        length = nextafter(length, direction)
    exact_ratio = Fraction(str(length)) / Fraction(str(joint_length))
    # At most 17 exact joint lengths need 16 welds (1600 at 100 per weld);
    # above that boundary, 18 sections need 17 welds (1700).
    assert ceil(exact_ratio) - 1 == welds
    result = estimate_pipeline_cost(
        **{
            **inputs,
            "length_m": length,
            "joint_length_m": joint_length,
            "steel_rate_per_kg": 0,
            "coating_rate_per_m2": 0,
        }
    )
    assert result.weld_count == welds
    assert result.weld_ndt_cost == pytest.approx(welds * 100)
    assert result.total_cost == pytest.approx(welds * 100)


def test_units_provenance_and_unevaluated_categories(inputs):
    result = estimate_pipeline_cost(**inputs)
    assert asdict(result.inputs) == inputs
    assert result.units == {
        "steel_mass_kg": "kg",
        "coating_area_m2": "m^2",
        "weld_count": "1",
        "steel_cost": "USD",
        "coating_cost": "USD",
        "weld_ndt_cost": "USD",
        "total_cost": "USD",
        "cost_per_m": "USD/m",
    }
    assert result.category_status == {
        "steel": "EVALUATED",
        "coating": "EVALUATED",
        "weld_ndt": "EVALUATED",
        "installation": "NOT_EVALUATED",
        "remaining_categories": "NOT_EVALUATED",
    }
    with pytest.raises(FrozenInstanceError):
        result.inputs.length_m = 48.0


def test_zero_rates_are_explicit_evaluated_costs(inputs):
    result = estimate_pipeline_cost(
        **{
            **inputs,
            "steel_rate_per_kg": 0,
            "coating_rate_per_m2": 0,
            "weld_ndt_rate_per_weld": 0,
        }
    )
    assert result.steel_mass_kg == pytest.approx(2160 * pi)
    assert result.steel_cost == result.coating_cost == result.weld_ndt_cost == 0
    assert result.total_cost == result.cost_per_m == 0
    assert result.category_status["installation"] == "NOT_EVALUATED"


NUMERIC_INPUTS = (
    "length_m",
    "outer_diameter_m",
    "wall_thickness_m",
    "steel_density_kg_m3",
    "steel_rate_per_kg",
    "coating_rate_per_m2",
    "joint_length_m",
    "weld_ndt_rate_per_weld",
)


@pytest.mark.parametrize("field", NUMERIC_INPUTS)
@pytest.mark.parametrize(
    "value",
    [float("nan"), float("inf"), -float("inf"), True, False, -1.0,
     "1", None, complex(1, 1), np.timedelta64(1, "s"), np.timedelta64(1)],
)
def test_invalid_numeric_inputs(inputs, field, value):
    with pytest.raises(ValueError, match=field):
        estimate_pipeline_cost(**{**inputs, field: value})


@pytest.mark.parametrize(
    "field",
    [
        "length_m", "outer_diameter_m", "wall_thickness_m",
        "steel_density_kg_m3", "joint_length_m",
    ],
)
def test_zero_physical_inputs(inputs, field):
    with pytest.raises(ValueError, match=field):
        estimate_pipeline_cost(**{**inputs, field: 0})


@pytest.mark.parametrize("wall", [0.5, 0.6, 1.0])
def test_wall_must_leave_a_bore(inputs, wall):
    with pytest.raises(ValueError, match="wall_thickness_m"):
        estimate_pipeline_cost(**{**inputs, "wall_thickness_m": wall})


@pytest.mark.parametrize("field", ["currency", "input_provenance"])
@pytest.mark.parametrize("value", ["", "  ", None, True, 1])
def test_metadata_is_required(inputs, field, value):
    with pytest.raises(ValueError, match=field):
        estimate_pipeline_cost(**{**inputs, field: value})


@pytest.mark.parametrize("field", NUMERIC_INPUTS + ("currency", "input_provenance"))
def test_no_implicit_inputs_or_price_defaults(inputs, field):
    del inputs[field]
    with pytest.raises(TypeError, match=field):
        estimate_pipeline_cost(**inputs)


@pytest.mark.parametrize(
    "changes",
    [
        {"length_m": 1e308},  # Finite inputs whose derived mass overflows.
        {"joint_length_m": 1e-308},  # Unrepresentable section ratio.
        {"steel_rate_per_kg": 1e308},  # Unrepresentable steel subtotal.
        {"length_m": 1e-300, "wall_thickness_m": 1e-300},  # Mass underflows.
        {"steel_density_kg_m3": 10**400},  # Not representable as a float.
        {  # Positive coating cost underflows while mass remains representable.
            "length_m": 1e-100,
            "outer_diameter_m": 1e-100,
            "wall_thickness_m": 1e-101,
            "coating_rate_per_m2": 1e-200,
        },
    ],
)
def test_unrepresentable_arithmetic_is_rejected(inputs, changes):
    with pytest.raises(ValueError):
        estimate_pipeline_cost(**{**inputs, **changes})


# --- installed-cost layer (issue #1740) -----------------------------------
from digitalmodel.economics.pipeline_cost_model import (  # noqa: E402
    capex_sensitivity,
    estimate_pipeline_capex,
)


def test_capex_all_categories(inputs):
    """Hand calc: concrete t=0.1 -> pi*0.1*1.1*24 m^3 at 10; 24 m / 12 m/day = 2 d."""
    r = estimate_pipeline_capex(
        concrete_thickness_m=0.1, concrete_rate_per_m3=10.0,
        vessel_day_rate=1000.0, lay_rate_m_per_day=12.0, mobilisation_cost=500.0,
        survey_fixed_cost=50.0, survey_rate_per_km=1000.0,
        shore_approach_cost=700.0, tie_in_cost_per_end=300.0, **inputs,
    )
    b = r.breakdown
    assert b["concrete_coating"] == pytest.approx(pi * 0.1 * 1.1 * 24 * 10)
    assert r.lay_days == pytest.approx(2.0)
    assert b["installation"] == pytest.approx(2500.0)
    assert b["survey"] == pytest.approx(50.0 + 24.0)
    assert b["shore_approach"] == 700.0
    assert b["tie_in_commissioning"] == 600.0
    assert r.total_cost == pytest.approx(sum(b.values()))
    assert r.cost_per_km == pytest.approx(r.total_cost / 0.024)
    assert set(r.category_status.values()) == {"EVALUATED"}


def test_capex_concrete_sits_over_the_anticorrosion_coating(inputs):
    """F4 (#8241): with a 0.005 m anti-corrosion coat on the 1.0 m steel OD the
    concrete bore is 1.01 m, so the concrete volume is pi*0.1*(1.01+0.1)*24 m^3."""
    r = estimate_pipeline_capex(
        concrete_thickness_m=0.1, concrete_rate_per_m3=10.0,
        anticorrosion_coating_thickness_m=0.005, **inputs,
    )
    assert r.breakdown["concrete_coating"] == pytest.approx(pi * 0.1 * 1.11 * 24 * 10, rel=1e-12)
    # Unset, the bore is the steel OD and earlier results are unchanged.
    same = estimate_pipeline_capex(concrete_thickness_m=0.1, concrete_rate_per_m3=10.0, **inputs)
    assert same.breakdown["concrete_coating"] == pytest.approx(pi * 0.1 * 1.1 * 24 * 10, rel=1e-12)


@pytest.mark.parametrize("t_ac", [-0.001, float("nan"), float("inf"), True])
def test_capex_refuses_a_bad_anticorrosion_thickness(inputs, t_ac):
    with pytest.raises(ValueError):
        estimate_pipeline_capex(
            concrete_thickness_m=0.1, concrete_rate_per_m3=10.0,
            anticorrosion_coating_thickness_m=t_ac, **inputs,
        )


def test_capex_refuses_an_anticorrosion_thickness_without_concrete(inputs):
    # The thickness only places the concrete; without the concrete group it would be dropped.
    with pytest.raises(ValueError, match="anticorrosion_coating_thickness_m"):
        estimate_pipeline_capex(anticorrosion_coating_thickness_m=0.005, **inputs)


def test_capex_omitted_categories_not_evaluated(inputs):
    r = estimate_pipeline_capex(**inputs)
    assert r.breakdown["installation"] is None
    assert r.category_status["installation"] == "NOT_EVALUATED"
    assert r.total_cost == pytest.approx(r.base.total_cost)


@pytest.mark.parametrize(
    "kw",
    [
        {"concrete_thickness_m": 0.1},
        {"vessel_day_rate": 1.0},
        {"survey_fixed_cost": 1.0},
        {"tie_in_cost_per_end": 1.0, "tie_in_ends": -1},
        {"vessel_day_rate": 1.0, "lay_rate_m_per_day": 0.0},
    ],
)
def test_capex_rejects_bad_groups(inputs, kw):
    with pytest.raises(ValueError):
        estimate_pipeline_capex(**kw, **inputs)


def test_capex_sensitivity_vessel(inputs):
    cases = [{"vessel_day_rate": d} for d in (1000.0, 2000.0)]
    out = capex_sensitivity(cases, lay_rate_m_per_day=12.0, **inputs)
    a, b = (r.breakdown["installation"] for _, r in out)
    assert b == pytest.approx(2 * a)


@pytest.mark.parametrize(
    "kw",
    [
        {"mobilisation_cost": 500.0},
        {"mobilisation_cost": float("nan")},
        {"tie_in_ends": 4},
        {"tie_in_ends": -1},
    ],
)
def test_capex_refuses_an_input_its_category_would_drop(inputs, kw):
    """#8241 F1, F2: a mobilisation cost without the vessel inputs, or a tie-in
    end count without a per-end cost, was dropped without a note, so the total
    left it out while the caller had supplied it."""
    with pytest.raises(ValueError, match="without"):
        estimate_pipeline_capex(**kw, **inputs)


@pytest.mark.parametrize("where", ["case", "common"])
def test_capex_sensitivity_refuses_an_unknown_key(inputs, where):
    """#8241 F3: a misspelt key raised TypeError from estimate_pipeline_cost,
    not the ValueError the other refusals use, and did not name the case."""
    case = {"vesel_day_rate": 2000.0} if where == "case" else {"vessel_day_rate": 2000.0}
    common = dict(inputs, lay_rate_m_per_day=12.0)
    if where == "common":
        common["vesel_day_rate"] = 1000.0
    with pytest.raises(ValueError, match=r"unknown input 'vesel_day_rate'.*case 0"):
        capex_sensitivity([case], **common)


def test_capex_sensitivity_names_the_failing_case(inputs):
    """#8241 F3: the index points at the case that holds the unknown key."""
    cases = [{"vessel_day_rate": 1000.0}, {"lay_rate_m_per_dya": 6.0}]
    with pytest.raises(ValueError, match=r"unknown input 'lay_rate_m_per_dya' in case 1"):
        capex_sensitivity(cases, lay_rate_m_per_day=12.0, **inputs)


def test_decimal_joint_boundary(inputs):
    # Five 12.2 m sections give four inter-section welds at exactly 61 m.
    inputs.update(length_m=61, joint_length_m=12.2, weld_ndt_rate_per_weld=1000)
    result = estimate_pipeline_cost(**inputs)
    assert result.weld_count == 4
    assert result.weld_ndt_cost == 4000
    assert result.total_cost == pytest.approx(61 * 183 * pi + 4000)
    inputs["length_m"] = nextafter(61, float("inf"))
    assert estimate_pipeline_cost(**inputs).weld_count == 5


def test_lay_rate_is_not_a_duration(inputs):
    day = np.timedelta64(1, "D").astype("timedelta64[ns]")
    with pytest.raises(ValueError, match="lay_rate"):
        estimate_pipeline_capex(**inputs, vessel_day_rate=150000, lay_rate_m_per_day=day)


def test_exact_rational_joint_boundary(inputs):
    inputs.update(length_m=61, joint_length_m=Fraction(61, 5), outer_diameter_m=0.3,
                  wall_thickness_m=0.01, steel_density_kg_m3=7850, weld_ndt_rate_per_weld=1000)
    result = estimate_pipeline_cost(**inputs)
    assert result.weld_count == 4  # five exact sections
    assert result.total_cost == pytest.approx(12897.71, abs=0.005)


@pytest.mark.parametrize("key,value", [
    ("mobilisation_cost", np.ma.masked), ("mobilisation_cost", np.bool_(False)),
    ("tie_in_ends", np.ma.masked),
])
def test_missing_category_requires_valid_default(inputs, key, value):
    with pytest.raises(ValueError, match=key):
        estimate_pipeline_capex(**inputs, **{key: value})
