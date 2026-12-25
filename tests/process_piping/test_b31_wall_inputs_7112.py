# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""b31_wall_thickness refuses huge integers and wrong code blocks with ValueError (#7112, F5, F6)."""

import pytest

from digitalmodel.process_piping.b31_wall_thickness import (
    B31WallCase, GasPipeline, LiquidPipeline, PowerPiping, compare_b31_wall_thickness,
)

BASE = dict(pressure_pa=10e6, outside_diameter_m=0.27305, corrosion_allowance_m=0.003,
            mill_tolerance_fraction=0.125, smys_pa=358e6, smts_pa=455e6)


@pytest.mark.parametrize("field", ["pressure_pa", "outside_diameter_m", "smys_pa"])
def test_huge_integer_is_value_error(field):
    # Before the fix: OverflowError: int too large to convert to float.
    case = B31WallCase(**{**BASE, field: 10**400}, b31_8=GasPipeline(0.72, 1.0, 1.0))
    with pytest.raises(ValueError, match="too large for a float"):
        compare_b31_wall_thickness(case)


def test_huge_integer_in_a_code_block_is_value_error():
    case = B31WallCase(**BASE, b31_1=PowerPiping(10**400, 1.0, 1.0, 0.4))
    with pytest.raises(ValueError, match="b31_1.allowable_stress_pa"):
        compare_b31_wall_thickness(case)


@pytest.mark.parametrize("block, value", [
    ("b31_1", "x"), ("b31_4", (0.72, 1.0)), ("b31_8", GasPipeline), ("b31_4", GasPipeline(0.72, 1.0, 1.0)),
])
def test_wrong_code_block_type_is_value_error(block, value):
    # Before the fix: AttributeError from reading the block's fields.
    with pytest.raises(ValueError, match=block):
        compare_b31_wall_thickness(B31WallCase(**BASE, **{block: value}))


def test_valid_case_unchanged():
    r = compare_b31_wall_thickness(B31WallCase(**BASE, b31_4=LiquidPipeline(0.72, 1.0)))
    assert r.results[0].nominal_thickness_m == pytest.approx(10e6 * 0.27305 / (2 * 0.72 * 358e6) + 0.003)


def test_huge_integer_in_a_nonnegative_input_is_value_error():
    case = B31WallCase(**{**BASE, "corrosion_allowance_m": 10**400}, b31_4=LiquidPipeline(0.72, 1.0))
    with pytest.raises(ValueError, match="corrosion_allowance_m is too large for a float"):
        compare_b31_wall_thickness(case)
