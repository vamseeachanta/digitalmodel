"""Engineering test curve to CalculiX *PLASTIC table, against hand values (#3874)."""

import math

import numpy as np
import pytest

from digitalmodel.solvers.calculix import INPWriter
from digitalmodel.solvers.calculix.plasticity import (
    engineering_to_true,
    plastic_table_from_engineering,
)

E = 210_000.0  # MPa, assumed for the synthetic curve
# Synthetic engineering curve (not test data): yield 420 MPa, UTS 577 MPa at
# 15 % uniform elongation, then a falling (necking) point that must be dropped.
STRAIN = [0.001, 0.002, 0.01, 0.05, 0.15, 0.20]
STRESS = [210.0, 420.0, 440.0, 520.0, 577.0, 560.0]


def test_true_stress_and_strain_hand_values():
    # sigma = s (1 + e); eps = ln(1 + e)
    eps, sigma = engineering_to_true(0.15, 577.0)
    assert sigma == pytest.approx(663.55, abs=1e-9)
    assert eps == pytest.approx(0.13976194237515863, abs=1e-15)
    assert engineering_to_true(0.0, 300.0) == (0.0, 300.0)


def test_table_hand_values_stop_at_uts():
    table = plastic_table_from_engineering(STRAIN, STRESS, E, yield_stress=420.0)
    # Hand values: eps_p = ln(1 + e) - s (1 + e) / E, less the value at yield.
    offset = math.log(1.002) - 420.0 * 1.002 / E
    assert table.plastic_strain_offset == pytest.approx(offset, abs=1e-15)
    assert offset == pytest.approx(-6.0e-6, abs=1e-8)
    expected = [
        (420.84, 0.0),
        (444.4, math.log(1.01) - 444.4 / E - offset),
        (546.0, math.log(1.05) - 546.0 / E - offset),
        (663.55, math.log(1.15) - 663.55 / E - offset),
    ]
    assert len(table.rows) == 4  # the post-UTS point is not converted
    for got, want in zip(table.rows, expected):
        assert got == pytest.approx(want, abs=1e-12)
    assert table.rows[-1][1] == pytest.approx(0.136608178, abs=1e-9)
    assert table.uts_engineering_stress == 577.0
    assert table.uniform_engineering_strain == 0.15


def test_table_feeds_the_plastic_card(tmp_path):
    table = plastic_table_from_engineering(STRAIN, STRESS, E, yield_stress=420.0)
    writer = INPWriter(np.zeros((4, 3)),
                       {"Quadrilateral 4": {"connectivity": np.arange(4).reshape(1, 4)}})
    writer.add_material("S355", E, 0.3)
    writer.add_plasticity("S355", table.rows)
    writer.add_shell_section("ESHELL_S4", "S355", 1.0)
    writer.add_step(nlgeom=True)
    text = writer.write(tmp_path / "coupon.inp").read_text()
    first = text.split("*PLASTIC\n", 1)[1].splitlines()[0]
    assert first == "420.84, 0.0"


@pytest.mark.parametrize(
    "strain, stress, yield_stress",
    [
        ([0.01, 0.01], [400.0, 500.0], 400.0),  # strain not increasing
        ([0.01, 0.02], [300.0, 350.0], 400.0),  # never reaches yield
        ([0.01, 0.02], [500.0, 450.0], 510.0),  # yield above the UTS
        ([0.01], [400.0], 400.0),  # too few points
    ],
)
def test_invalid_curves_rejected(strain, stress, yield_stress):
    with pytest.raises(ValueError):
        plastic_table_from_engineering(strain, stress, E, yield_stress)
