# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Catalogue leftovers of #5429 and #5428 (job PRO-105, #5432).

Each test fails on main before this change. The rod, pumping-unit and chain
corrections have their tests beside the existing ones:
tests/marine_ops/artificial_lift/test_reference_catalog.py,
tests/scripts/artificial_lift/test_extract_reference_catalogs.py and
tests/marine_ops/marine_engineering/test_component_database.py.
"""
import csv
import math
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[3]
ROPE = ROOT / "src/digitalmodel/data/marine_engineering/aqwa/rope.csv"


def _rope(series):
    with ROPE.open(newline="", encoding="utf-8") as stream:
        return {float(r["diameter_mm"]): r for r in csv.DictReader(stream) if r["series"] == series}


@pytest.mark.parametrize("series,diameter,mbl,below,above", [
    # Same digits, decimal point moved: 5295.51 -> 529.551 and 100.0263 -> 1000.263.
    ("marlow_12", 52, 529.551, 48, 56),
    ("turbo_75", 40, 1000.263, 36, 42),
])
def test_aqwa_rope_decimal_slips_are_corrected(series, diameter, mbl, below, above):
    rows = _rope(series)
    row = rows[diameter]
    assert float(row["mbl_kN"]) == mbl
    assert row["status"] == "estimate"
    # The corrected value lies between its neighbours of the same series.
    assert float(rows[below]["mbl_kN"]) < mbl < float(rows[above]["mbl_kN"])


def test_hyper_xii_rows_convert_the_maker_sheet():
    """34 mm: 45.0 lb per 100 ft and 185,000 lb spliced strength (83.9 t)."""
    rows = _rope("hyper_xii")
    assert len(rows) == 27
    row = rows[34]
    assert float(row["mbl_kN"]) == pytest.approx(185_000 * 4.4482216 / 1000, rel=1e-5)
    assert float(row["mbl_kN"]) / 9.80665 == pytest.approx(83.9, abs=0.05)
    assert float(row["mass_kg_km"]) == pytest.approx(45.0 * 0.45359237 / 30.48 * 1000, rel=1e-5)
    strengths = [float(rows[d]["mbl_kN"]) for d in sorted(rows)]
    assert strengths == sorted(strengths)


def test_plate_buckling_212_shear_coefficient_uses_the_aspect_ratio():
    """k = 5.34 + 4 (b/l)^2: b = 27.6 in, l = 104.04 in gives 5.621 (was 5.732)."""
    from digitalmodel.infrastructure.calculations.plate_buckling import (
        calculate_plate_buckling_212,
    )

    inches = calculate_plate_buckling_212({})
    assert inches["buckling_coefficient_shear"] == pytest.approx(
        5.34 + 4 * (27.6 / 104.04) ** 2, rel=1e-12)
    # Dimensionless: the same plate in millimetres gives the same coefficient.
    millimetres = calculate_plate_buckling_212({
        "PlateThickness": 0.552 * 25.4, "PlateBreadth": 27.6 * 25.4,
        "PlateLength": 104.04 * 25.4,
    })
    assert millimetres["buckling_coefficient_shear"] == pytest.approx(
        inches["buckling_coefficient_shear"], rel=1e-12)
    assert millimetres["critical_stress_shear"] == pytest.approx(
        inches["critical_stress_shear"], rel=1e-12)


def _line_type(**cfg):
    from digitalmodel.solvers.fea_model.LineType_components import LineType

    base = {"OD": 0.171, "Material": "steel", "MassPerUnitLength": 0.1795975}
    return LineType({"cfg": {**base, **cfg}})


def test_steel_hydrodynamic_diameter_reads_orcaflex_mass_in_te_per_m():
    """0.1795975 te/m = 179.5975 kg/m: sqrt(179.5975 * 0.13 * 4 / pi / 1025) = 0.170 m."""
    drag = _line_type().get_dragAndLift()
    expected = round(math.sqrt(179.5975 * 0.13 * 4 / math.pi / 1025), 3)
    assert expected == 0.170
    assert drag["NormalDragLiftDiameter"] == expected
    assert drag["AxialDragLiftDiameter"] == expected
    # Marine growth adds twice its thickness.
    grown = _line_type(MarineGrowthThickness=0.05).get_dragAndLift()
    assert grown["NormalDragLiftDiameter"] == pytest.approx(
        round(math.sqrt(179.5975 * 0.13 * 4 / math.pi / 1025) + 0.1, 3))


@pytest.mark.parametrize("key", ["EA", "EI"])
def test_calculated_stiffness_is_refused_with_a_message(key):
    with pytest.raises(ValueError, match=f"{key}: 'Calculated' is not available"):
        _line_type(**{key: "Calculated"}).get_structure()
