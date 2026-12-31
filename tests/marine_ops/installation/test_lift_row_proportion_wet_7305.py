"""Proportion-wet scaling of the lumped rows of the lift structure catalogue (#7305).

Comparators, the public OrcaFlex theory pages (Orcina, retrieved 25 Dec 2026):
- "6D buoy theory: Overview", section "Proportion wet" (lumped buoys):
  PW = h_wet / h, h_wet = h/2 + (depth of the centre of volume below the
  surface, negative above), 0 <= h_wet <= h; V_wet = PW V; buoyancy
  f_b = rho g V_wet;
  https://www.orcina.com/webhelp/OrcaFlex/Content/html/6Dbuoytheory,Overview.htm
- "6D buoy theory: Lumped buoy added mass, damping and drag": the
  translational added mass uses the instantaneous reference mass PW M_ref;
  the drag factor p is PW for hydrodynamics;
  https://www.orcina.com/webhelp/OrcaFlex/Content/html/6Dbuoytheory,Lumpedbuoyaddedmass,dampinganddrag.htm
The hand values below use the row's height, volume, Ca, Cd and area with
``math`` only.
"""

from __future__ import annotations

import math
from pathlib import Path

import pytest

from digitalmodel.marine_ops.installation.lift_structure_cases import (
    DATABASE_DIR,
    drag_force_n,
    extract_row,
    load_lift_structures,
    lumped_loads_at_depth,
    lumped_proportion_wet,
)

G = 9.80665


@pytest.fixture(scope="module")
def rows():
    return {row["id"]: row for row in load_lift_structures(DATABASE_DIR)}


@pytest.fixture(scope="module")
def cone(rows):
    return rows["orcina-f01-lowered-cone"]


@pytest.mark.parametrize("depth, expected", [
    (-6.0, 0.0),   # centre of volume more than h/2 above the surface: dry
    (-5.0, 0.0),   # bottom of the 10 m buoy at the surface
    (-2.5, 0.25),  # h_wet = 5 - 2.5 = 2.5 m of 10 m
    (0.0, 0.5),    # centre of volume at the surface
    (2.5, 0.75),
    (5.0, 1.0),    # top at the surface
    (8.0, 1.0),    # fully submerged
])
def test_proportion_wet_is_wetted_height_over_height(cone, depth, expected):
    assert cone["height_m"] == 10.0
    assert lumped_proportion_wet(cone, depth) == pytest.approx(expected, abs=1e-15)


def test_loads_scale_with_proportion_wet(cone):
    depth, velocity = 2.5, [0.4, -0.3, 1.2]
    pw = 0.75
    rho, volume = 1025.0, cone["displaced_volume_m3"]
    loads = lumped_loads_at_depth(cone, depth, velocity)
    assert loads["proportion_wet"] == pytest.approx(pw, rel=1e-15)
    assert loads["wetted_volume_m3"] == pytest.approx(pw * 281.762, rel=1e-12)
    assert loads["buoyancy_n"] == pytest.approx(rho * G * pw * volume, rel=1e-12)
    assert loads["weight_in_water_n"] == pytest.approx((300000.0 - rho * pw * volume) * G, rel=1e-12)
    assert loads["added_mass_kg"] == pytest.approx(
        [pw * ca * rho * volume for ca in cone["added_mass_coefficient"]], rel=1e-12)
    speed = math.sqrt(sum(v * v for v in velocity))
    expected_drag = [0.5 * pw * rho * cd * a * v * speed for cd, a, v in
                     zip(cone["drag_coefficient"], cone["drag_area_m2"], velocity)]
    assert loads["drag_force_n"] == pytest.approx(expected_drag, rel=1e-12)


def test_fully_submerged_equals_the_existing_row_checks(cone):
    loads = lumped_loads_at_depth(cone, 20.0, [1.0, 0.5, 0.0])
    assert loads["proportion_wet"] == 1.0
    assert loads["drag_force_n"] == pytest.approx(drag_force_n(cone, [1.0, 0.5, 0.0]), rel=1e-15)


def test_dry_part_carries_only_its_weight(cone):
    loads = lumped_loads_at_depth(cone, -5.0, [1.0, 0.0, 0.0])
    assert loads["buoyancy_n"] == 0.0
    assert loads["weight_in_water_n"] == pytest.approx(300000.0 * G, rel=1e-15)
    assert loads["drag_force_n"] == [0.0, 0.0, 0.0]
    assert loads["added_mass_kg"] == [0.0, 0.0, 0.0]


def test_basis_names_what_is_not_modelled(cone):
    loads = lumped_loads_at_depth(cone, 0.0, [0.0, 0.0, 0.0])
    text = " ".join(loads["not_established"])
    assert "slam" in text and "wave" in text


def test_spar_rows_are_refused(rows):
    with pytest.raises(ValueError, match="lumped"):
        lumped_proportion_wet(rows["orcina-f07-suction-anchor"], 0.0)


@pytest.mark.parametrize("bad", [math.nan, math.inf, "1", True, None])
def test_rejects_non_finite_depth(cone, bad):
    with pytest.raises(ValueError):
        lumped_proportion_wet(cone, bad)


ROOT = Path(__file__).resolve().parents[3]


def test_trapped_water_reference_masses(rows):
    # F01 Trapped water, includes/08_buoys.yml, Buoy2: 72.45 t, 72.45 t, default.
    row = extract_row(ROOT / rows["orcina-f01-trapped-water-pile"]["source_dir"], "Lumped Buoy2")
    loads = lumped_loads_at_depth(row, 0.0, [0.0] * 3)
    assert loads["added_mass_kg"] == pytest.approx(
        [29704.50, 29704.50, 0.5 * 0.08 * 1025 * 21.598449])
    assert row["hydrodynamic_mass_kg"] == [72450, 72450, None]


def test_half_wet_weight_basis(cone):
    from digitalmodel.marine_ops.installation import lift_structure_cases

    loads = lumped_loads_at_depth(cone, 0.0, [0.0] * 3)
    assert loads["weight_in_water_n"] == pytest.approx(1525885.07, abs=0.01)
    change = ROOT / "changelog.d/7305-lumped-proportion-wet.md"
    for text in (lift_structure_cases.__doc__, change.read_text(encoding="utf-8")):
        assert "dry weight minus" in " ".join(text.split())
