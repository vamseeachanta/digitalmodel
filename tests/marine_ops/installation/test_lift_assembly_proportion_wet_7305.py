"""Proportion wet per part in the lumped sums of the F01 Manifold block (#7305).

Comparator: a hand calculation from the example's own inputs
(``docs/domains/orcaflex/examples/modular/F01/F01 Manifold block/includes/08_buoys.yml``),
written out here without importing the code under test. Every lumped part has
attitude (0, 0, 0) and centre of volume (0, 0, 0), so its centre of volume
sits at its ``InitialPosition`` in the Main Buoy axes (z up):

- 32 mud-mat buoys: z -2.1 m, height 0.05 m, V 0.065625 m3, z drag area
  1.3125 m2 with Cd 1.14, z added-mass coefficient 29.21681168;
- 24 roof buoys: z 1.1 m, height 0.01 m, the same with V 0.013125 m3;
- Block B: z -1.0 m, height 4 m, V 8 m3, drag area 4 m2 on x and y with
  Cd 1.15, Ca 0.68 on each axis.

Proportion wet after the public OrcaFlex theory page (Orcina, "6D buoy
theory: Overview", "Proportion wet", retrieved 25 Dec 2026):
PW = clamp(h/2 + depth, 0, h) / h, depth of the centre of volume below the
surface. Added mass and drag of each part scale with its PW.
"""

from __future__ import annotations

from pathlib import Path

import pytest

from digitalmodel.marine_ops.installation.lift_structure_cases import (
    assembly_lumped_hydrodynamics,
)

ROOT = Path(__file__).resolve().parents[3]
MANIFOLD = ROOT / "docs/domains/orcaflex/examples/modular/F01/F01 Manifold block"
RHO = 1025.0
CA_Z_PLATE = 29.21681168
MUDMAT_V, ROOF_V = 0.065625, 0.013125


def _hand(pw_mudmat, pw_roof, pw_block):
    added = [pw_block * 0.68 * RHO * 8.0] * 2 + [
        CA_Z_PLATE * RHO * (32 * MUDMAT_V * pw_mudmat + 24 * ROOF_V * pw_roof)
        + pw_block * 0.68 * RHO * 8.0]
    cda = [pw_block * 4.0 * 1.15] * 2 + [1.3125 * 1.14 * (32 * pw_mudmat + 24 * pw_roof)]
    return added, cda


@pytest.mark.parametrize("parent_depth, pw", [
    # parent origin 1.0 m down: roof centre 0.1 m above the surface (dry),
    # Block B centre 2.0 m down (h_wet 4.0 of 4.0), mud mats 3.1 m down.
    (1.0, (1.0, 0.0, 1.0)),
    # parent origin 0.5 m above the surface: Block B centre 0.5 m down,
    # h_wet = 2.0 + 0.5 = 2.5 of 4.0 = 0.625; roof 1.6 m above: dry.
    (-0.5, (1.0, 0.0, 0.625)),
    # parent origin 1.1 m down: roof centre at the surface (PW 0.5); Block B
    # centre 2.1 m down (h_wet held to 4.0); mud mats 3.2 m down.
    (1.1, (1.0, 0.5, 1.0)),
    # parent origin 1.1 m above: roof centre 2.2 m above (dry); Block B
    # centre 0.1 m above, h_wet 1.9 of 4.0 = 0.475; mud mats 1.0 m down.
    (-1.1, (1.0, 0.0, 0.475)),
    # parent origin 2.1 m above: mud-mat centres at the surface (PW 0.5);
    # Block B centre 1.1 m above, h_wet 0.9 of 4.0 = 0.225.
    (-2.1, (0.5, 0.0, 0.225)),
])
def test_part_proportion_wet_scales_added_mass_and_drag(parent_depth, pw):
    hydro = assembly_lumped_hydrodynamics(MANIFOLD, "Main Buoy", parent_depth_m=parent_depth)
    added, cda = _hand(*pw)
    assert hydro["added_mass_kg"] == pytest.approx(added, rel=1e-12, abs=1e-9)
    assert hydro["drag_cd_area_m2"] == pytest.approx(cda, rel=1e-12, abs=1e-12)
    by_part = hydro["proportion_wet_by_part"]
    assert by_part["MudMat Port 1"] == pytest.approx(pw[0], abs=1e-12)
    assert by_part["Roof 24"] == pytest.approx(pw[1], abs=1e-12)
    assert by_part["Block B"] == pytest.approx(pw[2], abs=1e-12)
    assert hydro["parent_depth_m"] == parent_depth
    assert not any("partial submergence" in s for s in hydro["not_established"])


def test_deep_parent_equals_the_fully_submerged_sums():
    full = assembly_lumped_hydrodynamics(MANIFOLD, "Main Buoy")
    deep = assembly_lumped_hydrodynamics(MANIFOLD, "Main Buoy", parent_depth_m=50.0)
    for key in ("added_mass_tensor_kg", "drag_cd_area_tensor_m2"):
        assert sum(deep[key], []) == pytest.approx(sum(full[key], []), rel=1e-15)
    assert set(deep["proportion_wet_by_part"].values()) == {1.0}


def test_default_stays_fully_submerged_and_says_so():
    full = assembly_lumped_hydrodynamics(MANIFOLD, "Main Buoy")
    assert full["parent_depth_m"] is None
    assert full["proportion_wet_by_part"] is None
    assert any("partial submergence" in s for s in full["not_established"])


@pytest.mark.parametrize("bad", [float("nan"), float("inf"), True, "1.0"])
def test_rejects_bad_parent_depth(bad):
    with pytest.raises(ValueError, match="parent_depth_m"):
        assembly_lumped_hydrodynamics(MANIFOLD, "Main Buoy", parent_depth_m=bad)
