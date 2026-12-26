"""Wave-surface elevation at the lumped parts of the F01 Manifold block (#7305).

Comparator: a hand calculation from the example's own inputs
(``docs/domains/orcaflex/examples/modular/F01/F01 Manifold block/includes/08_buoys.yml``),
written out here without importing the code under test. Each lumped part has
attitude (0, 0, 0) and centre of volume (0, 0, 0), so its centre of volume
sits at its ``InitialPosition`` in the Main Buoy axes (z up):

- Block B: x 1.7 m, z -1.0 m, height 4 m;
- MudMat Port 1: x -2.1875 m, z -2.1 m, height 0.05 m;
- Roof 24: x -2.1875 m, z 1.1 m, height 0.01 m.

The lumped-buoy proportion wet uses "the depth of the specified centre of
volume below the surface" (Orcina, "6D buoy theory: Overview", "Proportion
wet", retrieved 25 Dec 2026): PW = clamp(h/2 + depth, 0, h) / h. With a
surface elevation eta(x, y) above still water, the depth of a part is
parent_depth - z + eta(x, y).
"""

from __future__ import annotations

from pathlib import Path

import pytest

from digitalmodel.marine_ops.installation.lift_structure_cases import (
    assembly_lumped_hydrodynamics,
)

ROOT = Path(__file__).resolve().parents[3]
MANIFOLD = ROOT / "docs/domains/orcaflex/examples/modular/F01/F01 Manifold block"


def _pw(height, depth):
    return min(max(height / 2.0 + depth, 0.0), height) / height


def test_uniform_elevation_equals_a_deeper_flat_surface():
    flat = assembly_lumped_hydrodynamics(MANIFOLD, "Main Buoy", parent_depth_m=-0.3)
    raised = assembly_lumped_hydrodynamics(MANIFOLD, "Main Buoy", parent_depth_m=-0.5,
                                           surface_elevation_m=lambda x, y: 0.2)
    assert raised["proportion_wet_by_part"] == pytest.approx(flat["proportion_wet_by_part"],
                                                             abs=1e-12)
    assert raised["added_mass_kg"] == pytest.approx(flat["added_mass_kg"], rel=1e-12)
    assert raised["surface_elevation_by_part"]["Block B"] == pytest.approx(0.2, abs=0.0)


def test_sloped_surface_wets_each_part_at_its_own_elevation():
    # eta = 0.1 x: Block B 0.17 m up, depth -0.5 + 1.0 + 0.17 = 0.67 m,
    # h_wet 2.67 of 4.0 = 0.6675; flat it is 0.625.
    hydro = assembly_lumped_hydrodynamics(MANIFOLD, "Main Buoy", parent_depth_m=-0.5,
                                          surface_elevation_m=lambda x, y: 0.1 * x)
    by_part = hydro["proportion_wet_by_part"]
    assert by_part["Block B"] == pytest.approx(_pw(4.0, -0.5 + 1.0 + 0.17), abs=1e-12)
    assert by_part["Block B"] == pytest.approx(0.6675, abs=1e-12)
    # Roof 24 at x -2.1875: depth -0.5 - 1.1 - 0.21875, dry.
    assert by_part["Roof 24"] == 0.0
    assert hydro["surface_elevation_by_part"]["MudMat Port 1"] == pytest.approx(-0.21875,
                                                                               abs=1e-12)


def test_mud_mat_crossing_the_sloped_surface():
    # Parent 2.1 m above still water puts the mud-mat centres at still water.
    # eta = 0.01 x: MudMat Port 1 at x -2.1875, depth -0.021875 m,
    # h_wet 0.025 - 0.021875 = 0.003125 of 0.05 = 0.0625.
    hydro = assembly_lumped_hydrodynamics(MANIFOLD, "Main Buoy", parent_depth_m=-2.1,
                                          surface_elevation_m=lambda x, y: 0.01 * x)
    assert hydro["proportion_wet_by_part"]["MudMat Port 1"] == pytest.approx(0.0625, abs=1e-9)


def test_flat_default_unchanged_and_basis_named():
    flat = assembly_lumped_hydrodynamics(MANIFOLD, "Main Buoy", parent_depth_m=-0.5)
    assert flat["surface_elevation_by_part"] is None
    assert any("flat and static" in s for s in flat["not_established"])
    wave = assembly_lumped_hydrodynamics(MANIFOLD, "Main Buoy", parent_depth_m=-0.5,
                                         surface_elevation_m=lambda x, y: 0.0)
    assert not any("flat and static" in s for s in wave["not_established"])
    assert any("vertical depth" in s for s in wave["not_established"])


def test_elevation_needs_a_parent_depth():
    with pytest.raises(ValueError, match="parent_depth_m"):
        assembly_lumped_hydrodynamics(MANIFOLD, "Main Buoy", surface_elevation_m=lambda x, y: 0.0)


@pytest.mark.parametrize("bad", [float("nan"), float("inf"), True, "0.1", None])
def test_rejects_a_bad_elevation_value(bad):
    with pytest.raises(ValueError, match="surface_elevation_m"):
        assembly_lumped_hydrodynamics(MANIFOLD, "Main Buoy", parent_depth_m=0.0,
                                      surface_elevation_m=lambda x, y: bad)


def test_rejects_a_non_callable_elevation():
    with pytest.raises(ValueError, match="surface_elevation_m"):
        assembly_lumped_hydrodynamics(MANIFOLD, "Main Buoy", parent_depth_m=0.0,
                                      surface_elevation_m=0.2)
