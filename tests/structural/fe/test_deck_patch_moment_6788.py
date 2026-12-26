"""Pure-moment pedestal load solved in CalculiX (#6788); skips without ccx."""

import shutil

import pytest

from digitalmodel.structural.fe.deck_patch import DeckPatch
from digitalmodel.structural.fe.deck_patch_results import pedestal_far_field, solve_calculix


@pytest.mark.skipif(shutil.which("ccx") is None, reason="needs CalculiX (ccx)")
def test_native_pure_moment_pedestal_load_solves(tmp_path):
    # A pure Mx gives nodal force components near 1e-13 N; their repr is 22
    # characters, which CalculiX 2.23 refused before the 20-character fields.
    patch = DeckPatch(length=1000.0, bay_spacing=500.0, n_bays=2, plate_t=10.0,
                      web_h=200.0, web_t=8.0, e_mpa=210000.0, nu=0.3,
                      footprint=(250.0, 750.0, 250.0, 750.0), load_n=1.0,
                      supports={"x0": (1, 2, 3), "x1": (2, 3)},
                      pedestal=(250.0, 250.0, 120.0, 960.0, 15.0),
                      pedestal_load=(0.0, 0.0, 0.0, 4.0e7, 0.0, 0.0))
    xyz, stress = solve_calculix(patch, per_bay=8, work_dir=tmp_path)
    ff = pedestal_far_field(patch, xyz, stress, z=600.0)
    assert ff["bending_rel_diff"] < 0.05
