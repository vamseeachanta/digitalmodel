"""Quadratic (C3D10) plate-with-hole Kt and the Tetrahedron 10 node order (#1675).

Gmsh numbers the last two mid-edge nodes of a 10-node tetrahedron on edges
(2, 3) and (1, 3) (zero-based). CalculiX C3D10 expects (1, 3) then (2, 3)
(CalculiX 2.24 manual, section 6.2.7 and Fig. 63; shape functions 9 and 10
in ``src/shape10tet.f``). The same swap is applied in
``digitalmodel.cad.bracket_sweep``.
"""

import json
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.fea.mesh_machine.components.plate_with_hole import (
    MESH_CHANGE_LIMIT_PCT,
    MeshStudy,
    run_mesh_study,
)
from digitalmodel.solvers.calculix import FEMChain
from digitalmodel.solvers.calculix.fem_chain import is_calculix_available

ROOT = Path(__file__).resolve().parents[3]
RECEIPT = ROOT / "docs" / "validation" / "calculix-plate-c3d10-ladder-1675.json"

try:
    import gmsh  # noqa: F401

    GMSH_AVAILABLE = True
except (ImportError, OSError):
    GMSH_AVAILABLE = False

# CalculiX C3D10 mid-edge nodes 5..10 (one-based) on corner pairs, zero-based.
CCX_C3D10_EDGES = ((0, 1), (1, 2), (2, 0), (0, 3), (1, 3), (2, 3))


@pytest.mark.parametrize("order", [0, 3, 1.0, True, "2"])
def test_plate_refuses_a_bad_element_order(tmp_path, order):
    with pytest.raises(ValueError, match="element order"):
        FEMChain(tmp_path).run_plate_validation(element_order=order)


@pytest.mark.skipif(not GMSH_AVAILABLE, reason="Requires gmsh")
def test_c3d10_mid_edge_nodes_follow_calculix_order(tmp_path):
    chain = FEMChain(tmp_path)
    chain.create_plate_with_hole(200.0, 200.0, 10.0, 1.0, 8.0, element_order=2)
    assert set(chain._elements) == {"Tetrahedron 10"}
    conn = chain._elements["Tetrahedron 10"]["connectivity"]
    xyz = chain._nodes[conn]  # (n_elem, 10, 3)
    # Edges away from the curved hole are straight: mid-edge node = midpoint.
    radius = np.hypot(xyz[..., 0], xyz[..., 1]).min(axis=1)
    straight = xyz[radius > 15.0]
    assert len(straight) > 100
    for k, (a, b) in enumerate(CCX_C3D10_EDGES):
        mid = 0.5 * (straight[:, a] + straight[:, b])
        assert np.abs(straight[:, 4 + k] - mid).max() < 1e-9, f"node {5 + k}"


@pytest.mark.slow  # about 2 min (0.625 mm mesh: 364k nodes): outside the PR fast gate
@pytest.mark.timeout(900)
@pytest.mark.skipif(
    not (GMSH_AVAILABLE and is_calculix_available()),
    reason="Requires gmsh and CalculiX (ccx)",
)
def test_native_c3d10_rim_ladder(tmp_path):
    """C3D10 ladder at 200 mm; values are in the receipt JSON."""
    study = run_mesh_study(tmp_path, element_order=2)
    receipt = json.loads(RECEIPT.read_text(encoding="utf-8"))["ladder"]
    assert study.rim_sizes_mm == tuple(receipt["rim_sizes_mm"][:3])
    # Mesh node counts depend on the Gmsh build; Kt is compared loosely.
    assert study.kt == pytest.approx(tuple(receipt["kt"][:3]), rel=5e-3)


def test_c3d10_receipt_agrees_with_the_screen():
    receipt = json.loads(RECEIPT.read_text(encoding="utf-8"))
    ladder = receipt["ladder"]
    assert receipt["issue"].endswith("/issues/1675")
    assert ladder["element_type"] == "C3D10"
    study = MeshStudy(tuple(ladder["rim_sizes_mm"]), tuple(ladder["kt"]))
    assert study.status == receipt["status"]
    assert [round(c, 3) for c in study.changes_pct] == ladder["changes_pct"]
    assert MESH_CHANGE_LIMIT_PCT == receipt["criterion"]["limit_pct"]
    for sxx, kt in zip(ladder["hole_sxx_mpa"], ladder["kt"]):
        assert kt == pytest.approx(sxx / 100.0, rel=1e-12)


def test_c3d10_receipt_states_the_null_order_as_a_reporting_policy():
    """Celik et al. (2008) Eqs. 3a-3c define p for oscillatory triplets.

    Eq. 3a takes |e32 / e21| and Eq. 3c a sign term; q(p) = 0 for constant r.
    On the receipt's Kt this gives p = ln(0.04390 / 0.00877) / ln 2 = 2.3236,
    so the null order is this implementation's monotone-only restriction,
    not a quantity Celik leaves undefined (after-merge read of #8516).
    """
    from math import log

    ladder = json.loads(RECEIPT.read_text(encoding="utf-8"))["ladder"]
    kt3, kt2, kt1 = ladder["kt"]
    e21, e32 = kt2 - kt1, kt3 - kt2
    assert e32 / e21 < 0  # oscillatory convergence (Celik, after Eq. 3c)
    p_celik = log(abs(e32 / e21)) / log(ladder["rim_sizes_mm"][0] / ladder["rim_sizes_mm"][1])
    assert p_celik == pytest.approx(2.3235721919779877, rel=1e-12)
    # The screen still reports no order for an oscillating triplet ...
    study = MeshStudy(tuple(ladder["rim_sizes_mm"]), tuple(ladder["kt"]))
    assert study.observed_order is None and ladder["observed_order_last_three"] is None
    # ... and the receipt must say that is a policy, not Celik's undefinedness.
    basis = ladder["observed_order_basis"]
    assert "not defined" not in basis
    assert "oscillatory" in basis and "policy" in basis
