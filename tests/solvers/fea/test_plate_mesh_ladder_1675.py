"""Mesh ladder for the plate-with-hole Kt (#1675).

The domain study holds the rim mesh size fixed at r/8. This ladder holds the
domain fixed and halves the rim element size, so the mesh change of Kt is
measured on its own.
"""

import json
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.fea.mesh_machine.components.plate_with_hole import (
    MESH_CHANGE_LIMIT_PCT,
    HoleStudy,
    MeshStudy,
    run_mesh_study,
)
from digitalmodel.solvers.calculix import FEMChain
from digitalmodel.solvers.calculix.fem_chain import is_calculix_available

ROOT = Path(__file__).resolve().parents[3]
RECEIPT = ROOT / "docs" / "validation" / "calculix-plate-mesh-ladder-1675.json"
QUALIFICATION = ROOT / "docs" / "validation" / "calculix-plate-native-qualification.json"

try:
    import gmsh  # noqa: F401

    GMSH_AVAILABLE = True
except (ImportError, OSError):
    GMSH_AVAILABLE = False


def test_mesh_change_and_observed_order_by_hand():
    assert MESH_CHANGE_LIMIT_PCT == 2
    # Hand inputs, not solver stresses. Rim sizes halve, so r = 2.
    # e21 = 3.00 - 2.96 = 0.04, e32 = 2.96 - 2.80 = 0.16; p = ln(4)/ln(2) = 2.
    # Extrapolated Kt = (4 * 3.00 - 2.96) / 3 = 3.0133...
    study = MeshStudy((2.5, 1.25, 0.625), (2.80, 2.96, 3.00))
    assert study.refinement_ratio == pytest.approx(2.0)
    assert study.changes_pct == pytest.approx((100 * 0.16 / 2.96, 100 * 0.04 / 3.00))
    assert study.observed_order == pytest.approx(2.0)
    assert study.extrapolated_kt == pytest.approx((4 * 3.00 - 2.96) / 3)
    assert study.status == "NUMERICALLY_CONVERGED"


def test_equal_decimal_changes_are_indistinguishable_from_zero_order():
    # 302, 301 and 300 MPa at 100 MPa nominal give equal changes of 0.01.
    study = MeshStudy((2.5, 1.25, 0.625), (3.02, 3.01, 3.00))
    assert study.observed_order is None
    assert study.extrapolated_kt is None


def test_unconverged_and_oscillating_ladders():
    # 3 % over the last two meshes is above the 2 % limit.
    study = MeshStudy((2.5, 1.25, 0.625), (2.70, 2.85, 2.94))
    assert study.changes_pct[-1] == pytest.approx(100 * 0.09 / 2.94)
    assert study.status == "NOT_ESTABLISHED"
    # Oscillating differences have no observed order and no extrapolation.
    study = MeshStudy((2.5, 1.25, 0.625), (2.90, 3.00, 2.98))
    assert study.observed_order is None
    assert study.extrapolated_kt is None
    assert study.status == "NUMERICALLY_CONVERGED"  # by the change limit only
    # Differences that grow under refinement (3 + 0.025 / h) have no
    # positive order: no order and no extrapolation (Codex review, #8432).
    study = MeshStudy((2.5, 1.25, 0.625), (3.01, 3.02, 3.04))
    assert study.observed_order is None
    assert study.extrapolated_kt is None
    # Two meshes give a change but no order.
    study = MeshStudy((2.5, 1.25), (2.90, 2.95))
    assert study.observed_order is None
    # Exactly 2 % is inside the inclusive limit.
    assert MeshStudy((2.0, 1.0), (2.94, 3.0)).status == "NUMERICALLY_CONVERGED"


@pytest.mark.parametrize(
    "sizes,kt",
    [
        ((2.5,), (3.0,)),
        ((1.25, 2.5), (3.0, 3.0)),
        ((2.5, 2.5), (3.0, 3.0)),
        ((2.5, 1.25), (3.0, float("nan"))),
        ((2.5, 1.25), (3.0,)),
        ((2.5, 0.0), (3.0, 3.0)),
        ((2.5, 1.25, 0.5), (3.0, 3.0, 3.0)),
    ],
)
def test_invalid_ladders(sizes, kt):
    with pytest.raises(ValueError):
        MeshStudy(sizes, kt)


def test_plate_refuses_a_bad_rim_size(tmp_path):
    chain = FEMChain(tmp_path)
    for bad in (0.0, -1.0, float("nan"), 25.0):
        with pytest.raises(ValueError, match="rim"):
            chain.run_plate_validation(rim_size_mm=bad)


@pytest.mark.skipif(
    not (GMSH_AVAILABLE and is_calculix_available()),
    reason="Requires gmsh and CalculiX (ccx)",
)
def test_native_rim_ladder_at_200_mm(tmp_path):
    """Preserved counterexample: Kt at the r/8 rim size is not mesh-converged.

    With CalculiX 2.23 and Gmsh 4.15.2 the ladder gave 2.656 / 2.987 / 3.078,
    a change of 2.94 % over the last two meshes (receipt JSON). Mesh node
    counts depend on the Gmsh build, so only the direction and the verdict
    are asserted here.
    """
    study = run_mesh_study(tmp_path)
    assert study.rim_sizes_mm == (2.5, 1.25, 0.625)
    assert study.kt[0] < study.kt[1] < study.kt[2]
    assert study.changes_pct[-1] > MESH_CHANGE_LIMIT_PCT
    assert study.status == "NOT_ESTABLISHED"


def test_receipt_agrees_with_the_screen():
    receipt = json.loads(RECEIPT.read_text(encoding="utf-8"))
    ladder = receipt["ladder"]
    study = MeshStudy(tuple(ladder["rim_sizes_mm"]), tuple(ladder["kt"]))
    assert receipt["issue"].endswith("/issues/1675")
    assert study.status == receipt["status"] == "NOT_ESTABLISHED"
    assert [round(c, 3) for c in study.changes_pct] == ladder["changes_pct"]
    # Kt = sigma_xx at the hole / 100 MPa applied, row by row.
    for sxx, kt in zip(ladder["hole_sxx_mpa"], ladder["kt"]):
        assert kt == pytest.approx(sxx / 100.0, rel=1e-12)
    # The 1.25 mm row reproduces the native qualification receipt.
    qual = json.loads(QUALIFICATION.read_text(encoding="utf-8"))["plate_validation"]
    row = ladder["rim_sizes_mm"].index(1.25)
    assert ladder["hole_sxx_mpa"][row] == qual["hole_sxx_mpa"]
    assert ladder["n_nodes"][row] == qual["n_nodes"]
    assert ladder["n_elements"][row] == qual["n_elements"]


def test_equal_kt_steps_have_no_richardson_limit():
    study = MeshStudy((2.5, 1.25, 0.625), (3.06, 3.03, 3.00))
    assert study.observed_order is None
    assert study.extrapolated_kt is None


@pytest.mark.parametrize("flag", [True, np.bool_(True)])
def test_boolean_kt_is_not_evidence(flag):
    with pytest.raises(TypeError):
        MeshStudy((2, 1), (flag, flag))
    with pytest.raises(TypeError):
        HoleStudy((100, 200, 400, 800), (flag, 3, 3, 3))


def test_unsigned_change_uses_signed_difference():
    assert MeshStudy((2, 1), (np.uint8(3), np.uint8(2))).changes_pct == (50,)
