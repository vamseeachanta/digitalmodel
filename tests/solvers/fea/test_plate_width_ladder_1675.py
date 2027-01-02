"""Plate-width ladder for the C3D10 plate-with-hole Kt (#1675).

The C3D10 rim ladder converged Kt at 3.09 on the 200 mm square (W/d = 10),
3.1 % above Kirsch's infinite-plate 3.0. This ladder holds the hole-relative
mesh and doubles the square side to 400 and 800 mm (W/d = 20 and 40), so the
share of the excess that comes from the finite domain is measured on the
solver itself. Values are in the receipt JSON.
"""

import json
from pathlib import Path

import pytest

from digitalmodel.fea.mesh_machine.components import plate_with_hole
from digitalmodel.fea.mesh_machine.components.plate_with_hole import (
    INFINITE_PLATE_KT,
    HoleStudy,
    run_hole_study,
)
from digitalmodel.solvers.calculix.fem_chain import is_calculix_available

ROOT = Path(__file__).resolve().parents[3]
RECEIPT = ROOT / "docs" / "validation" / "calculix-plate-width-ladder-1675.json"
C3D10_RIM = ROOT / "docs" / "validation" / "calculix-plate-c3d10-ladder-1675.json"

try:
    import gmsh  # noqa: F401

    GMSH_AVAILABLE = True
except (ImportError, OSError):
    GMSH_AVAILABLE = False


def _receipt():
    return json.loads(RECEIPT.read_text(encoding="utf-8"))


def test_hole_study_passes_rim_size_and_element_order(tmp_path, monkeypatch):
    calls = []

    class FakeChain:
        def __init__(self, work_dir):
            self.work_dir = work_dir

        def run_plate_validation(self, **kwargs):
            calls.append(kwargs)
            return {
                "kt": 3.0,
                "status": {"last_converged": {"step_time": 1.0}},
            }

    monkeypatch.setattr(plate_with_hole, "FEMChain", FakeChain)
    run_hole_study(tmp_path, rim_size_mm=2.5, element_order=2)
    assert [c["side_mm"] for c in calls] == [200.0, 400.0, 800.0]
    assert all(c["rim_size_mm"] == 2.5 and c["element_order"] == 2 for c in calls)
    calls.clear()
    run_hole_study(tmp_path)  # defaults unchanged: r/8 rim, C3D4
    assert all(c["rim_size_mm"] is None and c["element_order"] == 1 for c in calls)


def test_width_receipt_agrees_with_the_domain_screen():
    receipt = _receipt()
    assert receipt["issue"].endswith("/issues/1675")
    assert receipt["element_type"] == "C3D10"
    for row in receipt["rows"]:
        assert row["sides_mm"] == [200.0, 400.0, 800.0][: len(row["kt"])]
        assert [s / 20.0 for s in row["sides_mm"]] == row["width_over_diameter"]
        for sxx, kt in zip(row["hole_sxx_mpa"], row["kt"]):
            assert kt == pytest.approx(sxx / 100.0, rel=1e-12)
        study = HoleStudy(tuple(row["sides_mm"]), tuple(row["kt"]))
        assert [round(c, 3) for c in study.changes_pct] == row["changes_pct"]
        assert study.status == row["hole_study_status"]
        excess = [round(100 * (k - INFINITE_PLATE_KT) / INFINITE_PLATE_KT, 3)
                  for k in row["kt"]]
        assert excess == row["excess_over_kirsch_pct"]


def test_width_receipt_reproduces_the_200_mm_rim_ladder_rows():
    """The 200 mm entries are the C3D10 rim-ladder values (same meshes)."""
    rim = json.loads(C3D10_RIM.read_text(encoding="utf-8"))["ladder"]
    by_size = dict(zip(rim["rim_sizes_mm"], rim["kt"]))
    for row in _receipt()["rows"]:
        assert row["kt"][0] == pytest.approx(by_size[row["rim_size_mm"]], abs=5e-5)


def test_width_receipt_attributes_the_excess_to_the_domain():
    """Kt falls with width, by nearly the same amount on both rim meshes."""
    coarse, fine = _receipt()["rows"]
    for row in (coarse, fine):
        assert all(a > b for a, b in zip(row["kt"], row["kt"][1:]))
    drop_coarse = coarse["kt"][0] - coarse["kt"][1]  # 0.06265
    drop_fine = fine["kt"][0] - fine["kt"][1]  # 0.06537
    assert abs(drop_fine - drop_coarse) < 0.003
    # Widening 200 -> 400 mm removes most of the fine-mesh excess over 3.0.
    excess_200 = fine["kt"][0] - INFINITE_PLATE_KT
    assert drop_fine / excess_200 == pytest.approx(0.6516, abs=5e-4)
    # The 800 mm / 1.25 mm case is recorded as not established, not guessed.
    assert len(fine["kt"]) == 2
    assert any("800 mm square at the 1.25 mm rim" in item
               for item in _receipt()["not_established"])


@pytest.mark.slow  # about 4 min at the 2.5 mm rim (332k nodes at 800 mm)
@pytest.mark.timeout(1200)
@pytest.mark.skipif(
    not (GMSH_AVAILABLE and is_calculix_available()),
    reason="Requires gmsh and CalculiX (ccx)",
)
def test_native_c3d10_width_ladder_at_2p5_mm_rim(tmp_path):
    row = next(r for r in _receipt()["rows"] if r["rim_size_mm"] == 2.5)
    study = run_hole_study(tmp_path, rim_size_mm=2.5, element_order=2)
    # Mesh node counts depend on the Gmsh build; Kt is compared loosely.
    assert study.kt == pytest.approx(tuple(row["kt"]), rel=5e-3)
