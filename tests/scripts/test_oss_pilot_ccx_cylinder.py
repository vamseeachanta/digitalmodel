"""CalculiX thick cylinder: the third leg of the #5775 linearization check.

Same case as test_oss_pilot_skfem.py (a = 100, b = 150 mm, p = 10 MPa, ends
held axially). Lame hand values: membrane Tresca intensity 24 MPa, axial
membrane 2 nu A = 2 x 0.3 x 8 = 4.8 MPa.
"""

import importlib.util
import shutil
import sys
from pathlib import Path

import numpy as np
import pytest

_PILOT = Path(__file__).resolve().parents[2] / "scripts" / "oss_pilots" / "ccx_thick_cylinder.py"
_spec = importlib.util.spec_from_file_location("ccx_thick_cylinder", _PILOT)
pilot = importlib.util.module_from_spec(_spec)
sys.modules[_spec.name] = pilot
_spec.loader.exec_module(pilot)

needs_ccx = pytest.mark.skipif(not shutil.which("ccx"), reason="CalculiX ccx not on PATH")


def test_deck_loads_inner_face_and_holds_every_end_node():
    cyl = pilot.Cylinder()
    deck, mid_nodes = pilot.write_deck(cyl, np.int32(4))
    # 4 x 2 CAX8 elements: 9 x 5 grid less the 8 element centres = 37 nodes.
    assert deck.count("\n", deck.index("*NODE"), deck.index("*ELEMENT")) - 1 == 37
    assert deck.count(", P4, 10.0") == 2  # two inner-face elements
    end_rows = deck[deck.index("*BOUNDARY") : deck.index("*STEP")].strip().splitlines()[1:]
    assert len(end_rows) == 2 * 9  # every corner and midside node on both ends
    assert len(mid_nodes) == 9  # stations through the wall at mid-height


@pytest.mark.parametrize("bad", [0, 1.5, np.nan, -2])
def test_deck_refuses_bad_element_count(bad):
    with pytest.raises(ValueError, match="radial element count"):
        pilot.write_deck(pilot.Cylinder(), bad)


def test_frd_stresses_map_to_module_order():
    """CAX: x radial, y axial, z hoop; the module wants hoop, axial, radial."""
    row = {"sxx": -4.0, "syy": 4.8, "szz": 20.0, "sxy": 0.1, "syz": 0.0, "szx": 0.0}
    assert pilot.module_order(row).tolist() == [20.0, 4.8, -4.0, 0.0, 0.1, 0.0]


@needs_ccx
def test_ccx_ladder_converges_to_lame(tmp_path):
    ref, rungs = pilot.mesh_ladder(tmp_path, rungs=(2, 4, 8))
    assert ref["lame_membrane_mpa"] == pytest.approx(24.0, rel=1e-6)
    m_err = [abs(x.membrane_rel_err) for x in rungs]
    mb_err = [abs(x.membrane_bending_rel_err) for x in rungs]
    assert mb_err == sorted(mb_err, reverse=True)
    assert m_err[-1] < m_err[0]
    # Finest rung (8 CAX8 through the wall): within 0.05 %, above the wedge floor.
    assert m_err[-1] < 5e-4
    assert mb_err[-1] < 5e-4
    assert rungs[-1].axial_membrane_mpa == pytest.approx(4.8, rel=1e-3)


@needs_ccx
def test_ccx_and_skfem_agree_on_linearized_line(tmp_path):
    pytest.importorskip("skfem")
    sk = importlib.import_module("skfem_thick_cylinder")
    cyl = pilot.Cylinder()
    r_c, s_c = pilot.ccx_line_stress(cyl, 8, tmp_path)
    r_s, s_s = sk.skfem_line_stress(cyl, 16)
    a = cyl.inner_radius_mm
    assert pilot.linearized_intensities(r_c, s_c, a) == pytest.approx(
        pilot.linearized_intensities(r_s, s_s, a), rel=1e-3
    )
