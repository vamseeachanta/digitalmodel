"""scikit-fem thick cylinder as an independent check of stress linearization (#5775).

Hand value (a = 100, b = 150 mm, p = 10 MPa): A = p a^2/(b^2 - a^2) = 8 MPa.
Thickness averages of the Lame stresses: hoop A + A b/a = 20 MPa (= p a/t),
radial A - A b/a = -4 MPa, axial (plane strain) 2 nu A = 4.8 MPa.
Membrane Tresca intensity = 20 - (-4) = 24 MPa.
"""

import importlib.util
import sys
from pathlib import Path

import numpy as np
import pytest

_PILOT = Path(__file__).resolve().parents[2] / "scripts" / "oss_pilots" / "skfem_thick_cylinder.py"
_spec = importlib.util.spec_from_file_location("skfem_thick_cylinder", _PILOT)
pilot = importlib.util.module_from_spec(_spec)
sys.modules[_spec.name] = pilot  # dataclasses resolve the module by name
_spec.loader.exec_module(pilot)


def test_lame_membrane_intensity_matches_hand_value():
    cyl = pilot.Cylinder()
    r = np.linspace(100.0, 150.0, 4097)
    m, mb = pilot.linearized_intensities(r, pilot.lame_stress(cyl, r), 100.0)
    assert m == pytest.approx(24.0, rel=1e-6)
    assert mb > m


def test_skfem_ladder_converges_to_lame():
    pytest.importorskip("skfem")
    ref, rungs = pilot.mesh_ladder(rungs=(4, 8, 16))
    assert ref["lame_membrane_mpa"] == pytest.approx(24.0, rel=1e-6)
    m_err = [abs(x.membrane_rel_err) for x in rungs]
    mb_err = [abs(x.membrane_bending_rel_err) for x in rungs]
    assert m_err == sorted(m_err, reverse=True)
    assert mb_err == sorted(mb_err, reverse=True)
    # Finest rung (16 quadratic elements through the wall): within 0.05 %.
    assert m_err[-1] < 5e-4
    assert mb_err[-1] < 5e-4


def test_pilot_reports_missing_skfem(monkeypatch):
    import builtins

    real_import = builtins.__import__

    def no_skfem(name, *args, **kwargs):
        if name == "skfem":
            raise ImportError(name)
        return real_import(name, *args, **kwargs)

    monkeypatch.setattr(builtins, "__import__", no_skfem)
    assert pilot.main() == 2
