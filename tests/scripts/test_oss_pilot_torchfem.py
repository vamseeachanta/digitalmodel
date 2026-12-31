"""torch-fem thick cylinder: linearization and autograd sensitivities (#5775).

Hand values (a = 100, b = 150 mm, p = 10 MPa, E = 200000 MPa, nu = 0.3):
A = p a^2/(b^2 - a^2) = 8 MPa; membrane Tresca intensity 20 - (-4) = 24 MPa;
axial membrane (plane strain) 2 nu A = 4.8 MPa.
Bore displacement u(a) = (1 + nu) A/E ((1 - 2 nu) a + b^2/a)
= 1.3 x 8/200000 x (40 + 225) = 0.01378 mm.
du/dnu = A/E (b^2/a - a (1 + 4 nu)) = 4e-5 x (225 - 220) = 2.0e-4 mm.
du/db = 0.01378 x (-2b/(b^2 - a^2)) + (1 + nu) A/E x 2b/a
= -3.3072e-4 + 1.5600e-4 = -1.7472e-4 mm/mm.
"""

import importlib.util
import sys
import tomllib
from pathlib import Path

import numpy as np
import pytest
from packaging.requirements import Requirement
from packaging.utils import canonicalize_name

_PILOT = (
    Path(__file__).resolve().parents[2]
    / "scripts"
    / "oss_pilots"
    / "torchfem_thick_cylinder.py"
)
_spec = importlib.util.spec_from_file_location("torchfem_thick_cylinder", _PILOT)
pilot = importlib.util.module_from_spec(_spec)
sys.modules[_spec.name] = pilot  # dataclasses resolve the module by name
_spec.loader.exec_module(pilot)


def test_torchfem_stays_script_only(monkeypatch, capsys):
    project_file = _PILOT.parents[2] / "pyproject.toml"
    project = tomllib.loads(project_file.read_text(encoding="utf-8"))["project"]
    extras = project["optional-dependencies"]
    assert "torchfem" not in extras
    for group in (project["dependencies"], *extras.values()):
        names = {canonicalize_name(Requirement(req).name) for req in group}
        assert "torch-fem" not in names

    monkeypatch.setitem(sys.modules, "torchfem", None)
    assert pilot.main() == 2
    captured = capsys.readouterr()
    assert not captured.out
    assert f"torch-fem=={pilot.TORCHFEM_VERSION_TESTED}" in captured.err
    assert "separate environment" in captured.err


def test_torchfem_reports_broken_install(monkeypatch, tmp_path, capsys):
    monkeypatch.delitem(sys.modules, "torchfem", raising=False)
    (tmp_path / "torchfem.py").write_text(
        "import missing_pilot_dependency\n", encoding="utf-8"
    )
    monkeypatch.syspath_prepend(str(tmp_path))
    assert pilot.main() == 2
    captured = capsys.readouterr()
    assert not captured.out
    assert "missing_pilot_dependency" in captured.err
    assert "torch-fem is not installed" not in captured.err


def test_lame_bore_values_match_hand_calculation():
    cyl = pilot.Cylinder()
    assert pilot.lame_bore_displacement(cyl) == pytest.approx(0.01378, rel=1e-12)
    sens = pilot.lame_bore_sensitivities(cyl)
    assert sens["du_dnu_mm"] == pytest.approx(2.0e-4, rel=1e-9)
    assert sens["du_db_mm_per_mm"] == pytest.approx(-1.7472e-4, rel=1e-9)
    # The analytic derivatives agree with central differences of u(a).
    h = 1e-6
    fd_nu = (
        pilot.lame_bore_displacement(cyl, poisson=0.3 + h)
        - pilot.lame_bore_displacement(cyl, poisson=0.3 - h)
    ) / (2 * h)
    fd_b = (
        pilot.lame_bore_displacement(cyl, outer=150 + h)
        - pilot.lame_bore_displacement(cyl, outer=150 - h)
    ) / (2 * h)
    assert fd_nu == pytest.approx(sens["du_dnu_mm"], rel=1e-6)
    assert fd_b == pytest.approx(sens["du_db_mm_per_mm"], rel=1e-6)


def test_torchfem_ladder_converges_to_lame():
    pytest.importorskip("torchfem")
    ref, rungs = pilot.mesh_ladder(rungs=(4, 8, 16))
    assert ref["lame_membrane_mpa"] == pytest.approx(24.0, rel=1e-6)
    m_err = [abs(x.membrane_rel_err) for x in rungs]
    mb_err = [abs(x.membrane_bending_rel_err) for x in rungs]
    assert m_err == sorted(m_err, reverse=True)
    assert mb_err == sorted(mb_err, reverse=True)
    # 16 quadratic elements through the wall, 161 stations: within 0.001 %.
    assert m_err[-1] < 1e-5
    assert mb_err[-1] < 1e-5
    assert rungs[-1].axial_membrane_mpa == pytest.approx(4.8, rel=1e-9)
    # Observed in 0.16.0: the bore displacement equals Lame to round-off on every rung.
    assert all(abs(x.bore_displacement_rel_err) < 1e-9 for x in rungs)


def test_torchfem_bore_load_is_the_full_circumference():
    pytest.importorskip("torchfem")
    cyl = pilot.Cylinder()
    diag = {}
    r, s = pilot.torchfem_line_stress(cyl, 8, diagnostics=diag)
    expected = 2 * np.pi * cyl.inner_radius_mm * cyl.length_mm * cyl.pressure_mpa
    assert diag["total_bore_force_n"] == pytest.approx(expected, rel=1e-12)
    assert diag["n_axial"] % 2 == 0  # an element row ends at mid-height


def test_torchfem_autograd_matches_lame_derivatives():
    pytest.importorskip("torchfem")
    cyl = pilot.Cylinder()
    fem = pilot.autograd_sensitivities(cyl, n_radial=8)
    exact = pilot.lame_bore_sensitivities(cyl)
    assert fem["du_dnu_mm"] == pytest.approx(exact["du_dnu_mm"], rel=1e-9)
    assert fem["du_db_mm_per_mm"] == pytest.approx(exact["du_db_mm_per_mm"], rel=1e-9)
