"""Slice 2 CalculiX run of the box barge shell model against slice 1 (#9477).

Golden barge: 100 m x 20 m x 8 m, 82 t/m, 5 m hogging wave of hull length
(the case of test_box_barge_case.py). Slice 1 gives the Euler-Bernoulli
midship deflection M/EI; the shell also shears, and by hand the shear part
is M_mid / (G A_sides) with A_sides = 2 D t_side.
"""

from __future__ import annotations

import math
import shutil
import subprocess
import sys
from dataclasses import replace
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.naval_architecture.box_barge_case import box_barge_case_from_mapping
from digitalmodel.naval_architecture.box_barge_shell_model import (
    build_box_barge_shell_model,
    side_shell_deflection_m,
    write_box_barge_inp,
)

from .test_box_barge_case import CASE

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts" / "reusable" / "run_box_barge_calculix.py"


def _model(n_x=8, n_y=4, n_z=2, case="hogging", pieces=20, frames=True):
    shell = box_barge_case_from_mapping(CASE).shell_input(case, pieces)
    if not frames:
        shell = replace(shell, frames=())
    return build_box_barge_shell_model(shell, n_x, n_y, n_z)


def test_inp_asks_for_midline_shell_nodes(tmp_path):
    # Without OUTPUT=2D CalculiX writes only the expanded 3D nodes to the FRD.
    text = write_box_barge_inp(_model(), tmp_path / "b.inp").read_text()
    assert "*NODE FILE, OUTPUT=2D" in text


def test_rigid_motion_and_tilt_give_zero():
    model = _model()
    x, z = model.nodes[:, 0], model.nodes[:, 2]
    uz = 0.3 + 0.002 * x + 0.01 * z
    assert side_shell_deflection_m(model, uz) == pytest.approx(0.0, abs=1e-15)


def test_parabola_on_the_sides_gives_its_midship_rise():
    # w(x) = 4 a x (L - x) / L^2 rises a at midship above the chord; hogging +.
    model = _model()
    x, y = model.nodes[:, 0], model.nodes[:, 1]
    side = np.abs(np.abs(y) - 10.0) <= 1e-9
    uz = np.where(side, 4 * 0.05 * x * (100.0 - x) / 100.0**2, 7.0)  # deck/bottom local sag ignored
    assert side_shell_deflection_m(model, uz) == pytest.approx(0.05, rel=1e-12)


@pytest.mark.parametrize("bad", [
    [np.nan], [np.inf], [True], [1 + 2j], ["0.1"], [None], [np.timedelta64(1, "s")],
])
def test_refuses_non_finite_or_non_numeric_displacements(bad):
    model = _model()
    uz = [0.0] * (len(model.nodes) - 1) + bad
    with pytest.raises((TypeError, ValueError)):
        side_shell_deflection_m(model, uz)


def test_refuses_wrong_length_and_takes_int32():
    model = _model()
    with pytest.raises(ValueError, match="one value per node"):
        side_shell_deflection_m(model, np.zeros(len(model.nodes) - 1))
    assert side_shell_deflection_m(model, np.zeros(len(model.nodes), dtype=np.int32)) == 0.0


def test_refuses_a_mesh_without_a_midship_station():
    model = _model(n_x=7, case="still", pieces=3, frames=False)  # stations at L/7 and L/3 steps
    assert not np.isclose(model.station_x_m, 50.0, rtol=0.0, atol=1e-9).any()
    with pytest.raises(ValueError, match="midship"):
        side_shell_deflection_m(model, np.zeros(len(model.nodes)))


@pytest.mark.skipif(shutil.which("ccx") is None, reason="CalculiX (ccx) not on PATH")
def test_calculix_hogging_run_against_slice1(tmp_path):
    import json

    out = tmp_path / "run"
    subprocess.run([sys.executable, str(SCRIPT), "--case", "hogging", "--out", str(out),
                    "--mesh", "20,4,2", "--mesh", "40,8,4", str(_yaml(tmp_path))],
                   check=True, cwd=ROOT)
    rows = json.loads((out / "comparison.json").read_text())["rows"]
    assert [r["mesh"] for r in rows] == ["20x4x2", "40x8x4"]
    for r in rows:
        assert r["reaction_fraction"] < 1e-3               # target: below 0.1 %
        m_n_m = r["slice1_midship_moment_t_m"] * 1000.0 * 9.81  # module's t-f basis
        g = 200e9 / (2 * 1.3)
        shear = m_n_m / (g * 2 * 8.0 * 0.010)             # 0.0207 m by hand
        assert r["shear_deflection_m"] == pytest.approx(shear, rel=1e-12)
        assert r["slice1_deflection_m"] > 0.0
        # The shell deflects more than bending plus shear; the rest is not established.
        assert r["fe_deflection_m"] > r["slice1_deflection_m"] + r["shear_deflection_m"]
    # Mesh change from 20x4x2 to 40x8x4 moves the deflection under 1 %.
    assert math.isclose(rows[0]["fe_deflection_m"], rows[1]["fe_deflection_m"], rel_tol=1e-2)


def _yaml(tmp_path):
    import yaml

    path = tmp_path / "barge.yaml"
    path.write_text(yaml.safe_dump(CASE), encoding="utf-8")
    return path
