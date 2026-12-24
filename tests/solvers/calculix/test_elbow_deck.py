"""CalculiX deck and moment-rotation reader for the elbow bending case (#6444).

Hand values only: a synthetic elbow (R = 300, r = 100, t = 5, mm and MPa)
and synthetic .dat tables, no paper data.
"""

import math
import shutil
import subprocess

import numpy as np
import pytest

from digitalmodel.fea.mesh_machine.components.elbow import elbow_mesh
from digitalmodel.solvers.calculix.elbow_deck import elbow_bending_deck, moment_rotation
from digitalmodel.solvers.calculix.elbow_response import peak_moment

MESH = elbow_mesh(300.0, 100.0, circumferential=8, along_bend=4,
                  tangent_length=300.0, along_tangent=2)
BASE = dict(thickness=5.0, youngs_modulus=200000.0, poisson_ratio=0.3,
            end_rotation=0.02, increments=4)


def _cards(text, keyword):
    lines = text.splitlines()
    i = lines.index(keyword)
    out = []
    for line in lines[i + 1:]:
        if line.startswith("*"):
            break
        out.append(line)
    return out


def test_gauge_amplitude_is_the_rigid_rotation_of_the_end_ring():
    deck = elbow_bending_deck(MESH, **BASE)
    ring = MESH.nodes[MESH.end_ring]
    a, b = (ring[0] - ring.mean(axis=0))[:2]  # extrados offset (0, 100)
    gauge = len(MESH.nodes) + 2
    end_x = float(_cards(deck, f"*AMPLITUDE,NAME=A{gauge}_1")[-1].split(",")[1])
    end_y = float(_cards(deck, f"*AMPLITUDE,NAME=A{gauge}_2")[-1].split(",")[1])
    # Offset (0, 100) turned by 0.02 rad: (-100 sin 0.02, 100 (cos 0.02 - 1)).
    assert (a, b) == pytest.approx((0.0, 100.0), abs=1e-9)
    assert end_x == pytest.approx(-100 * math.sin(0.02), rel=1e-9)
    assert end_y == pytest.approx(100 * (math.cos(0.02) - 1), rel=1e-9)
    assert deck.count("*EQUATION") == 1
    assert len(_cards(deck, "*EQUATION")) == 2 * 3 * len(ring)
    assert "*DLOAD" not in deck and "PEEQ" not in deck


def test_pressure_step_and_closed_end_thrust():
    deck = elbow_bending_deck(MESH, **BASE, pressure=5.0,
                              plastic_rows=[(240.0, 0.0), (300.0, 0.05)])
    # 5 * pi * (100 - 2.5)**2 = 149323.83 N along -x on the centre node.
    centre, dof, force = _cards(deck, "*CLOAD")[0].split(",")
    assert (int(centre), int(dof)) == (len(MESH.nodes) + 1, 1)
    assert float(force) == pytest.approx(-149323.83, abs=0.01)
    assert deck.count("*STEP") == 2 and "EALL,P,5" in deck
    assert _cards(deck, "*PLASTIC") == ["240,0", "300,0.05"]
    assert "*EL FILE\nS,PEEQ" in deck
    open_deck = elbow_bending_deck(MESH, **BASE, pressure=5.0, closed_ends=False)
    assert "*CLOAD" not in open_deck


BAD = [float("nan"), math.inf, None, True, np.bool_(True), 1 + 0j, "5",
       np.timedelta64(1, "s"), np.datetime64("2026-01-01")]


@pytest.mark.parametrize("name", ["thickness", "youngs_modulus", "poisson_ratio",
                                  "end_rotation", "pressure", "increments"])
@pytest.mark.parametrize("value", BAD, ids=repr)
def test_every_scalar_input_refuses_bad_values(name, value):
    with pytest.raises((TypeError, ValueError)):
        elbow_bending_deck(MESH, **{**BASE, name: value})


@pytest.mark.parametrize("change", [
    {"thickness": 100.0}, {"thickness": 0.0}, {"poisson_ratio": 0.5},
    {"end_rotation": 0.0}, {"pressure": -1.0}, {"increments": 0},
    {"increments": 2.0}, {"closed_ends": 1},
    {"plastic_rows": [(240.0, 0.01), (300.0, 0.05)]},
    {"plastic_rows": [(240.0, 0.0), (300.0, 0.0)]},
    {"plastic_rows": [(240.0, 0.0), (math.nan, 0.05)]},
    {"plastic_rows": [(240.0, 0.0), (300.0, None)]},
    {"plastic_rows": [(240.0,), (300.0,)]},
    {"plastic_rows": np.ma.masked_array([[240.0, 0.0]], mask=[[False, True]])},
    {"plastic_rows": [(0.0, 0.0)]},
])
def test_out_of_domain_inputs_are_refused(change):
    with pytest.raises((TypeError, ValueError)):
        elbow_bending_deck(MESH, **{**BASE, **change})


def test_numpy_scalars_are_accepted():
    deck = elbow_bending_deck(MESH, **{**BASE, "thickness": np.float32(5.0),
                                       "increments": np.int32(4),
                                       "end_rotation": np.int64(1)})
    assert deck == elbow_bending_deck(MESH, **{**BASE, "end_rotation": 1.0})


def _dat(theta, force):
    """Synthetic GAUGE tables: rigid turn theta, force (fx, fy) per node."""
    ring = MESH.nodes[MESH.end_ring]
    off = (ring - ring.mean(axis=0))[:, :2]
    c, s = math.cos(theta), math.sin(theta)
    u = off @ np.array([[c, s], [-s, c]]) - off
    lines = ["", " displacements (vx,vy,vz) for set GAUGE and time  0.1E+01", ""]
    lines += [f"{900 + i} {x:.9E} {y:.9E} 0.0" for i, (x, y) in enumerate(u)]
    lines += ["", " forces (fx,fy,fz) for set GAUGE and time  0.1E+01", ""]
    lines += [f"{900 + i} {fx:.9E} {fy:.9E} 0.0" for i, (fx, fy) in enumerate(force(off @ np.array([[c, s], [-s, c]])))]
    return "\n".join(lines + [""])


def test_reader_gives_rotation_and_couple(tmp_path):
    # The end ring lies in x = -300, so the lever arm about z is the y offset
    # 100 cos(phi). Force 0.02 * (-y, x) per node gives
    # M = 0.02 * sum(y**2) = 0.02 * 16 * 100**2 / 2 = 1600.
    def tangential(bent):
        return 0.02 * np.c_[-bent[:, 1], bent[:, 0]]
    path = tmp_path / "e.dat"
    path.write_text(_dat(0.03, tangential))
    rotation, moment = moment_rotation(path, MESH)
    assert rotation == pytest.approx([0.03], abs=1e-9)
    assert moment == pytest.approx([1600.0], rel=1e-9)


def test_reader_refuses_missing_or_mismatched_tables(tmp_path):
    path = tmp_path / "e.dat"
    path.write_text("nothing here\n")
    with pytest.raises(ValueError):
        moment_rotation(path, MESH)
    text = _dat(0.01, lambda bent: np.zeros_like(bent)).splitlines()
    path.write_text("\n".join(text[:-2]) + "\n")  # drop one force row
    with pytest.raises(ValueError):
        moment_rotation(path, MESH)


def _run(tmp_path, name, **kw):
    (tmp_path / f"{name}.inp").write_text(elbow_bending_deck(MESH, **{**BASE, **kw}))
    out = subprocess.run(["ccx", "-i", name], cwd=tmp_path, capture_output=True,
                         text=True, timeout=600)
    assert "Job finished" in out.stdout and "*ERROR" not in out.stdout
    return moment_rotation(tmp_path / f"{name}.dat", MESH)


needs_ccx = pytest.mark.skipif(shutil.which("ccx") is None, reason="ccx not on PATH")


@needs_ccx
def test_elastic_stiffness_lies_between_beam_and_flexibility_factor(tmp_path):
    rotation, moment = _run(tmp_path, "el")
    assert rotation[-1] == pytest.approx(0.02, rel=1e-6)
    # Beam stiffness EI/(2L + pi R/2) with k = 1, and with k = 1.65/h
    # (h = t R / r**2 = 0.15, k = 11): the run must lie between them.
    ei = 200000.0 * math.pi * 100.0**3 * 5.0
    arc = math.pi * 300.0 / 2
    stiff = moment[0] / rotation[0]
    assert ei / (600.0 + 11.0 * arc) < stiff < ei / (600.0 + arc)
    _, pressed = _run(tmp_path, "pr", pressure=5.0)
    assert pressed[-1] > moment[-1]  # internal pressure stiffens the bend


@needs_ccx
def test_plastic_run_passes_the_peak(tmp_path):
    rotation, moment = _run(tmp_path, "pl", end_rotation=0.3, increments=15,
                            plastic_rows=[(240.0, 0.0), (300.0, 0.05)])
    assert peak_moment(rotation, moment).passed
