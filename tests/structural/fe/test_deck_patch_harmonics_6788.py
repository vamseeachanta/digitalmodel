"""Circumferential harmonics of the pedestal node deviation from beam theory (#6788).

The synthetic test runs everywhere; the native test solves with ccx and skips
without it.
"""

import math
import shutil

import numpy as np
import pytest

from digitalmodel.structural.fe.deck_patch import DeckPatch
from digitalmodel.structural.fe.deck_patch_results import (
    beam_section_stress, pedestal_far_field, read_frd_stress, solve_calculix,
)

_LOAD = (5.0e3, -3.0e3, -2.0e5, 4.0e7, -6.0e7, 1.5e7)


def _tall(load=_LOAD):   # the h = 8 r pedestal of test_deck_patch_results_6788.py
    return DeckPatch(length=1000.0, bay_spacing=500.0, n_bays=2, plate_t=10.0,
                     web_h=200.0, web_t=8.0, e_mpa=210000.0, nu=0.3,
                     footprint=(250.0, 750.0, 250.0, 750.0), load_n=1.0,
                     supports={"x0": (1, 2, 3), "x1": (2, 3)},
                     pedestal=(250.0, 250.0, 120.0, 960.0, 15.0), pedestal_load=load)


def _frd(rows):
    def rec(n, vals):
        return " -1" + f"{n:10d}" + "".join(f"{v:12.5E}" for v in vals)
    out = ["    1C", "    2C                          %d" % len(rows)]
    out += [rec(n, xyz) for n, xyz, _ in rows] + [" -3"]
    out += [" -4  DISP        4    1"] + [rec(n, (0, 0, 0)) for n, _, _ in rows] + [" -3"]
    out += [" -4  STRESS      6    1"] + [rec(n, s) for n, _, s in rows] + [" -3", "9999"]
    return "\n".join(out) + "\n"


def test_harmonics_recover_a_known_cos_2theta_deviation(tmp_path):
    patch = _tall()
    cx, cy, r, _, t = patch.pedestal
    b = beam_section_stress(patch, z=600.0)
    peak = abs(b["axial_mpa"]) + math.hypot(b["cos_mpa"], b["sin_mpa"])
    extra = 0.06 * peak                       # cos 2 theta, 6 % of the beam peak
    rows, n = [], 1
    for face in (r - t / 2, r + t / 2):
        for th in np.linspace(0, 2 * math.pi, 24, endpoint=False):
            s = (b["axial_mpa"] + face / r * (b["cos_mpa"] * math.cos(th)
                                              + b["sin_mpa"] * math.sin(th))
                 + extra * math.cos(2 * th))
            rows.append((n, (cx + face * math.cos(th), cy + face * math.sin(th), 600.0),
                         (0, 0, s, 0, 0, 0)))
            n += 1
    path = tmp_path / "h.frd"
    path.write_text(_frd(rows))
    ff = pedestal_far_field(patch, *read_frd_stress(path), z=600.0)
    amps = ff["node_dev_harmonics_rel"]
    assert len(amps) == 5                      # k = 0 .. 4
    assert amps[2] == pytest.approx(0.06, abs=2e-4)
    assert max(amps[0], amps[1], amps[3], amps[4]) < 2e-4
    assert ff["node_dev_residual_rel"] < 2e-4
    assert ff["max_node_dev_rel"] == pytest.approx(0.06, abs=2e-4)


@pytest.mark.skipif(shutil.which("ccx") is None, reason="needs CalculiX (ccx)")
def test_native_node_deviation_is_carried_by_the_cos_2theta_term(tmp_path):
    # CalculiX 2.23, per_bay 8, z = 600 mm: max node deviation 6.8 % of the
    # beam peak, cos 2 theta 5.9 %, residual after k <= 4 about 1.4 %.
    patch = _tall()
    xyz, stress = solve_calculix(patch, per_bay=8, work_dir=tmp_path)
    ff = pedestal_far_field(patch, xyz, stress, z=600.0)
    amps = ff["node_dev_harmonics_rel"]
    assert ff["max_node_dev_rel"] > 0.05               # the open item: above 5 %
    assert amps[2] > 0.75 * ff["max_node_dev_rel"]     # k = 2 carries it
    assert max(amps[0], amps[1]) < 0.005               # beam terms match
    assert ff["node_dev_residual_rel"] < 0.02


@pytest.mark.skipif(shutil.which("ccx") is None, reason="needs CalculiX (ccx)")
def test_native_cos_2theta_term_falls_as_the_base_plate_stiffens(tmp_path):
    # CalculiX 2.23, per_bay 8, z = 600 mm, k = 2 over the beam peak:
    # 5.89 %, 3.51 %, 1.63 %, 0.41 % for plate_t 10, 20, 40, 80 mm.
    amps = {}
    for plate_t in (10.0, 80.0):
        patch = DeckPatch(length=1000.0, bay_spacing=500.0, n_bays=2, plate_t=plate_t,
                          web_h=200.0, web_t=8.0, e_mpa=210000.0, nu=0.3,
                          footprint=(250.0, 750.0, 250.0, 750.0), load_n=1.0,
                          supports={"x0": (1, 2, 3), "x1": (2, 3)},
                          pedestal=(250.0, 250.0, 120.0, 960.0, 15.0), pedestal_load=_LOAD)
        xyz, stress = solve_calculix(patch, per_bay=8, work_dir=tmp_path / str(plate_t))
        ff = pedestal_far_field(patch, xyz, stress, z=600.0)
        amps[plate_t] = ff["node_dev_harmonics_rel"][2]
        if plate_t == 80.0:
            assert ff["max_node_dev_rel"] < 0.05
    assert amps[80.0] < 0.01 < 0.05 < amps[10.0]
