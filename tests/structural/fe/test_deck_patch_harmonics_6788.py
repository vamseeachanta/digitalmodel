"""Circumferential harmonics of the pedestal node deviation from beam theory (#6788).

The synthetic tests run everywhere; the native tests solve with ccx and skip
without it. Native values are CalculiX 2.23, per_bay 8, z = 600 mm, over the
beam peak 122.663773 MPa (follow-up to #8426).
"""

import math
import shutil

import numpy as np
import pytest

from digitalmodel.structural.fe.deck_patch import DeckPatch
from digitalmodel.structural.fe.deck_patch_results import (
    _deviation_harmonics, beam_section_stress, pedestal_far_field, read_frd_stress, solve_calculix,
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


def _synthetic(tmp_path, extra=lambda th: 0.0, patch=None):
    """FRD of the exact beam field plus ``extra(theta)`` MPa, 24 angles per face."""
    patch = patch or _tall()
    cx, cy, r, _, t = patch.pedestal
    b = beam_section_stress(patch, z=600.0)
    rows, n = [], 1
    for face in (r - t / 2, r + t / 2):
        for th in np.linspace(0, 2 * math.pi, 24, endpoint=False):
            s = (b["axial_mpa"] + face / r * (b["cos_mpa"] * math.cos(th)
                                              + b["sin_mpa"] * math.sin(th))
                 + extra(th))
            rows.append((n, (cx + face * math.cos(th), cy + face * math.sin(th), 600.0),
                         (0, 0, s, 0, 0, 0)))
            n += 1
    path = tmp_path / "h.frd"
    path.write_text(_frd(rows))
    return patch, *read_frd_stress(path)


def _peak(patch):
    b = beam_section_stress(patch, z=600.0)
    return abs(b["axial_mpa"]) + math.hypot(b["cos_mpa"], b["sin_mpa"])


@pytest.mark.parametrize("trig, expected", [(math.cos, (0.06, 0.0)), (math.sin, (0.0, 0.06))])
def test_harmonics_recover_a_known_second_harmonic_and_its_phase(tmp_path, trig, expected):
    # 6 % of the beam peak as cos 2 theta or as sin 2 theta: the amplitude is
    # the same, so only the signed (cos, sin) pair tells them apart.
    peak = _peak(_tall())
    patch, xyz, stress = _synthetic(tmp_path, lambda th: 0.06 * peak * trig(2 * th))
    ff = pedestal_far_field(patch, xyz, stress, z=600.0)
    amps = ff["node_dev_harmonics_rel"]
    assert len(amps) == 5                      # k = 0 .. 4
    assert amps[2] == pytest.approx(0.06, abs=2e-4)
    assert max(amps[0], amps[1], amps[3], amps[4]) < 2e-4
    assert ff["node_dev_residual_rel"] < 2e-4
    assert ff["max_node_dev_rel"] == pytest.approx(0.06, abs=2e-4)
    signed = ff["node_dev_cos_sin_rel"]
    assert len(signed) == 5 and signed[0][1] == 0.0
    assert signed[2] == pytest.approx(expected, abs=2e-4)


def test_residual_does_not_bound_an_error_shaped_like_a_harmonic(tmp_path):
    # A 6 % cos 2 theta perturbation of an exact beam field stands in for a
    # numerical error. The fit absorbs it whole: the residual stays near zero,
    # so the residual is not a bound on discretisation or recovery error.
    peak = _peak(_tall())
    patch, xyz, stress = _synthetic(tmp_path, lambda th: 0.06 * peak * math.cos(2 * th))
    ff = pedestal_far_field(patch, xyz, stress, z=600.0)
    assert ff["max_node_dev_rel"] == pytest.approx(0.06, abs=2e-4)
    assert ff["node_dev_residual_rel"] < 1e-5     # 2.7e-6: FRD prints 6 digits


_BAD_SCALARS = [True, np.bool_(True), math.nan, math.inf, None, "600", "6O0",
                np.timedelta64(600, "ms"), np.datetime64("2026-01-01"), 600 + 0j,
                np.ma.masked_array(600.0, mask=True)]


@pytest.mark.parametrize("z", _BAD_SCALARS + [0.0, 960.0, -1.0])
def test_far_field_refuses_a_bad_height(tmp_path, z):
    patch, xyz, stress = _synthetic(tmp_path)
    with pytest.raises((TypeError, ValueError)):
        beam_section_stress(patch, z)
    with pytest.raises((TypeError, ValueError)):
        pedestal_far_field(patch, xyz, stress, z)


def test_far_field_accepts_numpy_integer_and_float_heights(tmp_path):
    patch, xyz, stress = _synthetic(tmp_path)
    ref = pedestal_far_field(patch, xyz, stress, 600.0)
    for z in (np.int64(600), np.int32(600), np.float32(600.0), np.array(600.0)):
        ff = pedestal_far_field(patch, xyz, stress, z)
        assert ff["z_mm"] == 600.0 and type(ff["z_mm"]) is float
        assert ff["fe_axial_mpa"] == ref["fe_axial_mpa"]


def _with(array, index, value):
    out = np.array(array, dtype=object)
    out[index] = value
    return out


@pytest.mark.parametrize("which", ["xyz", "stress"])
@pytest.mark.parametrize("bad", [math.nan, None, True, np.bool_(False), "1.0",
                                 np.timedelta64(1, "s"), np.datetime64("2026-01-01"), 1 + 1j])
def test_far_field_refuses_a_bad_entry(tmp_path, which, bad):
    # One bad cell anywhere, even at a node away from the section.
    patch, xyz, stress = _synthetic(tmp_path)
    args = {"xyz": xyz, "stress": stress}
    args[which] = _with(args[which], (0, 0), bad)
    with pytest.raises(ValueError):
        pedestal_far_field(patch, args["xyz"], args["stress"], z=600.0)


def test_far_field_refuses_masked_nan_and_missing_columns(tmp_path):
    patch, xyz, stress = _synthetic(tmp_path)
    masked = np.ma.masked_array(stress, mask=np.zeros_like(stress, bool))
    masked.mask[0, 2] = True
    cases = [(xyz, masked), (xyz, np.full_like(stress, np.nan)),   # fully missing values
             (xyz, stress[:, :2]), (xyz, stress[:, :5]),          # missing columns
             (xyz[:, :2], stress), (xyz, stress[:-1]), (xyz, None), (None, stress),
             (xyz, stress.astype(complex))]
    for x, s in cases:
        with pytest.raises(ValueError):
            pedestal_far_field(patch, x, s, z=600.0)


@pytest.mark.parametrize("theta, dev", [
    (np.linspace(0, 6, 12), np.r_[np.nan, np.zeros(11)]),
    (np.r_[np.nan, np.linspace(0, 6, 11)], np.zeros(12)),
    (np.linspace(0, 6, 12), np.zeros(11)),
    (np.linspace(0, 6, 12), np.zeros(12, bool)),
    (np.linspace(0, 6, 12), np.zeros(12, "m8[s]")),
    (np.linspace(0, 6, 12), np.zeros(12, complex)),
    (np.linspace(0, 6, 12).reshape(3, 4), np.zeros((3, 4))),
])
def test_deviation_harmonics_refuses_bad_arrays(theta, dev):
    with pytest.raises(ValueError):
        _deviation_harmonics(theta, dev)


def test_deviation_harmonics_signed_terms_at_nonuniform_angles():
    th = np.sort(np.random.default_rng(8426).uniform(-math.pi, math.pi, 40))
    dev = 4.0 - 3.0 * np.cos(2 * th) + 2.0 * np.sin(2 * th) + 0.5 * np.sin(3 * th)
    amps, residual, signed = _deviation_harmonics(th, dev)
    assert signed[0] == pytest.approx((4.0, 0.0), abs=1e-12)
    assert signed[2] == pytest.approx((-3.0, 2.0), abs=1e-12)
    assert signed[3] == pytest.approx((0.0, 0.5), abs=1e-12)
    assert amps[2] == pytest.approx(math.hypot(3.0, 2.0), abs=1e-12)
    assert residual < 1e-12
    assert _deviation_harmonics(th[:9], dev[:9]) == (None, None, None)
    ints = _deviation_harmonics(np.arange(12, dtype=np.int64), np.arange(12, dtype=np.int32))
    assert all(type(a) is float for a in ints[0])


def _quadrature_second_harmonic(patch, xyz, stress, z):
    """cos/sin 2 theta of FE - beam by the periodic trapezoid rule on each face.

    Independent of the node pairing and of the least-squares fit; the two
    face values are averaged as in ``pedestal_far_field``.
    """
    cx, cy, r, _, t = patch.pedestal
    b = beam_section_stress(patch, z)
    rho = np.hypot(xyz[:, 0] - cx, xyz[:, 1] - cy)
    out = []
    for face in (r - t / 2, r + t / 2):
        sel = (np.abs(xyz[:, 2] - z) < 1e-2) & (np.abs(rho - face) < 1e-2)
        th = np.arctan2(xyz[sel, 1] - cy, xyz[sel, 0] - cx)
        order = np.argsort(th)
        th, s = th[order], stress[sel, 2][order]
        dev = s - (b["axial_mpa"] + b["cos_mpa"] * np.cos(th) + b["sin_mpa"] * np.sin(th))
        w = ((np.roll(th, -1) - np.roll(th, 1)) % (2 * math.pi)) / 2
        out.append((np.sum(w * dev * np.cos(2 * th)) / math.pi,
                    np.sum(w * dev * np.sin(2 * th)) / math.pi))
    return np.mean(out, axis=0) / _peak(patch)


@pytest.mark.skipif(shutil.which("ccx") is None, reason="needs CalculiX (ccx)")
def test_native_node_deviation_is_carried_by_the_second_harmonic(tmp_path):
    # CalculiX 2.23, per_bay 8, z = 600 mm, over the beam peak: max node
    # deviation 6.798 %, second harmonic 5.886 % (cos 2 theta 5.179 %,
    # sin 2 theta 2.797 %), k = 0 and k = 1 at most 0.041 %, residual after
    # k <= 4 1.334 %. Pinned to 0.05 % of the peak.
    patch = _tall()
    xyz, stress = solve_calculix(patch, per_bay=8, work_dir=tmp_path)
    ff = pedestal_far_field(patch, xyz, stress, z=600.0)
    amps, signed = ff["node_dev_harmonics_rel"], ff["node_dev_cos_sin_rel"]
    assert ff["max_node_dev_rel"] == pytest.approx(0.06798, abs=5e-4)
    assert amps[2] == pytest.approx(0.05886, abs=5e-4)
    assert signed[2] == pytest.approx((0.05179, 0.02797), abs=5e-4)
    assert max(amps[0], amps[1]) < 5e-4                  # beam terms within 0.05 %
    assert ff["node_dev_residual_rel"] == pytest.approx(0.01334, abs=5e-4)
    # Independent check of the phase: trapezoid quadrature on the raw faces
    # gives (5.107 %, 2.833 %), within 0.1 % of the least-squares pair.
    assert tuple(_quadrature_second_harmonic(patch, xyz, stress, 600.0)) == pytest.approx(
        signed[2], abs=1e-3)


@pytest.mark.skipif(shutil.which("ccx") is None, reason="needs CalculiX (ccx)")
def test_native_second_harmonic_falls_as_the_base_plate_stiffens(tmp_path):
    # CalculiX 2.23, per_bay 8, z = 600 mm, second harmonic over the beam peak:
    # 5.886 %, 3.507 %, 1.628 %, 0.405 % for plate_t 10, 20, 40, 80 mm; max
    # node deviation 1.507 % at 80 mm. The 10 and 80 mm values are pinned to
    # 0.05 % of the peak.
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
            assert ff["max_node_dev_rel"] == pytest.approx(0.01507, abs=5e-4)
    assert amps[10.0] == pytest.approx(0.05886, abs=5e-4)
    assert amps[80.0] == pytest.approx(0.00405, abs=5e-4)
