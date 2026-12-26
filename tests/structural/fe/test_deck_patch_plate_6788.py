"""Plate bay-centre stress of the deck patch over a mesh ladder (#6788).

Reader tests use a synthetic FRD and run everywhere; the native test solves
with ccx and skips without it.
"""

import datetime
import math
import shutil

import numpy as np
import pytest

from digitalmodel.structural.fe.deck_patch import DeckPatch
from digitalmodel.structural.fe.deck_patch_results import (
    plate_face_stress, read_frd_stress, solve_calculix,
)


def _patch():   # the deck of test_deck_patch_results_6788.py
    return DeckPatch(length=1000.0, bay_spacing=500.0, n_bays=2, plate_t=10.0,
                     web_h=200.0, web_t=8.0, e_mpa=210000.0, nu=0.3,
                     footprint=(250.0, 750.0, 250.0, 750.0), load_n=100000.0,
                     supports={"x0": (1, 2, 3), "x1": (2, 3)})


def _frd(rows):   # minimal ASCII FRD: nodes, a zero DISP block and a STRESS block
    def rec(n, vals):
        return " -1" + f"{n:10d}" + "".join(f"{v:12.5E}" for v in vals)
    out = ["    1C", "    2C                          %d" % len(rows)]
    out += [rec(n, xyz) for n, xyz, _ in rows] + [" -3"]
    out += [" -4  DISP        4    1"] + [rec(n, (0, 0, 0)) for n, _, _ in rows] + [" -3"]
    out += [" -4  STRESS      6    1"] + [rec(n, s) for n, _, s in rows] + [" -3", "9999"]
    return "\n".join(out) + "\n"


def _plate_rows(top, bottom, x=500.0, y=250.0, t=10.0):
    return [(1, (x, y, -t / 2), (0, bottom, 0, 0, 0, 0)),
            (2, (x, y, t / 2), (0, top, 0, 0, 0, 0)),
            (3, (x + 50.0, y, t / 2), (0, 999.0, 0, 0, 0, 0))]


def test_plate_face_stress_splits_membrane_and_bending(tmp_path):
    path = tmp_path / "p.frd"
    path.write_text(_frd(_plate_rows(top=-94.0, bottom=96.0)))
    s = plate_face_stress(_patch(), *read_frd_stress(path), x=500.0, y=250.0)
    assert s["top_mpa"] == pytest.approx(-94.0)
    assert s["bottom_mpa"] == pytest.approx(96.0)
    assert s["membrane_mpa"] == pytest.approx(1.0)       # (top + bottom) / 2
    assert s["bending_mpa"] == pytest.approx(-95.0)      # (top - bottom) / 2
    assert s["component"] == "syy"


def test_plate_face_stress_takes_sxx_and_refuses_a_missing_point(tmp_path):
    path = tmp_path / "p.frd"
    path.write_text(_frd(_plate_rows(top=-94.0, bottom=96.0)))
    xyz, stress = read_frd_stress(path)
    assert plate_face_stress(_patch(), xyz, stress, x=500.0, y=250.0,
                             component="sxx")["top_mpa"] == 0.0
    with pytest.raises(ValueError, match="two plate-face nodes"):
        plate_face_stress(_patch(), xyz, stress, x=10.0, y=250.0)
    with pytest.raises(ValueError, match="component"):
        plate_face_stress(_patch(), xyz, stress, x=500.0, y=250.0, component="szz")


@pytest.mark.skipif(shutil.which("ccx") is None, reason="needs CalculiX (ccx)")
def test_native_plate_bay_centre_converges_on_the_extended_ladder(tmp_path):
    # Centre of the outer bay, between the free edge y = 0 and the one
    # stiffener at y = 500 mm (webs only at s * bay_spacing, s = 1 .. n_bays - 1).
    # It is not a bay bounded by two stiffeners. CalculiX 2.23
    # bottom-face syy: 155.147, 102.743, 94.158, 92.564 MPa at per_bay 2, 4, 8, 16.
    patch = _patch()
    faces = {}
    for n in (4, 8, 16):
        xyz, stress = solve_calculix(patch, per_bay=n, work_dir=tmp_path / str(n))
        faces[n] = plate_face_stress(patch, xyz, stress, x=500.0, y=250.0)["bottom_mpa"]

    def change(a, b):
        return 100 * abs(faces[b] - faces[a]) / abs(faces[b])

    assert change(4, 8) > 2.0          # the (2, 4, 8) ladder does not converge here
    assert change(8, 16) <= 2.0
    assert faces[16] > 0               # outer-bay plate bottom face: tension


# After-merge read of #8413: one node on each signed face, finite real inputs.

def _write(tmp_path, rows):
    path = tmp_path / "p.frd"
    path.write_text(_frd(rows))
    return read_frd_stress(path)


def test_plate_face_stress_refuses_two_nodes_on_the_lower_face(tmp_path):
    # Second reader's repro: web (y = 505) and girder (x = 505) face nodes
    # meet at z = -10 = -plate_t / 2; there is no top-face node.
    from dataclasses import replace
    p = replace(_patch(), plate_t=20, web_t=10, girder_x=(500,), girder_h=200, girder_t=10)
    xyz, stress = _write(tmp_path, [(1, (505, 505, -10), (0, 12, 0, 0, 0, 0)),
                                    (2, (505, 505, -10), (0, 34, 0, 0, 0, 0))])
    with pytest.raises(ValueError, match="two plate-face nodes"):
        plate_face_stress(p, xyz, stress, 505, 505)


def test_plate_face_stress_refuses_two_nodes_on_the_upper_face(tmp_path):
    xyz, stress = _write(tmp_path, [(1, (500, 250, 5), (0, 12, 0, 0, 0, 0)),
                                    (2, (500, 250, 5), (0, 34, 0, 0, 0, 0))])
    with pytest.raises(ValueError, match="two plate-face nodes"):
        plate_face_stress(_patch(), xyz, stress, 500, 250)


def test_plate_face_stress_refuses_a_third_node_on_one_face(tmp_path):
    rows = _plate_rows(top=-94.0, bottom=96.0) + [(4, (500, 250, -5), (0, 7, 0, 0, 0, 0))]
    with pytest.raises(ValueError, match="two plate-face nodes"):
        plate_face_stress(_patch(), *_write(tmp_path, rows), 500, 250)


def test_plate_face_stress_takes_numpy_integer_query_and_sxy(tmp_path):
    rows = [(1, (500, 250, -5), (0, 0, 0, 3, 0, 0)), (2, (500, 250, 5), (0, 0, 0, -1, 0, 0))]
    s = plate_face_stress(_patch(), *_write(tmp_path, rows), np.int64(500), np.int32(250),
                          component="sxy")
    assert (s["top_mpa"], s["bottom_mpa"]) == (-1.0, 3.0)
    assert (s["membrane_mpa"], s["bending_mpa"]) == (1.0, -2.0)   # (-1+3)/2, (-1-3)/2


@pytest.mark.parametrize("bad", [True, np.True_, None, np.timedelta64(500, "ms"),
                                 np.datetime64("2026-01-01"), datetime.timedelta(1),
                                 datetime.datetime(2026, 1, 1), 500 + 0j, "500",
                                 np.ma.masked])
def test_plate_face_stress_refuses_non_real_query(tmp_path, bad):
    xyz, stress = _write(tmp_path, _plate_rows(top=-94.0, bottom=96.0))
    with pytest.raises(TypeError):
        plate_face_stress(_patch(), xyz, stress, bad, 250.0)
    with pytest.raises(TypeError):
        plate_face_stress(_patch(), xyz, stress, 500.0, bad)


@pytest.mark.parametrize("bad", [math.nan, math.inf, -math.inf])
def test_plate_face_stress_refuses_non_finite_query(tmp_path, bad):
    xyz, stress = _write(tmp_path, _plate_rows(top=-94.0, bottom=96.0))
    with pytest.raises(ValueError, match="finite"):
        plate_face_stress(_patch(), xyz, stress, bad, 250.0)


def test_plate_face_stress_refuses_non_finite_stress(tmp_path):
    xyz, stress = _write(tmp_path, _plate_rows(top=-94.0, bottom=96.0))
    stress[0, 1] = math.nan                     # the selected bottom-face syy
    with pytest.raises(ValueError, match="finite"):
        plate_face_stress(_patch(), xyz, stress, 500.0, 250.0)
    stress[0, 1], stress[2, 4] = 96.0, math.inf  # an unrelated node and component
    with pytest.raises(ValueError, match="finite"):
        plate_face_stress(_patch(), xyz, stress, 500.0, 250.0)


def test_plate_face_stress_refuses_a_missing_column(tmp_path):
    xyz, stress = _write(tmp_path, _plate_rows(top=-94.0, bottom=96.0))
    with pytest.raises(ValueError, match="stress"):
        plate_face_stress(_patch(), xyz, stress[:, :2], 500.0, 250.0)   # syy still present
    with pytest.raises(ValueError, match="xyz"):
        plate_face_stress(_patch(), xyz[:, :2], stress, 500.0, 250.0)
    with pytest.raises(ValueError, match="rows"):
        plate_face_stress(_patch(), xyz, stress[:2], 500.0, 250.0)


def test_plate_face_stress_refuses_boolean_masked_complex_and_text_arrays(tmp_path):
    xyz, stress = _write(tmp_path, _plate_rows(top=-94.0, bottom=96.0))
    masked = np.ma.masked_array(stress, mask=np.zeros_like(stress, bool))
    masked.mask[2, 0] = True
    for bad_stress in (stress.astype(bool), masked, stress.astype(complex),
                       stress.astype(str), stress.astype("m8[ms]")):
        with pytest.raises(ValueError, match="stress must be finite"):
            plate_face_stress(_patch(), xyz, bad_stress, 500.0, 250.0)
    for bad_xyz in (xyz.astype(complex), xyz.astype(str), xyz.astype("m8[ms]")):
        with pytest.raises(ValueError, match="xyz must be finite"):
            plate_face_stress(_patch(), bad_xyz, stress, 500.0, 250.0)
