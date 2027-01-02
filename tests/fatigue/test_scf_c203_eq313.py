"""Cruciform stress basis (DNV-RP-C203, Sec. 3.1.3) and butt weld eccentricity.

Hand checks:
- Cruciform, t = (20, 20, 10, 10) mm, l = (500, 500, 1000, 1000) mm, plate 1,
  delta = 6 mm: sum t^3/l = 16 + 16 + 1 + 1 = 34;
  SCF = 1 + 6 x 20² x 6 / (500 x 34) = 1.847059.
  With delta_0 = 0.3 t_1 = 6 mm the SCF is 1.0.
- Plate 3, own nominal stress (local basis, assumed):
  1 + 6 x 10² x 6 / (1000 x 34) = 1.105882; on plate 1's nominal stress
  (numerator t_1 t_3) 1 + 6 x 20 x 10 x 6 / (1000 x 34) = 1.211765.
- Butt weld, equal plates t = 20 mm, e = 4 mm: 1 + 3 x 4 / 20 = 1.6; with
  delta_0 = 0.1 t = 2 mm: 1 + 3 x 2 / 20 = 1.3.
"""

import math

import numpy as np
import pytest

from digitalmodel.fatigue import scf_butt_weld_misalignment, scf_cruciform_joint_c203
from digitalmodel.fatigue._scf_details import AssumedSCF

T = (20.0, 20.0, 10.0, 10.0)
L = (500.0, 500.0, 1000.0, 1000.0)


def test_cruciform_eq_3_1_3_hand_checked():
    assert scf_cruciform_joint_c203(T, L, plate=1, delta=6.0) == pytest.approx(1.8471, abs=1e-4)


def test_cruciform_deducts_delta_0():
    assert scf_cruciform_joint_c203(T, L, plate=1, delta=6.0, delta_0=0.3 * 20.0) == 1.0


@pytest.mark.parametrize("plate", [3, np.int32(4)])
def test_cruciform_thin_plate(plate):
    # plate 3, own basis: 1 + 6 x 10² x 6 / (1000 x 34) = 1.105882 (assumed).
    # Plate-1 basis: 1 + 6 x 20 x 10 x 6 / (1000 x 34) = 1.211765.
    scf = scf_cruciform_joint_c203(T, L, plate=plate, delta=6.0)
    assert scf == pytest.approx(1.1059, abs=1e-4)
    assert isinstance(scf, AssumedSCF)
    assert "assumed" in scf.assumptions[0] and "t_1 t_i" in scf.assumptions[0]
    assert "Xing" not in scf.assumptions[0]
    assert "plate 1" in scf.assumptions[0]
    assert 1 + (scf - 1) * T[0] / T[plate - 1] == pytest.approx(1.2118, abs=1e-4)


@pytest.mark.parametrize("plate", [1, 2, np.int32(1)])
def test_cruciform_loaded_plates_sourced(plate):
    scf = scf_cruciform_joint_c203(T, L, plate=plate, delta=6.0)
    assert scf == pytest.approx(1.8471, abs=1e-4)
    assert not isinstance(scf, AssumedSCF)


@pytest.mark.parametrize("plate", [np.timedelta64(1), 1.0, True, np.bool_(True), None, "1",
                                   math.nan, 1 + 0j, 0, 5])
def test_cruciform_rejects_bad_plate(plate):
    with pytest.raises(ValueError, match="plate"):
        scf_cruciform_joint_c203(T, L, plate=plate, delta=6.0)


@pytest.mark.parametrize("kwargs", [dict(plate=5, delta=1.0), dict(plate=1, delta=-1.0),
                                    dict(plate=1, delta=1.0, delta_0=float("nan"))])
def test_cruciform_rejects_bad_input(kwargs):
    with pytest.raises(ValueError):
        scf_cruciform_joint_c203(T, L, **kwargs)


def test_butt_weld_default_unchanged_and_delta_0_opt_in():
    assert scf_butt_weld_misalignment(20.0, 20.0, 4.0) == pytest.approx(1.6)
    assert scf_butt_weld_misalignment(20.0, 20.0, 4.0, delta_0=2.0) == pytest.approx(1.3)
    assert scf_butt_weld_misalignment(20.0, 20.0, 1.0, delta_0=2.0) == pytest.approx(1.0)
