"""DNV-RP-C203 (April 2010) Sec. 3.1.2 and 3.1.3, p. 21, checked on the page image.

Hand checks:
- Cruciform, t = (20, 20, 10, 10) mm, l = (500, 500, 1000, 1000) mm, plate 1,
  delta = 6 mm: sum t^3/l = 16 + 16 + 1 + 1 = 34;
  SCF = 1 + 6 x 20 x 6 / (500 x 34) = 1 + 720 / 17000 = 1.042353.
  With delta_0 = 0.3 t_1 = 6 mm the SCF is 1.0.
- Butt weld, equal plates t = 20 mm, e = 4 mm: 1 + 3 x 4 / 20 = 1.6; with
  delta_0 = 0.1 t = 2 mm: 1 + 3 x 2 / 20 = 1.3.
"""

import pytest

from digitalmodel.fatigue import scf_butt_weld_misalignment, scf_cruciform_joint_c203

T = (20.0, 20.0, 10.0, 10.0)
L = (500.0, 500.0, 1000.0, 1000.0)


def test_cruciform_eq_3_1_3_hand_checked():
    assert scf_cruciform_joint_c203(T, L, plate=1, delta=6.0) == pytest.approx(1.0424, abs=1e-4)


def test_cruciform_deducts_delta_0():
    assert scf_cruciform_joint_c203(T, L, plate=1, delta=6.0, delta_0=0.3 * 20.0) == 1.0


def test_cruciform_thin_plate():
    # plate 3: 1 + 6 x 10 x 6 / (1000 x 34) = 1.010588
    assert scf_cruciform_joint_c203(T, L, plate=3, delta=6.0) == pytest.approx(1.0106, abs=1e-4)


@pytest.mark.parametrize("kwargs", [dict(plate=5, delta=1.0), dict(plate=1, delta=-1.0),
                                    dict(plate=1, delta=1.0, delta_0=float("nan"))])
def test_cruciform_rejects_bad_input(kwargs):
    with pytest.raises(ValueError):
        scf_cruciform_joint_c203(T, L, **kwargs)


def test_butt_weld_default_unchanged_and_delta_0_opt_in():
    assert scf_butt_weld_misalignment(20.0, 20.0, 4.0) == pytest.approx(1.6)
    assert scf_butt_weld_misalignment(20.0, 20.0, 4.0, delta_0=2.0) == pytest.approx(1.3)
    assert scf_butt_weld_misalignment(20.0, 20.0, 1.0, delta_0=2.0) == pytest.approx(1.0)
