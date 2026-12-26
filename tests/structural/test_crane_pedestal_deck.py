"""Hand-worked checks of the pedestal deck insert plate check (#6733, W2 step 3).

Worked case: D = 2.0 m, insert plate t = 0.04 m, N = 2.0e6 N, M = 8.0e6 N m,
V = 5.0e5 N, T = 1.0e6 N m, allowable shear stress 1.2e8 Pa.
  axial line load    N / (pi D)       = 2.0e6 / (2 pi)   = 1.0e6 / pi N/m
  bending line load  4 M / (pi D^2)   = 3.2e7 / (4 pi)   = 8.0e6 / pi N/m
  shear flow         2 V / (pi D)     = 1.0e6 / (2 pi)   = 0.5e6 / pi N/m
  torsion flow       2 T / (pi D^2)   = 2.0e6 / (4 pi)   = 0.5e6 / pi N/m
  vertical 9.0e6 / pi, horizontal 1.0e6 / pi
  resultant q = sqrt(81 + 1) * 1.0e6 / pi = 9.0553851e6 / pi = 2882418.61 N/m
  tau = q / t = 72060465.3 Pa, UC = tau / 1.2e8 = 0.600504
"""
import datetime
import math

import numpy as np
import pytest

from digitalmodel.structural import crane_pedestal_deck as CD

CASE = dict(
    pedestal_diameter=2.0, insert_thickness=0.04, axial_force=2.0e6,
    bending_moment=8.0e6, shear_force=5.0e5, torque=1.0e6, allowable_shear=1.2e8,
)


def test_worked_case():
    r = CD.deck_insert_check(**CASE)
    assert r.vertical_line_load == pytest.approx(9.0e6 / math.pi, rel=1e-12)
    assert r.horizontal_line_load == pytest.approx(1.0e6 / math.pi, rel=1e-12)
    assert r.line_load == pytest.approx(2882418.61, rel=1e-8)
    assert r.shear_stress == pytest.approx(72060465.3, rel=1e-8)
    assert r.utilisation == pytest.approx(0.600504, rel=1e-6)


def test_load_signs_do_not_matter_and_numpy_ints_accepted():
    r = CD.deck_insert_check(**{**CASE, "axial_force": np.int32(-2_000_000),
                                "bending_moment": -8.0e6, "shear_force": np.int64(-500_000),
                                "torque": -1.0e6})
    assert r.utilisation == pytest.approx(0.600504, rel=1e-6)


def test_thin_ring_limits_match_step_one_shell_stresses():
    # Line load / t equals the thin-tube stress of the pedestal shell (step 1) when
    # the insert thickness equals the shell wall: sb = M Ro / I -> 4 M / (pi D^2 t).
    r = CD.deck_insert_check(**{**CASE, "axial_force": 0.0, "shear_force": 0.0, "torque": 0.0})
    assert r.shear_stress == pytest.approx(4 * 8.0e6 / (math.pi * 4.0 * 0.04), rel=1e-12)


@pytest.mark.parametrize("name", list(CASE))
@pytest.mark.parametrize("bad", [
    float("nan"), float("inf"), None, True, np.bool_(False), "1.0", 1 + 0j,
    datetime.timedelta(1), datetime.datetime(2026, 1, 1), np.ma.masked,
])
def test_refuses_bad_inputs(name, bad):
    with pytest.raises((TypeError, ValueError)):
        CD.deck_insert_check(**{**CASE, name: bad})


@pytest.mark.parametrize("override", [
    {"pedestal_diameter": 0.0}, {"insert_thickness": -0.01}, {"allowable_shear": 0.0},
])
def test_refuses_bad_geometry(override):
    with pytest.raises(ValueError):
        CD.deck_insert_check(**{**CASE, **override})
