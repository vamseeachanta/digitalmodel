"""Liner wrinkle screen over the reeling cycle (#5870).

Comparators (hand):
- classical axisymmetric buckling strain of a thin cylinder in axial
  compression ``t / (r sqrt(3 (1 - nu^2)))``: 0.003 / (0.121395 x 1.652271)
  = 0.0149568 for the illustrative liner below;
- liner compressive strain ``|kappa| r_l`` with ``r_l`` the liner mean
  radius (plane sections, liner bonded to the host): 0.121395 / 8 =
  0.0151744 at reel on, so the reel bend wrinkles the liner (1.0145).
"""

from __future__ import annotations

import math
from datetime import datetime, timedelta

import numpy as np
import pytest

from digitalmodel.pipelay.liner_screen import (
    classical_wrinkle_strain,
    liner_wrinkle_screen,
)
from digitalmodel.pipelay.moment_curvature import TubeSection

# Illustrative section, not a project case (as test_reeling_stages).
D, T, E, SY, TL = 0.2731, 0.013655, 207e9, 450e6, 0.003
RL = D / 2.0 - T - TL / 2.0  # 0.121395


def _run(**kw):
    args = dict(section=TubeSection(D, T, E, SY), liner_thickness_m=TL,
                reel_radius_m=8.0, aligner_radius_m=10.0)
    args.update(kw)
    return liner_wrinkle_screen(**args)


def test_classical_wrinkle_strain_by_hand():
    assert classical_wrinkle_strain(TL, RL, 0.3) == pytest.approx(0.0149568, rel=1e-5)
    # nu = 0: t / (r sqrt 3)
    assert classical_wrinkle_strain(0.01, 1.0, 0.0) == pytest.approx(0.01 / math.sqrt(3), rel=1e-12)


def test_reel_bend_wrinkles_reel_intrados_only():
    out = _run()
    assert out["liner_mean_radius_m"] == pytest.approx(RL, rel=1e-12)
    assert out["wrinkle_onset_strain"] == pytest.approx(0.0149568, rel=1e-5)
    reel = out["stages"][0]
    assert reel["stage"] == "reel_on"
    assert reel["reel_intrados_compressive_strain"] == pytest.approx(RL / 8.0, rel=1e-12)
    assert reel["reel_extrados_compressive_strain"] == 0.0
    assert reel["utilisation"] == pytest.approx(1.0145459, rel=1e-6)
    assert out["first_wrinkle_stage"] == "reel_on"
    assert out["wrinkled_sides"] == ["reel_intrados"]
    aligner = out["stages"][2]
    assert aligner["utilisation"] == pytest.approx(RL / 10.0 / 0.0149568, rel=1e-5)
    assert not aligner["wrinkle"]


def test_reverse_bend_wrinkles_opposite_side_with_caller_onset():
    out = _run(straightener_curvature_1_per_m=-0.02, wrinkle_onset_strain=0.002)
    st = out["stages"][3]
    assert st["reel_extrados_compressive_strain"] == pytest.approx(0.02 * RL, rel=1e-12)
    assert st["reel_intrados_compressive_strain"] == 0.0
    assert st["wrinkle"]
    assert out["wrinkled_sides"] == ["reel_intrados", "reel_extrados"]
    assert out["wrinkle_onset_basis"] == "caller input"


def test_no_wrinkle_on_large_reel():
    out = _run(reel_radius_m=20.0, aligner_radius_m=20.0)
    assert out["first_wrinkle_stage"] is None
    assert out["wrinkled_sides"] == []


def test_numpy_scalars_accepted():
    a = _run()
    b = _run(liner_thickness_m=np.float32(TL), reel_radius_m=np.int32(8),
             aligner_radius_m=np.int64(10), liner_poisson_ratio=np.float64(0.3),
             aligner_same_sense=np.bool_(True))
    assert b["peak_utilisation"] == pytest.approx(a["peak_utilisation"], rel=1e-6)


@pytest.mark.parametrize("name", [
    "liner_thickness_m", "reel_radius_m", "aligner_radius_m", "hardening_ratio",
    "straightener_curvature_1_per_m", "reel_off_curvature_1_per_m",
    "liner_poisson_ratio", "wrinkle_onset_strain",
])
@pytest.mark.parametrize("bad", [
    math.nan, math.inf, True, np.bool_(True), "0.003", "abc", 1 + 0j,
    timedelta(1), datetime(2026, 1, 1), np.ma.masked,
])
def test_bad_scalars_refused(name, bad):
    with pytest.raises((TypeError, ValueError)):
        _run(**{name: bad})


@pytest.mark.parametrize("kw", [
    {"liner_thickness_m": None}, {"reel_radius_m": None},
    {"liner_thickness_m": 0.0}, {"liner_thickness_m": D / 2.0 - T},
    {"liner_poisson_ratio": 0.5}, {"liner_poisson_ratio": -0.1},
    {"wrinkle_onset_strain": 0.0}, {"section": None}, {"aligner_same_sense": 1},
])
def test_out_of_domain_refused(kw):
    with pytest.raises((TypeError, ValueError)):
        _run(**kw)
