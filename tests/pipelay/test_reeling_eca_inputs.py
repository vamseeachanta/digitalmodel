"""ECA inputs and out-of-straightness from the reeling cycle (#5870).

Comparators:
- outer-fibre accumulated plastic strain by hand for an EPP section where
  every stage yields: ``(e1 - ey) + sum(|d e_i| - 2 ey)`` (closed form);
- residual curvature against the second-slice EPP route
  ``reeling_cycle.residual_curvature_after_straightener`` for a cycle whose
  aligner repeats the reel bend (Masing memory closes that inner loop);
- out-of-straightness ``|kappa_res| L^2 / 8`` (small-slope sagitta).
"""

from __future__ import annotations

import math
from datetime import datetime, timedelta

import numpy as np
import pytest

from digitalmodel.pipelay.moment_curvature import TubeSection
from digitalmodel.pipelay.reeling_cycle import residual_curvature_after_straightener
from digitalmodel.pipelay.reeling_stages import reeling_cycle_eca_inputs

# Illustrative section, not a project case (as test_reeling_stages).
D, T, E, SY = 0.2731, 0.013655, 207e9, 450e6
R_REEL, R_AL, SPAN = 8.0, 10.0, 12.0
RO = D / 2.0
EPS_Y = SY / E  # 0.00217391


def _sec() -> TubeSection:
    return TubeSection(D, T, E, SY)


def _run(**kw):
    args = dict(
        section=_sec(), reel_radius_m=R_REEL, aligner_radius_m=R_AL,
        span_m=SPAN, straightener_curvature_1_per_m=-0.01,
    )
    args.update(kw)
    return reeling_cycle_eca_inputs(**args)


def test_accumulated_plastic_strain_by_hand_epp():
    e1, ea, es = RO / R_REEL, RO / R_AL, -0.01 * RO
    # Every stage reverses by more than 2 ey, so each segment yields by
    # |d e| - 2 ey; the first by e1 - ey. Hand total 0.0475956.
    hand = (e1 - EPS_Y) + (e1 - 2 * EPS_Y) + (ea - 2 * EPS_Y) + (ea - es - 2 * EPS_Y)
    assert hand == pytest.approx(0.0475956, rel=1e-5)
    out = _run()
    assert out["accumulated_plastic_strain"] == pytest.approx(hand, rel=1e-12)
    assert out["peak_outer_fibre_nominal_strain"] == pytest.approx(e1, rel=1e-12)
    assert out["peak_stage"] == "reel_on"


def test_residual_and_out_of_straightness_match_epp_route():
    ks = -0.02
    # Aligner repeats the reel bend: the history reduces to reel bend + ks.
    out = _run(aligner_radius_m=R_REEL, straightener_curvature_1_per_m=ks)
    ref = residual_curvature_after_straightener(_sec(), 1.0 / R_REEL, ks)
    assert out["residual_curvature_1_per_m"] == pytest.approx(ref, rel=1e-9)
    assert out["out_of_straightness_m"] == pytest.approx(abs(ref) * SPAN**2 / 8.0, rel=1e-12)
    assert out["out_of_straightness_span_m"] == SPAN


def test_zero_residual_setting_gives_straight_pipe():
    out = _run(straightener_curvature_1_per_m=None)
    assert out["straightener_curvature_1_per_m"] == pytest.approx(
        out["zero_residual_straightener_curvature_1_per_m"], rel=1e-15)
    assert out["out_of_straightness_m"] == pytest.approx(0.0, abs=1e-9)
    assert out["equivalent_straightener_efficiency"] == pytest.approx(1.0, abs=1e-8)


def test_numpy_scalars_accepted():
    a = _run()
    b = _run(reel_radius_m=np.int32(8), aligner_radius_m=np.float32(10.0),
             span_m=np.int64(12), hardening_ratio=np.float64(0.0),
             aligner_same_sense=np.bool_(True))
    assert b["accumulated_plastic_strain"] == pytest.approx(a["accumulated_plastic_strain"], rel=1e-6)


@pytest.mark.parametrize("key", [
    "reel_radius_m", "aligner_radius_m", "span_m", "hardening_ratio",
    "straightener_curvature_1_per_m", "reel_off_curvature_1_per_m",
])
@pytest.mark.parametrize("bad", [
    True, np.bool_(False), math.nan, math.inf, None, "8.0", 1 + 2j,
    timedelta(1), datetime(2026, 1, 1), np.ma.masked,
])
def test_bad_scalars_refused(key, bad):
    if bad is None and key == "straightener_curvature_1_per_m":
        pytest.skip("None selects the zero-residual setting")
    with pytest.raises((TypeError, ValueError)):
        _run(**{key: bad})


@pytest.mark.parametrize("key,value", [
    ("reel_radius_m", 0.0), ("aligner_radius_m", -1.0), ("span_m", 0.0),
    ("hardening_ratio", 1.0), ("hardening_ratio", -0.1),
])
def test_out_of_domain_refused(key, value):
    with pytest.raises(ValueError):
        _run(**{key: value})


@pytest.mark.parametrize("bad", [1, 1.0, "yes", None, math.nan])
def test_aligner_sense_must_be_boolean(bad):
    with pytest.raises(TypeError):
        _run(aligner_same_sense=bad)


def test_section_type_checked():
    with pytest.raises(TypeError):
        _run(section=(D, T, E, SY))
