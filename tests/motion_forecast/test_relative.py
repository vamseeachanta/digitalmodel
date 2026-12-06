"""Relative vertical motion between two bodies (digitalmodel #578, slice 1).

All inputs are explicitly synthetic arithmetic cases. The point model is
``z = heave - rx*pitch_rad + ry*roll_rad`` (heave in m, angles in deg).
"""

import numpy as np
import pytest

from digitalmodel.motion_forecast.models import MotionForecast
from digitalmodel.motion_forecast.relative import (
    MotionBasis,
    relative_vertical_motion,
)

BASIS = MotionBasis(frame="body", phase_reference="common", units="m-deg-s")
D2R = np.pi / 180.0


def _motion(t, horizon=None, **dofs):
    t = np.asarray(t, dtype=float)
    base = {d: np.zeros_like(t) for d in ("heave", "roll", "pitch")}
    base.update({k: np.asarray(v, dtype=float) for k, v in dofs.items()})
    return MotionForecast(t=t, dof=base, origin_time=float(t[0]),
                          horizon=float(t[-1] - t[0]) if horizon is None else horizon)


def _rel(rec, acc, r_off=(0.0, 0.0, 0.0), a_off=(0.0, 0.0, 0.0), rb=BASIS, ab=BASIS):
    return relative_vertical_motion(rec, acc, r_off, a_off,
                                    receiving_basis=rb, access_basis=ab)


def test_equal_point_motions_cancel():
    t = np.linspace(0.0, 10.0, 21)
    m = _motion(t, heave=np.sin(t), pitch=2 * np.cos(t), roll=np.sin(2 * t))
    r = _rel(m, m, (12.0, -3.0, 4.0), (12.0, -3.0, 4.0))
    np.testing.assert_allclose(r.displacement, 0.0, rtol=0, atol=1e-12)
    np.testing.assert_allclose(r.velocity, 0.0, rtol=0, atol=1e-12)


def test_opposed_unit_rate_heave_gives_2_mps():
    """Receiving heave = +t m, access heave = -t m: dz/dt = +1 - (-1) = 2 m/s."""
    t = np.linspace(0.0, 10.0, 11)
    r = _rel(_motion(t, heave=t), _motion(t, heave=-t))
    np.testing.assert_allclose(r.displacement, 2.0 * t, rtol=0, atol=1e-12)
    np.testing.assert_allclose(r.velocity, 2.0, rtol=0, atol=1e-12)
    np.testing.assert_allclose(r.velocity_magnitude, 2.0, rtol=0, atol=1e-12)


def test_sign_is_receiving_minus_access():
    t = np.linspace(0.0, 1.0, 3)
    up = _motion(t, heave=np.ones(3))
    still = _motion(t)
    np.testing.assert_allclose(_rel(up, still).displacement, 1.0, rtol=0, atol=0)
    np.testing.assert_allclose(_rel(still, up).displacement, -1.0, rtol=0, atol=0)


def test_positive_pitch_lowers_forward_point():
    """Pitch +1 deg at rx = +10 m: z = -10*pi/180 m = -0.174533 m."""
    t = np.linspace(0.0, 1.0, 3)
    r = _rel(_motion(t, pitch=np.ones(3)), _motion(t), (10.0, 0.0, 0.0))
    np.testing.assert_allclose(r.displacement, -10.0 * D2R, rtol=0, atol=1e-12)


def test_downward_velocity_is_negative_with_positive_magnitude():
    t = np.linspace(0.0, 4.0, 5)
    r = _rel(_motion(t, heave=-0.5 * t), _motion(t))
    np.testing.assert_allclose(r.velocity, -0.5, rtol=0, atol=1e-12)
    np.testing.assert_allclose(r.velocity_magnitude, 0.5, rtol=0, atol=1e-12)
    np.testing.assert_allclose(r.displacement_magnitude, 0.5 * t, rtol=0, atol=1e-12)


def test_mixed_axis_linear_traces_on_nonuniform_grid():
    """Receiving: heave 0.1t m, pitch 0.2t deg, roll 0.3t deg at (20, -5, 0) m.
    z_r = t*(0.1 - 20*0.2*pi/180 - 5*0.3*pi/180) = t*(0.1 - 5.5*pi/180).
    Access: heave -0.05t m, roll -0.4t deg at (-10, 8, 0) m.
    z_a = t*(-0.05 - 8*0.4*pi/180) = t*(-0.05 - 3.2*pi/180).
    Relative = t*(0.15 - 2.3*pi/180) = 0.109857 t m; velocity 0.109857 m/s.
    """
    t = np.array([0.0, 0.5, 1.5, 3.0, 4.0])
    rec = _motion(t, heave=0.1 * t, pitch=0.2 * t, roll=0.3 * t)
    acc = _motion(t, heave=-0.05 * t, roll=-0.4 * t)
    r = _rel(rec, acc, (20.0, -5.0, 0.0), (-10.0, 8.0, 0.0))
    rate = 0.15 - 2.3 * D2R
    np.testing.assert_allclose(r.displacement, rate * t, rtol=0, atol=1e-12)
    np.testing.assert_allclose(r.velocity, rate, rtol=0, atol=1e-12)


def test_sinusoidal_heave_pitch_roll_lever_arms():
    """w = 0.5 rad/s. Receiving: heave sin(wt) m, pitch 2 sin(wt) deg, rx = 15 m:
    z_r = (1 - 30*pi/180) sin(wt). Access: heave 0.5 sin(wt) m, roll 3 sin(wt) deg,
    ry = -10 m: z_a = (0.5 - 30*pi/180) sin(wt). Relative = 0.5 sin(wt) m and
    velocity 0.25 cos(wt) m/s. Central-difference error at dt = 0.01 s is about
    0.5*w^3*dt^2/6 = 1e-6 m/s, so interior points are compared at 1e-5 m/s.
    """
    w = 0.5
    t = np.linspace(0.0, 20.0, 2001)
    s = np.sin(w * t)
    r = _rel(_motion(t, heave=s, pitch=2 * s), _motion(t, heave=0.5 * s, roll=3 * s),
             (15.0, 0.0, 0.0), (0.0, -10.0, 0.0))
    np.testing.assert_allclose(r.displacement, 0.5 * s, rtol=0, atol=1e-12)
    np.testing.assert_allclose(r.velocity[1:-1], 0.25 * np.cos(w * t[1:-1]), rtol=0, atol=1e-5)


def test_inputs_unchanged_and_outputs_detached():
    t = np.linspace(0.0, 2.0, 5)
    rec = _motion(t, heave=t.copy(), pitch=t.copy())
    acc = _motion(t, roll=-t.copy())
    before = {k: v.copy() for k, v in rec.dof.items()}, {k: v.copy() for k, v in acc.dof.items()}
    t_before = t.copy()
    r = _rel(rec, acc, (5.0, 1.0, 0.0), (2.0, 3.0, 0.0))
    for after, saved in zip((rec.dof, acc.dof), before):
        for k in saved:
            np.testing.assert_array_equal(after[k], saved[k])
    np.testing.assert_array_equal(rec.t, t_before)
    assert not np.shares_memory(r.t, rec.t) and not np.shares_memory(r.t, acc.t)
    r.t[:] = -1.0
    np.testing.assert_array_equal(rec.t, t_before)


def test_result_carries_basis_and_is_not_evaluated():
    t = np.linspace(0.0, 1.0, 3)
    r = _rel(_motion(t), _motion(t))
    assert r.basis == BASIS
    assert r.limit_status == "NOT_EVALUATED"
    assert "arithmetic only" in r.qualification


@pytest.mark.parametrize("field, value", [("frame", "earth"), ("phase_reference", "other"),
                                          ("units", "m-rad-s")])
def test_mismatched_declarations_raise(field, value):
    t = np.linspace(0.0, 1.0, 3)
    other = MotionBasis(**{**BASIS.__dict__, field: value})
    with pytest.raises(ValueError, match=field):
        _rel(_motion(t), _motion(t), ab=other)


@pytest.mark.parametrize("basis", [None, "body",
                                   MotionBasis(frame="", phase_reference="c", units="m-deg-s"),
                                   MotionBasis(frame="b", phase_reference=3, units="m-deg-s"),
                                   MotionBasis(frame="b", phase_reference="c", units="SI")])
def test_malformed_or_unsupported_declarations_raise(basis):
    t = np.linspace(0.0, 1.0, 3)
    with pytest.raises(ValueError):
        _rel(_motion(t), _motion(t), rb=basis, ab=basis)


def test_missing_body_raises():
    t = np.linspace(0.0, 1.0, 3)
    with pytest.raises(ValueError, match="receiving"):
        _rel(None, _motion(t))
    with pytest.raises(ValueError, match="access"):
        _rel(_motion(t), None)


@pytest.mark.parametrize("t_acc", [np.array([0.0, 0.5, 1.0, 1.5]), np.array([0.0, 0.6, 1.0])])
def test_unequal_time_arrays_raise(t_acc):
    t = np.linspace(0.0, 1.0, 3)
    with pytest.raises(ValueError, match="time"):
        _rel(_motion(t), _motion(t_acc, horizon=1.5))


@pytest.mark.parametrize("t", [[0.0], [0.0, 1.0, 1.0], [0.0, 2.0, 1.0], [0.0, np.nan, 2.0],
                               [[0.0, 1.0], [2.0, 3.0]]])
def test_bad_time_grid_raises(t):
    t = np.asarray(t, dtype=float)
    m = MotionForecast(t=t, dof={d: np.zeros_like(t) for d in ("heave", "roll", "pitch")},
                       origin_time=0.0, horizon=2.0)
    with pytest.raises(ValueError, match="time"):
        _rel(m, m)


@pytest.mark.parametrize("horizon", [np.nan, np.inf, 0.0, -1.0, 0.5])
def test_invalid_horizon_raises(horizon):
    t = np.linspace(0.0, 1.0, 3)
    with pytest.raises(ValueError, match="horizon"):
        _rel(_motion(t, horizon=horizon), _motion(t, horizon=horizon))


def test_inconsistent_horizons_or_origins_raise():
    t = np.linspace(0.0, 1.0, 3)
    with pytest.raises(ValueError, match="horizon"):
        _rel(_motion(t), _motion(t, horizon=2.0))
    shifted = _motion(t)
    shifted.origin_time = -0.5
    with pytest.raises(ValueError, match="origin"):
        _rel(_motion(t), shifted)


@pytest.mark.parametrize("dof", ["heave", "roll", "pitch"])
def test_missing_component_raises(dof):
    t = np.linspace(0.0, 1.0, 3)
    m = _motion(t)
    del m.dof[dof]
    with pytest.raises(ValueError, match=dof):
        _rel(_motion(t), m)


@pytest.mark.parametrize("bad", [np.nan, np.inf, -np.inf])
@pytest.mark.parametrize("dof", ["heave", "roll", "pitch"])
def test_nonfinite_component_raises(dof, bad):
    t = np.linspace(0.0, 1.0, 3)
    with pytest.raises(ValueError, match=f"receiving {dof} must be finite"):
        _rel(_motion(t, **{dof: np.array([0.0, bad, 0.0])}), _motion(t))


def test_component_length_mismatch_raises():
    t = np.linspace(0.0, 1.0, 3)
    with pytest.raises(ValueError, match="heave"):
        _rel(_motion(t, heave=np.zeros(4)), _motion(t))


@pytest.mark.parametrize("offset", [(1.0, 2.0), (1.0, 2.0, 3.0, 4.0), (np.nan, 0.0, 0.0),
                                    (0.0, np.inf, 0.0), ("a", 0.0, 0.0), None])
def test_invalid_offsets_raise(offset):
    t = np.linspace(0.0, 1.0, 3)
    with pytest.raises(ValueError, match="offset"):
        _rel(_motion(t), _motion(t), a_off=offset)


def test_nonfinite_computed_output_raises():
    t = np.linspace(0.0, 1.0, 3)
    with pytest.raises(ValueError, match="finite"):
        _rel(_motion(t, heave=np.full(3, 1e308)), _motion(t, heave=np.full(3, -1e308)))
