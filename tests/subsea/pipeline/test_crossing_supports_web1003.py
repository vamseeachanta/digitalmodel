"""Static tensioned beam on supports and seabed, with lift-off (aceengineer-website #1003).

Closed-form checks of ``crossing_static_profile``, the engine core of the
pipeline crossing first support layout:

- simply supported beam, no tension: midspan deflection 5 q L^4 / (384 EI),
  midspan moment q L^2 / 8;
- simply supported beam in tension T: the solution of EI w'''' - T w'' = q,
  w(0) = w(L) = w''(0) = w''(L) = 0, with k^2 = T / EI:
  w(x) = q / (T k^2) [cosh(k (x - L/2)) / cosh(k L/2) - 1] + q x (L - x) / (2 T)
  (checked by substitution: w(0) = 0, w''(0) = 0, EI w'''' - T w'' = q);
- two equal spans on three rigid supports: middle reaction 5 q L / 4 and end
  reactions 3 q L / 8 each;
- a support below the free sag line lifts off: zero reaction, same profile as
  without it;
- flat Winkler seabed far from the ends: settlement q / k.
"""

import math

import numpy as np
import pytest

from digitalmodel.subsea.pipeline.crossing_supports import crossing_static_profile

EI = 1.0e6  # N m^2
Q = 1000.0  # N/m submerged weight
L = 20.0  # m


def _free_beam(**kw):
    args = dict(
        seabed_x_m=[0.0, L],
        seabed_z_m=[0.0, 0.0],
        bending_stiffness_n_m2=EI,
        submerged_weight_n_per_m=Q,
        tension_n=0.0,
        soil_stiffness_n_per_m2=0.0,
        element_length_m=0.1,
    )
    args.update(kw)
    return crossing_static_profile(**args)


def _at(result, x):
    i = int(np.argmin(np.abs(np.asarray(result["x_m"]) - x)))
    return i


def test_simply_supported_beam_no_tension():
    r = _free_beam()
    i = _at(r, L / 2)
    assert r["z_m"][i] == pytest.approx(-5 * Q * L**4 / (384 * EI), rel=1e-6)
    assert r["moment_kn_m"][i] == pytest.approx(Q * L**2 / 8 / 1000.0, rel=1e-4)
    assert r["end_reactions_kn"] == pytest.approx([Q * L / 2 / 1000.0] * 2, rel=1e-6)
    assert r["status"] == "converged"


def test_simply_supported_beam_in_tension():
    t = 1.0e5
    k = math.sqrt(t / EI)
    w_mid = Q / (t * k**2) * (1.0 / math.cosh(k * L / 2) - 1.0) + Q * L**2 / (8 * t)
    m_mid = EI * Q / t * (1.0 - 1.0 / math.cosh(k * L / 2))
    r = _free_beam(tension_n=t)
    i = _at(r, L / 2)
    assert r["z_m"][i] == pytest.approx(-w_mid, rel=1e-4)
    assert r["moment_kn_m"][i] == pytest.approx(m_mid / 1000.0, rel=1e-3)


def test_two_span_continuous_beam_reactions():
    r = _free_beam(
        seabed_x_m=[0.0, 2 * L],
        seabed_z_m=[0.0, 0.0],
        support_x_m=[L],
        support_top_z_m=[0.0],
        support_stiffness_n_per_m=1.0e13,
    )
    (sup,) = r["supports"]
    assert sup["reaction_kn"] == pytest.approx(5 * Q * L / 4 / 1000.0, rel=1e-4)
    assert not sup["lifted_off"]
    assert r["end_reactions_kn"] == pytest.approx(
        [3 * Q * L / 8 / 1000.0] * 2, rel=1e-4
    )


def test_support_below_sag_line_lifts_off():
    free = _free_beam()
    r = _free_beam(support_x_m=[L / 2], support_top_z_m=[-3.0])
    (sup,) = r["supports"]
    assert sup["lifted_off"]
    assert sup["reaction_kn"] == 0.0
    assert sup["gap_m"] == pytest.approx(free["z_m"][_at(free, L / 2)] + 3.0, rel=1e-6)
    assert any("lifts off" in w for w in r["warnings"])
    np.testing.assert_allclose(r["z_m"], free["z_m"], atol=1e-12)


def test_flat_winkler_seabed_settlement():
    k_soil = 1.0e5  # N/m per m
    r = _free_beam(
        seabed_x_m=[0.0, 100.0],
        seabed_z_m=[0.0, 0.0],
        soil_stiffness_n_per_m2=k_soil,
        element_length_m=0.5,
    )
    i = _at(r, 50.0)
    assert r["z_m"][i] == pytest.approx(-Q / k_soil, rel=1e-6)
    assert r["free_spans"] == []


def test_crossing_gap_and_clash_are_reported():
    # Pipe on a rigid flat seabed passing over an existing line 0.3 m high at
    # x = 50 m: it must bear on the existing line, and the gap is reported.
    r = _free_beam(
        seabed_x_m=[0.0, 100.0],
        seabed_z_m=[0.0, 0.0],
        soil_stiffness_n_per_m2=1.0e8,
        element_length_m=0.5,
        crossing_x_m=50.0,
        crossing_top_z_m=0.3,
        required_gap_m=0.3,
    )
    c = r["crossing"]
    assert c["reaction_kn"] > 0.0
    assert c["gap_m"] < 0.3
    assert not c["gap_met"]
    assert r["free_spans"], "a span either side of the crossing"


@pytest.mark.parametrize(
    "kw, match",
    [
        (dict(seabed_x_m=[0.0, 0.0], seabed_z_m=[0.0, 0.0]), "increasing"),
        (dict(support_x_m=[5.0], support_top_z_m=[]), "same length"),
        (dict(support_x_m=[25.0], support_top_z_m=[0.0]), "inside"),
        (dict(bending_stiffness_n_m2=0.0), "bending_stiffness"),
    ],
)
def test_bad_inputs_raise(kw, match):
    with pytest.raises(ValueError, match=match):
        _free_beam(**kw)
