"""Regression tests for digitalmodel #4278 item 1.

The general catenary solver takes L as the unstretched length. Elastic
stretch is the integral of tension over unstretched arclength divided by EA,
and both endpoint span equations close (NREL/TP-500-41958, 2007, Eqs. 2-35a,b
and 2-41; transcribed in
tests/fixtures/test_vectors/mooring_risers/mooring_catenary_solver.yaml).
"""

import numpy as np
import pytest
from scipy.integrate import quad

from digitalmodel.marine_ops.marine_analysis.catenary.solver import (
    CatenaryInput,
    CatenarySolver,
)


def _spans(H, Va, w, L, EA):
    """Independent elastic endpoint spans from signed anchor force Va."""
    Vf = Va + w * L
    x = quad(lambda s: H / np.hypot(H, Va + w * s) + H / EA, 0.0, L)[0]
    z = quad(lambda s: (Va + w * s) / np.hypot(H, Va + w * s)
             + (Va + w * s) / EA, 0.0, L)[0]
    stretch = quad(lambda s: np.hypot(H, Va + w * s) / EA, 0.0, L)[0]
    return x, z, stretch, Vf


def test_audit_case_matches_independent_elastic_answer():
    """Audit case: H = 671447.442 N and stretch 0.0135918 m, not 0.0104921 m."""
    r = CatenarySolver().solve(CatenaryInput(
        length=1000.0, horizontal_span=800.0, vertical_span=100.0,
        weight_per_length=1962.0, ea_stiffness=64e9,
    ))
    assert r.converged
    assert r.horizontal_tension == pytest.approx(671447.442408, abs=1e-3)
    assert r.vertical_tension_fairlead == pytest.approx(1100067.363321, abs=1e-3)
    assert r.elongation == pytest.approx(0.013591821950, rel=1e-9)


def test_soft_line_closes_both_spans_and_integrates_stretch():
    """A soft line (stretch about 0.7 % of L) closes X and z on unstretched L."""
    L, X, z, w, EA = 100.0, 90.0, 20.0, 10.0, 1e5
    r = CatenarySolver().solve(CatenaryInput(
        length=L, horizontal_span=X, vertical_span=z,
        weight_per_length=w, ea_stiffness=EA,
    ))
    assert r.converged
    Va = r.vertical_tension_fairlead - w * L
    x, zz, stretch, _ = _spans(r.horizontal_tension, Va, w, L, EA)
    assert x == pytest.approx(X, abs=1e-8)
    assert zz == pytest.approx(z, abs=1e-8)
    assert r.elongation == pytest.approx(stretch, rel=1e-9)
    assert r.shape_x[-1] == pytest.approx(X, abs=1e-8)
    assert r.shape_y[-1] == pytest.approx(z, abs=1e-8)
    assert r.tension_distribution[0] == pytest.approx(r.total_tension_anchor)
    assert r.tension_distribution[-1] == pytest.approx(r.total_tension_fairlead)


def _elastic_crossing(H, Va, w, EA, depth, s_hi):
    """Independent first crossing of elevation `depth` on the elastic line."""
    from scipy.optimize import brentq

    def z_at(s):
        return quad(lambda t: (Va + w * t) / np.hypot(H, Va + w * t)
                    + (Va + w * t) / EA, 0.0, s)[0]

    s = brentq(lambda t: z_at(t) - depth, 0.0, s_hi, xtol=1e-13)
    return quad(lambda t: H / np.hypot(H, Va + w * t) + H / EA, 0.0, s)[0]


def test_touchdown_uses_elastic_geometry():
    """Crossing of the water-depth elevation is found on the elastic x(s), y(s).

    The inextensible profile on the elastic H tops out below 19.9 m here, so
    the previous check returned None although the line reaches z = 20 m.
    """
    L, X, z, w, EA, depth = 100.0, 90.0, 20.0, 10.0, 1e5, 19.9
    r = CatenarySolver().solve(CatenaryInput(
        length=L, horizontal_span=X, vertical_span=z,
        weight_per_length=w, ea_stiffness=EA, water_depth=depth,
    ))
    assert r.converged
    Va = r.vertical_tension_fairlead - w * L
    expected = _elastic_crossing(r.horizontal_tension, Va, w, EA, depth, L)
    assert expected == pytest.approx(89.909025, abs=1e-6)
    assert r.touchdown_distance is not None
    assert r.touchdown_distance == pytest.approx(expected, abs=1e-8)


def test_touchdown_at_fairlead_elevation_is_the_fairlead():
    """Exact elastic case H = 100 N, V_anchor = 0: crossing at the fairlead."""
    w, L, EA, H = 10.0, 100.0, 1e5, 100.0
    X = (H / w) * np.arcsinh(w * L / H) + H * L / EA
    z = (np.hypot(H, w * L) - H) / w + 0.5 * w * L * L / EA
    r = CatenarySolver().solve(CatenaryInput(
        length=L, horizontal_span=X, vertical_span=z,
        weight_per_length=w, ea_stiffness=EA, water_depth=z,
    ))
    assert r.horizontal_tension == pytest.approx(H, rel=1e-9)
    assert r.touchdown_distance is not None
    assert r.touchdown_distance == pytest.approx(X, abs=1e-8)


def test_inextensible_line_unchanged():
    """EA = inf keeps the exact inextensible chord/arc solution and no stretch."""
    r = CatenarySolver().solve(CatenaryInput(
        length=100.0, horizontal_span=90.0, vertical_span=20.0,
        weight_per_length=10.0, ea_stiffness=float("inf"),
    ))
    a = r.catenary_parameter
    chord = np.sqrt(100.0**2 - 20.0**2)
    assert 2.0 * a * np.sinh(90.0 / (2.0 * a)) == pytest.approx(chord, rel=1e-9)
    assert r.elongation == 0.0
