"""CatenarySolver keeps the line on or above a flat seabed (#4278 item 3).

With ``water_depth`` given, every caller places the anchor on the seabed.
The free-hanging solve previously returned a shape whose low point lay
between the endpoints, below the anchor and hence below the bed.

Comparators are closed forms, not solver output:

* Inextensible grounded catenary with horizontal touchdown (Irvine,
  *Cable Structures*, 1981; the same geometry as
  ``src/digitalmodel/marine_ops/fowt_quasi_static/mooring.py``):
  ``s = sqrt(z^2 + 2 a z)``, ``x_s = a acosh(1 + z / a)``,
  ``X = (L - s) + x_s``, ``T_top = H + w z``.
  For ``a = z = 100 m`` and ``w = 100 N/m``: ``s = 173.205 m``,
  ``x_s = 131.696 m``; with 200 m grounded, ``L = 373.205 m`` and
  ``X = 331.696 m``. Then ``H = 10 kN``, ``T_top = 20 kN``,
  ``V_top = w s = 17.3205 kN`` and touchdown is 200 m from the anchor.
* Elastic grounded endpoint equations with zero seabed friction,
  Jonkman, NREL/TP-500-41958 (2007), Eqs. 2-38a,b with C_B = 0:
  ``X = L_B + (H/w) asinh(V/H) + H L / EA`` and
  ``z = (H/w) (sqrt(1 + (V/H)^2) - 1) + V^2 / (2 w EA)``,
  ``L_B = L - V / w``. Evaluated forward from a chosen (H, V); the solver
  must recover the chosen H from the resulting spans.
"""

import math

import pytest

from digitalmodel.marine_ops.marine_analysis.catenary.solver import (
    CatenaryInput,
    CatenarySolver,
)

A = Z = 100.0
W = 100.0
S = math.sqrt(Z**2 + 2.0 * A * Z)  # 173.205 m
XS = A * math.acosh(1.0 + Z / A)  # 131.696 m
GROUNDED = 200.0


def _grounded(**overrides) -> CatenaryInput:
    values = dict(
        length=GROUNDED + S,
        horizontal_span=GROUNDED + XS,
        vertical_span=Z,
        weight_per_length=W,
        ea_stiffness=math.inf,
        water_depth=Z,
    )
    values.update(overrides)
    return CatenaryInput(**values)


def test_hand_values_of_the_case():
    assert S == pytest.approx(173.205, abs=5e-4)
    assert GROUNDED + XS == pytest.approx(331.69579, abs=5e-6)


def test_inextensible_grounded_line_matches_closed_form():
    result = CatenarySolver(tolerance=1e-10).solve(_grounded())

    assert result.converged
    assert result.horizontal_tension == pytest.approx(W * A, rel=1e-6)
    assert result.total_tension_fairlead == pytest.approx(W * A + W * Z, rel=1e-6)
    assert result.vertical_tension_fairlead == pytest.approx(W * S, rel=1e-6)
    # Frictionless bed: the anchor carries the horizontal tension only.
    assert result.total_tension_anchor == pytest.approx(W * A, rel=1e-6)
    assert result.touchdown_distance == pytest.approx(GROUNDED, rel=1e-6)


def test_grounded_shape_never_goes_below_the_bed():
    result = CatenarySolver(tolerance=1e-10).solve(_grounded())

    assert result.shape_y.min() >= -1e-9
    assert result.shape_x[-1] == pytest.approx(GROUNDED + XS, abs=1e-6)
    assert result.shape_y[-1] == pytest.approx(Z, abs=1e-6)


@pytest.mark.parametrize("stiffness", [1.0e6, 6.4e8])
def test_elastic_grounded_line_recovers_forward_endpoint_equations(stiffness):
    length, horizontal, vertical = 400.0, 9000.0, 16000.0
    ratio = vertical / horizontal
    grounded = length - vertical / W
    span = (
        grounded
        + horizontal / W * math.asinh(ratio)
        + horizontal * length / stiffness
    )
    rise = horizontal / W * (math.hypot(1.0, ratio) - 1.0) + vertical**2 / (
        2.0 * W * stiffness
    )
    inputs = CatenaryInput(
        length=length,
        horizontal_span=span,
        vertical_span=rise,
        weight_per_length=W,
        ea_stiffness=stiffness,
        water_depth=rise,
    )

    result = CatenarySolver(tolerance=1e-12).solve(inputs)

    assert result.converged
    assert result.horizontal_tension == pytest.approx(horizontal, rel=1e-7)
    assert result.vertical_tension_fairlead == pytest.approx(vertical, rel=1e-7)
    # Stretch: H L_B / EA on the bed plus the integral of T / EA on the
    # suspended part, (H/(2 w EA)) (V sqrt(1+r^2) + H asinh r) for r = V/H.
    stretch = horizontal * grounded / stiffness + (
        vertical * math.hypot(horizontal, vertical)
        + horizontal**2 * math.asinh(ratio)
    ) / (2.0 * W * stiffness)
    assert result.elongation == pytest.approx(stretch, rel=1e-7)
    assert result.touchdown_distance == pytest.approx(
        grounded * (1.0 + horizontal / stiffness), rel=1e-7
    )


def test_fully_suspended_line_is_unchanged_by_the_bed():
    # Chord 197.231 m of 200 m: the anchor end rises (V_anchor > 0), so the
    # line does not reach the bed and the free-hanging solution stands.
    free = CatenaryInput(
        length=200.0,
        horizontal_span=170.0,
        vertical_span=100.0,
        weight_per_length=W,
        ea_stiffness=math.inf,
    )
    with_bed = CatenaryInput(**{**free.__dict__, "water_depth": 100.0})
    a = CatenarySolver(tolerance=1e-10).solve(free)
    b = CatenarySolver(tolerance=1e-10).solve(with_bed)

    assert b.horizontal_tension == pytest.approx(a.horizontal_tension, rel=1e-12)
    assert b.vertical_tension_fairlead - W * 200.0 > 0.0
    assert b.touchdown_distance is None


def test_slack_line_longer_than_reach_is_rejected():
    # X < L - z: even hanging vertically the grounded part overshoots the
    # anchor, so no single grounded catenary closes the geometry.
    with pytest.raises(ValueError, match="grounded"):
        CatenarySolver().solve(_grounded(horizontal_span=150.0))
