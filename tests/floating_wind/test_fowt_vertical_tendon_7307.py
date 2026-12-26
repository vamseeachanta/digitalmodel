"""Vertical tendon in the licence-free FOWT static check (#7307).

A TLP tendon has its anchor below its fairlead, so the horizontal span is 0.
The elastic catenary has no closed form there (h -> 0); the line is an elastic
bar. Comparator, by hand: a vertical line of unstretched length L, axial
stiffness EA and submerged weight w per metre, stretched over a rise z, has
stretched length L + (V L - w L^2 / 2) / EA = z, so the fairlead tension is
V = EA (z - L) / L + w L / 2 and the anchor tension V - w L.
"""
from __future__ import annotations

import math

import pytest

from digitalmodel.floating_wind.fowt_static_checks import (
    catenary_endpoint,
    equilibrium,
    model_from_spec,
    solve_catenary,
)
from digitalmodel.floating_wind.mit_nrel_tlp_orcaflex_spec import (
    build_mit_nrel_tlp_spec,
    load_sources,
)

G = 9.80665
EA = 1.5e9  # N, MAP line dictionary of the MIT/NREL TLP
L0 = 151.73  # m
W = (116.027 - 1025.0 * math.pi * 0.127 ** 2 / 4) * G  # N/m, wet weight
RISE = 200.0 - 47.89  # m


def _bar(rise: float) -> float:
    return EA * (rise - L0) / L0 + W * L0 / 2


def test_zero_span_returns_the_elastic_bar_tension():
    h, v = solve_catenary(0.0, RISE, L0, W, EA)
    assert h == 0.0
    assert v == pytest.approx(_bar(RISE), rel=1e-12)
    assert v == pytest.approx(3833.33e3, rel=1e-5)


def test_small_span_converges_to_the_bar_limit():
    h, v = solve_catenary(0.01, RISE, L0, W, EA)
    x, z = catenary_endpoint(h, v, L0, W, EA)
    assert x == pytest.approx(0.01, abs=1e-9) and z == pytest.approx(RISE, abs=1e-9)
    assert v == pytest.approx(_bar(RISE), rel=1e-6)
    # Near vertical, asinh(V/H) = ln(2V/H) to (H/V)^2, so the span is
    # H (ln(V/Va) / w + L / EA) with Va = V - w L.
    va = v - W * L0
    assert h == pytest.approx(0.01 / (math.log(v / va) / W + L0 / EA), rel=1e-6)


def test_slack_vertical_line_is_refused():
    # rise shorter than the hanging length: the anchor end would be in compression
    with pytest.raises(ValueError, match="slack"):
        solve_catenary(0.0, L0 - 1.0, L0, W, EA)


def test_tlp_still_water_equilibrium_against_the_hand_balance():
    basis, data = load_sources()
    spec = build_mit_nrel_tlp_spec(basis, data)
    still = equilibrium(model_from_spec(spec))
    q = still["position"]
    rho = 1025.0
    surplus = (rho * 12179.6 - basis["system"]["mass"]["value"]) * G
    c33 = data["hydrodynamics"]["hydrostatic_stiffness_nondimensional"]["value"][2][2]
    k = 8 * EA / L0 + rho * G * c33
    heave = (surplus - 8 * _bar(RISE)) / k  # 7.1 mm up
    assert q[2] == pytest.approx(heave, abs=5e-4)
    assert -still["mooring_load"][2] == pytest.approx(
        surplus - rho * G * c33 * q[2], rel=1e-6)
    # The CG lies 0.015 m aft, so the hull pitches by 4.6e-5 rad and the
    # tendons at x = +/-27 m differ by about 12 kN; their mean is the bar
    # tension at the mean rise.
    tensions = [line["tension"] for line in still["lines"]]
    assert sum(tensions) / 8 == pytest.approx(_bar(RISE + q[2]), rel=1e-6)
    assert max(tensions) - min(tensions) < 30e3
