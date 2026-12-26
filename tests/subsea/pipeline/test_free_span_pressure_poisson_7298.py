"""External-pressure and Poisson terms of the span's effective tension (#7298).

Source: Orcina, OrcaFlex help, "Line theory: Calculation stage 1 tension forces"
(public web help, retrieved 25 Dec 2026): Te = Tw + (po ao - pi ai) and
Tw = EA eps - 2 nu (po ao - pi ai) + torque and damping terms. The written span
has no bore (pi ai = 0) and no torque or damping in statics, so
Te = EA eps + (1 - 2 nu) po ao. The comparator below writes po as the gauge
hydrostatic pressure at the centreline, rho g (depth - centreline height), and
ao from the line type outer diameter, by hand. Inputs are synthetic.
"""

import math

import numpy as np
import pytest

from digitalmodel.subsea.pipeline.free_span import span_cases

from .test_free_span_statics_7298 import BRIDGE, OD, G, _TRAPZ, _closed_form, _props, _spec


def _term(spec, nu):
    depth = spec["environment"]["water"]["depth"]
    height = spec["riser"]["lines"][0]["end_a"]["position"][2]
    p_o = 1025.0 * G * (depth - height)
    return (1.0 - 2.0 * nu) * p_o * math.pi / 4 * OD**2


@pytest.mark.parametrize("force", [0.0, 2.0e5, -1.0e5])
def test_effective_tension_adds_the_pressure_and_poisson_term(force):
    case, spec = _spec(force=force)
    out = span_cases.predicted_statics(spec)
    term = _term(spec, BRIDGE["poisson_ratio"])
    assert out["pressure_poisson_term_n"] == pytest.approx(term, rel=1e-12)
    assert term == pytest.approx(32_910.3, rel=1e-5)  # 0.4 x 0.9985 MPa x 0.0824 m2
    assert out["effective_tension_n"] == pytest.approx(out["axial_force_n"] + term, rel=1e-12)
    # The beam-column is driven by the effective tension.
    ei, ea = _props(spec)
    sag, moment, slope = _closed_form(out["weight_n_per_m"], 40.0, ei,
                                      out["effective_tension_n"])
    assert out["midspan_sag_m"] == pytest.approx(sag, rel=1e-9)
    assert out["midspan_moment_n_m"] == pytest.approx(moment, rel=1e-6)
    # The axial-strain force stays the case force plus the sag stretch.
    x = np.linspace(0.0, 40.0, 200001)
    stretch = 0.5 * _TRAPZ(slope(x) ** 2, x)
    length = spec["riser"]["lines"][0]["sections"][0]["length"]
    assert out["axial_force_n"] == pytest.approx(force + ea * stretch / length, rel=1e-8)


def test_incompressible_wall_has_no_pressure_term():
    _, spec = _spec()
    spec["riser"]["line_types"][0]["poisson_ratio"] = 0.5
    out = span_cases.predicted_statics(spec)
    assert out["pressure_poisson_term_n"] == 0.0
    assert out["effective_tension_n"] == out["axial_force_n"]


def test_pressure_term_lowers_the_sag_of_the_tensioned_span():
    _, spec = _spec()
    with_term = span_cases.predicted_statics(spec)
    spec["riser"]["line_types"][0]["poisson_ratio"] = 0.5
    without = span_cases.predicted_statics(spec)
    assert with_term["effective_tension_n"] > without["effective_tension_n"]
    assert with_term["midspan_sag_m"] < without["midspan_sag_m"]


def test_dry_span_rejected_in_writer_and_statics():
    with pytest.raises(ValueError, match="submerged"):
        span_cases.expand_cases(
            pipes=[{"name": "p12", "od_m": OD, "wt_m": 0.0159}], span_lengths_m=[40],
            gaps_m=[3], current_velocities_ms=[0], water_depth_m=1)
    case, spec = _spec(gap=3.0)
    case["environment"]["water_depth_m"] = 1.0
    spec["environment"]["water"]["depth"] = 1.0
    with pytest.raises(ValueError, match="submerged"):
        span_cases.to_modular_spec(case, bridge=BRIDGE)
    with pytest.raises(ValueError, match="submerged"):
        span_cases.predicted_statics(spec)


def test_crown_at_surface_is_fully_submerged():
    case, _ = _spec()
    case["environment"]["water_depth_m"] = 0.5 + OD
    spec = span_cases.to_modular_spec(case, bridge=BRIDGE)
    # At the crown boundary the centreline pressure head is one radius.
    term = 0.4 * 1025 * G * (OD / 2) * math.pi * OD**2 / 4
    assert span_cases.predicted_statics(spec)["pressure_poisson_term_n"] == pytest.approx(term)


@pytest.mark.parametrize("nu", [0.51, -0.01, math.nan, math.inf])
def test_poisson_ratio_matches_riser_schema(nu):
    case, spec = _spec()
    with pytest.raises(ValueError, match="poisson_ratio"):
        span_cases.to_modular_spec(case, bridge=dict(BRIDGE, poisson_ratio=nu))
    spec["riser"]["line_types"][0]["poisson_ratio"] = nu
    with pytest.raises(ValueError, match="poisson_ratio"):
        span_cases.predicted_statics(spec)


def test_pressure_alone_offsets_case_force_only_before_sag():
    _, spec = _spec(force=0.0)
    out = span_cases.predicted_statics(spec)
    assert out["axial_force_n"] == pytest.approx(410_415.97, abs=0.01)
    assert out["effective_tension_n"] == pytest.approx(443_326.27, abs=0.01)
    assert any("before sag" in gap and "external-pressure" in gap
               for gap in span_cases.MODULAR_BRIDGE_GAPS)
    assert "EA eps = EA (L / L0 - 1)" in span_cases.predicted_statics.__doc__
