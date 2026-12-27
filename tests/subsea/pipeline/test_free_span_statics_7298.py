"""Closed-form statics of the written free-span spec (#7298).

``span_cases.predicted_statics`` solves the pinned-pinned span of
:func:`span_cases.to_modular_spec` as an extensible beam-column with a sine
series. Comparators are independent: the closed-form hyperbolic (tension) and
trigonometric (compression) solutions of EI v'''' - T v'' = q with
v = v'' = 0 at both ends (each checked by substitution when written) at the
effective tension (see test_free_span_pressure_poisson_7298.py), the
axial strain of the deflected shape by numerical quadrature of
the closed-form slope, and the drag-to-weight ratio of the lateral load.
Pipe sizes, gaps, currents and bridge inputs are synthetic, assumed values.
No OrcaFlex licence is used.
"""

import math

import numpy as np
import pytest

from digitalmodel.subsea.pipeline.free_span import span_cases

G = 9.80665
_TRAPZ = getattr(np, "trapezoid", None) or np.trapz
OD, WT = 0.3239, 0.0159
BRIDGE = {
    "torsional_stiffness_kn_m2": 10.0, "poisson_ratio": 0.3, "drag_coefficient": 1.2,
    "added_mass_coefficient": 1.0, "segment_length_m": 1.0,
    "seabed_normal_stiffness_kn_m_m2": 100.0, "seabed_shear_stiffness_kn_m_m2": 100.0,
    "seabed_lateral_friction": 0.5, "seabed_axial_friction": 0.5,
}
PIPE = {"name": "p12", "od_m": OD, "wt_m": WT}


def _spec(span=40.0, gap=0.5, current=0.0, force=0.0):
    case = span_cases.expand_cases(
        pipes=[PIPE], span_lengths_m=[span], gaps_m=[gap], current_velocities_ms=[current],
        water_depth_m=100.0, effective_axial_force_n=force,
        boundary_condition="pinned-pinned")[0]
    return case, span_cases.to_modular_spec(case, bridge=BRIDGE)


def _props(spec):
    lt = spec["riser"]["line_types"][0]
    return lt["bending_stiffness"] * 1e3, lt["axial_stiffness"] * 1e3


def _closed_form(w, span, ei, force):
    """Midspan deflection, midspan moment and slope v'(x) of the beam-column."""
    if force > 0:
        k = math.sqrt(force / ei)
        sag = w / (force * k**2) * (1 / math.cosh(k * span / 2) - 1) + w * span**2 / (8 * force)
        moment = w / k**2 * (1 - 1 / math.cosh(k * span / 2))

        def slope(x):
            return (w / (force * k) * np.sinh(k * (x - span / 2)) / math.cosh(k * span / 2)
                    + w * (span - 2 * x) / (2 * force))
    else:
        p = -force
        k = math.sqrt(p / ei)
        sag = w / (p * k**2) * (1 / math.cos(k * span / 2) - 1) - w * span**2 / (8 * p)
        moment = w / k**2 * (1 / math.cos(k * span / 2) - 1)

        def slope(x):
            return (-w / (p * k) * np.sin(k * (x - span / 2)) / math.cos(k * span / 2)
                    - w * (span - 2 * x) / (2 * p))
    return sag, moment, slope


@pytest.mark.parametrize("force", [0.0, 2.0e5, -1.0e5])
def test_sag_and_moment_match_the_closed_form_beam_column(force):
    case, spec = _spec(force=force)
    out = span_cases.predicted_statics(spec)
    ei, _ = _props(spec)
    w = span_cases.submerged_weight_n_per_m(case)
    assert out["weight_n_per_m"] == pytest.approx(w, rel=1e-12)
    sag, moment, _ = _closed_form(w, 40.0, ei, out["effective_tension_n"])
    assert out["midspan_sag_m"] == pytest.approx(sag, rel=1e-9)
    assert out["midspan_moment_n_m"] == pytest.approx(moment, rel=1e-6)


@pytest.mark.parametrize("force", [0.0, 2.0e5, -1.0e5])
def test_axial_force_is_the_case_force_plus_the_sag_stretch(force):
    case, spec = _spec(force=force)
    out = span_cases.predicted_statics(spec)
    ei, ea = _props(spec)
    w = out["weight_n_per_m"]
    _, _, slope = _closed_form(w, 40.0, ei, out["effective_tension_n"])
    x = np.linspace(0.0, 40.0, 200001)
    stretch = 0.5 * _TRAPZ(slope(x) ** 2, x)
    length = spec["riser"]["lines"][0]["sections"][0]["length"]
    assert out["axial_force_n"] == pytest.approx(force + ea * stretch / length, rel=1e-8)
    assert out["axial_force_n"] > force


def test_light_line_in_compression_matches_the_trigonometric_closed_form():
    # Near-neutral buoyancy (net 5 N/m, assumed) keeps the sag stretch small, so the
    # case compression of 1.0e5 N (under the 2.336e5 N Euler load) survives the sag.
    case, spec = _spec(force=-1.0e5)
    lt = spec["riser"]["line_types"][0]
    lt["mass_per_length"] = (1025.0 * math.pi / 4 * OD**2 + 5.0 / G) / 1e3
    out = span_cases.predicted_statics(spec)
    assert out["weight_n_per_m"] == pytest.approx(5.0, rel=1e-9)
    assert -1.0e5 < out["axial_force_n"] < 0
    ei, ea = _props(spec)
    sag, moment, slope = _closed_form(5.0, 40.0, ei, out["effective_tension_n"])
    assert out["midspan_sag_m"] == pytest.approx(sag, rel=1e-9)
    assert out["midspan_moment_n_m"] == pytest.approx(moment, rel=1e-6)
    x = np.linspace(0.0, 40.0, 200001)
    stretch = 0.5 * _TRAPZ(slope(x) ** 2, x)
    length = spec["riser"]["lines"][0]["sections"][0]["length"]
    assert out["axial_force_n"] == pytest.approx(-1.0e5 + ea * stretch / length, rel=1e-8)


def test_cross_flow_drag_turns_the_sag_out_of_the_vertical_plane():
    case, spec = _spec(current=0.6)
    out = span_cases.predicted_statics(spec)
    drag = 0.5 * 1025.0 * BRIDGE["drag_coefficient"] * OD * 0.6**2
    assert out["drag_n_per_m"] == pytest.approx(drag, rel=1e-12)
    assert out["sag_lateral_m"] / out["sag_vertical_m"] == pytest.approx(
        drag / out["weight_n_per_m"], rel=1e-12)
    assert math.hypot(out["sag_lateral_m"], out["sag_vertical_m"]) == pytest.approx(
        out["midspan_sag_m"], rel=1e-12)


def test_sag_past_the_gap_is_flagged_as_seabed_contact():
    _, spec = _spec(span=80.0, gap=0.05)
    out = span_cases.predicted_statics(spec)
    assert out["sag_vertical_m"] > 0.05
    assert out["touches_seabed"] is True
    assert out["seabed_clearance_m"] == pytest.approx(0.05 - out["sag_vertical_m"], rel=1e-12)
    _, spec = _spec(span=20.0, gap=0.5)
    assert span_cases.predicted_statics(spec)["touches_seabed"] is False


def test_gaps_are_named():
    _, spec = _spec()
    gaps = " ".join(span_cases.predicted_statics(spec)["gaps"])
    assert "Poisson" in gaps and "small-slope" in gaps


@pytest.mark.parametrize("offset, contact", [(-1e-10, True), (0, True), (1e-10, False)])
def test_first_seabed_contact(offset, contact):
    # 40 m span, gap equal to the vertical deflection at first contact.
    _, spec = _spec(gap=0.2863029146279164 + offset)
    result = span_cases.predicted_statics(spec)
    if offset == 0:
        assert result["seabed_clearance_m"] == 0
    assert result["touches_seabed"] is contact
