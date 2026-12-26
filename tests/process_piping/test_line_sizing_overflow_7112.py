"""evaluate_line and size_line refuse an overflowing result with ValueError (#7112, F13).

Finite inputs whose results overflow a float returned an infinite or NaN
pressure drop (or erosional velocity, or outlet velocity) and judged the
velocity check on it. Each is now refused; a non-finite result is never
returned.
"""

import math

import pytest

from digitalmodel.process_piping.line_sizing import Flow, evaluate_line, size_line

# Synthetic water line of the module report, revision C (H8); not plant values.
WATER = dict(phase="liquid", flow_m3_s=0.02, density_kg_m3=998.0, viscosity_pa_s=1.0e-3,
             length_m=100.0, roughness_m=4.5e-5, fittings_k=2.0, elevation_change_m=5.0)
GAS = dict(phase="gas", flow_m3_s=0.05, density_kg_m3=50.0, viscosity_pa_s=1.2e-5,
           length_m=1000.0, roughness_m=4.5e-5, inlet_pressure_pa_abs=5e6)
TWO_PHASE = dict(phase="two_phase", flow_m3_s=0.05, density_kg_m3=100.0, viscosity_pa_s=None,
                 length_m=100.0, roughness_m=4.5e-5, erosional_c_us=100.0,
                 erosional_c_basis="synthetic report input C = 100")
LIMIT = 3.048  # 10 ft/s x 0.3048 m/ft, the general-water bound of H8.


def test_report_water_line_unchanged():
    # H8: V = 4Q / (pi D^2) with NPS 4 Sch 40 bore 0.10226 m (B36.10M 4.026 in).
    r = evaluate_line(Flow(**WATER), nps=4.0, schedule="40", velocity_limit_m_s=LIMIT)
    d = (4.500 - 2 * 0.237) * 0.0254
    assert r.velocity_m_s == pytest.approx(4 * 0.02 / (math.pi * d * d), rel=1e-12)
    assert math.isfinite(r.pressure_drop_pa)


@pytest.mark.parametrize("change", [
    # F13: f L / D overflows: an infinite pressure drop.
    {"length_m": 1e308},
    # F13: K overflows the velocity-head product: an infinite pressure drop.
    {"fittings_k": 1e308},
    # F13: rho g dz overflows: an infinite pressure drop.
    {"elevation_change_m": 1e308},
    # F13: 64/Re overflows while V^2 underflows to zero: inf x 0 gave a NaN pressure drop.
    {"flow_m3_s": 1e-308},
])
def test_liquid_overflow_is_refused(change):
    with pytest.raises(ValueError, match="overflow"):
        evaluate_line(Flow(**{**WATER, **change}), nps=4.0, schedule="40",
                      velocity_limit_m_s=LIMIT)


def test_gas_overflow_is_refused():
    # F13: p1 / rho overflows for rho = 1e-308 kg/m3: a NaN outlet velocity and drop.
    with pytest.raises(ValueError, match="overflow"):
        evaluate_line(Flow(**{**GAS, "density_kg_m3": 1e-308}), nps=4.0, schedule="40",
                      velocity_limit_m_s=60.0)


def test_two_phase_erosional_overflow_is_refused():
    # F13: 0.3048 C / sqrt(rho / 16.018) overflows for C = 1e308: an infinite Ve.
    with pytest.raises(ValueError, match="overflow"):
        evaluate_line(Flow(**{**TWO_PHASE, "erosional_c_us": 1e308, "density_kg_m3": 1e-2}),
                      nps=4.0, schedule="40", velocity_limit_m_s=20.0)


def test_size_line_never_selects_an_overflowing_candidate():
    # F13: size_line returned NPS 3 with an infinite pressure drop for L = 1e308 m.
    with pytest.raises(ValueError, match="no candidate"):
        size_line(Flow(**{**WATER, "length_m": 1e308}), velocity_limit_m_s=LIMIT,
                  candidate_nps=(3.0, 4.0))
