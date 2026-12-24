# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Linear transfer function of one damped soil layer on damped elastic rock.

Derivation (vertically incident harmonic SH waves, time factor exp(i*w*t)):
z is depth from the free surface, h the layer thickness. The complex shear
modulus G*=G*(1+2i*xi) gives the complex speed v*=vs*sqrt(1+2i*xi) and
wavenumber k*=w/v*. A traction-free surface gives soil motion
u(z)=2A*cos(k*z). Continuity of displacement and shear stress at z=h gives
the upgoing rock wave A_r=A*(cos(k*h)+i*alpha*sin(k*h)), with the complex
impedance ratio alpha=rho_s*v*_s/(rho_r*v*_r). Rock outcrop motion is 2*A_r,
so the surface/outcrop transfer function is

    F = 1 / (cos(k*h) + i*alpha*sin(k*h))
      = 2*exp(-i*k*h) / ((1+alpha) + (1-alpha)*exp(-2i*k*h)).

The second form is evaluated: Im(k*h) <= 0, so both exponentials have modulus
at most 1, and Re(alpha) > 0 makes |1-alpha| < |1+alpha|, so the denominator
never vanishes and a damped layer does not overflow at high frequency.
Checks: F(0)=1; alpha=1 without damping gives the delay exp(-i*k*h); a
rigid base (alpha -> 0) gives 1/cos(k*h), as in elastic_layer.py.

This is the linear step of a SHAKE-type analysis only. Strain-compatible
(equivalent-linear) iteration, several layers and record propagation are
not done here (#1185).
"""

from __future__ import annotations

import numpy as np

from digitalmodel.common.validate import in_range, non_negative_values, positive


def layer_on_rock_transfer(
    frequency_hz: object,
    *,
    thickness_m: float,
    soil_shear_wave_speed_m_s: float,
    soil_damping_ratio: float,
    soil_density_kg_m3: float,
    rock_shear_wave_speed_m_s: float,
    rock_damping_ratio: float,
    rock_density_kg_m3: float,
) -> np.ndarray:
    """Return the complex surface/rock-outcrop transfer function F(f).

    Args:
        frequency_hz: Finite nonnegative frequencies in Hz, any shape.
        thickness_m: Finite positive layer thickness, in m.
        soil_shear_wave_speed_m_s, rock_shear_wave_speed_m_s: Finite positive
            shear-wave speeds, in m/s.
        soil_damping_ratio, rock_damping_ratio: Hysteretic damping ratios in
            [0, 1), dimensionless.
        soil_density_kg_m3, rock_density_kg_m3: Finite positive mass
            densities, in kg/m3.

    Returns:
        Complex array of the frequency array's shape. ``abs`` gives the
        amplification; the same ratio holds for displacement, velocity and
        acceleration.

    Raises:
        ValueError: A frequency is not a finite nonnegative real number, a
            scalar is out of its domain, or the phase overflows.
        TypeError: A scalar is not a real number (booleans included).
    """
    frequency = non_negative_values("frequency_hz", frequency_hz)
    thickness = positive("thickness_m", thickness_m)
    vs_soil = positive("soil_shear_wave_speed_m_s", soil_shear_wave_speed_m_s)
    rho_soil = positive("soil_density_kg_m3", soil_density_kg_m3)
    vs_rock = positive("rock_shear_wave_speed_m_s", rock_shear_wave_speed_m_s)
    rho_rock = positive("rock_density_kg_m3", rock_density_kg_m3)
    xi_soil = in_range("soil_damping_ratio", soil_damping_ratio, 0.0, 1.0, high_inclusive=False)
    xi_rock = in_range("rock_damping_ratio", rock_damping_ratio, 0.0, 1.0, high_inclusive=False)

    v_soil = vs_soil * np.sqrt(1.0 + 2.0j * xi_soil)
    v_rock = vs_rock * np.sqrt(1.0 + 2.0j * xi_rock)
    alpha = (rho_soil * v_soil) / (rho_rock * v_rock)
    with np.errstate(over="ignore", invalid="ignore"):
        kh = (2.0 * np.pi * frequency) * (thickness / v_soil)
        delay = np.exp(-1j * kh)
        result = 2.0 * delay / ((1.0 + alpha) + (1.0 - alpha) * delay * delay)
    if not np.isfinite(result).all():
        raise ValueError("phase 2*pi*f*h/vs exceeds floating-point range")
    return result
