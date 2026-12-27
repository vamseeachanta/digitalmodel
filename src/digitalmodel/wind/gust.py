"""Along-wind gust response factors of EN 1991-1-4 and ASCE 7-02.

* :func:`en1991_cscd` structural factor ``cs cd``: Expression (6.1) with
  Annex B (Procedure 1). It multiplies the peak velocity pressure.
* :func:`asce7_flexible_gust_factor` ``Gf``: 6.5.8.2, Eqs. 6-5 to 6-14. It
  multiplies the 3 s gust velocity pressure.

Both are quasi-static factors for the fundamental along-wind mode. The
exposure constants (ASCE Table 6-2) and the Annex B constants come from the
register. The fixed numbers inside the printed equations (ASCE 7-02 Eqs. 6-5
to 6-14: 33 ft, 0.63, 7.47, 10.3, 4.6, 15.4, 0.53, 0.47, 3600 s, 0.577, 0.925,
1.7 and g_Q = g_v = 3.4 of 6.5.8.2; EN (B.4): 0.6) are written in the code
next to the equation that prints them. The ASCE set is checked against the
printed example of Table C6-5 (tests/wind/test_wind_benchmarks.py). Units: SI.
"""

from __future__ import annotations

import math
from dataclasses import dataclass

from digitalmodel.wind.coefficients import FT, EN1991Profile
from digitalmodel.wind.sources import Register, positive_number


def _positive(**values: float) -> None:
    for name, value in values.items():
        positive_number(value, name)


def _admittance(eta: float) -> float:
    """1/eta - (1 - exp(-2 eta)) / (2 eta^2); EN (B.7), (B.8) and ASCE Eq. 6-13."""
    if eta < 1e-9:
        return 1.0
    return 1.0 / eta - (1.0 - math.exp(-2.0 * eta)) / (2.0 * eta * eta)


@dataclass(frozen=True)
class CsCd:
    value: float
    background: float  #: B^2
    resonance: float  #: R^2
    peak_factor: float
    turbulence_intensity: float
    size_factor: float  #: ``cs``, Expression (6.2); ``cd = value / cs`` is Expression (6.3)

    @property
    def dynamic_factor(self) -> float:
        """``cd``, Expression (6.3)."""
        return self.value / self.size_factor


def en1991_cscd(register: Register, profile: EN1991Profile, *, basic_speed: float, height: float,
                width: float, natural_frequency: float, log_decrement: float) -> CsCd:
    """``cs cd`` of a vertical structure; ``log_decrement`` is the total (F.15)."""
    _positive(basic_speed=basic_speed, height=height, width=width,
              natural_frequency=natural_frequency, log_decrement=log_decrement)
    c = register["gust.en1991.annex_b"].require()
    peak = register["gust.en1991.peak"].require()
    zs = max(c["zs_over_h"] * height, profile.z_min)
    vm = basic_speed * profile.roughness_factor(zs)
    iv = profile.turbulence_intensity(zs)
    length = c["L_t"] * (zs / c["z_t"]) ** (c["alpha0"] + c["alpha1"] * math.log(profile.z0))
    b2 = 1.0 / (1.0 + c["b_coef"] * ((width + height) / length) ** c["b_exp"])
    fl = natural_frequency * length / vm
    sl = c["s_num"] * fl / (1.0 + c["s_den"] * fl) ** (5.0 / 3.0)
    rh = _admittance(c["adm"] * height / length * fl)
    rb = _admittance(c["adm"] * width / length * fl)
    r2 = math.pi**2 / (2.0 * log_decrement) * sl * rh * rb
    nu = max(natural_frequency * math.sqrt(r2 / (b2 + r2)), c["nu_min"])
    root = math.sqrt(2.0 * math.log(nu * c["T"]))
    kp = max(root + 0.6 / root, c["kp_min"])  # EN (B.4)
    value = (1.0 + 2.0 * kp * iv * math.sqrt(b2 + r2)) / (1.0 + peak * iv)
    cs = (1.0 + peak * iv * math.sqrt(b2)) / (1.0 + peak * iv)
    return CsCd(value, b2, r2, kp, iv, cs)


def en1991_aerodynamic_decrement(*, cf: float, rho: float, width: float, mean_speed: float,
                                 natural_frequency: float, mass_per_length: float) -> float:
    """Along-wind aerodynamic damping ``delta_a`` (Expression F.18)."""
    _positive(cf=cf, rho=rho, width=width, natural_frequency=natural_frequency,
              mass_per_length=mass_per_length)
    if not math.isfinite(mean_speed) or mean_speed < 0:
        raise ValueError(f"mean_speed must be finite and >= 0, got {mean_speed}")
    return cf * rho * width * mean_speed / (2.0 * natural_frequency * mass_per_length)


@dataclass(frozen=True)
class GustFactor:
    value: float
    background: float  #: Q^2
    resonance: float  #: R^2
    mean_hourly_speed: float
    turbulence_intensity: float
    quasi_static: float  #: Eq. 6-8 with R = 0: the background (gust) part of ``Gf``

    @property
    def dynamic_factor(self) -> float:
        """``Gf`` over its value with R = 0: the resonant amplification."""
        return self.value / self.quasi_static


def asce7_flexible_gust_factor(*, gust_speed: float, height: float, width: float, depth: float,
                               natural_frequency: float, damping_ratio: float,
                               exposure: dict) -> GustFactor:
    """``Gf`` (Eq. 6-8). ``gust_speed`` is the 3 s basic speed at 10 m.

    ``exposure`` holds alpha_bar, b_bar, c, l_ft, eps_bar and z_min_ft (Table 6-2).
    """
    _positive(gust_speed=gust_speed, height=height, width=width, depth=depth,
              natural_frequency=natural_frequency, damping_ratio=damping_ratio)
    _positive(**{f"exposure.{key}": exposure[key]
                 for key in ("alpha_bar", "b_bar", "c", "l_ft", "eps_bar", "z_min_ft")})
    # Constants below are those printed in ASCE 7-02 6.5.8.2, Eqs. 6-5 to 6-14.
    ft33 = 33.0 * FT
    z = max(0.6 * height, exposure["z_min_ft"] * FT)
    iz = exposure["c"] * (ft33 / z) ** (1.0 / 6.0)
    lz = exposure["l_ft"] * FT * (z / ft33) ** exposure["eps_bar"]
    q2 = 1.0 / (1.0 + 0.63 * ((width + height) / lz) ** 0.63)
    vz = exposure["b_bar"] * (z / ft33) ** exposure["alpha_bar"] * gust_speed
    n1 = natural_frequency
    nn = n1 * lz / vz
    rn = 7.47 * nn / (1.0 + 10.3 * nn) ** (5.0 / 3.0)
    rh = _admittance(4.6 * n1 * height / vz)
    rb = _admittance(4.6 * n1 * width / vz)
    rl = _admittance(15.4 * n1 * depth / vz)
    r2 = rn * rh * rb * (0.53 + 0.47 * rl) / damping_ratio
    gq = gv = 3.4
    root = math.sqrt(2.0 * math.log(3600.0 * n1))
    gr = root + 0.577 / root
    value = 0.925 * (1.0 + 1.7 * iz * math.sqrt(gq**2 * q2 + gr**2 * r2)) / (1.0 + 1.7 * gv * iz)
    background = 0.925 * (1.0 + 1.7 * iz * gq * math.sqrt(q2)) / (1.0 + 1.7 * gv * iz)
    return GustFactor(value, q2, r2, vz, iz, background)
