"""Thermal resistance network for a bare-die GPU under a straight-fin cold plate.

Series network from the die active face to the coolant inlet:

    R_die (1-D conduction) + R_tim + R_base,1D + R_spread + R_conv + R_caloric/2

* Laminar rectangular-channel friction and Nusselt numbers: Shah and London,
  "Laminar Flow Forced Convection in Ducts" (1978), polynomial fits in the
  aspect ratio alpha = w/h; apparent-friction entrance term K(inf).
* Thermal entrance: Hausen mean Nusselt correction with Graetz number.
* Fin efficiency tanh(mH)/(mH), adiabatic fin tip (the lid).
* Spreading resistance: Lee, Song, Au and Moran, "Constriction/spreading
  resistance model for electronics packaging", ASME/JSME Thermal Engineering
  Conference (1995), circular equivalents of the source and plate.
"""

from __future__ import annotations

import math
from dataclasses import dataclass, field

MM = 1e-3


def _number(name: str, value: object, *, positive: bool | None = True) -> float:
    """Finite real number (not a boolean or text): > 0 if ``positive``, >= 0 if False, any sign if None."""
    if isinstance(value, bool) or not isinstance(value, (int, float)):
        raise ValueError(f"{name} must be a real number, not {type(value).__name__}")
    try:
        x = float(value)
    except OverflowError as exc:
        raise ValueError(f"{name} is too large for a float") from exc
    if not math.isfinite(x):
        raise ValueError(f"{name} must be finite, got {value!r}")
    if positive and x <= 0.0:
        raise ValueError(f"{name} must be > 0, got {value!r}")
    if positive is False and x < 0.0:
        raise ValueError(f"{name} must be >= 0, got {value!r}")
    return x


def _aspect(alpha: object) -> float:
    """Aspect ratio folded to (0, 1]: the fits are symmetric in w/h and h/w."""
    a = _number("alpha", alpha)
    return min(a, 1.0 / a)


def fre_rect(alpha: float) -> float:
    """Fanning f*Re for fully developed laminar flow in a rectangular duct (alpha <= 1)."""
    a = _aspect(alpha)
    return 24.0 * (1 - 1.3553 * a + 1.9467 * a**2 - 1.7012 * a**3 + 0.9564 * a**4 - 0.2537 * a**5)


def k_inf_rect(alpha: float) -> float:
    """Incremental pressure drop number K(inf) for hydrodynamic entry (Shah and London)."""
    a = _aspect(alpha)
    return 0.6796 + 1.2197 * a + 3.3089 * a**2 - 9.5921 * a**3 + 8.9089 * a**4 - 2.9959 * a**5


def nu_h1_rect(alpha: float) -> float:
    """Fully developed Nusselt number, H1 boundary condition, four walls heated."""
    a = _aspect(alpha)
    return 8.235 * (1 - 2.0421 * a + 3.0853 * a**2 - 2.4765 * a**3 + 1.0578 * a**4 - 0.1861 * a**5)


def spreading_resistance(a: float, b: float, t: float, k: float, h: float) -> tuple[float, float]:
    """(R_spread_avg, R_spread_max) for a central circular source radius a on a plate radius b.

    Raises:
        ValueError: a non-positive or non-finite input, or a source radius above the plate radius.
    """
    a, b, t, k, h = (_number(n, v) for n, v in
                     (("source radius a", a), ("plate radius b", b), ("thickness t", t),
                      ("conductivity k", k), ("film coefficient h", h)))
    if a > b:
        raise ValueError(f"source radius a = {a!r} exceeds plate radius b = {b!r}")
    eps, tau, bi = a / b, t / b, h * b / k
    lam = math.pi + 1.0 / (math.sqrt(math.pi) * eps)
    th = math.tanh(lam * tau)
    phi = (th + lam / bi) / (1 + lam / bi * th)
    psi_avg = 0.5 * (1 - eps) ** 1.5 * phi
    # Lee et al. give psi_max = eps tau / sqrt(pi) + (1 - eps) Phi / sqrt(pi); the first term is the
    # 1-D plate resistance, kept separately here, so only the spreading part is returned.
    psi_max = (1 - eps) * phi / math.sqrt(math.pi)
    denom = math.sqrt(math.pi) * k * a
    return psi_avg / denom, psi_max / denom


@dataclass
class ColdPlate:
    power_w: float = 700.0
    flow_lpm: float = 1.5
    t_in_c: float = 30.0
    die_l: float = 26 * MM  # along the flow
    die_w: float = 31 * MM
    die_t: float = 0.75 * MM
    tim_t: float = 0.10 * MM
    base_t: float = 2.0 * MM
    fin_h: float = 3.0 * MM
    channel_w: float = 0.6 * MM
    fin_t: float = 0.4 * MM
    n_channels: int = 40
    plate_l: float = 50 * MM
    k_si: float = 130.0
    k_tim: float = 5.0
    k_cu: float = 390.0
    water: dict = field(default_factory=lambda: {"rho": 995.0, "cp": 4178.0, "mu": 7.5e-4, "k": 0.62})

    def _check(self) -> None:
        """Refuse inputs that gave complex, negative or non-finite results (F12, #7116)."""
        _number("power_w", self.power_w, positive=False)
        _number("t_in_c", self.t_in_c, positive=None)
        for name in ("flow_lpm", "die_l", "die_w", "die_t", "tim_t", "base_t", "fin_h", "channel_w",
                     "fin_t", "plate_l", "k_si", "k_tim", "k_cu"):
            _number(name, getattr(self, name))
        if isinstance(self.n_channels, bool) or not isinstance(self.n_channels, int) or self.n_channels < 1:
            raise ValueError(f"n_channels must be a positive integer, got {self.n_channels!r}")
        if not isinstance(self.water, dict) or set(self.water) != {"rho", "cp", "mu", "k"}:
            raise ValueError("water must give exactly rho, cp, mu and k")
        for key, value in self.water.items():
            _number(f"water[{key!r}]", value)
        if self.die_l > self.plate_l or self.die_w > self.plate_w:
            raise ValueError("the die must fit within the plate footprint")

    @property
    def pitch(self) -> float:
        return self.channel_w + self.fin_t

    @property
    def plate_w(self) -> float:
        return self.n_channels * self.pitch

    @property
    def m_dot(self) -> float:
        return self.flow_lpm / 60000.0 * self.water["rho"]

    def network(self) -> dict:
        self._check()
        w = self.water
        q = self.power_w
        a_die = self.die_l * self.die_w
        a_plate = self.plate_l * self.plate_w
        alpha = self.channel_w / self.fin_h
        a_ch = self.channel_w * self.fin_h
        dh = 4 * a_ch / (2 * (self.channel_w + self.fin_h))
        v = self.m_dot / w["rho"] / (self.n_channels * a_ch)
        re = w["rho"] * v * dh / w["mu"]
        if re >= 2300:
            raise ValueError("laminar channel correlations require Reynolds number below 2300")
        pr = w["mu"] * w["cp"] / w["k"]
        fre = fre_rect(alpha)
        dp_fd = 4 * fre / re * self.plate_l / dh * 0.5 * w["rho"] * v**2
        dp_dev = dp_fd + k_inf_rect(alpha) * 0.5 * w["rho"] * v**2
        nu_fd = nu_h1_rect(alpha)
        gz = dh * re * pr / self.plate_l
        nu_m = nu_fd + 0.0668 * gz / (1 + 0.04 * gz ** (2 / 3))
        h = nu_m * w["k"] / dh
        mfin = math.sqrt(2 * h / (self.k_cu * self.fin_t))
        eta = math.tanh(mfin * self.fin_h) / (mfin * self.fin_h)
        h_eff = h * (2 * self.fin_h * eta + self.channel_w) / self.pitch
        r_die = self.die_t / (self.k_si * a_die)
        r_tim = self.tim_t / (self.k_tim * a_die)
        r_1d = self.base_t / (self.k_cu * a_plate)
        r_sp, r_sp_max = spreading_resistance(math.sqrt(a_die / math.pi), math.sqrt(a_plate / math.pi),
                                              self.base_t, self.k_cu, h_eff)
        r_conv = 1 / (h_eff * a_plate)
        r_cal = 1 / (self.m_dot * w["cp"])
        r_case = r_tim + r_1d + r_sp + r_conv + 0.5 * r_cal  # die top (case) to inlet
        r_j = r_die + r_case
        t_case = self.t_in_c + q * r_case
        t_j = self.t_in_c + q * r_j
        t_j_max = t_j + q * (r_sp_max - r_sp)
        for name, value in (("t_junction_max_c", t_j_max), ("dp_pa", dp_dev)):
            if not math.isfinite(value):
                raise ValueError(f"{name} is not finite for these inputs")
        return {
            "inputs": {"power_w": q, "flow_lpm": self.flow_lpm, "t_in_c": self.t_in_c,
                       "die_mm": [self.die_l / MM, self.die_w / MM, self.die_t / MM],
                       "tim_mm": self.tim_t / MM, "base_mm": self.base_t / MM, "fin_h_mm": self.fin_h / MM,
                       "channel_w_mm": self.channel_w / MM, "fin_t_mm": self.fin_t / MM,
                       "n_channels": self.n_channels, "plate_mm": [self.plate_l / MM, self.plate_w / MM],
                       "k_si": self.k_si, "k_tim": self.k_tim, "k_cu": self.k_cu, "water": w},
            "flow": {"dh_mm": dh / MM, "v_m_s": v, "re": re, "pr": pr, "fRe": fre, "graetz": gz,
                     "dp_fully_developed_pa": dp_fd, "dp_with_entry_pa": dp_dev},
            "heat": {"nu_fd_h1": nu_fd, "nu_mean_hausen": nu_m, "h_w_m2k": h, "fin_eff": eta,
                     "h_eff_footprint_w_m2k": h_eff},
            "resistance_k_w": {"die": r_die, "tim": r_tim, "base_1d": r_1d, "spreading_avg": r_sp,
                               "spreading_max": r_sp_max, "convection": r_conv, "caloric_half": 0.5 * r_cal,
                               "case_to_inlet": r_case, "junction_to_inlet": r_j},
            "summary": {"t_case_avg_c": t_case, "t_junction_avg_c": t_j, "t_junction_max_c": t_j_max,
                        "t_out_c": self.t_in_c + q * r_cal, "dp_pa": dp_dev,
                        "r_ja_k_w": r_j, "r_ca_k_w": r_case},
        }

    def as_dict(self) -> dict:
        return self.network()
