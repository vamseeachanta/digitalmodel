"""1-D thermal network for a Project Natick Phase 2 class subsea data center vessel.

Published inputs (Microsoft Project Natick facts and press material, 2018 to 2020):
12.2 m long, 2.8 m diameter steel vessel; 12 racks, 864 servers, 240 kW at
full capacity; one atmosphere of dry nitrogen; seawater piped through
radiators on the back of each rack and returned to the sea; 35.7 m depth;
cold aisle 12 C reported at deployment (June 2018).

Assumed inputs (not public): server air rise, rack heat exchanger
effectiveness, seawater flow, hull wall thickness, end-cap shape, internal
hull-side convection coefficient and near-bed current.

Network (steady state):

    servers --Q--> nitrogen loop --Q_hx--> rack HX --> seawater (discharged)
                                  \\--Q_hull--> hull wall --> sea (external convection)

    T_hot  = T_ca + Q / C_gas                       (server air rise)
    Q_hx   = eps * C_min * (T_hot - T_sw)           (rack HX, effectiveness model)
    Q_hull = UA_hull * ((T_ca + T_hot)/2 - T_sw)    (internal gas to sea through hull)
    Q      = Q_hx + Q_hull                          -> solve for T_ca
"""

from __future__ import annotations

import math
from dataclasses import dataclass

# seawater about 10 C, 35 g/kg
SW = {"rho": 1027.0, "cp": 3990.0, "mu": 1.39e-3, "k": 0.58}
CP_N2 = 1040.0


def _positive(name: str, value: float) -> float:
    """Refuse a non-finite or non-positive input instead of returning a NaN or a sign-flipped result."""
    if not (math.isfinite(value) and value > 0):
        raise ValueError(f"{name} must be finite and > 0, got {value!r}")
    return value


def spheroid_cap_area(a: float, b: float) -> float:
    """Surface area of half an oblate spheroid end cap: semi-axis a along the vessel axis, radius b."""
    # #7116: a = 0 raised a math domain error, a < 0 gave a positive area and NaN gave NaN.
    _positive("a (cap semi-axis)", a)
    _positive("b (cap radius)", b)
    if a >= b:
        raise ValueError("oblate cap needs a < b")
    e = math.sqrt(1 - a**2 / b**2)
    full = 2 * math.pi * b**2 * (1 + (1 - e**2) / e * math.atanh(e))
    return full / 2


@dataclass
class Vessel:
    length: float = 12.2
    diameter: float = 2.8
    cap_length: float = 1.0  # assumed: domed end caps 1.0 m deep
    wall_t: float = 0.025  # assumed steel wall thickness
    k_steel: float = 45.0

    @property
    def radius(self) -> float:
        return self.diameter / 2

    @property
    def area(self) -> float:
        # #7116: a vessel shorter than its two caps gave a negative cylinder length and a
        # smaller hull area; negative wall or conductivity entered the hull resistance.
        for name in ("length", "diameter", "cap_length", "wall_t", "k_steel"):
            _positive(name, getattr(self, name))
        if self.length < 2 * self.cap_length:
            raise ValueError(
                f"length must be at least two cap lengths ({2 * self.cap_length!r} m), got {self.length!r}"
            )
        cyl = 2 * math.pi * self.radius * (self.length - 2 * self.cap_length)
        return cyl + 2 * spheroid_cap_area(self.cap_length, self.radius)


def h_external_axial(u: float, length: float, sw: dict = SW) -> float:
    """Mean external h for uniform hull flux, turbulent axial flow, flat-plate analogy.

    Local Nu_x = 0.0308 Re_x^0.8 Pr^(1/3) (uniform heat flux, Incropera Eq. 7.46);
    the length-mean wall excess temperature is dT(L)/1.2, so h_mean = 1.2 h(L).
    """
    # #6299: NaN gave a NaN h; zero length divided by zero; u < 0 gave a complex power.
    if not (math.isfinite(u) and u > 0):
        raise ValueError(f"u must be finite and > 0 m/s, got {u!r}")
    if not (math.isfinite(length) and length > 0):
        raise ValueError(f"length must be finite and > 0 m, got {length!r}")
    nu = sw["mu"] / sw["rho"]
    pr = sw["mu"] * sw["cp"] / sw["k"]
    re = u * length / nu
    h_l = 0.0308 * re**0.8 * pr ** (1 / 3) * sw["k"] / length
    return 1.2 * h_l


@dataclass
class NatickNetwork:
    q_it_w: float = 240e3
    t_sw_c: float = 10.0
    server_rise_k: float = 12.0  # assumed
    hx_effectiveness: float = 0.80  # assumed, air side (C_min)
    sw_rise_k: float = 1.0  # assumed seawater rise across rack HX
    h_internal: float = 3.0  # W/(m2 K), assumed natural convection nitrogen to hull
    current_m_s: float = 0.5  # assumed near-bed current
    vessel: Vessel = None  # type: ignore[assignment]

    def __post_init__(self):
        if self.vessel is None:
            self.vessel = Vessel()

    def _check_inputs(self) -> None:
        # #7116: an effectiveness of 1.5 gave a cold aisle of 5.98 C below a 10 C sea;
        # NaN inputs gave NaN temperatures and zero inputs divided by zero.
        for name in ("q_it_w", "server_rise_k", "sw_rise_k", "h_internal"):
            _positive(name, getattr(self, name))
        e = self.hx_effectiveness
        if not (math.isfinite(e) and 0 < e <= 1):
            raise ValueError(f"hx_effectiveness must be in (0, 1], got {e!r}")
        if not math.isfinite(self.t_sw_c):
            raise ValueError(f"t_sw_c must be finite, got {self.t_sw_c!r}")

    def solve(self) -> dict:
        self._check_inputs()
        v = self.vessel
        c_gas = self.q_it_w / self.server_rise_k
        m_sw = self.q_it_w / (SW["cp"] * self.sw_rise_k)
        c_sw = m_sw * SW["cp"]
        c_min = min(c_gas, c_sw)
        h_o = h_external_axial(self.current_m_s, v.length)
        a = v.area
        r_hull = 1 / (self.h_internal * a) + v.wall_t / (v.k_steel * a) + 1 / (h_o * a)
        ua = 1 / r_hull
        e = self.hx_effectiveness
        q = self.q_it_w
        # Q = e Cmin (x + Q/Cg - Tsw) + UA (x + Q/(2Cg) - Tsw)
        x = (q - e * c_min * (q / c_gas - self.t_sw_c) - ua * (q / (2 * c_gas) - self.t_sw_c)) / (e * c_min + ua)
        t_ca = x
        t_hot = t_ca + q / c_gas
        q_hull = ua * ((t_ca + t_hot) / 2 - self.t_sw_c)
        q_hx = q - q_hull
        t_sw_out = self.t_sw_c + q_hx / c_sw
        q_flux = q_hull / a
        return {
            "inputs": {"q_it_w": q, "t_sw_c": self.t_sw_c, "server_rise_k": self.server_rise_k,
                       "hx_effectiveness": e, "sw_rise_k_design": self.sw_rise_k,
                       "h_internal": self.h_internal, "current_m_s": self.current_m_s,
                       "vessel": {"length": v.length, "diameter": v.diameter, "cap_length": v.cap_length,
                                  "wall_t": v.wall_t, "area_m2": a}},
            "gas_flow_kg_s": c_gas / CP_N2, "seawater_flow_kg_s": m_sw,
            "seawater_flow_m3_min": m_sw / SW["rho"] * 60,
            "h_external": h_o, "ua_hull_w_k": ua,
            "t_cold_aisle_c": t_ca, "t_hot_aisle_c": t_hot,
            "q_hx_w": q_hx, "q_hull_w": q_hull, "hull_share": q_hull / q,
            "t_discharge_c": t_sw_out, "discharge_rise_k": t_sw_out - self.t_sw_c,
            "hull_flux_w_m2": q_flux,
            "hull_outer_rise_k": q_flux / h_o,
            "bounding_all_heat_through_hull": {
                "hull_flux_w_m2": q / a, "hull_outer_rise_k_mean": q / a / h_o},
        }

    def wake_mixed_rise(self, q_w: float, area_m2: float) -> float:
        """Fully mixed temperature rise of a stream tube of ``area_m2`` carrying ``q_w``."""
        return q_w / (SW["rho"] * SW["cp"] * self.current_m_s * area_m2)
