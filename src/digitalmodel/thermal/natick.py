"""1-D thermal network for a Project Natick Phase 2 class subsea data center vessel.

Published inputs (Microsoft Project Natick facts and press material, 2018 to 2020):
12.2 m long, 2.8 m diameter steel vessel; 12 racks, 864 servers, 240 kW electrical power
at full capacity; one atmosphere of dry nitrogen; seawater piped through
radiators on the back of each rack and returned to the sea; 35.7 m depth;
cold aisle 12 C reported at deployment (June 2018; Data Center Knowledge,
13 June 2018, "Why Microsoft Thinks Underwater Data Centers May Cost Less").

The model assumes all 240 kW become server heat. The IT-only load is not
established by the published electrical consumption.
Other assumed inputs include server air rise, rack heat exchanger
effectiveness, seawater flow, hull wall thickness, end-cap shape, internal
hull-side convection coefficient and near-bed current.

Network (steady state):

    servers --Q--> nitrogen loop --Q_hx--> rack HX --> seawater (discharged)
                                  \\--Q_hull--> hull wall --> sea (external convection)

    T_hot  = T_ca + Q / C_gas                       (server air rise)
    Q_hx   = eps * C_min * (T_hot - T_sw)           (rack HX, effectiveness model)
    Q_hull = UA_hull * ((T_ca + T_hot)/2 - T_sw)    (internal gas to sea through hull)
    Q      = Q_hx + Q_hull                          -> solve for T_ca

    T_ca - T_sw = Q (1 - phi) / (eps C_min + UA),  phi = eps C_min / C_gas + UA / (2 C_gas)

Inputs with phi >= 1 are refused: the lumped hull path would then cool the gas
to or below the sea.
"""

from __future__ import annotations

import math
from collections.abc import Mapping
from dataclasses import dataclass

from digitalmodel.common import validate

# seawater about 10 C, 35 g/kg
SW = {"rho": 1027.0, "cp": 3990.0, "mu": 1.39e-3, "k": 0.58}
CP_N2 = 1040.0


def spheroid_cap_area(a: float, b: float) -> float:
    """Surface area of half an oblate spheroid end cap: semi-axis a along the vessel axis, radius b.

    Accepted domain: a and b real, finite, 0 < a < b [m], with a**2 and b**2
    inside the float range. Booleans, NaN, None, complex, date and time values
    and text are refused.
    """
    # #7116: a = 0 raised a math domain error, a < 0 gave a positive area and NaN gave NaN.
    a = validate.positive("a (cap semi-axis)", a)
    b = validate.positive("b (cap radius)", b)
    if a >= b:
        raise ValueError(f"a (cap semi-axis) must be below b (cap radius) for an oblate cap, got a={a!r}, b={b!r}")
    validate.positive("b (cap radius) squared", b * b)
    e = math.sqrt(1 - a**2 / b**2)
    if e == 1.0:
        # a/b below about 1e-8: atanh(1) fails, and atanh(e) = ln((1 + e) b / a) -> ln(2 b / a).
        r = a / b
        rr = r * r
        full = 2 * math.pi * b**2 * (1 + (rr * math.log(2 / r) if rr > 0 else 0.0))
    else:
        full = 2 * math.pi * b**2 * (1 + (1 - e**2) / e * math.atanh(e))
    return validate.positive("cap area", full / 2)


@dataclass
class Vessel:
    """Steel hull: cylinder with two oblate end caps.

    Accepted domain: length, diameter, cap_length, wall_t [m] and k_steel
    [W/(m K)] real, finite and > 0; cap_length < diameter / 2 and
    length >= 2 cap_length. Booleans, NaN, None, complex, date and time
    values and text are refused.
    """

    length: float = 12.2
    diameter: float = 2.8
    cap_length: float = 1.0  # assumed: domed end caps 1.0 m deep
    wall_t: float = 0.025  # assumed steel wall thickness
    k_steel: float = 45.0

    @property
    def radius(self) -> float:
        return self.diameter / 2

    def checked(self) -> dict:
        """The five fields as floats, each refused outside the accepted domain."""
        # #7116: a vessel shorter than its two caps gave a negative cylinder length and a
        # smaller hull area; negative wall or conductivity entered the hull resistance.
        return {name: validate.positive(name, getattr(self, name))
                for name in ("length", "diameter", "cap_length", "wall_t", "k_steel")}

    @property
    def area(self) -> float:
        d = self.checked()
        if d["length"] < 2 * d["cap_length"]:
            raise ValueError(
                f"length must be at least two cap lengths ({2 * d['cap_length']!r} m), got {d['length']!r}"
            )
        radius = d["diameter"] / 2
        cyl = 2 * math.pi * radius * (d["length"] - 2 * d["cap_length"])
        return validate.positive("hull area", cyl + 2 * spheroid_cap_area(d["cap_length"], radius))


def h_external_axial(u: float, length: float, sw: dict = SW) -> float:
    """Mean external h for uniform hull flux, axial flow, flat-plate analogy.

    Below Re_L = 5e5 use the laminar uniform-flux relation. For turbulent flow,
    local Nu_x = 0.0308 Re_x^0.8 Pr^(1/3) (uniform heat flux, Incropera Eq. 7.46);
    the length-mean wall excess temperature is dT(L)/1.2, so h_mean = 1.2 h(L).

    Accepted domain: u [m/s], length [m] and the seawater properties rho, cp,
    mu and k real, finite and > 0, with a finite result. Booleans, NaN, None,
    complex, date and time values and text are refused.
    """
    # #6299: NaN gave a NaN h; zero length divided by zero; u < 0 gave a complex power.
    u = validate.positive("u (current, m/s)", u)
    length = validate.positive("length (m)", length)
    if not isinstance(sw, Mapping):
        raise TypeError(f"sw must be a mapping of seawater properties, got {sw!r}")
    missing = [key for key in ("rho", "cp", "mu", "k") if key not in sw]
    if missing:
        raise ValueError(f"sw lacks seawater properties {missing}")
    p = {key: validate.positive(f"seawater {key}", sw[key]) for key in ("rho", "cp", "mu", "k")}
    nu = p["mu"] / p["rho"]
    pr = p["mu"] * p["cp"] / p["k"]
    re = u * length / nu
    if re < 5e5:
        # Uniform flux, untripped plate. Wall excess scales as sqrt(x),
        # so its mean is 2/3 of the end value (Incropera, ch. 7).
        h_l = 0.453 * math.sqrt(re) * pr ** (1 / 3) * p["k"] / length
        return validate.positive("external h", 1.5 * h_l)
    h_l = 0.0308 * re**0.8 * pr ** (1 / 3) * p["k"] / length
    return validate.positive("external h", 1.2 * h_l)


@dataclass
class NatickNetwork:
    """Steady 1-D network of servers, rack heat exchangers and hull.

    Accepted domain: q_it_w [W], server_rise_k [K], sw_rise_k [K], h_internal
    [W/(m2 K)] and current_m_s [m/s] real, finite and > 0; t_sw_c [C] real and
    finite; hx_effectiveness in (0, 1]; vessel a Vessel (see its domain).
    Inputs whose solution puts the cold aisle at or below the sea, that is
    e C_min / C_gas + UA / (2 C_gas) >= 1, are refused: the lumped hull path then
    over-cools the gas. Booleans, NaN, None, complex, date and time values and
    text are refused.
    """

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

    def _check_inputs(self) -> dict:
        # #7116: an effectiveness of 1.5 gave a cold aisle of 5.98 C below a 10 C sea;
        # NaN inputs gave NaN temperatures and zero inputs divided by zero.
        if not isinstance(self.vessel, Vessel):
            raise TypeError(f"vessel must be a Vessel, got {self.vessel!r}")
        p = {name: validate.positive(name, getattr(self, name))
             for name in ("q_it_w", "server_rise_k", "sw_rise_k", "h_internal", "current_m_s")}
        p["hx_effectiveness"] = validate.in_range(
            "hx_effectiveness", self.hx_effectiveness, 0.0, 1.0, low_inclusive=False)
        p["t_sw_c"] = validate.finite("t_sw_c", self.t_sw_c)
        if p["t_sw_c"] < -273.15:
            raise ValueError("t_sw_c is below absolute zero")
        return p

    def solve(self) -> dict:
        p = self._check_inputs()
        v = self.vessel
        d = v.checked()
        a = v.area
        q = p["q_it_w"]
        t_sw = p["t_sw_c"]
        c_gas = validate.positive("gas heat capacity rate", q / p["server_rise_k"])
        m_sw = validate.positive("seawater flow", q / (SW["cp"] * p["sw_rise_k"]))
        c_sw = validate.positive("seawater heat capacity rate", m_sw * SW["cp"])
        c_min = min(c_gas, c_sw)
        h_o = h_external_axial(p["current_m_s"], d["length"])
        r_hull = 1 / (p["h_internal"] * a) + d["wall_t"] / (d["k_steel"] * a) + 1 / (h_o * a)
        ua = validate.positive("hull UA", 1 / r_hull)
        e = p["hx_effectiveness"]
        # #7228 follow-up: T_ca - T_sw = Q (1 - phi) / (e C_min + UA). With phi >= 1 the
        # cold aisle sat at or below the sea (e = 1.0 gave 9.903 C, a 5 kW load 8.539 C,
        # h_internal = 100 gave 9.695 C, all with a 10 C sea).
        phi = e * c_min / c_gas + ua / (2 * c_gas)
        if not phi < 1:
            raise ValueError(
                f"hx_effectiveness, q_it_w, h_internal: e C_min/C_gas + UA/(2 C_gas) = {phi!r} >= 1, so the "
                "lumped hull path over-cools the gas and the cold aisle would sit at or below the sea")
        # Q = e Cmin (x + Q/Cg - Tsw) + UA (x + Q/(2Cg) - Tsw)
        x = (q - e * c_min * (q / c_gas - t_sw) - ua * (q / (2 * c_gas) - t_sw)) / (e * c_min + ua)
        t_ca = validate.finite("t_cold_aisle_c", x)
        if not t_ca > t_sw:
            raise ValueError(
                f"t_cold_aisle_c = {t_ca!r} C is not above t_sw_c = {t_sw!r} C: the lumped hull path "
                "over-cools the gas")
        t_hot = validate.finite("t_hot_aisle_c", t_ca + q / c_gas)
        q_hull = ua * ((t_ca + t_hot) / 2 - t_sw)
        q_hx = q - q_hull
        t_sw_out = t_sw + q_hx / c_sw
        q_flux = q_hull / a
        return {
            "inputs": {"q_it_w": q, "t_sw_c": t_sw, "server_rise_k": p["server_rise_k"],
                       "hx_effectiveness": e, "sw_rise_k_design": p["sw_rise_k"],
                       "h_internal": p["h_internal"], "current_m_s": p["current_m_s"],
                       "vessel": {"length": d["length"], "diameter": d["diameter"],
                                  "cap_length": d["cap_length"], "wall_t": d["wall_t"], "area_m2": a}},
            "gas_flow_kg_s": c_gas / CP_N2, "seawater_flow_kg_s": m_sw,
            "seawater_flow_m3_min": m_sw / SW["rho"] * 60,
            "h_external": h_o, "ua_hull_w_k": ua,
            "t_cold_aisle_c": t_ca, "t_hot_aisle_c": t_hot,
            "q_hx_w": q_hx, "q_hull_w": q_hull, "hull_share": q_hull / q,
            "t_discharge_c": t_sw_out, "discharge_rise_k": t_sw_out - t_sw,
            "hull_flux_w_m2": q_flux,
            "hull_outer_rise_k": q_flux / h_o,
            "bounding_all_heat_through_hull": {
                "hull_flux_w_m2": q / a, "hull_outer_rise_k_mean": q / a / h_o},
        }

    def wake_mixed_rise(self, q_w: float, area_m2: float) -> float:
        """Fully mixed temperature rise of a stream tube of ``area_m2`` carrying ``q_w``."""
        speed = validate.positive("current_m_s", self.current_m_s)
        area = validate.positive("area_m2", area_m2)
        return validate.finite("q_w", q_w) / (SW["rho"] * SW["cp"] * speed * area)
