"""Force coefficients and code height profiles read from the register.

Each function evaluates one clause. The constants come from
``data/wind_basis_register.yml`` (document, edition and locator per entry), so
no code number is written in this module. Units: SI.
"""

from __future__ import annotations

import math
from bisect import bisect_left
from dataclasses import dataclass
from typing import Any, Mapping, Sequence

from digitalmodel.wind.sources import Register, positive_number

FT = 0.3048  #: metres per foot (definition)


def interpolate(x: float, points: Sequence[Sequence[float]], *, log_x: bool = False) -> float:
    """Linear interpolation, held constant outside the tabulated range."""
    xs = [math.log(p[0]) if log_x else float(p[0]) for p in points]
    ys = [float(p[1]) for p in points]
    x = math.log(x) if log_x else x
    if x <= xs[0]:
        return ys[0]
    if x >= xs[-1]:
        return ys[-1]
    k = bisect_left(xs, x)
    w = (x - xs[k - 1]) / (xs[k] - xs[k - 1])
    return ys[k - 1] + w * (ys[k] - ys[k - 1])


# ----------------------------------------------------------------- profiles


@dataclass(frozen=True)
class EN1991Profile:
    """``vm(z) = kr ln(z/z0) vb`` (EN 1991-1-4 Expressions 4.3 to 4.5), flat terrain."""

    z0: float
    z_min: float
    kr: float
    name: str = "EN 1991-1-4 4.3"

    @classmethod
    def from_register(cls, register: Register, category: str = "II") -> "EN1991Profile":
        z0 = register["profile.en1991.roughness_z0"].require()[category]
        z_min = register["profile.en1991.z_min"].require()[category]
        factor, z0_ii, exponent = register["profile.en1991.kr"].require()
        return cls(z0=z0, z_min=z_min, kr=factor * (z0 / z0_ii) ** exponent)

    def roughness_factor(self, z: float) -> float:
        return self.kr * math.log(max(z, self.z_min) / self.z0)

    def turbulence_intensity(self, z: float) -> float:
        """``Iv = 1 / ln(z/z0)`` (Expression 4.7 with kl = co = 1)."""
        return 1.0 / math.log(max(z, self.z_min) / self.z0)

    def speed(self, u_ref: float, z_ref: float, z: float) -> float:
        if z_ref != 10.0:
            raise ValueError("the basic wind velocity vb is defined at 10 m")
        return u_ref * self.roughness_factor(z)


@dataclass(frozen=True)
class ASCE7Profile:
    """Speed profile ``sqrt(Kz)`` with ``Kz = 2.01 (z/zg)^(2/alpha)`` (ASCE 7-02 Table 6-3)."""

    factor: float
    alpha: float
    zg: float
    z_floor: float
    name: str = "ASCE 7-02 Table 6-3"

    @classmethod
    def from_register(cls, register: Register) -> "ASCE7Profile":
        c = register["profile.asce7.kz_c"].require()
        return cls(factor=c["factor"], alpha=c["alpha"], zg=c["zg_ft"] * FT, z_floor=c["z_floor_ft"] * FT)

    def kz(self, z: float) -> float:
        return self.factor * (max(z, self.z_floor) / self.zg) ** (2.0 / self.alpha)

    def speed(self, u_ref: float, z_ref: float, z: float) -> float:
        if z_ref != 10.0:
            raise ValueError("the basic wind speed V is defined at 33 ft (10 m)")
        return u_ref * math.sqrt(self.kz(z))


# ----------------------------------------------------------------- cylinders


def en1991_cylinder_cf0(register: Register, reynolds: float, k_over_b: float) -> float:
    """``cf,0`` of a circular cylinder without free-end flow (Figure 7.28)."""
    c = register["cylinder.en1991.cf0"].require()
    re6 = reynolds / 1.0e6
    critical = min(c["sub"], c["crit"] / re6 ** c["crit_exp"])
    denominator = 1.0 + c["re"] * math.log10(re6)
    if denominator <= 0.0:
        return critical
    rough = c["base"] + c["rough"] * math.log10(10.0 * max(k_over_b, c["kb_min"])) / denominator
    return max(critical, rough, c["floor"])


def en1991_effective_slenderness(length: float, width: float) -> float:
    """Circular cylinder, Table 7.16 rows 1 to 3: 0.7 l/b from 50 m, l/b below 15 m, at most 70."""
    for name, value in (("length", length), ("width", width)):
        if not math.isfinite(value) or value <= 0:
            raise ValueError(f"{name} must be finite and > 0, got {value}")
    ratio = length / width
    weight = min(max((length - 15.0) / 35.0, 0.0), 1.0)
    return min((1.0 - 0.3 * weight) * ratio, 70.0)


def en1991_end_effect(register: Register, slenderness: float) -> float:
    """``psi_lambda`` for solidity 1.0 (Figure 7.36)."""
    return interpolate(slenderness, register["cylinder.en1991.end_effect"].require(), log_x=True)


def dnv_cylinder_cds(register: Register, k_over_d: float) -> float:
    """Post-critical drag coefficient against relative roughness (DNV-RP-C205 6.7.1.5)."""
    c = register["cylinder.dnv.cds"].require()
    if k_over_d < 1.0e-4:
        return c["smooth"]
    if k_over_d > 1.0e-2:
        return c["rough"]
    return (c["a"] + c["b"] * math.log10(k_over_d)) / c["div"]


def dnv_finite_length(register: Register, length_over_d: float) -> float:
    return interpolate(length_over_d, register["cylinder.dnv.kappa"].require())


# ----------------------------------------------------------------- frames


def solidity_band(solidity: float) -> int:
    """Row of ASCE 7-02 Figure 6-21."""
    if not 0.0 < solidity <= 0.7:
        raise ValueError("Figure 6-21 covers solidity up to 0.7")
    return 0 if solidity < 0.1 else (1 if solidity < 0.3 else 2)


def asce7_lattice_cf(register: Register, solidity: float, *, round_diameter: float | None = None,
                     q: float | None = None) -> float:
    """``Cf`` of a lattice framework member (ASCE 7-02 Figure 6-21)."""
    c = register["loads.asce7.lattice_cf"].require()
    band = solidity_band(solidity)
    if round_diameter is None:
        return c["flat"][band]
    if q is None:
        raise ValueError("a round member needs the velocity pressure q")
    above = round_diameter * math.sqrt(q) > c["d_sqrt_q_limit"]
    return c["round_supercritical" if above else "round_subcritical"][band]


def dnv_frame_ce(register: Register, solidity: float, reynolds: float | None = None) -> float:
    """Effective shape coefficient of a single frame (DNV-RP-C205 Table 5-4)."""
    c = register["frame.dnv.ce"].require()
    if reynolds is None:
        values = c["flat"]
    else:
        reynolds = positive_number(reynolds, "reynolds")
        values = c["round_low" if reynolds < c["re_limit"] else "round_high"]
    return interpolate(solidity, list(zip(c["phi"], values)))


def dnv_shielding(register: Register, spacing_ratio: float, solidity: float, member: str = "flat") -> float:
    """Shielding factor ``eta`` (DNV-RP-C205 Table 5-1), bilinear in alpha and beta.

    ``member`` is ``flat``, ``round_low`` (subcritical) or ``round_high``.
    The "< 1.0" row is used up to spacing ratio 1.0 and the "> 6.0" row from 6.0.
    """
    c = register["frame.dnv.shielding"].require()
    beta = c["a"][member] * solidity
    if beta > c["beta"][-1]:
        raise ValueError("aerodynamic solidity ratio above the range of Table 5-1")
    by_row = [interpolate(beta, list(zip(c["beta"], row))) for row in c["eta"]]
    return interpolate(spacing_ratio, list(zip(c["alpha"], by_row)))


# ----------------------------------------------------------------- ship


def ufc_transverse_drag(register: Register, c: float, hull_area: float, superstructure_area: float,
                        waterline_length: float, superstructure_height: float) -> float:
    """``Cyw`` of a moored ship (UFC 4-159-03 Equation 4-2).

    The equation carries the height profile of the wind, so the speed goes in at 10 m.
    """
    k: Mapping[str, Any] = register["ship.ufc.cyw_form"].require()
    hull_height = hull_area / waterline_length
    sup = (k["half"] * (superstructure_height + hull_height) / k["hr"]) ** k["exponent"]
    hull = (k["half"] * hull_height / k["hr"]) ** k["exponent"]
    total = hull_area + superstructure_area
    return c * (sup * superstructure_area + hull * hull_area) / total
