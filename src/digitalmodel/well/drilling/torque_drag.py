# ABOUTME: Soft-string torque and drag on a surveyed (minimum-curvature) well path (#9329).
# ABOUTME: Method: Johancsik, Friesen and Dawson (1984), JPT 36(6), SPE-11380-PA, element by element from the bit.

"""
Soft-string torque and drag
===========================

Hook load when pulling out (pick-up), running in (slack-off), rotating off
bottom and rotating on bottom, and surface torque, for a drill string, casing
or landing string on a surveyed well path.

Method
------
The soft-string force balance of Johancsik, C.A., Friesen, D.B. and Dawson, R.,
"Torque and Drag in Directional Wells - Prediction and Measurement", Journal of
Petroleum Technology 36(6), June 1984, SPE-11380-PA. The string lies on the
low or high side of the hole along the well path; each element is balanced
from the bit upward:

* normal (wall) force: the lateral part of the buoyed weight plus the
  tension times the change of direction across the element;
* axial: ``F_top = F_bottom + W cos(theta) +/- mu N``, plus for pulling out,
  minus for running in, and no axial friction when rotating;
* torque (rotating): ``M_top = M_bottom + mu N r``.

The normal force is written as a vector sum rather than the paper's
component formula, so the sign of the tension term follows the geometry: the
tension pulls the string toward the centre of curvature and the lateral
weight pulls it toward the low side; in a build these oppose and in a drop
they add. For inclination and azimuth increments dtheta and da in radians,
the small-angle approximation is
``N = sqrt((F da sin(theta))^2 + (F dtheta - W sin(theta))^2)``.
For finite station changes the exact dogleg D satisfies
``cos(D) = cos(theta1) cos(theta2) + sin(theta1) sin(theta2) cos(da)``; it is
evaluated as ``D = 2 atan2(|t2 - t1|, |t2 + t1|)`` from the unit tangents,
which stays accurate for nearly parallel tangents (identical tangents give
D = 0 exactly, so a straight element keeps its full lateral weight).
A weightless element under constant tension has N = F D. Agreement of the
sign with the element convention printed in the paper is not checked here.

Numerics
--------
The path between survey stations is the minimum-curvature arc (the same arc
as ``digitalmodel.well.wellpath.workflow``); tangents inside an interval are
spherical interpolations of the station tangents. Each interval is split at
section boundaries and the casing shoe, then into elements no longer than
``max_element_length_m``. The axial weight of an element is ``w x dTVD`` on
the arc, so the rotating hook load equals the buoyed weight times the TVD
projection exactly. When pulling out or running in, the tension term uses
the element-mean tension, solved by fixed-point iteration (trapezoidal
rule, second order in element length).
In rotation the contact force of each arc element is integrated along the
arc itself. The integral captures contact reversals (the string changing
sides) for either sign of buoyed weight. The in-plane load is
``A + 2 W (n_z cos(phi) - t_z sin(phi))``, with ``A = F_top D - W n_z``,
phi the angle turned from the element top, D the element dogleg, W the
element's buoyed weight and t, n the top tangent and inward normal. It is
split at its zeros and integrated exactly; a constant out-of-plane weight
is added by adaptive Gauss-Legendre quadrature.

Buoyancy is the buoyancy-factor form ``w_b = w_air (1 - rho_mud / rho_steel)``
with the same mud inside and outside the string.

Limits
------
* No string bending stiffness (soft string), so contact forces in tight
  doglegs and through stiff BHA components are not represented.
* No buckling check: a string in compression (slack-off, weight on bit) is
  still treated as lying on the wall; helical or sinusoidal buckling and its
  extra contact force are not modelled.
* No hydraulic (viscous) drag, no pump-off or pressure-area effects, no
  travelling-block or top-drive weight in the hook load.
* Friction factors are caller inputs (calibrated or assumed); no default is
  supplied.
* A survey interval whose dogleg exceeds ``MAX_INTERVAL_DOGLEG_DEG`` (179 deg)
  is rejected: the plane of the minimum-curvature arc is set only by the
  station tangents' departure from antiparallel, so it is undetermined at
  180 deg and ill-conditioned near it. At a 179 deg dogleg, moving one
  tangent by 1 deg perpendicular to the arc plane rotates the plane by
  about 45 deg. An in-plane change to 178 deg leaves the plane unchanged.
  Add intermediate survey stations. The 179 deg limit is a conditioning choice
  of this module, not a value from a standard.

Units: SI. Depth in m, linear weight in N/m, diameters in m, density in
kg/m3; forces returned in kN, torques in kN.m.
"""

from __future__ import annotations

import math
import sys
from dataclasses import dataclass, field
from typing import Any, Mapping, Sequence

import numpy as _np

from digitalmodel.common.validate import (
    finite,
    finite_values,
    in_range,
    non_negative,
    positive,
)

__all__ = [
    "StringSection",
    "SurveyStation",
    "TorqueDragProfile",
    "soft_string_profile",
    "soft_string_torque_drag",
]

MODES = ("pull_out", "run_in", "rotate")

METHOD_REFERENCE = (
    "Johancsik, C.A., Friesen, D.B. and Dawson, R. (1984), Torque and Drag in "
    "Directional Wells - Prediction and Measurement, JPT 36(6), SPE-11380-PA "
    "(soft-string element balance)"
)

MAX_INTERVAL_DOGLEG_DEG = 179.0

LIMITS = (
    "soft string: no bending stiffness",
    "no buckling check: compression is treated as wall contact",
    "no hydraulic drag, no block weight in hook load",
    "friction factors are caller inputs",
    f"survey interval dogleg at most {MAX_INTERVAL_DOGLEG_DEG:g} deg",
)


@dataclass(frozen=True)
class SurveyStation:
    """One survey station: measured depth (m), inclination and azimuth (deg)."""

    measured_depth_m: float
    inclination_deg: float
    azimuth_deg: float


@dataclass(frozen=True)
class StringSection:
    """One string section, listed from the bit upward.

    ``tool_joint_od_m`` is the contact radius source for torque; when absent
    the body OD is used.
    """

    length_m: float
    weight_in_air_n_per_m: float
    od_m: float
    tool_joint_od_m: float | None = None

    @property
    def contact_radius_m(self) -> float:
        od = self.tool_joint_od_m if self.tool_joint_od_m is not None else self.od_m
        return 0.5 * od


@dataclass
class TorqueDragProfile:
    """Axial force (kN, tension positive) and torque (kN.m) from surface to bit."""

    mode: str
    measured_depth_m: list[float] = field(default_factory=list)
    axial_force_kn: list[float] = field(default_factory=list)
    torque_knm: list[float] = field(default_factory=list)

    @property
    def hook_load_kn(self) -> float:
        return self.axial_force_kn[0]

    @property
    def surface_torque_knm(self) -> float:
        return self.torque_knm[0]


# --------------------------------------------------------------------------- #
# Input checks
# --------------------------------------------------------------------------- #


def _station(item: Any, index: int) -> SurveyStation:
    if isinstance(item, SurveyStation):
        raw = (item.measured_depth_m, item.inclination_deg, item.azimuth_deg)
    elif isinstance(item, Mapping):
        try:
            raw = (
                item["measured_depth_m"],
                item["inclination_deg"],
                item["azimuth_deg"],
            )
        except KeyError as exc:
            raise ValueError(f"survey[{index}] is missing {exc.args[0]!r}") from exc
    else:
        try:
            raw = tuple(item)
        except TypeError as exc:
            raise TypeError(
                f"survey[{index}] must be a station, mapping or triple"
            ) from exc
        if len(raw) != 3:
            raise ValueError(f"survey[{index}] must have three values (md, inc, azi)")
    md = finite(f"survey[{index}].measured_depth_m", raw[0])
    inc = finite(f"survey[{index}].inclination_deg", raw[1])
    azi = finite(f"survey[{index}].azimuth_deg", raw[2])
    if not 0.0 <= inc <= 180.0:
        raise ValueError(f"survey[{index}].inclination_deg must be between 0 and 180")
    return SurveyStation(md, inc, azi)


def _survey(survey: Sequence[Any]) -> list[SurveyStation]:
    if isinstance(survey, (str, bytes)) or len(survey) < 2:
        raise ValueError("survey must hold at least two stations")
    stations = [_station(item, i) for i, item in enumerate(survey)]
    if stations[0].measured_depth_m != 0.0:
        raise ValueError("survey must start at measured depth 0 (the string top)")
    for i, (a, b) in enumerate(zip(stations, stations[1:]), start=1):
        if b.measured_depth_m <= a.measured_depth_m:
            raise ValueError(f"survey measured depths must increase (station {i})")
    return stations


def _sections(sections: Sequence[Any]) -> list[StringSection]:
    if isinstance(sections, (str, bytes)) or len(sections) < 1:
        raise ValueError("sections must hold at least one string section")
    out = []
    for i, item in enumerate(sections):
        if isinstance(item, StringSection):
            raw = item
        elif isinstance(item, Mapping):
            raw = StringSection(
                item["length_m"],
                item["weight_in_air_n_per_m"],
                item["od_m"],
                item.get("tool_joint_od_m"),
            )
        else:
            raise TypeError(f"sections[{i}] must be a StringSection or mapping")
        length = positive(f"sections[{i}].length_m", raw.length_m)
        weight = finite(
            f"sections[{i}].weight_in_air_n_per_m", raw.weight_in_air_n_per_m
        )
        if weight < 0.0:
            raise ValueError(f"sections[{i}].weight_in_air_n_per_m must be >= 0")
        od = positive(f"sections[{i}].od_m", raw.od_m)
        tj = raw.tool_joint_od_m
        if tj is not None:
            tj = positive(f"sections[{i}].tool_joint_od_m", tj)
        out.append(StringSection(length, weight, od, tj))
    return out


def _friction(name: str, value: object) -> float:
    mu = finite(name, value)
    if mu < 0.0:
        raise ValueError(f"{name} must be >= 0")
    return mu


# --------------------------------------------------------------------------- #
# Geometry
# --------------------------------------------------------------------------- #


def _tangent(inc_deg: float, azi_deg: float) -> tuple[float, float, float]:
    """Unit tangent (north, east, down)."""
    i = math.radians(inc_deg)
    a = math.radians(azi_deg)
    return (math.sin(i) * math.cos(a), math.sin(i) * math.sin(a), math.cos(i))


def _dot(u, v) -> float:
    return u[0] * v[0] + u[1] * v[1] + u[2] * v[2]


def _angle(u, v) -> float:
    """Angle between unit vectors, ``2 atan2(|v - u|, |v + u|)``.

    Unlike ``acos(u . v)`` this is accurate for nearly parallel vectors:
    identical tangents give exactly 0, where a rounded dot product of
    0.9999999999999999 would give a spurious 1.49e-8 rad.
    """
    d = math.sqrt(sum((v[i] - u[i]) ** 2 for i in range(3)))
    s = math.sqrt(sum((v[i] + u[i]) ** 2 for i in range(3)))
    return 2.0 * math.atan2(d, s)


def _slerp(t1, t2, beta: float, s: float) -> tuple[float, float, float]:
    if beta < 1.0e-12:
        return (
            t1[0] + s * (t2[0] - t1[0]),
            t1[1] + s * (t2[1] - t1[1]),
            t1[2] + s * (t2[2] - t1[2]),
        )
    sb = math.sin(beta)
    a = math.sin((1.0 - s) * beta) / sb
    b = math.sin(s * beta) / sb
    return (a * t1[0] + b * t2[0], a * t1[1] + b * t2[1], a * t1[2] + b * t2[2])


class _Path:
    """Minimum-curvature path through survey stations."""

    def __init__(self, stations: list[SurveyStation]):
        self.md = [s.measured_depth_m for s in stations]
        self.t = [_tangent(s.inclination_deg, s.azimuth_deg) for s in stations]
        self.beta = [_angle(a, b) for a, b in zip(self.t, self.t[1:])]
        limit = math.radians(MAX_INTERVAL_DOGLEG_DEG)
        for k, beta in enumerate(self.beta):
            if beta > limit:
                raise ValueError(
                    f"survey interval {k} to {k + 1} (measured depth "
                    f"{self.md[k]:g} to {self.md[k + 1]:g} m) has a dogleg of "
                    f"{math.degrees(beta):.3f} deg, over the "
                    f"{MAX_INTERVAL_DOGLEG_DEG:g} deg limit: the "
                    "arc plane is ill-conditioned near 180 deg and undetermined at 180 deg, so "
                    "add intermediate survey stations"
                )

    def _interval(self, md: float) -> int:
        for k in range(len(self.md) - 1):
            if md <= self.md[k + 1]:
                return k
        return len(self.md) - 2

    def tangent(self, md: float, k: int | None = None):
        if k is None:
            k = self._interval(md)
        s = (md - self.md[k]) / (self.md[k + 1] - self.md[k])
        return _slerp(self.t[k], self.t[k + 1], self.beta[k], s)

    def delta_tvd(self, ta, tb, length: float) -> float:
        """TVD change along a minimum-curvature arc of the given end tangents."""
        beta = _angle(ta, tb)
        rf = 1.0 if beta < 1.0e-12 else (2.0 / beta) * math.tan(beta / 2.0)
        return 0.5 * length * (ta[2] + tb[2]) * rf


# --------------------------------------------------------------------------- #
# Core balance
# --------------------------------------------------------------------------- #


@dataclass(frozen=True)
class _Element:
    top_md: float
    bottom_md: float
    t_top: tuple[float, float, float]
    t_bottom: tuple[float, float, float]
    w_b: float  # buoyed weight per metre, N/m
    radius: float  # contact radius, m
    mu: float


def _elements(path, sections, bf, shoe_md, mu_cased, mu_open, max_len):
    bit_md = sum(s.length_m for s in sections)
    if bit_md > path.md[-1] * (1.0 + 1.0e-12):
        raise ValueError(
            f"string length {bit_md:.3f} m exceeds the last survey depth {path.md[-1]:.3f} m"
        )
    # section boundaries as measured depths (from the bit upward)
    bounds = []  # (top_md, bottom_md, section)
    bottom = bit_md
    for i, sec in enumerate(sections):
        # The top section ends at the surface: bit_md is the sum of the
        # lengths, but subtracting them one by one can leave a rounding
        # residue (about 5e-15 m for 200 + 0.2157052) that no section covers.
        top = 0.0 if i == len(sections) - 1 else max(0.0, bottom - sec.length_m)
        bounds.append((top, bottom, sec))
        bottom = top
    breaks = {0.0, bit_md}
    breaks.update(m for m in path.md if 0.0 < m < bit_md)
    breaks.update(b[0] for b in bounds if 0.0 < b[0] < bit_md)
    if 0.0 < shoe_md < bit_md:
        breaks.add(shoe_md)
    pts = sorted(breaks)
    elements = []
    for a, b in zip(pts, pts[1:]):
        n = max(1, math.ceil((b - a) / max_len - 1.0e-9))
        mid = 0.5 * (a + b)
        k = path._interval(mid)
        sec = next(s for top, bot, s in bounds if top <= mid <= bot)
        mu = mu_cased if mid <= shoe_md else mu_open
        for j in range(n):
            top = a + (b - a) * j / n
            bot = a + (b - a) * (j + 1) / n
            elements.append(
                _Element(
                    top,
                    bot,
                    path.tangent(top, k),
                    path.tangent(bot, k),
                    sec.weight_in_air_n_per_m * bf,
                    sec.contact_radius_m,
                    mu,
                )
            )
    return elements


def _rotating_normal(ta, tb, delta, weight, f_top, midpoint):
    """Contact force on one rotating arc element, integrated along the arc.

    The path supplies two finite three-component tangents and a dogleg
    in [0, pi) radians. Buoyed weight and top tension are signed finite
    forces in N. The midpoint contact magnitude is finite and non-negative.

    In rotation there is no axial friction, so the tension along the arc is
    the top tension less the buoyed weight times the TVD gained. With phi
    the angle turned from the top tangent ta and n0 the inward normal at the
    top, the in-plane load (force, per unit angle times delta) is
    ``Q(phi) = A + 2 W (n0_z cos(phi) - ta_z sin(phi))`` with
    ``A = f_top delta - W n0_z``; the out-of-plane load is the constant
    ``S = W |b_z|``. The element normal force is
    ``(1/delta) * integral_0^delta sqrt(Q^2 + S^2) dphi``. Q is split at
    its zeros (contact reversals), so each piece is smooth: exactly by its
    primitive when S = 0, otherwise by adaptive Gauss-Legendre quadrature.
    A straight or weightless element keeps the element-mean ``midpoint``,
    which is exact there.
    """
    ta = finite_values("ta", ta)
    tb = finite_values("tb", tb)
    if ta.shape != (3,) or tb.shape != (3,):
        raise ValueError("ta and tb must each have three components")
    ta, tb = ta.tolist(), tb.tolist()
    delta = in_range("delta", delta, 0.0, math.pi, high_inclusive=False)
    weight = finite("weight", weight)
    f_top = finite("f_top", f_top)
    midpoint = non_negative("midpoint", midpoint)
    if delta < 1.0e-9 or not weight:
        return midpoint
    sd = math.sin(delta)
    c = math.cos(delta)
    n0 = tuple((tb[i] - c * ta[i]) / sd for i in range(3))
    a = f_top * delta - weight * n0[2]
    amp = 2.0 * weight * math.hypot(n0[2], ta[2])
    psi = math.atan2(ta[2], n0[2])  # n0_z cos(phi) - ta_z sin(phi) = rho cos(phi + psi)
    side = abs(weight * (ta[0] * n0[1] - ta[1] * n0[0]))

    cuts = [0.0, delta]
    # Buoyant strings have negative amplitude. Keep its sign in the root.
    if amp != 0.0 and abs(a) <= abs(amp):
        root = math.acos(-a / amp)
        for k in range(-2, 3):
            for phi in (root - psi + 2.0 * math.pi * k, -root - psi + 2.0 * math.pi * k):
                if 0.0 < phi < delta:
                    cuts.append(phi)
    cuts.sort()

    def load(phi):
        return a + amp * math.cos(phi + psi)

    def primitive(phi):
        return a * phi + amp * math.sin(phi + psi)

    total = 0.0
    for lo, hi in zip(cuts, cuts[1:]):
        if hi <= lo:
            continue
        if side == 0.0:
            total += abs(primitive(hi) - primitive(lo))
        else:
            # Q is a difference of terms up to |a| + |amp|, so the integrand
            # carries an absolute rounding error of about eps * scale; a
            # purely relative stopping test cannot be met below that floor.
            floor = 64.0 * _EPS * (abs(a) + abs(amp) + side) * (hi - lo)
            total += _adaptive(lambda p: math.hypot(load(p), side), lo, hi, floor)
    return total / delta


# Gauss-Legendre nodes and weights on [-1, 1] (10 and 20 points).
_GL = {n: tuple(zip(*(arr.tolist() for arr in _np.polynomial.legendre.leggauss(n)))) for n in (10, 20)}


def _gauss(fn, lo, hi, n):
    h = 0.5 * (hi - lo)
    m = 0.5 * (hi + lo)
    return h * sum(w * fn(m + h * x) for x, w in _GL[n])


_EPS = sys.float_info.epsilon


def _adaptive(fn, lo, hi, floor=0.0, depth=0):
    """Integrate a smooth function to about 1e-13 relative accuracy.

    ``floor`` is the absolute rounding floor of the integral over [lo, hi];
    it is halved with the interval, so the total absolute tolerance stays
    at ``floor`` and the recursion ends once the estimates agree to within
    the integrand's own rounding error.
    """
    coarse = _gauss(fn, lo, hi, 10)
    fine = _gauss(fn, lo, hi, 20)
    tol = max(1.0e-13 * abs(fine), floor, 1.0e-300)
    if depth >= 30 or abs(fine - coarse) <= tol:
        return fine
    mid = 0.5 * (lo + hi)
    return _adaptive(fn, lo, mid, 0.5 * floor, depth + 1) + _adaptive(
        fn, mid, hi, 0.5 * floor, depth + 1
    )


def _balance(path, elements, mode, bit_force_n, bit_torque_nm):
    f = bit_force_n
    m = bit_torque_nm
    md = [elements[-1].bottom_md]
    force = [f]
    torque = [m]
    down = (0.0, 0.0, 1.0)
    for el in reversed(elements):
        length = el.bottom_md - el.top_md
        ta, tb = el.t_top, el.t_bottom
        weight = el.w_b * length
        axial_w = el.w_b * path.delta_tvd(ta, tb, length)
        # mean tangent and lateral weight
        tm = (ta[0] + tb[0], ta[1] + tb[1], ta[2] + tb[2])
        norm = math.sqrt(_dot(tm, tm))
        tm = (tm[0] / norm, tm[1] / norm, tm[2] / norm)
        c = _dot(down, tm)
        w_lat = (
            weight * (down[0] - c * tm[0]),
            weight * (down[1] - c * tm[1]),
            weight * (down[2] - c * tm[2]),
        )
        # change of direction scaled to the element dogleg angle
        d = (tb[0] - ta[0], tb[1] - ta[1], tb[2] - ta[2])
        dn = math.sqrt(_dot(d, d))
        delta = _angle(ta, tb)
        if dn > 0.0:
            d = (d[0] * delta / dn, d[1] * delta / dn, d[2] * delta / dn)
        sign = {"pull_out": 1.0, "run_in": -1.0, "rotate": 0.0}[mode]
        f_top = f + axial_w
        for _ in range(100):
            fm = 0.5 * (f + f_top)
            lat = (fm * d[0] + w_lat[0], fm * d[1] + w_lat[1], fm * d[2] + w_lat[2])
            normal = math.sqrt(_dot(lat, lat))
            new = f + axial_w + sign * el.mu * normal
            if abs(new - f_top) <= 1.0e-10 * max(1.0, abs(new)):
                f_top = new
                break
            f_top = new
        else:  # pragma: no cover - contraction holds for mu*delta < 2
            raise RuntimeError(
                "element balance did not converge; reduce max_element_length_m"
            )
        if mode == "rotate":
            normal = _rotating_normal(ta, tb, delta, weight, f_top, normal)
            m = m + el.mu * normal * el.radius
        f = f_top
        md.append(el.top_md)
        force.append(f)
        torque.append(m)
    md.reverse()
    force.reverse()
    torque.reverse()
    return md, force, torque


def _setup(
    survey,
    sections,
    mud_density_kg_m3,
    steel_density_kg_m3,
    friction_cased,
    friction_open,
    casing_shoe_md_m,
    max_element_length_m,
):
    path = _Path(_survey(survey))
    secs = _sections(sections)
    rho_m = finite("mud_density_kg_m3", mud_density_kg_m3)
    if rho_m < 0.0:
        raise ValueError("mud_density_kg_m3 must be >= 0")
    rho_s = positive("steel_density_kg_m3", steel_density_kg_m3)
    mu_c = _friction("friction_cased", friction_cased)
    mu_o = _friction("friction_open", friction_open)
    shoe = finite("casing_shoe_md_m", casing_shoe_md_m)
    if shoe < 0.0:
        raise ValueError("casing_shoe_md_m must be >= 0")
    max_len = positive("max_element_length_m", max_element_length_m)
    bf = 1.0 - rho_m / rho_s
    return path, _elements(path, secs, bf, shoe, mu_c, mu_o, max_len), bf, secs


def soft_string_profile(
    survey: Sequence[Any],
    sections: Sequence[Any],
    *,
    mode: str,
    mud_density_kg_m3: float,
    friction_cased: float,
    friction_open: float,
    casing_shoe_md_m: float,
    bit_force_kn: float = 0.0,
    bit_torque_knm: float = 0.0,
    max_element_length_m: float = 10.0,
    steel_density_kg_m3: float = 7850.0,
) -> TorqueDragProfile:
    """Axial force and torque from surface to bit for one operating mode.

    ``mode`` is ``pull_out``, ``run_in`` or ``rotate``. ``bit_force_kn`` is the
    axial force at the bit, tension positive (weight on bit is negative).
    ``steel_density_kg_m3`` defaults to 7850, a typical carbon-steel density
    used only in the buoyancy factor; pass the string material's value.
    """
    if mode not in MODES:
        raise ValueError(f"mode must be one of {MODES}, got {mode!r}")
    path, elements, _, _ = _setup(
        survey,
        sections,
        mud_density_kg_m3,
        steel_density_kg_m3,
        friction_cased,
        friction_open,
        casing_shoe_md_m,
        max_element_length_m,
    )
    f0 = finite("bit_force_kn", bit_force_kn) * 1.0e3
    m0 = finite("bit_torque_knm", bit_torque_knm) * 1.0e3
    md, force, torque = _balance(path, elements, mode, f0, m0)
    return TorqueDragProfile(
        mode=mode,
        measured_depth_m=md,
        axial_force_kn=[x / 1.0e3 for x in force],
        torque_knm=[x / 1.0e3 for x in torque],
    )


def soft_string_torque_drag(
    survey: Sequence[Any],
    sections: Sequence[Any],
    *,
    mud_density_kg_m3: float,
    friction_cased: float,
    friction_open: float,
    casing_shoe_md_m: float,
    bit_weight_kn: float = 0.0,
    bit_torque_knm: float = 0.0,
    max_element_length_m: float = 10.0,
    steel_density_kg_m3: float = 7850.0,
) -> dict[str, Any]:
    """Hook loads and surface torque for the four standard operations.

    Survey stations are ``(measured_depth_m, inclination_deg, azimuth_deg)``
    triples, mappings with those keys, or :class:`SurveyStation`; the first is
    at measured depth 0. Sections are listed from the bit upward; the bit is
    at the sum of their lengths, which must not exceed the last survey depth.

    Returns hook loads (kN) for pulling out, running in and rotating off
    bottom with no load at the bit; for rotating on bottom with
    ``bit_weight_kn`` compressive at the bit and ``bit_torque_knm`` at the
    bit; the surface torques (kN.m) for both rotating cases; the buoyed
    string weight; and the method reference and limits.
    """
    wob = finite("bit_weight_kn", bit_weight_kn)
    if wob < 0.0:
        raise ValueError("bit_weight_kn must be >= 0 (compressive weight on bit)")
    tob = finite("bit_torque_knm", bit_torque_knm)
    if tob < 0.0:
        raise ValueError("bit_torque_knm must be >= 0")
    path, elements, bf, secs = _setup(
        survey,
        sections,
        mud_density_kg_m3,
        steel_density_kg_m3,
        friction_cased,
        friction_open,
        casing_shoe_md_m,
        max_element_length_m,
    )
    results = {}
    for name, mode, f0, m0 in (
        ("pull_out", "pull_out", 0.0, 0.0),
        ("run_in", "run_in", 0.0, 0.0),
        ("rotate_off_bottom", "rotate", 0.0, 0.0),
        ("rotate_on_bottom", "rotate", -wob * 1.0e3, tob * 1.0e3),
    ):
        _, force, torque = _balance(path, elements, mode, f0, m0)
        results[name] = (force[0] / 1.0e3, torque[0] / 1.0e3)
    buoyed = sum(s.weight_in_air_n_per_m * s.length_m for s in secs) * bf / 1.0e3
    return {
        "hook_load_pull_out_kn": results["pull_out"][0],
        "hook_load_run_in_kn": results["run_in"][0],
        "hook_load_rotate_off_bottom_kn": results["rotate_off_bottom"][0],
        "hook_load_rotate_on_bottom_kn": results["rotate_on_bottom"][0],
        "surface_torque_off_bottom_knm": results["rotate_off_bottom"][1],
        "surface_torque_on_bottom_knm": results["rotate_on_bottom"][1],
        "buoyed_string_weight_kn": buoyed,
        "buoyancy_factor": bf,
        "bit_depth_m": sum(s.length_m for s in secs),
        "element_count": len(elements),
        "method": METHOD_REFERENCE,
        "limits": list(LIMITS),
    }
