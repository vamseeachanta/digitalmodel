# ABOUTME: Feasibility estimate of semisubmersible heave: natural period, the wave period at
# ABOUTME: which column and pontoon forces cancel, and a damped heave RAO, checked against diffraction
"""Semisubmersible heave period and RAO estimate from member geometry (#5465).

A screening engine for concept feasibility. The hull is a set of vertical-axis members
(columns, pontoons, heave plates), each a prism with a circular or rectangular plan, its
plan position and its bottom and top heights (z up, still water at z = 0). Four-column
hulls of :mod:`semisub_stability` convert with :func:`members_from_semi`.

Heave excitation per unit wave amplitude, linear Airy wave of heading ``beta``:

* Froude-Krylov: the incident pressure ``rho g P(z)`` on every horizontal face, upward on a
  bottom face and downward on a submerged top face, ``P(z) = cosh k(z + h) / cosh kh``
  (``e^{kz}`` in deep water). Where a member stands on another the shared face cancels, so
  only wetted faces remain. Members may share a face but not a volume: overlapping members
  are refused by name (#6438), since their waterplane, faces and added mass would count twice.
  The plane-wave phase is averaged over each face: ``2 J1(kR)/(kR)``
  for a circle, ``sinc`` in x and y for a rectangle.
* Diffraction (inertia) correction: ``-a33 omega^2 sinh(k(z_c+h))/sinh(kh)`` with the heave added mass ``a33``
  of each submerged member (no top face at the waterline) at its centre height ``z_c``. The
  added mass is either given (total, shared among the submerged members in proportion to
  their plan area) or from a sourced 2D coefficient for a rectangular pontoon section,
  ``a33 = C_a rho (pi/4) b^2 L`` (``b`` breadth, ``L`` length, the reference area of a circle
  of diameter ``b``); the coefficient must come with its source.

Response: ``z/zeta = F / (C - (M + A) omega^2 + i omega B)`` with ``C = rho g A_w``; natural
period ``T_n = 2 pi sqrt((M + A) / C)``. ``B`` (damping) is an input; without it no RAO value
is given within 15 % of ``T_n``. The cancellation period is the longest period at which the
column and pontoon forces, taken in phase (all members at one plan point), cancel.

When a reference heave RAO (a diffraction result) is supplied, the estimate is compared at
the cancellation period, between 13 and 17 s and at resonance. A difference above 20 %
between 13 and 17 s refuses the RAO; the natural and cancellation periods are still given.

Sources: linear wave theory and Froude-Krylov pressure integration with a strip added-mass
correction, as in Faltinsen, Sea Loads on Ships and Offshore Structures (1990), Ch. 3 and 4.

Limits, stated in every result: uncoupled heave of a rigid body; long-crested regular waves;
added mass constant with frequency; no viscous damping unless included in ``B``; braces
and members smaller than the wave length treated in the same strip sense; not a
replacement for a diffraction analysis.
"""

from __future__ import annotations

import math
from dataclasses import dataclass, field, fields
from typing import Mapping, Optional, Sequence

import numpy as np
from scipy.special import j1

from ..common.validate import finite_values
from ..common.workflow_inputs import refuse_unknown_keys
from ..hydrodynamics.diffraction.long_wave_limits import wavenumber

G = 9.80665
RHO_SEAWATER_T_M3 = 1.025
RESONANCE_BAND = 0.15  # #5465: no RAO within 15 % of T_n without damping
COMPARE_BAND_S = (13.0, 17.0)
COMPARE_LIMIT = 0.20  # #5465: refuse the RAO above 20 % difference in COMPARE_BAND_S
OVERLAP_TOL_M = 1e-6  # #6438: members touching within 1 micrometre share a face
DEFAULT_PERIODS_S = tuple(float(t) for t in np.arange(5.0, 30.0 + 1e-9, 0.5))

METHOD = ("Froude-Krylov pressure on the wetted horizontal faces (finite-depth Airy wave, plane-"
          "wave phase averaged over each face) minus a33 omega^2 sinh(k(z_c+h))/sinh(kh) on the submerged "
          "members; z/zeta = F / (C - (M+A) omega^2 + i omega B), C = rho g A_w, "
          "T_n = 2 pi sqrt((M+A)/C).")
SOURCE = ("Linear wave theory with Froude-Krylov integration and a strip added-mass correction; "
          "Faltinsen, Sea Loads on Ships and Offshore Structures (1990), Ch. 3 and 4.")
LIMITS = (
    "Feasibility estimate, not a diffraction analysis; uncoupled rigid-body heave.",
    "Long-crested regular waves; added mass constant with frequency.",
    "Members may share a face but not a volume; overlapping members are refused.",
    "Damping B is an input; without it no RAO is given within 15 % of the natural period.",
    "The in-phase cancellation search covers periods from 3 to 60 s.",
    "A supplied reference must span 13 to 17 s. A difference above 20 % at a reference, "
    "requested, whole-second, natural or cancellation period in that band refuses the RAO.",
)


def _num(name: str, value, *, positive: bool = True, allow_zero: bool = False,
         allow_inf: bool = False) -> float:
    """``value`` as a Python float. Accepts int, float, NumPy integer or float scalars and
    0-d arrays of them; refuses None and masked values as missing, NaN, infinities (``+inf``
    too when ``allow_inf``), booleans in any wrapper, complex numbers, arrays with a
    dimension, text and other non-numbers (#6437)."""
    if value is None:
        raise ValueError(f"missing input: {name}")
    if (isinstance(value, (str, bytes, bytearray, memoryview, np.datetime64, np.timedelta64,
                           complex, np.complexfloating))
            or (isinstance(value, np.ndarray) and value.dtype.kind in "cmMSUV")):
        # text, dates or durations, and complex: float() reads a nanosecond date as a count
        # and keeps only the real part of a NumPy complex (#6715 after-merge read)
        raise ValueError(f"{name} must be a number, got {value!r}")
    if not isinstance(value, (int, float, np.generic)) and np.ndim(value) != 0:
        # np.array([True]) or a pandas slice is not one number (#6568 after-merge read)
        raise ValueError(f"{name} must be a single number, got {value!r}")
    if isinstance(value, np.ndarray):  # 0-d: np.array(True) and its object form hide a bool
        if np.ma.is_masked(value):  # .item() returns the data under the mask (#6715 read)
            raise ValueError(f"missing input: {name}")
        return _num(name, value.item(), positive=positive, allow_zero=allow_zero,
                    allow_inf=allow_inf)
    if isinstance(value, (bool, np.bool_)):  # a flag is not 1 (#6436)
        raise ValueError(f"{name} must be a number, not a boolean, got {value!r}")
    try:
        v = float(value)
    except (TypeError, ValueError, OverflowError):
        raise ValueError(f"{name} must be a number, got {value!r}") from None
    if (math.isnan(v) or (math.isinf(v) and not (allow_inf and v > 0.0))
            or (positive and (v < 0.0 if allow_zero else v <= 0.0))):
        if allow_inf:
            want = "a positive number (math.inf for deep water)"
        elif not positive:
            want = "finite"
        else:
            want = f"finite and {'non-negative' if allow_zero else 'positive'}"
        raise ValueError(f"{name} must be {want}, got {value!r}")
    return v


@dataclass(frozen=True)
class Member:
    """A vertical-axis prism: circle (``diameter_m``) or rectangle (``length_m`` in x,
    ``width_m`` in y), centred at (``x_m``, ``y_m``), from ``z_bottom_m`` to ``z_top_m``."""

    name: str
    x_m: float
    y_m: float
    z_bottom_m: float
    z_top_m: float
    diameter_m: Optional[float] = None
    length_m: Optional[float] = None
    width_m: Optional[float] = None

    def __post_init__(self) -> None:
        # Hold every size and coordinate as a Python float: a NumPy integer size would keep
        # its fixed width, and length_m * width_m could wrap to a negative area (#6437).
        for n in ("x_m", "y_m", "z_bottom_m", "z_top_m"):
            object.__setattr__(self, n, _num(f"member {self.name!r} {n}", getattr(self, n),
                                             positive=False))
        if not self.z_top_m > self.z_bottom_m or not self.z_bottom_m < 0.0:
            raise ValueError(f"member {self.name!r}: need z_bottom_m < 0 and z_top_m > z_bottom_m")
        circle = self.diameter_m is not None
        rect = self.length_m is not None or self.width_m is not None
        if circle == rect:
            raise ValueError(f"member {self.name!r}: give diameter_m, or length_m and width_m")
        for n in (("diameter_m",) if circle else ("length_m", "width_m")):
            object.__setattr__(self, n, _num(f"member {self.name!r} {n}", getattr(self, n)))

    @property
    def area_m2(self) -> float:
        if self.diameter_m is not None:
            return math.pi * self.diameter_m ** 2 / 4.0
        return self.length_m * self.width_m

    def overlaps(self, other: "Member") -> bool:
        """True when the two prisms share a volume, not just a face or an edge
        (``OVERLAP_TOL_M`` absorbs rounding in touching faces)."""
        if min(self.z_top_m, other.z_top_m) - max(self.z_bottom_m, other.z_bottom_m) <= OVERLAP_TOL_M:
            return False
        dx, dy = abs(self.x_m - other.x_m), abs(self.y_m - other.y_m)
        circles = [m for m in (self, other) if m.diameter_m is not None]
        if len(circles) == 2:
            return math.hypot(dx, dy) < 0.5 * (self.diameter_m + other.diameter_m) - OVERLAP_TOL_M
        if len(circles) == 1:
            rect = other if circles[0] is self else self
            gap = math.hypot(max(dx - 0.5 * rect.length_m, 0.0), max(dy - 0.5 * rect.width_m, 0.0))
            return gap < 0.5 * circles[0].diameter_m - OVERLAP_TOL_M
        return (dx < 0.5 * (self.length_m + other.length_m) - OVERLAP_TOL_M
                and dy < 0.5 * (self.width_m + other.width_m) - OVERLAP_TOL_M)

    @property
    def pierces_surface(self) -> bool:
        return self.z_top_m >= 0.0

    def phase_average(self, k: float, beta: float) -> complex:
        """Mean of exp(-i k (x cos beta + y sin beta)) over the plan."""
        centre = complex(math.cos(-k * (self.x_m * math.cos(beta) + self.y_m * math.sin(beta))),
                         math.sin(-k * (self.x_m * math.cos(beta) + self.y_m * math.sin(beta))))
        if self.diameter_m is not None:
            kr = k * self.diameter_m / 2.0
            return centre * (1.0 if kr < 1e-12 else 2.0 * float(j1(kr)) / kr)
        return centre * float(np.sinc(k * self.length_m * math.cos(beta) / (2 * math.pi))
                              * np.sinc(k * self.width_m * math.sin(beta) / (2 * math.pi)))


@dataclass(frozen=True)
class HeaveInput:
    members: tuple[Member, ...]
    mass_t: float
    water_depth_m: float = math.inf
    damping_kn_s_m: Optional[float] = None
    added_mass_t: Optional[float] = None
    pontoon_added_mass_coefficient: Optional[float] = None
    coefficient_source: Optional[str] = None
    heading_deg: float = 0.0
    rho_t_m3: float = RHO_SEAWATER_T_M3
    gravity_m_s2: float = G

    def __post_init__(self) -> None:
        object.__setattr__(self, "members", tuple(self.members))
        if not self.members:
            raise ValueError("missing input: members")
        names = [m.name for m in self.members]
        if len(set(names)) != len(names):
            raise ValueError("member names must be unique: the added mass is shared by name")
        for i, a in enumerate(self.members):
            for b in self.members[i + 1:]:
                if a.overlaps(b):
                    raise ValueError(f"members {a.name!r} and {b.name!r} overlap: members may share "
                                     "a face but not a volume (the overlap would count twice)")
        # Hold each number as the float _num returns: a raw Decimal or 0-d array kept here
        # would fail, or count a flag as 1, further on (#6568 after-merge read).
        def hold(name: str, **kw) -> None:
            object.__setattr__(self, name, _num(name, getattr(self, name), **kw))

        for name in ("mass_t", "rho_t_m3", "gravity_m_s2"):
            hold(name)
        hold("heading_deg", positive=False)
        hold("water_depth_m", allow_inf=True)
        for member in self.members:
            if member.z_bottom_m < -self.water_depth_m:
                raise ValueError(f"water_depth_m places member {member.name!r} below the seabed")
        if self.damping_kn_s_m is not None:
            hold("damping_kn_s_m", allow_zero=True)
        given, coef = self.added_mass_t is not None, self.pontoon_added_mass_coefficient is not None
        if given == coef:
            raise ValueError("missing input: give added_mass_t, or pontoon_added_mass_coefficient "
                             "with coefficient_source")
        if given:
            hold("added_mass_t", allow_zero=True)
        else:
            hold("pontoon_added_mass_coefficient")
            if not isinstance(self.coefficient_source, str) or not self.coefficient_source.strip():
                raise ValueError("missing input: coefficient_source (the source of the pontoon "
                                 "added-mass coefficient)")
            if any(m.diameter_m is not None for m in self.submerged()):
                raise ValueError("the pontoon coefficient applies to rectangular submerged members; "
                                 "give added_mass_t for circular plates")
        if not any(m.pierces_surface for m in self.members):
            raise ValueError("no member pierces the water surface: there is no waterplane")
        if given and self.added_mass_t > 0.0 and not self.submerged():
            # The added mass is shared among the fully submerged members; with none it would be
            # dropped and the natural period would read short (PRO-163, #5484).
            raise ValueError("added_mass_t: no member is fully submerged, so there is no pontoon "
                             "or plate to carry the added mass; add the submerged members, or "
                             "give 0")

    def submerged(self) -> list[Member]:
        return [m for m in self.members if not m.pierces_surface]

    @classmethod
    def from_dict(cls, data: Mapping) -> "HeaveInput":
        refuse_unknown_keys("heave", data, (f.name for f in fields(cls)))
        for name in ("members", "mass_t"):
            if data.get(name) is None:
                raise ValueError(f"missing input: {name}")
        extra = {k: data[k] for k in ("water_depth_m", "damping_kn_s_m", "added_mass_t",
                                      "pontoon_added_mass_coefficient", "coefficient_source",
                                      "heading_deg", "rho_t_m3", "gravity_m_s2")
                 if data.get(k) is not None}
        return cls(members=tuple(Member(**m) for m in data["members"]), mass_t=data["mass_t"],
                   **extra)


def members_from_semi(semi) -> tuple[Member, ...]:
    """Members of a :class:`semisub_stability.SemiInput` hull, still water at its draft."""
    out = []
    for i, ((x0, x1), (y0, y1), (z0, z1)) in enumerate(semi.boxes()):
        out.append(Member(name=f"box {i}", x_m=0.5 * (x0 + x1), y_m=0.5 * (y0 + y1),
                          z_bottom_m=z0 - semi.draft_m, z_top_m=z1 - semi.draft_m,
                          length_m=x1 - x0, width_m=y1 - y0))
    return tuple(out)


@dataclass(frozen=True)
class Comparison:
    cancellation_reference: Optional[float]
    band_periods_s: tuple[float, ...]
    band_estimate: tuple[float, ...]
    band_reference: tuple[float, ...]
    band_max_difference: float
    resonance_reference: Optional[float]
    resonance_estimate: Optional[float]


@dataclass(frozen=True)
class HeaveResult:
    waterplane_area_m2: float
    stiffness_kn_m: float
    added_mass_t: float
    natural_period_s: float
    cancellation_period_s: Optional[float]
    periods_s: tuple[float, ...]
    rao_m_m: Optional[tuple[Optional[float], ...]]
    comparison: Optional[Comparison]
    refused: Optional[str]
    method: str = METHOD
    source: str = SOURCE
    limits: tuple[str, ...] = LIMITS
    notes: tuple[str, ...] = field(default=())


def _depth_factor(k: float, z: float, h: float) -> float:
    """cosh k(z + h) / cosh kh, written as e^{kz} (1 + e^{-2k(z+h)}) / (1 + e^{-2kh}) so
    that a large kh does not overflow; e^{kz} in deep water."""
    if math.isinf(h):
        return math.exp(k * z)
    return math.exp(k * z) * (1.0 + math.exp(-2.0 * k * (z + h))) / (1.0 + math.exp(-2.0 * k * h))


def _vertical_motion_factor(k: float, z: float, h: float) -> float:
    """sinh(k(z+h))/sinh(kh), zero at the bed. Scale out exp(kh) before dividing."""
    if math.isinf(h):
        return math.exp(k * z)
    return math.exp(k * z) * math.expm1(-2 * k * (z + h)) / math.expm1(-2 * k * h)


def _member_added_mass(inp: HeaveInput) -> dict[str, float]:
    sub = inp.submerged()
    if inp.added_mass_t is not None:
        total_area = sum(m.area_m2 for m in sub)
        if not sub or total_area <= 0.0:
            return {}
        return {m.name: inp.added_mass_t * m.area_m2 / total_area for m in sub}
    c = inp.pontoon_added_mass_coefficient
    out = {}
    for m in sub:
        breadth, length = sorted((m.length_m, m.width_m))
        out[m.name] = c * inp.rho_t_m3 * math.pi / 4.0 * breadth ** 2 * length
    return out


def heave_force_per_amplitude(inp: HeaveInput, omega: float, *, plan_phase: bool = True) -> complex:
    """Heave excitation per unit wave amplitude (kN/m).

    ``plan_phase=False`` drops the plane-wave phase over the plan (all members at one point):
    the column and pontoon forces then cancel at one period, the cancellation period.
    """
    k = wavenumber(omega, inp.water_depth_m, inp.gravity_m_s2)
    beta = math.radians(inp.heading_deg)
    rho_g = inp.rho_t_m3 * inp.gravity_m_s2
    a33 = _member_added_mass(inp)
    force = 0j
    for m in inp.members:
        phase = m.phase_average(k, beta) if plan_phase else 1.0
        force += rho_g * m.area_m2 * _depth_factor(k, m.z_bottom_m, inp.water_depth_m) * phase
        if not m.pierces_surface:
            force -= rho_g * m.area_m2 * _depth_factor(k, m.z_top_m, inp.water_depth_m) * phase
            zc = 0.5 * (m.z_bottom_m + m.z_top_m)
            force -= a33[m.name] * omega ** 2 * _vertical_motion_factor(k, zc, inp.water_depth_m) * phase
    return force


def _cancellation(inp: HeaveInput, lo_s: float = 3.0, hi_s: float = 60.0) -> Optional[float]:
    """Longest period below ``hi_s`` at which the in-phase column and pontoon forces cancel."""
    if not inp.submerged():
        return None  # Only upward bottom-face forces.

    def force(t: float) -> float:
        return heave_force_per_amplitude(inp, 2 * math.pi / t, plan_phase=False).real

    periods = np.geomspace(hi_s, lo_s, 600)  # from long waves (F = rho g A_w > 0) downward
    previous_t, previous_f = periods[0], force(periods[0])
    for t in periods[1:]:
        f = force(t)
        # The product of two tiny positive pressures can underflow to zero.
        if (previous_f < 0) != (f < 0):
            a, b, fa = t, previous_t, f
            for _ in range(80):
                m = 0.5 * (a + b)
                fm = force(m)
                if (fa < 0) != (fm < 0):
                    b = m
                else:
                    a, fa = m, fm
            return float(0.5 * (a + b))
        previous_t, previous_f = t, f
    return None


def _response(inp, t, tn, stiffness, total_mass) -> Optional[float]:
    damping = inp.damping_kn_s_m or 0.0
    if not damping and (1 - RESONANCE_BAND) * tn <= t <= (1 + RESONANCE_BAND) * tn:
        return None
    w = 2 * math.pi / t
    return abs(heave_force_per_amplitude(inp, w)
               / complex(stiffness - total_mass * w * w, w * damping))


def heave_screen(inp: HeaveInput, periods_s: Sequence[float] = DEFAULT_PERIODS_S,
                 reference: Optional[Mapping[str, Sequence[float]]] = None) -> HeaveResult:
    """Natural period, cancellation period and the heave RAO at ``periods_s``.

    ``reference`` is an optional diffraction heave RAO, ``{"periods_s": [...], "rao_m_m": [...]}``.
    """
    aw = sum(m.area_m2 for m in inp.members if m.pierces_surface)
    stiffness = inp.rho_t_m3 * inp.gravity_m_s2 * aw
    added = sum(_member_added_mass(inp).values())
    total_mass = inp.mass_t + added
    tn = 2 * math.pi * math.sqrt(total_mass / stiffness)
    if not math.isfinite(tn):  # a subnormal rho or g passes _num and overflows (#6568 read)
        raise ValueError(f"natural period is not finite (stiffness {stiffness!r} kN/m): check "
                         "rho_t_m3, gravity_m_s2 and the waterplane")
    tc = _cancellation(inp)
    notes = []
    periods = tuple(_num("period", t) for t in periods_s)
    raos = tuple(_response(inp, t, tn, stiffness, total_mass) for t in periods)
    if not inp.damping_kn_s_m:
        notes.append(f"no damping given: no RAO within 15 % of the natural period {tn:.2f} s")
    if inp.added_mass_t is None:
        notes.append(f"pontoon added-mass coefficient {inp.pontoon_added_mass_coefficient} from: "
                     f"{inp.coefficient_source}")
    comparison, refused = None, None
    if reference is not None:
        comparison = _compare(inp, reference, tn, tc, stiffness, total_mass, periods)
        if not comparison.band_periods_s:
            refused = (f"the reference does not cover {COMPARE_BAND_S[0]:g} to "
                       f"{COMPARE_BAND_S[1]:g} s; the RAO is refused, the natural and cancellation "
                       "periods stand")
        elif not math.isfinite(comparison.band_max_difference):
            refused = ("the relative difference is not established at one or more periods "
                       "between 13 and 17 s (missing response or zero reference), the RAO is refused")
        elif comparison.band_max_difference > COMPARE_LIMIT:
            refused = (f"the estimate differs from the reference by {comparison.band_max_difference:.0%} "
                       f"between {COMPARE_BAND_S[0]:g} and {COMPARE_BAND_S[1]:g} s (limit 20 %); "
                       "the RAO is refused, the natural and cancellation periods stand")
    return HeaveResult(
        waterplane_area_m2=aw, stiffness_kn_m=stiffness, added_mass_t=added, natural_period_s=tn,
        cancellation_period_s=tc, periods_s=periods,
        rao_m_m=None if refused else raos, comparison=comparison, refused=refused,
        notes=tuple(notes))


def _compare(inp, reference, tn, tc, stiffness, total_mass, periods) -> Comparison:
    ref_t = finite_values("reference periods_s", reference.get("periods_s"))
    ref_r = finite_values("reference rao_m_m", reference.get("rao_m_m"))
    if (ref_t.ndim != 1 or not ref_t.size or not np.all(np.isfinite(ref_t))
            or np.any(ref_t <= 0) or len(np.unique(ref_t)) != len(ref_t)):
        raise ValueError("reference periods_s must be a nonempty vector of distinct positive finite periods")
    if ref_r.shape != ref_t.shape or not np.all(np.isfinite(ref_r)) or np.any(ref_r < 0):
        raise ValueError("reference rao_m_m needs one finite non-negative amplitude per period")
    order = np.argsort(ref_t)
    ref_t, ref_r = ref_t[order], ref_r[order]

    def ref_at(t: Optional[float]) -> Optional[float]:
        if t is None or not ref_t[0] <= t <= ref_t[-1]:
            return None
        return float(np.interp(t, ref_t, ref_r))

    lo, hi = COMPARE_BAND_S
    band = []
    if ref_t[0] <= lo and ref_t[-1] >= hi:
        # Keep the 1 s grid even with sparse in-band samples. Include each
        # requested period and the two characteristic periods inside the band.
        samples = (*ref_t, *periods, *np.arange(lo, hi + 1, 1), tn, tc)
        band = sorted({float(t) for t in samples if t is not None and lo <= t <= hi})
    est = [_response(inp, t, tn, stiffness, total_mass) for t in band]
    refs = tuple(ref_at(t) for t in band)
    diffs = [0.0 if e == r else math.inf if e is None or r == 0 else abs(e - r) / r
             for e, r in zip(est, refs)]
    return Comparison(
        cancellation_reference=ref_at(tc), band_periods_s=tuple(float(t) for t in band),
        band_estimate=tuple(math.nan if e is None else e for e in est),
        band_reference=refs,
        band_max_difference=max(diffs) if diffs else math.inf,
        resonance_reference=ref_at(tn), resonance_estimate=_response(inp, tn, tn, stiffness, total_mass))


# Invented proportions for the example; not a real unit. Ring pontoon 72 x 72 m, 12 m wide,
# 8 m high; four 12 x 12 m columns at 60 m spacing; draft 20 m (as semisub_stability's example).
EXAMPLE_INPUT = {
    "members": (
        [{"name": f"side pontoon {y:+.0f}", "x_m": 0.0, "y_m": y, "z_bottom_m": -20.0,
          "z_top_m": -12.0, "length_m": 72.0, "width_m": 12.0} for y in (-30.0, 30.0)]
        + [{"name": f"cross pontoon {x:+.0f}", "x_m": x, "y_m": 0.0, "z_bottom_m": -20.0,
            "z_top_m": -12.0, "length_m": 12.0, "width_m": 48.0} for x in (-30.0, 30.0)]
        + [{"name": f"column {x:+.0f} {y:+.0f}", "x_m": x, "y_m": y, "z_bottom_m": -12.0,
            "z_top_m": 16.0, "length_m": 12.0, "width_m": 12.0}
           for x in (-30.0, 30.0) for y in (-30.0, 30.0)]
    ),
    "mass_t": 30700.8,
    "added_mass_t": 12000.0,
    "damping_kn_s_m": 500.0,
    "water_depth_m": 1000.0,
}
