"""Legacy DYNMOOR 3-DOF dynamic mooring analysis - static + passing-ship port.

Port of a legacy in-house Fortran mooring program ("DYNMOOR", v4.10 1986
through v6.10 March 2007, single-file Fortran 77). The full program is a
3-degree-of-freedom (surge/sway/yaw) nonlinear time-domain simulation of a
moored vessel under wind, current, waves, wave drift and passing-ship
excitation, with up to 30 mooring lines of up to 3 mixed-material segments
(chain / wire / nylon), fender force-deflection curves and anchor pulls.

This module ports the complete *static* chain and the *passing-ship force
models* faithfully (see the TODO note at the bottom for the time-domain
integrator, which is deliberately not yet ported):

1. **Mooring-line load-excursion tables** (subroutines ``CATINB``,
   ``FULCAT``, ``CATNRY``, ``STRETC``, ``SUB``): each line type is reduced
   to an ``N = 50``-row table of horizontal fairlead tension ``H``, total
   fairlead tension ``T``, horizontal fairlead-to-anchor distance ``U``,
   horizontal anchor pull ``HA``, grounded line length ``Z`` and vertical
   anchor pull ``P``. Row ``j`` (1-based, rows 2..N) is evaluated at
   ``H = BS_min * ((j-1)/(N-1))**2`` (``FULCAT`` uses
   ``(N-1)/0.8165`` in the denominator so the table tops out at 2/3 of
   breaking strength).

   * ``CATINB`` - single segment to a drag anchor on a (possibly sloped)
     bottom with bottom friction;
   * ``FULCAT`` - single segment to an elevated pile/bollard (full
     catenary, both ends off bottom);
   * ``CATNRY`` - three segments with optional buoy at the seg2/seg3
     junction and clump weight at the seg1/seg2 junction (Newton iteration
     on the non-dimensional fairlead slope ``XI``).

2. **Table interpolation** (``INTERP``, ``ANPULL``, ``QINTER`` and the
   main-program ``QINTRP`` statement function): quadratic 3-point
   interpolation (linear near the table foot). CATINB anchor reactions
   use the line equilibrium between rows. CATNRY tension lookups refuse
   interpolation across clump pickup.

3. **Pretension setup**: pretension in percent of minimum segment breaking
   strength -> horizontal fairlead-anchor distance and anchor coordinates.

4. **Static restoring force** (``RFORCE``): line tensions and body-frame
   surge/sway forces + yaw moment for a vessel offset (x, y, yaw).

5. **Fender forces** (``FENDER``): piecewise-linear force-deflection.

6. **Static wind force** (``WINDAF``/``WCOEF`` + the wind term of
   ``OSCILL``): per-area 100-knot forces ``0.0338 * Ch * Cs * A`` (kips)
   scaled by ``V**2 / 10`` (lb) and resolved by wind angle off the bow.

7. **Passing-ship forces**:

   * ``PARSHIP`` (parallel passing, Wang 1975 slender-body method): double
     Simpson integration (fixed ``NT = 50`` panels) over both hulls with
     parabolic sectional-area distributions, finite-depth image sources
     ``n = -10..10``;
   * ``PERSHIP`` (perpendicular passing, v6.00 Nov 2006): regression force
     coefficients and piecewise quartic/quintic stagger shape functions
     fitted to U.S. Naval Academy model data (D. Kriebel, 2005/2006).

Units are the legacy English set throughout: ft, lb (tables and forces),
kips (inputs/reports), knots (wind/current/ship speeds), degrees clockwise
from the bow for directions. ``g = 32.174 ft/s**2``, seawater
``rho = 1.99 slug/ft**3`` (``1.9905`` inside ``PARSHIP``,
``62.4 lb/ft**3`` inside ``PERSHIP``) - preserved as in the source.

Faithfulness notes (all deliberate):

* All arithmetic is float64. The legacy binary is default ``REAL*4``;
  agreement with it is therefore limited to single precision (~1e-6
  relative), which the validation tolerances reflect.
* ``PARSHIP`` keeps one legacy quirk: the truncated ``PI = 3.1415279``
  (a typo in the source). The legacy *implicit INTEGER* passing-ship
  length ``L2`` is not kept (issue 5972): the passing hull now uses 50
  equal intervals of ``L2/NT`` over the exact, possibly fractional,
  length. Lengths that are whole multiples of 50 ft give the legacy
  result.
* All three catenary models evaluate the fitted spring law in percent of
  the spring's own breaking strength.
* ``SUB`` uses friction coefficient times submerged weight as the grounded
  drag gradient, replacing the legacy full-weight gradient (friction 1).
* ``SUB`` integrates grounded stretch under linearly decaying tension:
  a fully dragged-out length contributes ``h**2/(2*mu*w*EA)`` instead of
  the legacy ``h**2/(w*EA)``. ``TestCatnryVsLegacyBinary`` agrees only
  within its excursion tolerances, ``0.011 + 6e-4*abs(u)`` ft.
* Excursion lookups use the slack row for nonnegative spans below its
  distance and raise ``ValueError`` beyond the final row.
* ``WCOEF`` leaves the height coefficient undefined for a height of
  exactly 50 ft; this port treats ``h <= 50`` as 1.0.

TODO(dynmoor-time-domain): the time-domain integrator (``OSCILL`` -
semi-implicit Euler with linearised damping ``C(J)``), the random-sea
Fourier synthesis (``FOURIE``/``OMAP``/``SPECT``/``REGWAV``), the Morison
panel loads on the hull sub-areas (``AGEN``/``WFCE``/``AFORCE``/``WAVEL``),
the four wave-drift options (``DRIFTF``/``WAVEF``/``WFORCE``/``SEMID``/
``DIMM``), wind gusting (``WNGUST``) and the peak statistics (``SIG``:
average / significant / 1/10 / 1/100-highest excursions and tensions) are
NOT yet ported. ``tests/subsea/mooring_analysis/test_dynmoor.py`` carries
a skipped test skeleton for that follow-up.
"""

from __future__ import annotations

import math
from dataclasses import dataclass
from numbers import Integral
from typing import NamedTuple, Optional, Sequence
from digitalmodel.common import validate as _v

__all__ = [
    "GRAVITY_FT_S2",
    "N_TABLE",
    "WATER_WEIGHT_FACTORS",
    "KNOTS_TO_FPS_MAIN",
    "KNOTS_TO_FPS_ENVIN",
    "DynmoorSegment",
    "NonlinearSpring",
    "DynmoorLineType",
    "DynmoorLine",
    "LineTable",
    "Fender",
    "WindArea",
    "WindLoadModel",
    "PassingForce",
    "RestoringForceResult",
    "PretensionSolution",
    "build_line_table",
    "interp_table",
    "anchor_pull",
    "qinter_table",
    "solve_pretension",
    "anchor_position",
    "restoring_force",
    "fender_forces",
    "wind_height_coefficient",
    "build_wind_model",
    "static_wind_force",
    "anchor_holding_power",
    "parship_forces",
    "pership_forces",
    "passing_ship_sweep",
]

# Constants exactly as assigned in the legacy main program.
GRAVITY_FT_S2 = 32.174
N_TABLE = 50  # rows per load-excursion table ("SCM CHANGED N TO 50, DEC 1998")

# Weight-in-water factors applied to weight-in-air per material (main, DO 20).
WATER_WEIGHT_FACTORS = {"chain": 0.87, "wire": 0.795, "nylon": 1.0}

# knots -> ft/s. The main program uses 1.6888 for the passing ship speed,
# ENVIN uses 1.6889 for the current. Both preserved.
KNOTS_TO_FPS_MAIN = 1.6888
KNOTS_TO_FPS_ENVIN = 1.6889

_DEG = math.pi / 180.0  # FAC2 = 3.1415927/180. in the source


def _func1(a: float) -> float:
    """FUNC1(A) = SQRT(1 + A*A)."""
    return math.sqrt(1.0 + a * a)


def _func2(a: float) -> float:
    """FUNC2(A) = ALOG(A + SQRT(1 + A*A)) (i.e. asinh)."""
    return math.log(a + _func1(a))


def _func3(a: float, b: float, c: float, d: float) -> float:
    """FUNC3(A,B,C,D) = (A + B*SQRT(1 + 4 D^2 / (C^2 (B^2 - A^2)))) * C / 2."""
    return (a + b * math.sqrt(1.0 + 4.0 * d * d / (c * c * (b * b - a * a)))) * c / 2.0


def _qintrp(d, a, b, c, fa, fb, fc):
    """QINTRP statement function: 3-point Lagrange quadratic interpolation."""
    return (
        (d - b) * (d - c) / ((a - b) * (a - c)) * fa
        + (d - a) * (d - c) / ((b - a) * (b - c)) * fb
        + (d - a) * (d - b) / ((c - a) * (c - b)) * fc
    )


# ---------------------------------------------------------------------------
# Input model
# ---------------------------------------------------------------------------


@dataclass(frozen=True)
class DynmoorSegment:
    """One mooring-line segment (a TYPE1/TYPE2/TYPE3 input card).

    ``length_ft`` under 5 ft on segment 2 marks a single-segment line
    (legacy convention ``S2 < 5``). ``modulus_ksi`` is the apparent elastic
    modulus in ksi; ``EA = area * modulus * 1000`` lb as in the source.
    """

    material: str = "none"  # chain | wire | nylon | none
    length_ft: float = 0.0
    weight_air_lb_ft: float = 0.0  # W0, weight in air, lb/ft
    area_in2: float = 0.0  # metallic cross-section, in^2
    modulus_ksi: float = 0.0  # apparent elastic modulus, ksi
    breaking_strength_kips: float = 0.0
    size_in: float = 0.0  # nominal size (report only)

    @property
    def weight_water_lb_ft(self) -> float:
        """Weight in water, lb/ft. Material 'none' uses the weight as supplied."""
        if not isinstance(self.material, str):
            raise ValueError(f"Unknown DYNMOOR segment material {self.material!r}")
        material = self.material.lower()
        if material == "none":
            return self.weight_air_lb_ft
        if material not in WATER_WEIGHT_FACTORS:
            raise ValueError(f"Unknown DYNMOOR segment material {self.material!r}")
        return self.weight_air_lb_ft * WATER_WEIGHT_FACTORS[material]

    @property
    def ea_lb(self) -> float:
        """Axial stiffness EA in lb (A[in^2] * E[ksi] * 1000)."""
        return self.area_in2 * self.modulus_ksi * 1000.0


@dataclass(frozen=True)
class NonlinearSpring:
    """Nonlinear (synthetic) line segment characteristics (TYPESP card).

    Quadratic load-stretch: at ``p1`` percent of the spring breaking
    strength the segment stretches ``ep1`` percent, at ``p2`` -> ``ep2``.
    """

    length_ft: float  # SLSP
    breaking_strength_kips: float  # BRSP
    ep1: float  # percent stretch at p1
    p1: float  # percent of breaking strength
    ep2: float
    p2: float


@dataclass(frozen=True)
class DynmoorLineType:
    """One line type (the 8-card group of the legacy deck).

    ``segment1`` is the anchor-end segment, ``segment2`` the middle
    (seg1-buoy), ``segment3`` the top (buoy-fairlead). ``water_depth_ft``
    (WDEP) is the vertical distance anchor to fairlead. ``pile_height_ft``
    (ZDEP) > 0 selects the pile/bollard full-catenary model for
    single-segment lines. ``bottom_slope_deg`` (ALPHA) tilts the bottom for
    the single-segment anchor model.
    """

    segment1: DynmoorSegment
    segment2: DynmoorSegment = DynmoorSegment()
    segment3: DynmoorSegment = DynmoorSegment()
    spring: Optional[NonlinearSpring] = None
    water_depth_ft: float = 0.0  # WDEP: vertical distance anchor->fairlead
    pile_height_ft: float = 0.0  # ZDEP
    bottom_slope_deg: float = 0.0  # ALPHA (deg)
    bottom_friction_percent: float = 0.0  # FRIC input (percent)
    anchor_weight_kips: float = 0.0  # WA0
    anchor_mud_efficiency: float = 0.0  # AEF
    anchor_sand_efficiency: float = 0.0  # SEF
    buoy_buoyancy_kips: float = 0.0  # WB0 -> WB = WB0*1000 lb
    clump_weight_kips: float = 0.0  # WC0 -> WC = WC0*870 lb (in-water chain factor)

    def __post_init__(self) -> None:
        """Reject bottom friction that cannot define a finite resisting drag."""
        if (
            not math.isfinite(self.bottom_friction_percent)
            or self.bottom_friction_percent < 0.0
        ):
            raise ValueError("bottom_friction_percent must be finite and nonnegative")

    @property
    def brkm_kips(self) -> float:
        """Minimum positive strength in kips across the declared components.

        Lengths, spring activation stretch and strengths are finite nonnegative
        real scalars. Active components require a positive strength.
        """
        lengths = [_v.non_negative(f"segment{i}.length_ft", segment.length_ft)
                   for i, segment in enumerate((self.segment1, self.segment2, self.segment3), 1)]
        multi_segment = lengths[1] >= 5.0
        components = [
            ("segment1", self.segment1, lengths[0] > 0),
            ("segment2", self.segment2, multi_segment),
            ("segment3", self.segment3, multi_segment and lengths[2] > 0),
        ]
        if self.spring is not None:
            components.append(("spring", self.spring, _v.non_negative("spring.ep1", self.spring.ep1) > 0))
        strengths = []
        for name, component, active in components:
            validate = _v.positive if active else _v.non_negative
            strength = validate(f"{name}.breaking_strength_kips", component.breaking_strength_kips)
            if strength:
                strengths.append(strength)
        if not strengths:
            raise ValueError("line type requires a positive breaking_strength_kips")
        return min(strengths)

    @property
    def friction(self) -> float:
        """Bottom friction coefficient (FRIC/100)."""
        return self.bottom_friction_percent / 100.0


@dataclass(frozen=True)
class DynmoorLine:
    """One mooring line (fairlead card): geometry + pretension."""

    line_type: int  # 1-based index into the line-type list (ITYPE)
    fairlead_x_ft: float  # XSP, + fwd of midship
    fairlead_y_ft: float  # YSP, + to starboard of CL
    angle_deg: float  # THETA, deg clockwise from bow
    pretension_percent: float  # TI, percent of BRKM


class _CatinbLine(NamedTuple):
    """Uniform line and bed parameters validated by _catinb."""

    length_ft: float
    depth_ft: float
    weight_lb_ft: float
    ea_lb: float
    spring_ft: float
    sk1: float
    sk2: float
    spring_strength_lb: float
    slope_deg: float
    friction: float

    def at_load(
        self, horizontal_lb: float, *, stored: bool = False
    ) -> tuple[float, float, float, float, float]:
        """Return T, U, HA, Z and P at a finite positive horizontal load in lb.

        The internal stored-row flag preserves legacy coordinate rounding.
        """
        h = _v.positive("horizontal tension", horizontal_lb)
        length, depth, w = self.length_ft, self.depth_ft, self.weight_lb_ft
        angle = math.radians(self.slope_deg)
        sine, cosine = math.sin(angle), math.cos(angle)
        c = h / w
        # Solve the vertical rise from a touchdown tangent parallel to the bed.
        rise = depth - length * sine
        hanging = (rise * sine + math.sqrt(rise**2 + 2 * rise * c * cosine)) / cosine**2
        if hanging < length:
            contact = length - hanging
            stretch, tangent = _stretc(
                h, length, w, contact, self.ea_lb, sine + cosine * self.friction, cosine
            )
            bottom = sine / cosine
            top = bottom + hanging / c
            span = contact * cosine + c * (math.asinh(top) - math.asinh(bottom)) + stretch
            tension = h * math.hypot(1, top)
            normal = 0.0
        else:
            contact = 0.0
            chord = math.sqrt(length**2 - depth**2)
            # The logarithm in FUNC2 loses precision when inverting short,
            # nearly taut spans. Only stored rows need its endpoint rounding.
            asinh = _func2 if stored else math.asinh
            span = 2 * c * asinh(chord / (2 * c)) + length * h / self.ea_lb
            tension = _func3(depth, length, w, h)
            vertical = w / 2 * (depth * math.hypot(1, 2 * c / chord) - length)
            tangent = h * cosine + vertical * sine
            normal = vertical * cosine - h * sine
        if self.spring_ft:
            stretch = _spring_stretch(h, self.sk1, self.sk2, self.spring_strength_lb)
            span += self.spring_ft * stretch / 100
        return tension, span, tangent, contact, normal


@dataclass
class LineTable:
    """Load-excursion table for one line type (COMMON /TENS/ row).

    All lists have ``N_TABLE`` entries; index 0 is the slack row. Units:
    lb and ft. For CATINB on a sloped bed, ``ha`` and ``p`` are resolved
    along the bed and normal to it, respectively. For FULCAT, negative
    ``p`` denotes downward pull on the pile. ``vertical_anchor_pull_lb``
    gives the global vertical projection used by lookups and exports.
    """

    h: list[float]  # HC: horizontal tension at fairlead, lb
    t: list[float]  # T:  total (maximum) line tension, lb
    u: list[float]  # U:  horizontal distance fairlead->anchor, ft
    ha: list[float]  # HFA: horizontal pull on anchor, lb
    z: list[float]  # XFL: line length lying on bottom, ft
    p: list[float]  # VFA: vertical pull on anchor, lb
    model: str = ""  # catinb | fulcat | catnry
    total_length_ft: float = 0.0  # S1+S2+S3 (for suspended-length reports)
    bottom_slope_deg: float = 0.0
    lift_off: tuple[float, float, float] | None = None  # H (lb), span (ft), vertical (lb)
    suspended: _CatinbLine | None = None
    clump_position_ft: float = 0.0  # distance along line from anchor, zero if no movable clump

    @property
    def vertical_anchor_pull_lb(self) -> list[float]:
        """Resolve the current anchor reactions into global vertical."""
        if self.model != "catinb":
            return self.p.copy()
        angle = math.radians(self.bottom_slope_deg)
        sine, cosine = math.sin(angle), math.cos(angle)
        return [tangent * sine + normal * cosine for tangent, normal in zip(self.ha, self.p)]

    def span_from_coordinates(
        self, fairlead: tuple[float, float], anchor: tuple[float, float]
    ) -> float:
        """Return the horizontal span in ft for interp_table and qinter_table."""
        xc, yc = fairlead
        xan, yan = anchor
        span = math.sqrt((xan - xc) ** 2 + (yan - yc) ** 2)
        endpoint = self.u[-1]
        if math.isfinite(span) and span > endpoint:
            # Coordinate placement, subtraction and norm evaluation each round.
            roundoff = sum(math.ulp(v) for v in (xan, yan, xc, yc))
            roundoff += 2 * math.ulp(span) + math.ulp(endpoint)
            if span - endpoint <= roundoff:
                return endpoint
        return span


# ---------------------------------------------------------------------------
# Nonlinear spring helper (shared preamble of CATINB / FULCAT / CATNRY)
# ---------------------------------------------------------------------------


def _spring_constants(spring: Optional[NonlinearSpring]):
    """Fit p = sk1*e**2 + sk2*e in percent and return the spring strength in lb."""
    if spring is None or spring.ep1 == 0.0:
        return 1.0, 0.0, 1.0
    ep1, ep2 = spring.ep1, spring.ep2
    p1, p2 = spring.p1, spring.p2
    den = ep1 * ep2 * (ep1 - ep2)
    sk1 = (p1 * ep2 - p2 * ep1) / den
    linear = p2 * ep1 * ep1, p1 * ep2 * ep2
    sk2 = (linear[0] - linear[1]) / den
    if abs(linear[0] - linear[1]) <= 1e-12 * max(linear):
        sk2 = 0.0  # a purely quadratic calibration, apart from roundoff
    if sk2 < 0.0:
        raise ValueError(
            "spring fit has a negative linear term and nonzero zero-load stretch"
        )
    if sk1 < 0.0:
        peak = -sk2 / (2.0 * sk1)
        if max(ep1, ep2) > peak * (1.0 + 1e-9):
            raise ValueError(
                f"spring calibration point at {max(ep1, ep2):g}% stretch lies beyond the "
                f"fitted maximum load at {peak:g}%"
            )
    brspr = spring.breaking_strength_kips * 1000.0
    return sk1, sk2, brspr


def _spring_stretch(h: float, sk1: float, sk2: float, brspr: float) -> float:
    """Invert the fitted law on its increasing-load branch (percent stretch)."""
    p = h * 100.0 / brspr
    disc = sk2 * sk2 + 4.0 * sk1 * p
    if disc < 0.0:
        tolerance = 1e-12 * max(sk2 * sk2, abs(4.0 * sk1 * p))
        if disc >= -tolerance:
            disc = 0.0
        else:
            maximum = -sk2 ** 2 / (4.0 * sk1)
            raise ValueError(
                f"spring load {p:g}% of breaking strength exceeds fitted maximum "
                f"{maximum:g}% of breaking strength"
            )
    root = math.sqrt(disc)
    if sk2 < 0.0:
        return (root - sk2) / (2.0 * sk1)
    return 2.0 * p / (sk2 + root)


# ---------------------------------------------------------------------------
# Load-excursion tables (CATINB / FULCAT / CATNRY)
# ---------------------------------------------------------------------------


def _catinb(lt: DynmoorLineType) -> LineTable:
    """Single segment to a drag anchor with finite real inputs.

    Length exceeds positive depth. Weight and active strengths are positive.
    Area, modulus, friction and spring data are nonnegative. Bed slope is
    strictly between -90 and 90 degrees.
    """
    n = N_TABLE
    fac = n - 1.0
    seg = lt.segment1
    s1 = _v.positive("segment1.length_ft", seg.length_ft)
    za = _v.positive("water_depth_ft", lt.water_depth_ft)
    if s1 <= za:
        raise ValueError("CATINB line length must exceed the water depth")
    _v.positive("segment1.weight_air_lb_ft", seg.weight_air_lb_ft)
    w = _v.positive("segment1 weight in water", seg.weight_water_lb_ft)
    area = _v.non_negative("segment1.area_in2", seg.area_in2)
    modulus = _v.non_negative("segment1.modulus_ksi", seg.modulus_ksi)
    ea = _v.non_negative("segment1 EA", area * modulus * 1000) or 1.0e20
    fric = _v.non_negative("bottom_friction_percent", lt.bottom_friction_percent) / 100
    angle = _v.in_range("bottom_slope_deg", lt.bottom_slope_deg, -90, 90,
                        low_inclusive=False, high_inclusive=False)
    alpha = angle * _DEG
    for i, segment in enumerate((seg, lt.segment2, lt.segment3), 1):
        _v.non_negative(f"segment{i}.breaking_strength_kips", segment.breaking_strength_kips)
    cc = math.cos(alpha)
    ss = math.sin(alpha)
    c1 = ss / cc

    spring = lt.spring
    if spring is not None:
        spring = NonlinearSpring(**{
            field: _v.non_negative(f"spring.{field}", getattr(spring, field))
            for field in ("length_ft", "breaking_strength_kips", "ep1", "p1", "ep2", "p2")
        })
        if spring.ep1 and spring.ep2 in (0, spring.ep1):
            raise ValueError("active spring requires two distinct positive stretches")
    brkmp = 1000.0 * _v.positive("breaking strength", lt.brkm_kips)
    sk1, sk2, brspr = _spring_constants(spring)
    has_spring = spring is not None and spring.ep1 != 0.0
    sp = spring.length_ft if has_spring else 0.0
    line = _CatinbLine(s1, za, w, ea, sp, sk1, sk2, brspr, angle, fric)

    h = [0.0] * n
    t = [0.0] * n
    u = [0.0] * n
    ha = [0.0] * n
    z = [0.0] * n
    p = [0.0] * n

    for j in range(1, n):  # Fortran rows 2..N
        h[j] = brkmp * (j / fac) ** 2
        t[j], u[j], ha[j], z[j], p[j] = line.at_load(h[j], stored=True)

    # slack row (Fortran row 1)
    z[0] = (s1 - za) / (1.0 - ss)
    u[0] = z[0] * cc
    t[0] = w * (za - z[0] * ss)
    # At lift-off the full arc is suspended with the initial bed slope.
    # Keep this knot separate so the legacy 50 load rows retain their indices.
    lift_off = None
    if za > s1 * ss and s1 > za:
        load = w * (s1**2 - za**2) * cc / (2 * (za - s1 * ss))
        if 0 < load < h[-1]:
            lift_off = load, line.at_load(load)[1], load * c1
    return LineTable(
        h, t, u, ha, z, p, model="catinb", lift_off=lift_off, total_length_ft=s1,
        bottom_slope_deg=angle,
        suspended=line,
    )


def _stretc(h, s1, w, z, ea, fact, cc):
    """Subroutine STRETC: elastic stretch + anchor pull, grounded case.

    Returns ``(ue, ha)``: horizontal elastic elongation (ft) and bed-tangent
    anchor pull (lb). ``z`` is the grounded length, ``fact`` combines the
    bottom slope and friction.
    """
    tangent = h / cc
    if tangent > fact * w * z:
        ht = 2.0 * tangent - fact * w * z
        ueb = ht * z / (2.0 * ea) * cc
        ha = tangent - fact * w * z
    else:
        z0 = tangent / (fact * w)
        ueb = tangent * z0 / (2.0 * ea) * cc
        ha = 0.0
    z2 = s1 - z
    ue1 = h * z2 / ea
    return ue1 + ueb, ha


def _fulcat(lt: DynmoorLineType) -> LineTable:
    """Subroutine FULCAT: single segment to an elevated pile/bollard."""
    n = N_TABLE
    fac = (n - 1) / 0.8165
    seg = lt.segment1
    s = seg.length_ft
    w = seg.weight_water_lb_ft
    ea = seg.ea_lb
    zdep = lt.pile_height_ft  # DZ: pile top above ... (vertical offsets)
    zspan = lt.water_depth_ft  # Z: vertical distance between attachments
    brkmp = lt.brkm_kips * 1000.0

    sk1, sk2, brspr = _spring_constants(lt.spring)
    has_spring = lt.spring is not None and lt.spring.ep1 != 0.0
    sp = lt.spring.length_ft if has_spring else 0.0
    if has_spring and ea == 0.0:
        ea = 1.0e20  # "LR added"
    if ea == 0.0:
        ea = 1.0e20  # port guard: inextensible when EA is omitted

    c1 = s * s
    c2 = zspan * zspan
    d2 = c1 - c2
    y1 = zdep
    y2 = y1 + zspan

    h = [0.0] * n
    t = [0.0] * n
    u = [0.0] * n
    ha = [0.0] * n
    zb = [0.0] * n
    p = [0.0] * n

    for j in range(1, n):
        hj = brkmp * (j / fac) ** 2
        h[j] = hj
        c = hj / w
        s1 = math.sqrt(y1 * y1 + 2.0 * c * y1)
        s2 = math.sqrt(y2 * y2 + 2.0 * c * y2)
        st = s1 + s2
        taut_span = False
        if st > s:
            c3 = c * c
            b = c2 * c3 / d2 - d2 / 4.0
            rd = math.sqrt(c1 + 4.0 * b)
            s1 = (s - rd) / 2.0
            if s1 < 0.0:
                taut_span = True
            else:
                s2 = s - s1
                z2 = -c + math.sqrt(s2 * s2 + c3)
                t[j] = hj + w * z2
                zb[j] = 0.0
        else:
            zb[j] = s - st
            t[j] = hj + w * y2

        if not taut_span:
            span = c * (_func2(s1 / c) + _func2(s2 / c)) + zb[j]
            p[j] = -w * s1
        else:
            y = math.sqrt(c1 - c2) / (2.0 * c)
            span = 2.0 * c * _func2(y)
            t[j] = _func3(zspan, s, w, hj)
            vt = math.sqrt(t[j] ** 2 - hj * hj)
            p[j] = vt - w * s

        ha[j] = hj
        u[j] = span + hj * s / ea
        if has_spring:
            u[j] += _spring_stretch(hj, sk1, sk2, brspr) * sp / 100.0

    # At zero horizontal load both free legs hang vertically.
    anchor_leg = min(zdep, (s - zspan) / 2.0)
    t[0] = (zspan + anchor_leg) * w
    p[0] = -anchor_leg * w
    zb[0] = s - (zspan + 2.0 * anchor_leg)
    u[0] = zb[0]
    return LineTable(h, t, u, ha, zb, p, model="fulcat", total_length_ft=s)


def _catnry(lt: DynmoorLineType) -> LineTable:
    """Build the CATNRY table for a segmented line with optional buoy and clump.

    All calculation inputs are finite real scalars. Depth, lower segment
    weights and active breaking strengths are positive. Lengths, top weight,
    areas, moduli, friction, buoyancy, clump weight and spring data are
    nonnegative. Total length exceeds depth. An active spring needs two
    distinct positive stretches. A neutral top segment is straight under
    tension. The buoy rise is limited by the lower length and the fairlead.
    The clump position marks where bed contact changes the suspended load.
    """
    n = N_TABLE
    fac = float(n - 1)
    d = _v.positive("water_depth_ft", lt.water_depth_ft)
    s1 = _v.non_negative("segment1.length_ft", lt.segment1.length_ft)
    s2 = _v.non_negative("segment2.length_ft", lt.segment2.length_ft)
    s3 = _v.non_negative("segment3.length_ft", lt.segment3.length_ft)
    if s1 + s2 + s3 <= d:
        raise ValueError("CATNRY line length must exceed the water depth")
    # Validate before material factors or products can disguise a boolean
    # or overflow a NumPy integer. Zero stiffness denotes an inextensible leg.
    stiffness = []
    for name, segment in (("segment1", lt.segment1), ("segment2", lt.segment2),
                          ("segment3", lt.segment3)):
        _v.non_negative(f"{name}.weight_air_lb_ft", segment.weight_air_lb_ft)
        _v.non_negative(f"{name}.breaking_strength_kips", segment.breaking_strength_kips)
        area = _v.non_negative(f"{name}.area_in2", segment.area_in2)
        modulus = _v.non_negative(f"{name}.modulus_ksi", segment.modulus_ksi)
        stiffness.append(_v.non_negative(f"{name} EA", area * modulus * 1000) or 1.0e20)
    ea1, ea2, ea3 = stiffness
    w1 = _v.positive("segment1 weight in water", lt.segment1.weight_water_lb_ft)
    w2 = _v.positive("segment2 weight in water", lt.segment2.weight_water_lb_ft)
    w3 = (_v.non_negative("segment3 weight in water", lt.segment3.weight_water_lb_ft)
          if s3 else 1.0)
    friction = _v.non_negative("bottom_friction_percent", lt.bottom_friction_percent) / 100
    drag1 = friction * w1
    drag2 = friction * w2
    wb = _v.non_negative("buoy_buoyancy_kips", lt.buoy_buoyancy_kips) * 1000.0
    wc = _v.non_negative("clump_weight_kips", lt.clump_weight_kips) * 870.0
    spring = lt.spring
    if spring is not None:
        spring = NonlinearSpring(**{
            field: _v.non_negative(f"spring.{field}", getattr(spring, field))
            for field in ("length_ft", "breaking_strength_kips", "ep1", "p1", "ep2", "p2")
        })
        if spring.ep1 and spring.ep2 in (0, spring.ep1):
            raise ValueError("active spring requires two distinct positive stretches")
    brkmp = 1000.0 * _v.positive("breaking strength", lt.brkm_kips)
    sk1, sk2, brspr = _spring_constants(spring)
    has_spring = spring is not None and spring.ep1 != 0.0
    slsp = spring.length_ft if has_spring else 0.0

    slope = 0.0
    xi = 6.0

    h = [0.0] * n
    t = [0.0] * n
    u = [0.0] * n
    ha = [0.0] * n
    zz = [0.0] * n
    p = [0.0] * n

    for i in range(1, n):
        hi = brkmp * (i / fac) ** 2
        h[i] = hi
        b1 = w1 / hi
        b2 = w2 / hi
        b3 = w3 / hi
        # Without a buoy, touchdown may lie above the second joint.
        suspended = math.sqrt(d * (d + 2 / b3)) if b3 else math.inf
        if wb == 0 and suspended <= s3:
            z = s1 + s2 + (s3 - suspended)
            ue, ha[i] = _sub(s1, s2, s3, drag1, drag2, ea1, ea2, ea3, hi, z,
                             drag3=friction * w3)
            zz[i] = z
            t[i] = hi + w3 * d
            u[i] = z + math.asinh(b3 * suspended) / b3 + ue
            if has_spring:
                u[i] += _spring_stretch(hi, sk1, sk2, brspr) * slsp / 100.0
            xi = 0.0
            continue
        p1 = p2 = p3 = p4 = p5 = 0.0
        converged = False
        low_slope, high_slope = 0.0, math.inf
        for _ in range(100):
            p1 = max(slope, xi - b2 * s2)
            p2 = max(slope, xi - b2 * s2 - wc / hi)
            p3 = max(slope, xi - b2 * s2 - wc / hi - b1 * s1)
            p4 = max(b3 * s3 / 2.0, xi - wb / hi + b3 * s3)
            p5 = max(-b3 * s3 / 2.0, xi - wb / hi)
            delt1 = 1.0 if p1 > 0.0 else 0.0
            delt2 = 1.0 if p2 > 0.0 else 0.0
            delt3 = 1.0 if p3 > 0.0 else 0.0
            delt4 = 1.0 if p5 > -b3 * s3 / 2.0 else 0.0
            # Rationalize differences of nearly equal tensions on shallow
            # lines. The top leg always spans its full arc length, including
            # the straight, weightless limit.
            top_rise = s3 * (p4 + p5) / (_func1(p4) + _func1(p5))
            if b3:
                top_derivative = (p4 / _func1(p4) - p5 / _func1(p5)) / b3
            else:
                top_derivative = s3 / _func1(p4) ** 3
            d0 = (
                min(s2, xi / b2) * (xi + p1) / (_func1(xi) + _func1(p1))
                + min(s1, p2 / b1) * (p2 + p3) / (_func1(p2) + _func1(p3))
                + top_rise
            )
            # Accept the evaluated state, never an update with stale joint slopes.
            if abs(d - d0) <= 1e-10 * max(1.0, d):
                converged = True
                break
            dd0 = (
                1.0 / b2 * (xi / _func1(xi) - delt1 * p1 / _func1(p1))
                + 1.0 / b1 * (delt2 * p2 / _func1(p2) - delt3 * p3 / _func1(p3))
                + delt4 * top_derivative
            )
            # Rise increases with the joint slope. At a change of contact
            # a Newton step can jump back and forth across the solution.
            if d0 < d:
                low_slope = xi
            else:
                high_slope = xi
            trial = xi + (d - d0) / dd0 if dd0 > 0 else math.inf
            if low_slope < trial < high_slope:
                xi = trial
            elif math.isfinite(high_slope):
                xi = (low_slope + high_slope) / 2
            else:
                xi = max(1.0, 2 * low_slope)
        if not converged:
            raise ArithmeticError(
                f"no convergence in CATNRY after 100 iterations at table row {i + 1}"
            )
        # Subtract only the suspended part of each lower segment.
        z = max(0.0, s1 - p2 / b1) + max(0.0, s2 - xi / b2)
        ue, han = _sub(s1, s2, s3, drag1, drag2, ea1, ea2, ea3, hi, z)
        top_span = (_func2(p4) - _func2(p5)) / b3 if b3 else s3 / _func1(p4)
        ui = (
            z
            + 1.0 / b2 * (_func2(xi) - _func2(p1))
            + 1.0 / b1 * (_func2(p2) - _func2(p3))
            + top_span
            + ue
        )
        u[i] = ui
        if has_spring:
            stretch = _spring_stretch(hi, sk1, sk2, brspr)
            u[i] = ui + stretch * slsp / 100.0
        tn1 = hi * _func1(xi)
        tn2 = hi * _func1(p4)
        t[i] = max(tn1, tn2)
        zz[i] = z
        ha[i] = han
        if p2 > 0.0:
            p[i] = hi * p3
        elif p1 > 0.0:
            p[i] = -wc + hi * p1
            if z > 0.0:
                p[i] = 0.0
        else:
            p[i] = -wc
            if z > 0.0:
                p[i] = 0.0

    # At zero H, only the hanging length below each joint loads it. A clump
    # exactly at touchdown is supported by the bed. The buoy can support the
    # lower leg and part of the top leg, with maximum tension at either end.
    # The weighted legs hang vertically. A neutral leg can still have span.
    def lower_weight(rise):
        return min(rise, s2) * w2 + (wc + (rise - s2) * w1 if rise > s2 else 0.0)

    rise = max(0.0, d - s3)
    lower = lower_weight(rise)
    if wb > lower:
        # Limit of the CATNRY buoy branch: the top leg hangs on both sides
        # of its low point, with the buoy at most level with the fairlead.
        lo, high = rise, min(d, s1 + s2)
        for _ in range(50):
            rise = (lo + high) / 2
            if lower_weight(rise) + (s3 - d + rise) * w3 / 2 < wb:
                lo = rise
            else:
                high = rise
        rise = high
        joint_pull = wb - (s3 - d + rise) * w3 / 2
        if rise == s1 + s2:
            # The anchor takes the buoy's residual pull once all lower
            # line and the clump are suspended.
            lower = joint_pull
            p[0] = max(0.0, lower - (s1 * w1 + s2 * w2 + wc))
        else:
            lower = min(lower_weight(rise), joint_pull)
        t[0] = max(lower, (s3 + d - rise) * w3 / 2)
        grounded_top = 0.0
    else:
        t[0] = max(lower, lower + min(d, s3) * w3 - wb)
        grounded_top = max(0.0, s3 - d) if w3 else 0.0
    zz[0] = s1 + s2 - rise + grounded_top
    u[0] = zz[0]
    if w3 == 0:
        u[0] += math.sqrt(max(0.0, s3**2 - (d - rise)**2))
    return LineTable(h, t, u, ha, zz, p, model="catnry", total_length_ft=s1 + s2 + s3,
                     clump_position_ft=s1 if wc else 0.0)


def _sub(s1, s2, s3, drag1, drag2, ea1, ea2, ea3, h, z, *, drag3=0.0):
    """Subroutine SUB: elastic stretch + horizontal anchor pull, 3-segment.

    ``z`` is the grounded length. The drag gradients are friction coefficient
    times submerged weight (lb/ft) on each grounded segment. Returns ``(ue, ha)``.
    """
    stretch = 0.0
    pull = h
    for length, start, drag, ea in ((s3, s1 + s2, drag3, ea3),
                                   (s2, s1, drag2, ea2), (s1, 0, drag1, ea1)):
        grounded = min(length, max(0.0, z - start))
        stretch += (length - grounded) * h / ea
        # Integrate tension only over the moving part of the bed contact.
        moving = min(grounded, pull / drag) if drag else grounded
        end = max(0.0, pull - grounded * drag)
        stretch += moving * (pull + end) / (2 * ea)
        pull = end
    return stretch, pull


def build_line_table(line_type: DynmoorLineType) -> LineTable:
    """Build the 50-row load-excursion table for a line type.

    The middle length and pile height are finite nonnegative real scalars.
    Dispatch follows the legacy main program (DO 30):
    3 segments (``S2 >= 5``) -> ``CATNRY``; single segment with
    ``pile_height_ft > 0`` -> ``FULCAT``; else ``CATINB``.
    """
    pile_height = _v.non_negative("pile_height_ft", line_type.pile_height_ft)
    if _v.non_negative("segment2.length_ft", line_type.segment2.length_ft) >= 5.0:
        return _catnry(line_type)
    if pile_height > 0.0:
        return _fulcat(line_type)
    return _catinb(line_type)


# ---------------------------------------------------------------------------
# Table lookups (INTERP / ANPULL / QINTER) and pretension setup
# ---------------------------------------------------------------------------


def _check_excursion(table: LineTable):
    """Check six finite 50-row columns and slope. Loads H, T and span are nonnegative."""
    # Report nonfinite reactions before checking the common table length.
    columns = {}
    for name in ("h", "ha", "p", "t", "u", "z"):
        validate = _v.non_negative_values if name in ("h", "t", "u") else _v.finite_values
        columns[name] = validate(f"table.{name}", getattr(table, name, None))
    for name, values in columns.items():
        if values.shape != (N_TABLE,):
            raise ValueError(f"table.{name} must have {N_TABLE} rows")
    _v.finite("table.bottom_slope_deg", table.bottom_slope_deg)
    return columns


def interp_table(table: LineTable, distance_ft: float) -> tuple[float, float]:
    """Return horizontal and peak tension in lb at a finite nonnegative span.

    The span in ft must be within the table reach. All six columns have
    50 finite real entries. Slope is finite, length and any clump position
    are nonnegative. Exact rows and spans below the slack row need no fit.
    Linear and quadratic fits across clump pickup are unsupported.
    """
    _check_excursion(table)
    return _interp_tensions(table, distance_ft)


def _interp_tensions(table: LineTable, distance_ft: float) -> tuple[float, float]:
    """Evaluate a checked table at a finite nonnegative span within its reach."""
    length = _v.non_negative("table.total_length_ft", table.total_length_ft)
    clump = _v.in_range("table.clump_position_ft", table.clump_position_ft, 0, length)
    # Admit one arithmetic rounding step at the endpoint.
    distance_ft = _v.in_range("excursion", distance_ft, 0, math.nextafter(table.u[-1], math.inf))
    idx = next((i for i, span in enumerate(table.u) if span >= distance_ft), N_TABLE - 1)
    if idx == 0 or distance_ft >= table.u[idx]:
        return table.h[idx], table.t[idx]

    quadratic = idx >= 4  # Legacy INTERP uses three points from row 5 onward.
    if clump:
        # Z reaches the joint while the bed still supports some or all of
        # the clump. No interpolant through these rows resolves that transfer.
        contact = table.z[idx - (2 if quadratic else 1):idx + 1]
        tolerance = 1e-10 * max(1.0, length)
        if min(contact) - tolerance <= clump <= max(contact) + tolerance:
            raise ValueError("cannot interpolate tension across clump pickup")
    if quadratic:
        x1, x2, x3 = table.u[idx - 2], table.u[idx - 1], table.u[idx]
        hten = _qintrp(
            distance_ft, x1, x2, x3, table.h[idx - 2], table.h[idx - 1], table.h[idx]
        )
        tens = _qintrp(
            distance_ft, x1, x2, x3, table.t[idx - 2], table.t[idx - 1], table.t[idx]
        )
        if hten < 0.0:
            hten = 0.0
        if tens < table.t[0]:
            tens = table.t[0]
        return hten, tens
    dh = table.h[idx] - table.h[idx - 1]
    dt = table.t[idx] - table.t[idx - 1]
    dx = table.u[idx] - table.u[idx - 1]
    xx3 = distance_ft - table.u[idx - 1]
    return table.h[idx - 1] + dh * xx3 / dx, table.t[idx - 1] + dt * xx3 / dx


def _lagrange(x, points):
    """Value at ``x`` of the polynomial through ``points`` of (abscissa, value)."""
    return sum(value * math.prod((x - xj) / (xi - xj)
                                 for j, (xj, _) in enumerate(points) if j != i)
               for i, (xi, value) in enumerate(points))


def _anchor_reaction(table: LineTable, x: float, *, by_span: bool) -> tuple[float, float]:
    """Return vertical pull and bed contact for a finite nonnegative load or span.

    A LineTable has six finite 50-row columns, a finite slope, and optionally
    the CATINB lift-off and uniform-line data. The selector is internal.
    """
    columns = _check_excursion(table)
    angle = math.radians(table.bottom_slope_deg)
    line = table.suspended
    if line is not None:
        _v.finite_values("table.suspended", line)
    if table.lift_off is not None:
        load, span, vertical = _v.finite_values("table.lift_off", table.lift_off).tolist()
        if line is None:
            raise ValueError("CATINB lift-off requires line parameters")
    axis = table.u if by_span else table.h
    name = "excursion" if by_span else "horizontal tension"
    x = _v.in_range(name, x, 0, math.nextafter(axis[-1], math.inf))
    rows = list(zip(axis, table.vertical_anchor_pull_lb, table.z))
    if x <= axis[0]:
        return rows[0][1:]
    if x >= axis[-1]:
        return rows[-1][1:]
    if table.lift_off is not None and math.isclose(x, span if by_span else load, rel_tol=1e-14):
        return vertical, 0.0
    right = next(i for i, row in enumerate(rows) if row[0] >= x)
    if x == rows[right][0]:
        return rows[right][1:]
    if line is not None:
        # Invert the same reach that generated the rows. The bracket may
        # straddle either the friction cutoff or lift-off.
        if by_span:
            low, high = columns["h"][right - 1:right + 1].tolist()
            while True:
                mid = low + (high - low) / 2
                if mid == low or mid == high:
                    break
                if line.at_load(mid)[1] < x:
                    low = mid
                else:
                    high = mid
            x = high
        _, _, tangent, contact, normal = line.at_load(x)
        return tangent * math.sin(angle) + normal * math.cos(angle), contact
    # Tables without uniform-line geometry retain their three-row stencil.
    start = max(0, right - 2)
    points = rows[start:start + 3]
    pull = _lagrange(x, [(xi, v) for xi, v, _ in points])
    grounded = _lagrange(x, [(xi, z) for xi, _, z in points])
    return pull, max(0.0, grounded)


def anchor_pull(table: LineTable, horizontal_lb: float) -> tuple[float, float]:
    """Subroutine ANPULL: (global vertical anchor pull lb, grounded length ft)
    at a given horizontal fairlead tension.

    Raises ValueError above the table's last horizontal tension (or for a
    negative or nonfinite tension): the table has no qualified row there, and
    quadratic extrapolation reported an unbounded anchor pull (#4278 item 39).
    """
    return _anchor_reaction(table, horizontal_lb, by_span=False)


def qinter_table(table: LineTable, distance_ft: float) -> tuple[float, float]:
    """Subroutine QINTER: (grounded length ft, global vertical anchor pull kips)
    at a finite nonnegative fairlead-anchor distance. Uses the same excursion
    range and slack row as interp_table. For coordinate inputs, obtain the
    distance with ``table.span_from_coordinates(fairlead, anchor)``."""
    pull, grounded = _anchor_reaction(table, distance_ft, by_span=True)
    return grounded, pull / 1000.0


@dataclass(frozen=True)
class PretensionSolution:
    """Pretension setup for one line (main program DO 50 block)."""

    pretension_lb: float  # PT (total tension)
    horizontal_distance_ft: float  # USTAR: fairlead->anchor horizontal
    horizontal_tension_lb: float  # HORTN at pretension
    fairlead_angle_deg: float  # BETA: line angle with horizontal
    anchor_x_ft: float  # XAN
    anchor_y_ft: float  # YAN


def solve_pretension(
    line: DynmoorLine, line_type: DynmoorLineType, table: LineTable
) -> PretensionSolution:
    """Place the anchor so the line carries its specified pretension.

    A positive integer line type, finite coordinates and bearing, and a
    finite nonnegative percentage of positive breaking strength are required.
    The target must lie between the slack tension and the final tension
    (exclusive at the upper bound) in a table accepted by ``interp_table``.
    A clump pickup interval cannot establish an anchor position.
    """
    _v.positive("line_type", line.line_type)
    if not isinstance(line.line_type, Integral):
        raise ValueError("line_type must be an integer")
    x = _v.finite("fairlead_x_ft", line.fairlead_x_ft)
    y = _v.finite("fairlead_y_ft", line.fairlead_y_ft)
    gamma = _v.finite("angle_deg", line.angle_deg) * _DEG
    percent = _v.non_negative("pretension_percent", line.pretension_percent)
    lb_per_percent = _v.positive("lb per percent", line_type.brkm_kips * 10.0)
    pt = _v.non_negative("pretension_lb", percent * lb_per_percent)
    columns = _check_excursion(table)
    tensions, spans = columns["t"], columns["u"]
    # Compare in the input units. Multiplying back to pounds can move an
    # exact stored row into the unsupported pickup interval by one ulp.
    percentages = tensions / lb_per_percent
    k = next((i for i, value in enumerate(percentages) if value > percent), None)
    if k is None:
        raise ValueError(
            f"pretension {pt / 1000.0:.1f} kips too large ... off table"
        )
    if k == 0:
        raise ValueError(f"pretension {pt / 1000.0:.1f} kips too small ... off table")
    if percent == percentages[k - 1]:
        pt = float(tensions[k - 1])
        ustar = float(spans[k - 1])
    else:
        # A quadratic fitted with the axes exchanged is not the inverse.
        # Bisect the actual restoring curve inside the bracketing rows.
        lo, hi = spans[k - 1:k + 1].tolist()
        for _ in range(60):
            ustar = (lo + hi) / 2
            if ustar == lo or ustar == hi:
                break
            if _interp_tensions(table, ustar)[1] < pt:
                lo = ustar
            else:
                hi = ustar
    hortn, _ = _interp_tensions(table, ustar)
    vtctn = math.sqrt(pt * pt - hortn * hortn)
    beta = math.atan2(vtctn, hortn) / _DEG
    xan = x + ustar * math.cos(gamma)
    yan = y + ustar * math.sin(gamma)
    return PretensionSolution(pt, ustar, hortn, beta, xan, yan)


def anchor_position(line: DynmoorLine, horizontal_distance_ft: float):
    """Anchor coordinates for a fairlead-anchor distance along the line."""
    _v.non_negative("horizontal_distance_ft", horizontal_distance_ft)
    gamma = line.angle_deg * _DEG
    return (
        line.fairlead_x_ft + horizontal_distance_ft * math.cos(gamma),
        line.fairlead_y_ft + horizontal_distance_ft * math.sin(gamma),
    )


# ---------------------------------------------------------------------------
# Static restoring force (RFORCE)
# ---------------------------------------------------------------------------


@dataclass
class RestoringForceResult:
    """Mooring restoring forces at a vessel offset (subroutine RFORCE)."""

    surge_lb: float  # FC(1), body frame, + fwd
    sway_lb: float  # FC(2), body frame, + stbd
    yaw_lb_ft: float  # FC(3)
    horizontal_tensions_lb: list[float]  # HF per line
    total_tensions_lb: list[float]  # TT per line
    max_tension_line: Optional[int]  # 1-based, or None when no lines are active


def restoring_force(
    lines: Sequence[DynmoorLine],
    tables: Sequence[LineTable],
    anchors: Sequence[tuple[float, float]],
    surge_ft: float,
    sway_ft: float,
    yaw_rad: float,
    broken: Optional[Sequence[int]] = None,
) -> RestoringForceResult:
    """Subroutine RFORCE: line tensions + restoring force at an offset.

    ``anchors`` are (XAN, YAN) pairs; ``broken`` is an optional list of
    1-based line numbers carrying zero load (broken-line option).
    """
    def index(name, value, size):
        if isinstance(value, bool) or not isinstance(value, Integral) or not 1 <= value <= size:
            raise ValueError(f"{name} must be an integer in 1..{size}")
        return int(value)

    broken_set = {index("broken", number, len(lines)) for number in (() if broken is None else broken)}
    types = [index("line_type", line.line_type, len(tables)) for line in lines]
    c = math.cos(yaw_rad)
    s = math.sin(yaw_rad)
    fcx = fcy = xmz = 0.0
    hf: list[float] = []
    tt: list[float] = []
    for i, line in enumerate(lines):
        if i + 1 in broken_set:
            hf.append(0.0)
            tt.append(0.0)
            continue
        xc = surge_ft + line.fairlead_x_ft * c - line.fairlead_y_ft * s
        yc = sway_ft + line.fairlead_x_ft * s + line.fairlead_y_ft * c
        xan, yan = anchors[i]
        table = tables[types[i] - 1]
        hd = table.span_from_coordinates((xc, yc), anchors[i])
        hff, tnn = interp_table(table, hd)
        hf.append(hff)
        tt.append(tnn)
        if hd == 0.0:
            continue  # No horizontal direction; retain total tension for ranking.
        fx = (xan - xc) * hff / hd
        fy = (yan - yc) * hff / hd
        cmz = fy * (line.fairlead_x_ft * c - line.fairlead_y_ft * s) - fx * (
            line.fairlead_y_ft * c + line.fairlead_x_ft * s
        )
        fcx += fx
        fcy += fy
        xmz += cmz
    ffc = fcx * c + fcy * s
    flc = fcy * c - fcx * s
    active_lines = (no for no in range(1, len(tt) + 1) if no not in broken_set)
    itmax = max(active_lines, key=lambda no: tt[no - 1], default=None)
    return RestoringForceResult(ffc, flc, xmz, hf, tt, itmax)


# ---------------------------------------------------------------------------
# Fenders (FENDER)
# ---------------------------------------------------------------------------


@dataclass(frozen=True)
class Fender:
    """One fender: station, initial gap and 4-point force-deflection curve.

    ``deflections_ft`` / ``forces_kips`` are the (E, F) breakpoints; the
    curve is piecewise linear through the origin and extrapolates beyond
    the last point with the last-segment stiffness.
    """

    station_x_ft: float  # XF: + fwd of midship
    initial_gap_ft: float  # EO
    deflections_ft: tuple[float, float, float, float]
    forces_kips: tuple[float, float, float, float]

    def stiffnesses(self) -> tuple[float, float, float, float]:
        e, f = self.deflections_ft, self.forces_kips
        return (
            f[0] / e[0],
            (f[1] - f[0]) / (e[1] - e[0]),
            (f[2] - f[1]) / (e[2] - e[1]),
            (f[3] - f[2]) / (e[3] - e[2]),
        )


def _require_finite(**values: float) -> None:
    for name, value in values.items():
        if not math.isfinite(value):
            raise ValueError(f"{name} must be finite")


def _require_positive(**values: float) -> None:
    for name, value in values.items():
        if not math.isfinite(value) or value <= 0:
            raise ValueError(f"{name} must be finite and positive")


def fender_forces(
    fenders: Sequence[Fender], sway_ft: float, yaw_rad: float, side: int = 1
):
    """Subroutine FENDER: (sway force lb, yaw moment lb-ft, per-fender kips).

    ``side`` is ISIDE: fenders engage for positive local deflection when
    ``side >= 0``, negative when ``side < 0``.
    """
    _require_finite(sway_ft=sway_ft, yaw_rad=yaw_rad, side=side)
    per_fender: list[float] = []
    for fen in fenders:
        _require_finite(station_x_ft=fen.station_x_ft, initial_gap_ft=fen.initial_gap_ft)
        gap = -fen.initial_gap_ft if side < 0 else fen.initial_gap_ft
        y = sway_ft + fen.station_x_ft * yaw_rad - gap
        engaged = (y < 0.0) if side < 0 else (y > 0.0)
        if not engaged:
            per_fender.append(0.0)
            continue
        e = fen.deflections_ft
        f = fen.forces_kips
        sk = fen.stiffnesses()
        yab = abs(y)
        if yab >= e[2]:
            fy = (f[2] + sk[3] * (yab - e[2])) * yab / (-y)
        elif yab >= e[1]:
            fy = (f[1] + sk[2] * (yab - e[1])) * yab / (-y)
        elif yab >= e[0]:
            fy = (f[0] + sk[1] * (yab - e[0])) * yab / (-y)
        else:
            fy = sk[0] * (-y)
        per_fender.append(fy)
    fl = sum(1000.0 * fy for fy in per_fender)
    fmz = sum(
        1000.0 * fen.station_x_ft * fy for fen, fy in zip(fenders, per_fender)
    )
    return fl, fmz, per_fender


# ---------------------------------------------------------------------------
# Static wind force (WINDAF / WCOEF + OSCILL wind term)
# ---------------------------------------------------------------------------

_WCOEF_STEPS = (
    (50.0, 1.1),
    (100.0, 1.2),
    (150.0, 1.3),
    (200.0, 1.37),
    (250.0, 1.43),
    (300.0, 1.48),
    (350.0, 1.52),
    (400.0, 1.56),
    (450.0, 1.60),
    (500.0, 1.63),
    (550.0, 1.67),
    (600.0, 1.7),
    (650.0, 1.72),
    (700.0, 1.75),
    (750.0, 1.77),
    (800.0, 1.79),
    (850.0, 1.8),
)


def wind_height_coefficient(height_ft: float) -> float:
    """Subroutine WCOEF: wind height coefficient step table.

    The legacy cascade leaves CH undefined at exactly 50 ft; this port
    treats ``height <= 50`` as 1.0.
    """
    _v.positive("height_ft", height_ft)
    _require_finite(height_ft=height_ft)
    ch = 1.0
    for threshold, value in _WCOEF_STEPS:
        if height_ft > threshold:
            ch = value
    return ch


@dataclass(frozen=True)
class WindArea:
    """One windage area card (WINDAF): width x height at a VCG above keel."""

    width_ft: float  # AW
    height_ft: float  # AH
    vca_above_keel_ft: float  # VCA: vertical center of area
    shape_coefficient: float  # CS
    lever_arm_ft: float = 0.0  # CLA (+ fwd), lateral areas only


@dataclass(frozen=True)
class WindLoadModel:
    """100-knot wind force sums (WNFF/WNFL/WNMY of COMMON /WNF/), kips."""

    frontal_force_100kt_kips: float  # SUM1
    lateral_force_100kt_kips: float  # SUM3
    yaw_moment_100kt_kip_ft: float  # SUM5


def build_wind_model(
    frontal_areas: Sequence[WindArea],
    lateral_areas: Sequence[WindArea],
    draft_ft: float,
) -> WindLoadModel:
    """Subroutine WINDAF: per-area force ``0.0338 * Ch * Cs * A`` (kips at
    100 knots), height coefficient at ``VCA - draft`` above the waterline."""

    def force(area: WindArea) -> float:
        _require_positive(width_ft=area.width_ft, height_ft=area.height_ft)
        ch = wind_height_coefficient(area.vca_above_keel_ft - draft_ft)
        return 0.0338 * ch * area.shape_coefficient * (area.height_ft * area.width_ft)

    sum1 = sum(force(a) for a in frontal_areas)
    sum3 = sum(force(a) for a in lateral_areas)
    sum5 = sum(force(a) * a.lever_arm_ft for a in lateral_areas)
    return WindLoadModel(sum1, sum3, sum5)


def static_wind_force(
    model: WindLoadModel,
    wind_speed_knots: float,
    wind_direction_deg: float,
    yaw_rad: float = 0.0,
):
    """Steady wind force (lb, lb, lb-ft) as applied in OSCILL:
    ``FWD = -(WNFF cos, WNFL sin, WNMY sin)(theta_rel) * V^2/10``."""
    _v.non_negative("wind_speed_knots", wind_speed_knots)
    _require_finite(wind_direction_deg=wind_direction_deg, yaw_rad=yaw_rad)
    thetr = wind_direction_deg * _DEG - yaw_rad
    fac = wind_speed_knots * wind_speed_knots / 10.0
    return (
        -model.frontal_force_100kt_kips * math.cos(thetr) * fac,
        -model.lateral_force_100kt_kips * math.sin(thetr) * fac,
        -model.yaw_moment_100kt_kip_ft * math.sin(thetr) * fac,
    )


def anchor_holding_power(line_type: DynmoorLineType) -> tuple[float, float]:
    """(mud, sand) horizontal anchor holding power, kips
    (``HMUD = AEF * WA0``, ``HSAND = SEF * WA0``)."""
    return (
        line_type.anchor_mud_efficiency * line_type.anchor_weight_kips,
        line_type.anchor_sand_efficiency * line_type.anchor_weight_kips,
    )


# ---------------------------------------------------------------------------
# Passing-ship forces (PARSHIP / PERSHIP + the OSCILL sweep wrapper)
# ---------------------------------------------------------------------------

_PARSHIP_RHO = 1.9905  # slug/ft^3, as in PARSHIP
_PARSHIP_PI = 3.1415279  # legacy typo'd PI, preserved
_PARSHIP_NT = 50


def parship_forces(
    moored_length_ft: float,
    passing_length_ft: float,
    separation_ft: float,
    water_depth_ft: float,
    stagger_ft: float,
    speed_fps: float,
    moored_midship_area_ft2: float,
    passing_midship_area_ft2: float,
) -> "PassingForce":
    """Subroutine PARSHIP (Wang 1975): parallel passing-ship forces.

    ``stagger_ft`` is the along-track position of the passing ship
    (midship-to-midship, XI in the source); ``speed_fps`` is the speed
    over ambient (SOA, ft/s). Returns surge/sway lb and yaw lb-ft.

    The passing hull is split into ``NT`` equal intervals of ``L2 / NT``
    over the exact passer length (Wang 1975; Varyani et al., MARSIM'03,
    Eqs. 2.4-2.9). The legacy code truncated ``L2`` to a whole foot, placed
    stations at ``(i * L2) // NT`` (uneven intervals) and weighted them with
    the step ``L2 // NT``; when ``L2`` was not a multiple of 50 ft this was
    wrong by an amount with no fixed bound or sign (issue 5972).
    Legacy quirk preserved: ``PI = 3.1415279``.
    """
    _require_positive(
        moored_length_ft=moored_length_ft, passing_length_ft=passing_length_ft,
        separation_ft=separation_ft, water_depth_ft=water_depth_ft,
        moored_midship_area_ft2=moored_midship_area_ft2,
        passing_midship_area_ft2=passing_midship_area_ft2,
    )
    _require_finite(stagger_ft=stagger_ft, speed_fps=speed_fps)
    l1 = moored_length_ft
    a1 = moored_midship_area_ft2
    a2 = passing_midship_area_ft2
    nt = _PARSHIP_NT
    l2 = float(passing_length_ft)
    step = l1 / nt
    step2 = l2 / nt
    x1 = [i * l1 / nt - l1 / 2.0 for i in range(nt + 1)]
    x2 = [i * l2 / nt - l2 / 2.0 for i in range(nt + 1)]

    def ds1(x: float) -> float:
        return -8.0 * x / (l1 * l1) * a1

    def s1ds1(x: float) -> float:
        return (-8.0 * x / (l1 * l1) * a1 * x) + (
            (1.0 - 4.0 * x * x / (l1 * l1)) * a1
        )

    def y_funcs(x: float, xx: float, eta: float) -> tuple[float, float]:
        """Subroutine Y: kernel pair (func1 -> sway, func2 -> surge)."""
        base = -8.0 * xx / (l2 * l2) * a2
        den = ((xx - x + stagger_ft) ** 2 + eta * eta) ** 1.5
        return base / den, base * (xx - x + stagger_ft) / den

    def simpson(x: float, eta: float) -> tuple[float, float]:
        """Subroutine SIMPSON over the passing-ship stations."""
        f1, f2 = y_funcs(x, x2[0], eta)
        sum1, sum2 = f1, f2
        f1, f2 = y_funcs(x, x2[nt], eta)
        sum1 += f1
        sum2 += f2
        for i in range(1, nt, 2):
            f1, f2 = y_funcs(x, x2[i], eta)
            sum1 += 4.0 * f1
            sum2 += 4.0 * f2
        for j in range(2, nt - 1, 2):
            f1, f2 = y_funcs(x, x2[j], eta)
            sum1 += 2.0 * f1
            sum2 += 2.0 * f2
        return sum1 * step2 / 3.0, sum2 * step2 / 3.0

    surge = sway = yaw = 0.0
    u2 = speed_fps * speed_fps
    for n in range(-10, 11):  # finite-depth image sources
        eta = math.sqrt(separation_ft**2 + 4.0 * n * n * water_depth_ft**2)
        deep_surge = deep_sway = deep_yaw = 0.0
        for x, weight in _parship_stations(x1, nt):
            del_sway, del_surge = simpson(x, eta)
            deep_surge += weight * ds1(x) * del_surge
            deep_sway += weight * ds1(x) * del_sway
            deep_yaw += weight * s1ds1(x) * del_sway
        deep_surge = step / 3.0 * deep_surge * _PARSHIP_RHO * u2 / (2.0 * _PARSHIP_PI)
        deep_sway = step / 3.0 * deep_sway * _PARSHIP_RHO * u2 * eta / _PARSHIP_PI
        deep_yaw = step / 3.0 * deep_yaw * _PARSHIP_RHO * u2 * eta / _PARSHIP_PI
        surge += deep_surge
        sway += deep_sway / eta
        yaw += deep_yaw / eta
    sway *= separation_ft
    yaw *= separation_ft
    return PassingForce(surge, sway, yaw)


def _parship_stations(x1: list[float], nt: int):
    """Moored-ship Simpson stations in the legacy summation order."""
    yield x1[0], 1.0
    yield x1[nt], 1.0
    for i in range(1, nt, 2):
        yield x1[i], 4.0
    for j in range(2, nt - 1, 2):
        yield x1[j], 2.0


_PERSHIP_RHO = 62.4  # lb/ft^3
_PERSHIP_POLY = {
    # x/L bin -> (surge poly, sway poly, yaw poly), highest power first
    (-2.0, -1.0): (
        (1.419, 9.0382, 20.849, 20.649, 7.6018),
        (-9.7937, -69.192, -187.36, -241.7, -148.4, -35.033),
        (3.731, 27.595, 79.179, 109.54, 72.6, 18.243),
    ),
    (-1.0, 0.0): (
        (6.7137, 17.523, 13.05, 1.0989, -0.9719),
        (-20.71, -51.384, -37.299, -3.4041, 3.2853, -0.3051),
        (17.298, 52.456, 49.428, 11.82, -2.081, 0.2464),
    ),
    (0.0, 1.0): (
        (1.1534, -7.087, 7.8348, -0.6277, -0.9807),
        (-7.6176, 25.002, -24.951, 4.5771, 3.3527, -0.2989),
        (5.7009, -21.431, 23.595, -5.5488, -2.4947, 0.225),
    ),
    (1.0, 2.0): (
        (-0.0334, -0.5831, 3.5534, -6.3502, 3.7323),
        (-0.539, 4.2775, -14.152, 23.885, -20.221, 6.8103),
        (0.6101, -5.9171, 21.92, -38.921, 33.14, -10.778),
    ),
}


def _polyval(coeffs: Sequence[float], x: float) -> float:
    value = 0.0
    for c in coeffs:
        value = value * x + c
    return value


def pership_forces(
    moored_length_ft: float,
    moored_displacement_kips: float,
    passing_length_ft: float,
    passing_draft_ft: float,
    passing_displacement_kips: float,
    stagger_ft: float,
    speed_fps: float,
    water_depth_ft: float,
    separation_ft: float,
) -> "PassingForce":
    """Subroutine PERSHIP (v6.00, Nov 2006): perpendicular passing forces.

    Regression coefficients and stagger shape functions fitted to U.S.
    Naval Academy model-test data (D. Kriebel, 2005/2006). ``stagger_ft``
    is XI = (x/L)*L of the passing ship's track intersection; forces are
    zero outside ``-2 <= x/L <= 2`` (the caller's cutoff in the legacy
    time loop).
    """
    _require_positive(
        moored_length_ft=moored_length_ft, passing_length_ft=passing_length_ft,
        moored_displacement_kips=moored_displacement_kips,
        passing_displacement_kips=passing_displacement_kips,
        passing_draft_ft=passing_draft_ft, water_depth_ft=water_depth_ft,
        separation_ft=separation_ft,
    )
    if passing_draft_ft >= water_depth_ft:
        raise ValueError("passing_draft_ft must be below water_depth_ft")
    _require_finite(stagger_ft=stagger_ft, speed_fps=speed_fps)
    dr = passing_displacement_kips / moored_displacement_kips
    t_over_wd = passing_draft_ft / water_depth_ft
    cls_over_sl = separation_ft / moored_length_ft
    cx = 0.0043 * dr * math.exp(2.3 * t_over_wd) * math.exp(
        -1.8 * (cls_over_sl - 0.5)
    )
    cy = 0.0044 * dr * math.exp(4.0 * t_over_wd) * math.exp(
        -1.6 * (cls_over_sl - 0.5)
    )
    cm = 0.0007 * dr * math.exp(3.7 * t_over_wd) * math.exp(
        -2.0 * (cls_over_sl - 0.5)
    )
    fnormal = 0.5 * _PERSHIP_RHO * passing_length_ft * passing_draft_ft * (
        speed_fps * speed_fps
    ) / GRAVITY_FT_S2
    fnormalm = fnormal * passing_length_ft
    xnormal = fnormal * cx
    ynormal = fnormal * cy
    mnormal = fnormalm * cm
    x_over_l = stagger_ft / moored_length_ft
    for (lo, hi), (psurge, psway, pyaw) in _PERSHIP_POLY.items():
        inside = (lo <= x_over_l < hi) or (hi == 2.0 and lo <= x_over_l <= hi)
        if inside:
            return PassingForce(
                _polyval(psurge, x_over_l) * xnormal,
                _polyval(psway, x_over_l) * ynormal,
                _polyval(pyaw, x_over_l) * mnormal,
            )
    return PassingForce(0.0, 0.0, 0.0)


@dataclass(frozen=True)
class PassingForce:
    """Passing-ship force sample: surge/sway in lb, yaw in lb-ft."""

    surge_lb: float
    sway_lb: float
    yaw_lb_ft: float


@dataclass(frozen=True)
class PassingSweepSample:
    """One row of the passing-ship force history (the legacy .PAS file)."""

    step: int
    x_over_l: float
    surge_lb: float
    sway_lb: float
    yaw_lb_ft: float


def passing_ship_sweep(
    mode: str,
    nsteps: int,
    start_step: int,
    direction: float,
    speed_knots: float,
    moored_length_ft: float,
    moored_beam_ft: float,
    moored_displacement_kips: float,
    passing_length_ft: float,
    passing_beam_ft: float,
    separation_ft: float,
    water_depth_ft: float,
    current_knots: float = 0.0,
    current_direction_deg: float = 0.0,
    moored_midship_area_ft2: float = 0.0,
    passing_midship_area_ft2: float = 0.0,
    passing_draft_ft: float = 0.0,
    passing_displacement_kips: float = 0.0,
) -> list[PassingSweepSample]:
    """Passing-ship force time history (the OSCILL wrapper around
    PARSHIP/PERSHIP; one step = one second at the legacy DT = 1).

    ``mode`` is "parallel" (IMOVSH = 1) or "perpendicular" (IMOVSH = 2);
    ``direction`` is DIR (+/-1); speeds in knots. Stagger position
    ``x/L = DIR*((i - ISTAR)*SOG - 2 L)/L``; forces are zero (and no sample
    is emitted, matching the .PAS file) outside ``|x/L| <= 2``. Raises on
    the legacy separation guards.
    """
    if mode not in ("parallel", "perpendicular"):
        raise ValueError(f"mode must be parallel or perpendicular, got {mode!r}")
    _require_positive(moored_length_ft=moored_length_ft, separation_ft=separation_ft,
                      moored_beam_ft=moored_beam_ft, passing_beam_ft=passing_beam_ft)
    _require_finite(current_knots=current_knots, current_direction_deg=current_direction_deg)
    if direction not in (-1, 1):
        raise ValueError("direction must be -1 or 1")
    if not math.isfinite(speed_knots) or speed_knots < 0:
        raise ValueError("speed_knots must be finite and >= 0")
    if mode == "parallel":
        if separation_ft <= passing_beam_ft / 2.0 + moored_beam_ft / 2.0:
            raise ValueError(
                "centerline to centerline separation distance is too small"
            )
    else:
        if separation_ft <= moored_length_ft / 2.0:
            raise ValueError(
                "centerline to bow/stern separation distance is too small"
            )
    sog = speed_knots * KNOTS_TO_FPS_MAIN
    cv = current_knots * KNOTS_TO_FPS_ENVIN
    soa = sog * direction + cv * math.cos(
        current_direction_deg * (3.1415927 / 180.0)
    )
    samples: list[PassingSweepSample] = []
    for i in range(start_step, nsteps + 1):
        xloc = direction * ((i - start_step) * sog - moored_length_ft * 2.0) / (
            moored_length_ft
        )
        if abs(xloc) > 2.0:
            continue
        if mode == "parallel":
            force = parship_forces(
                moored_length_ft,
                passing_length_ft,
                separation_ft,
                water_depth_ft,
                xloc * moored_length_ft,
                soa,
                moored_midship_area_ft2,
                passing_midship_area_ft2,
            )
        else:
            force = pership_forces(
                moored_length_ft,
                moored_displacement_kips,
                passing_length_ft,
                passing_draft_ft,
                passing_displacement_kips,
                xloc * moored_length_ft,
                soa,
                water_depth_ft,
                separation_ft,
            )
        samples.append(
            PassingSweepSample(i, xloc, force.surge_lb, force.sway_lb, force.yaw_lb_ft)
        )
    return samples
