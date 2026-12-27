"""Generic prismatic hull library and sweeps for roll damping screening.

Builds on :mod:`digitalmodel.hydrodynamics.roll_damping_components` (Ikeda
components as restated by Chakrabarti 2001 and ITTC 7.5-02-07-04.5) and
:mod:`digitalmodel.hydrodynamics.section_radiation_2d` (2-D radiation by a
Frank close-fit source method). It adds:

* :class:`HullForm`: a prismatic hull of constant section, one of

  - ``"box"``: rectangular, sharp bilge corners;
  - ``"chamfer"``: a single 45 deg chine (chamfer) of leg ``corner`` at each
    bilge, the usual "chined" barge bilge;
  - ``"rounded"``: quarter-circle bilges of radius ``corner``;

  each with or without bilge keels (``keel_breadth``, ``keel_length_fraction``);
* the section contour, hydrostatics and roll inertia of each form;
* :func:`evaluate`: every component at one amplitude, at the roll natural
  frequency (iterated with the strip-theory added inertia) or a given one;
* :func:`hull_family` and :func:`sweep`: parameter sweeps over beam/draught,
  corner size, keel size, period and amplitude, returned as plain rows;
* :func:`roll_velocity_on_contour`: rigid-body roll velocity of the hull
  surface, split into components along and normal to the plating.

Method choice for eddy making, by shape:

* ``box``: the sharp-cornered barge formula (Chakrabarti 2001 eq. 35, after
  Ikeda; ITTC 7.5-02-07-04.5) is primary; the sectional Ikeda ``C_R`` with a
  zero radius is reported as ``eddy_alternative``;
* ``rounded``: sectional Ikeda ``C_R`` with the bilge radius (eqs. 18-34),
  times the length; eq. 35 is reported as ``eddy_alternative`` for comparison;
* ``chamfer``: no public eddy formula addresses a chined bilge directly. The
  section is treated as a Lewis form with its true area coefficient and a
  zero bilge radius (``FLAG_CHAMFER_AS_LEWIS``), and eq. 35 is reported as
  ``eddy_alternative``. The two bracket the chined hull until 2-D CFD or a
  test decides.

Bilge keels use the Ikeda normal-force and hull-pressure terms (eqs. 46-60)
times the keel length, with the bilge radius of the shape (an equivalent
radius from the area coefficient for the chamfer, zero for the box, which is
outside the keel tests: ``FLAG_KEEL_ON_SHARP_BILGE``). Skin friction is
Kato's turbulent formula (eq. 10) with the exact wetted girth of the section.
Wave damping and added roll inertia are strip theory: the 2-D section value
times the length, with no end effects (``FLAG_STRIP_THEORY``).

Everything here is generic: no vessel, client or project data.
"""

from __future__ import annotations

import functools
import itertools
import math
from dataclasses import asdict, dataclass, replace
from typing import Iterable, Literal, Optional, Sequence

import numpy as np

from digitalmodel.hydrodynamics import roll_damping_components as rdc
from digitalmodel.hydrodynamics.section_radiation_2d import (
    SectionRadiation,
    solve_section_radiation,
)

__all__ = [
    "FLAG_CHAMFER_AS_LEWIS",
    "FLAG_KEEL_ON_SHARP_BILGE",
    "FLAG_STRIP_THEORY",
    "HullForm",
    "HullRollResult",
    "evaluate",
    "explorer_constants",
    "hull_family",
    "roll_velocity_on_contour",
    "section_contour",
    "standard_library",
    "sweep",
]

Shape = Literal["box", "chamfer", "rounded"]
STANDARD_GRAVITY = rdc.STANDARD_GRAVITY
FLAG_CHAMFER_AS_LEWIS = "chamfer_as_lewis_section"
FLAG_KEEL_ON_SHARP_BILGE = "keel_on_sharp_bilge"
FLAG_STRIP_THEORY = "strip_theory_no_end_effects"


@dataclass(frozen=True)
class HullForm:
    """A prismatic hull of constant section (consistent units, SI expected).

    ``corner`` is the bilge radius (``rounded``) or chamfer leg (``chamfer``);
    it must be zero for ``box``. ``kxx_ratio`` is the dry roll radius of
    gyration over the beam. ``keel_breadth`` is the depth of each bilge keel
    normal to the hull and ``keel_length_fraction`` its length over ``length``;
    one keel per side.
    """

    name: str
    shape: Shape
    length: float
    beam: float
    draft: float
    kg: float
    corner: float = 0.0
    keel_breadth: float = 0.0
    keel_length_fraction: float = 0.0
    kxx_ratio: float = 0.35

    def __post_init__(self) -> None:
        for attr in ("length", "beam", "draft", "kg", "kxx_ratio"):
            rdc._positive(attr, getattr(self, attr))
        rdc._non_negative("corner", self.corner)
        rdc._non_negative("keel_breadth", self.keel_breadth)
        frac = rdc._non_negative("keel_length_fraction", self.keel_length_fraction)
        if frac > 1.0:
            raise rdc.RollDampingComponentError("keel_length_fraction must not exceed 1")
        if (self.keel_breadth > 0.0) != (frac > 0.0):
            raise rdc.RollDampingComponentError(
                "a bilge keel needs both a breadth and a length fraction"
            )
        if self.shape == "box" and self.corner != 0.0:
            raise rdc.RollDampingComponentError("a box has no corner size; use 'rounded' or 'chamfer'")
        if self.shape in ("rounded", "chamfer"):
            rdc._positive("corner", self.corner)
            if self.corner > min(self.draft, self.beam / 2.0):
                raise rdc.RollDampingComponentError(
                    f"corner {self.corner!r} exceeds min(draft, beam/2)"
                )
        if self.shape not in ("box", "chamfer", "rounded"):
            raise rdc.RollDampingComponentError(f"unknown shape {self.shape!r}")

    # --- geometry -------------------------------------------------------------

    @property
    def og(self) -> float:
        """Waterline to roll axis (G), positive downward."""
        return self.draft - self.kg

    @property
    def section_area(self) -> float:
        c = self.corner
        if self.shape == "rounded":
            return self.beam * self.draft - (4.0 - math.pi) / 2.0 * c**2
        if self.shape == "chamfer":
            return self.beam * self.draft - c**2
        return self.beam * self.draft

    @property
    def sigma(self) -> float:
        """Section area coefficient."""
        return self.section_area / (self.beam * self.draft)

    @property
    def girth(self) -> float:
        """Wetted girth of the section."""
        c = self.corner
        if self.shape == "rounded":
            return self.beam + 2.0 * self.draft - 4.0 * c + math.pi * c
        if self.shape == "chamfer":
            return self.beam + 2.0 * self.draft - 4.0 * c + 2.0 * math.sqrt(2.0) * c
        return self.beam + 2.0 * self.draft

    @property
    def bilge_radius(self) -> float:
        """Radius used by the sectional formulas (equivalent for a chamfer)."""
        if self.shape == "rounded":
            return self.corner
        if self.shape == "chamfer":
            return rdc.bilge_radius_from_area_coefficient(self.beam, self.draft, self.sigma)
        return 0.0

    def kb(self) -> float:
        pts = section_contour(self, 400)
        poly = np.vstack([pts, pts[:1]])
        x, y = poly[:, 0], poly[:, 1]
        cross = x[:-1] * y[1:] - x[1:] * y[:-1]
        area = 0.5 * cross.sum()
        cy = ((y[:-1] + y[1:]) * cross).sum() / (6.0 * area)
        return self.draft + cy

    def gm(self) -> float:
        bm = self.beam**3 / (12.0 * self.section_area)
        return self.kb() + bm - self.kg

    def mass(self, rho: float) -> float:
        return rho * self.section_area * self.length


def section_contour(hull: HullForm, panels: int = 120) -> np.ndarray:
    """Wetted contour from the starboard waterline round to port (y up, y = 0 at WL).

    Panels are clustered towards corners and the waterline (cosine spacing on
    each straight or curved segment).
    """
    if panels < 12:
        raise rdc.RollDampingComponentError("use at least 12 panels")
    b2, d, c = hull.beam / 2.0, hull.draft, hull.corner
    segments: list[tuple[str, tuple]] = []
    if hull.shape == "box":
        segments = [("line", ((b2, 0.0), (b2, -d))), ("line", ((b2, -d), (-b2, -d))), ("line", ((-b2, -d), (-b2, 0.0)))]
    elif hull.shape == "chamfer":
        segments = [
            ("line", ((b2, 0.0), (b2, -d + c))),
            ("line", ((b2, -d + c), (b2 - c, -d))),
            ("line", ((b2 - c, -d), (-b2 + c, -d))),
            ("line", ((-b2 + c, -d), (-b2, -d + c))),
            ("line", ((-b2, -d + c), (-b2, 0.0))),
        ]
    else:
        segments = [
            ("line", ((b2, 0.0), (b2, -d + c))),
            ("arc", ((b2 - c, -d + c), c, 0.0, -math.pi / 2.0)),
            ("line", ((b2 - c, -d), (-b2 + c, -d))),
            ("arc", ((-b2 + c, -d + c), c, -math.pi / 2.0, -math.pi)),
            ("line", ((-b2, -d + c), (-b2, 0.0))),
        ]
    lengths = []
    for kind, geo in segments:
        if kind == "line":
            (xa, ya), (xb, yb) = geo
            lengths.append(math.hypot(xb - xa, yb - ya))
        else:
            lengths.append(abs(geo[3] - geo[2]) * geo[1])
    total = sum(lengths)
    pts = [np.array([[b2, 0.0]])]
    for (kind, geo), seg_len in zip(segments, lengths):
        if seg_len <= 1e-12 * total:  # the largest corner leaves no flat side or bottom
            continue
        n = max(3, int(round(panels * seg_len / total)))
        if kind == "arc":
            u = np.linspace(0.0, 1.0, n + 1)[1:]
        else:
            u = 0.5 * (1.0 - np.cos(np.linspace(0.0, math.pi, n + 1)))[1:]
        if kind == "line":
            (xa, ya), (xb, yb) = geo
            seg = np.column_stack([xa + (xb - xa) * u, ya + (yb - ya) * u])
        else:
            (xc, yc), r, a0, a1 = geo
            ang = a0 + (a1 - a0) * u
            seg = np.column_stack([xc + r * np.cos(ang), yc + r * np.sin(ang)])
        pts.append(seg)
    out = np.vstack(pts)
    out[-1] = [-b2, 0.0]
    return out


def roll_velocity_on_contour(
    contour: np.ndarray, roll_axis: tuple[float, float], omega: float, amplitude: float
) -> dict[str, np.ndarray]:
    """Peak rigid-body roll velocity of the hull plating, by panel midpoint.

    Returns ``x, y`` (midpoints), ``radius`` from the roll axis, ``speed``
    ``= omega amplitude radius``, and its components ``tangential`` (along the
    plating; it drives skin friction) and ``normal`` (into the water; it
    pushes fluid round the bilge). On a flat panel the tangential part is the
    same everywhere (``omega amplitude`` times the panel's perpendicular
    distance from the axis), while the normal part grows linearly towards the
    corner; the total speed peaks at the corner.
    """
    pts = np.asarray(contour, dtype=float)
    mids = 0.5 * (pts[:-1] + pts[1:])
    tang = np.diff(pts, axis=0)
    tang /= np.linalg.norm(tang, axis=1)[:, None]
    normal = np.column_stack([-tang[:, 1], tang[:, 0]])
    x0, y0 = roll_axis
    rx, ry = mids[:, 0] - x0, mids[:, 1] - y0
    vel = omega * amplitude * np.column_stack([-ry, rx])
    return {
        "x": mids[:, 0],
        "y": mids[:, 1],
        "radius": np.hypot(rx, ry),
        "speed": np.hypot(vel[:, 0], vel[:, 1]),
        "tangential": (vel * tang).sum(axis=1),
        "normal": (vel * normal).sum(axis=1),
    }


@dataclass(frozen=True)
class HullRollResult:
    """Roll damping of one hull at one amplitude and frequency (whole hull).

    Damping in N m s/rad, inertia in kg m2, stiffness in N m/rad. ``viscous``
    is friction + eddy + bilge keel (what is added to a diffraction run);
    ``total`` adds ``wave``. Percentages use ``2 sqrt(C44 (I44 + A44))``.
    """

    name: str
    shape: str
    beam_draft: float
    corner_beam: float
    keel_breadth_beam: float
    amplitude_deg: float
    omega: float
    period: float
    natural_period: float
    gm: float
    c44: float
    i44: float
    a44: float
    b_crit: float
    friction: float
    eddy: float
    eddy_alternative: float
    bilge_keel: float
    wave: float
    eddy_method: str
    flags: tuple[str, ...] = ()

    @property
    def viscous(self) -> float:
        return self.friction + self.eddy + self.bilge_keel

    @property
    def total(self) -> float:
        return self.viscous + self.wave

    @property
    def pct_viscous(self) -> float:
        return 100.0 * self.viscous / self.b_crit

    @property
    def pct_total(self) -> float:
        return 100.0 * self.total / self.b_crit

    def as_row(self) -> dict:
        row = asdict(self)
        row["flags"] = ";".join(self.flags)
        row.update(
            viscous=self.viscous,
            total=self.total,
            pct_viscous=self.pct_viscous,
            pct_total=self.pct_total,
        )
        return row


#: Limit of the fixed-point iteration on the roll natural frequency.
NATURAL_FREQUENCY_ITERATIONS = 40


@functools.lru_cache(maxsize=512)
def _radiation(hull: HullForm, omega: float, rho: float, gravity: float, panels: int) -> SectionRadiation:
    """Cached per hull and frequency: the section solve dominates sweep time."""
    return solve_section_radiation(
        section_contour(hull, panels), omega, (0.0, hull.kg - hull.draft), rho, gravity
    )


def evaluate(
    hull: HullForm,
    amplitude: float,
    omega: Optional[float] = None,
    rho: float = 1025.0,
    nu: float = 1.19e-6,
    gravity: float = STANDARD_GRAVITY,
    panels: int = 120,
    eddy_variant: rdc.EddyVariant = "chakrabarti2001",
) -> HullRollResult:
    """All roll damping components of ``hull`` at ``amplitude`` (rad).

    With ``omega`` of ``None`` the roll natural frequency is found by fixed
    point iteration on ``omega = sqrt(C44 / (I44 + A44(omega)))`` with the
    strip-theory ``A44``; otherwise ``omega`` is used as given (forced roll)
    and the critical damping is still based on the natural frequency.
    """
    amplitude = rdc._amplitude(amplitude, positive=True)
    rho = rdc._positive("rho", rho)
    gravity = rdc._positive("gravity", gravity)
    gm = hull.gm()
    if gm <= 0.0:
        raise rdc.RollDampingComponentError(f"{hull.name}: GM {gm!r} is not positive")
    mass = hull.mass(rho)
    c44 = mass * gravity * gm
    i44 = mass * (hull.kxx_ratio * hull.beam) ** 2

    w_n = math.sqrt(c44 / (1.25 * i44))
    for _ in range(NATURAL_FREQUENCY_ITERATIONS):
        rad_n = _radiation(hull, w_n, rho, gravity, panels)
        a44_n = rad_n.a44() * hull.length
        new = math.sqrt(c44 / (i44 + a44_n))
        if abs(new - w_n) < 1e-7 * w_n:
            w_n = new
            break
        w_n = new
    else:
        raise rdc.RollDampingComponentError(
            f"{hull.name}: roll natural frequency did not converge in "
            f"{NATURAL_FREQUENCY_ITERATIONS} iterations (HY-21)")
    rad_n = _radiation(hull, w_n, rho, gravity, panels)
    a44_n = rad_n.a44() * hull.length
    b_crit = 2.0 * math.sqrt(c44 * (i44 + a44_n))

    w = w_n if omega is None else rdc._positive("omega", omega)
    rad = rad_n if omega is None else _radiation(hull, w, rho, gravity, panels)
    flags = [FLAG_STRIP_THEORY, *rad.flags]
    if amplitude > rdc.PAPER_EXAMPLE_AMPLITUDE:
        flags.append(rdc.FLAG_AMPLITUDE_ABOVE_PAPER_EXAMPLES)

    og = hull.og
    area = hull.girth * hull.length
    r_f = rdc.friction_radius(hull.sigma, area, hull.length, og)
    friction = rdc.friction_damping_turbulent(rho, nu, area, r_f, amplitude, w)

    eq35 = rdc.barge_eddy_damping(rho, hull.length, hull.beam, hull.draft, og, amplitude, w)

    def sectional(radius: float) -> float:
        return hull.length * rdc.eddy_damping_section(
            rho, hull.beam, hull.draft, hull.sigma, og, radius, amplitude, w, eddy_variant
        )

    if hull.shape == "box":
        eddy, method = eq35, "eq35_sharp_barge"
        try:
            alternative = sectional(0.0)
        except rdc.RollDampingComponentError:
            alternative = math.nan
    elif hull.shape == "rounded":
        eddy, method, alternative = sectional(hull.corner), "ikeda_sectional", eq35
    else:
        eddy, method, alternative = sectional(0.0), "ikeda_sectional_lewis_chamfer", eq35
        flags.append(FLAG_CHAMFER_AS_LEWIS)

    keel = 0.0
    if hull.keel_breadth > 0.0:
        if hull.shape == "box":
            flags.append(FLAG_KEEL_ON_SHARP_BILGE)
        keel = hull.keel_length_fraction * hull.length * rdc.bilge_keel_damping_section(
            rho, hull.beam, hull.draft, hull.sigma, og, hull.keel_breadth, amplitude, w, hull.bilge_radius
        )

    return HullRollResult(
        name=hull.name,
        shape=hull.shape,
        beam_draft=hull.beam / hull.draft,
        corner_beam=hull.corner / hull.beam,
        keel_breadth_beam=hull.keel_breadth / hull.beam,
        amplitude_deg=math.degrees(amplitude),
        omega=w,
        period=2.0 * math.pi / w,
        natural_period=2.0 * math.pi / w_n,
        gm=gm,
        c44=c44,
        i44=i44,
        a44=rad.a44() * hull.length,
        b_crit=b_crit,
        friction=friction,
        eddy=eddy,
        eddy_alternative=alternative,
        bilge_keel=keel,
        wave=rad.b44() * hull.length,
        eddy_method=method,
        flags=tuple(flags),
    )


def explorer_constants(
    hull: HullForm,
    rho: float = 1025.0,
    nu: float = 1.19e-6,
    gravity: float = STANDARD_GRAVITY,
    panels: int = 100,
) -> dict:
    """Amplitude-independent constants of ``hull`` for interactive charts.

    The radiation solve (natural frequency, added inertia, wave damping,
    critical damping) is the expensive part and does not depend on roll
    amplitude or keel size, so it is done here once per hull. Everything that
    does depend on them (eddy making, bilge keel, skin friction) is a closed
    form that a chart can evaluate live from these constants with the same
    equations as :func:`evaluate`:

    * eddy, box: eq. 35 with ``beam, draft, og, length``;
    * eddy, rounded: ``(4 / 3 pi) rho d**4 phi_a omega C_R`` times the length,
      with ``cr`` the sectional ``C_R`` (it depends on geometry only);
    * friction: Kato eq. 10 with ``wetted_area`` and ``friction_radius``;
    * keel: eqs. 46 to 60 with ``sigma``, ``og`` and ``bilge_radius``.

    ``wave`` is the strip-theory wave damping at the natural frequency.
    Only ``box`` and ``rounded`` shapes are supported (the chamfer has no
    sectional formula of its own).
    """
    if hull.shape not in ("box", "rounded"):
        raise rdc.RollDampingComponentError("explorer constants cover box and rounded hulls only")
    res = evaluate(hull, math.radians(5.0), rho=rho, nu=nu, gravity=gravity, panels=panels)
    area = hull.girth * hull.length
    cr = None
    if hull.shape == "rounded":
        cr = rdc.eddy_pressure_ratio(hull.beam, hull.draft, hull.sigma, hull.og, hull.corner)
    return {
        "name": hull.name,
        "shape": hull.shape,
        "length": hull.length,
        "beam": hull.beam,
        "draft": hull.draft,
        "kg": hull.kg,
        "og": hull.og,
        "corner": hull.corner,
        "sigma": hull.sigma,
        "bilge_radius": hull.bilge_radius,
        "wetted_area": area,
        "friction_radius": rdc.friction_radius(hull.sigma, area, hull.length, hull.og),
        "cr": cr,
        "eddy_method": res.eddy_method,
        "omega": res.omega,
        "natural_period": res.natural_period,
        "gm": res.gm,
        "c44": res.c44,
        "i44": res.i44,
        "a44": res.a44,
        "b_crit": res.b_crit,
        "wave": res.wave,
        "rho": rho,
        "nu": nu,
    }


def standard_library(
    length: float = 100.0, beam: float = 30.0, draft: float = 5.0, kg: float = 7.0
) -> list[HullForm]:
    """Six generic forms of one size: box, 45 deg chamfer and rounded bilge,
    each bare and with bilge keels (keel depth 1.5 % of beam over half the
    length; corner 5 % of beam)."""
    corner = 0.05 * beam
    keel = dict(keel_breadth=0.015 * beam, keel_length_fraction=0.5)
    base = dict(length=length, beam=beam, draft=draft, kg=kg)
    return [
        HullForm("box", "box", **base),
        HullForm("chamfer", "chamfer", corner=corner, **base),
        HullForm("rounded", "rounded", corner=corner, **base),
        HullForm("box+keels", "box", **base, **keel),
        HullForm("chamfer+keels", "chamfer", corner=corner, **base, **keel),
        HullForm("rounded+keels", "rounded", corner=corner, **base, **keel),
    ]


def hull_family(
    base: HullForm,
    beam_draft: Sequence[float] = (),
    corner_beam: Sequence[float] = (),
    keel_breadth_beam: Sequence[float] = (),
    kg_draft: Sequence[float] = (),
) -> list[HullForm]:
    """Variants of ``base`` over the given ratios (beam held, draught varied).

    Empty sequences keep the base value. A corner ratio of zero turns a
    rounded or chamfered hull into a box. ``kg_draft`` is KG over draught.
    """
    bt = list(beam_draft) or [base.beam / base.draft]
    cb = list(corner_beam) or [base.corner / base.beam]
    kb = list(keel_breadth_beam) or [base.keel_breadth / base.beam]
    kgd = list(kg_draft) or [base.kg / base.draft]
    out = []
    for ratio, corner, keel, kg_ratio in itertools.product(bt, cb, kb, kgd):
        draft = base.beam / ratio
        shape = base.shape if corner > 0.0 else "box"
        if shape == "box" and corner > 0.0:
            shape = "rounded"
        fraction = base.keel_length_fraction if keel > 0.0 else 0.0
        if keel > 0.0 and fraction == 0.0:
            fraction = 0.5
        name = f"{shape} B/T{ratio:g} c/B{corner:g} k/B{keel:g} KG/T{kg_ratio:g}"
        out.append(
            replace(
                base,
                name=name,
                shape=shape,
                draft=draft,
                kg=kg_ratio * draft,
                corner=corner * base.beam,
                keel_breadth=keel * base.beam,
                keel_length_fraction=fraction,
            )
        )
    return out


def sweep(
    hulls: Iterable[HullForm],
    amplitudes_deg: Sequence[float],
    periods: Optional[Sequence[float]] = None,
    **kwargs,
) -> list[dict]:
    """Rows of :meth:`HullRollResult.as_row` over hulls, amplitudes and periods.

    ``periods`` of ``None`` uses each hull's natural period. A combination
    outside an empirical formula's domain gives a row with ``error`` set and
    no numbers, so a sweep never stops on one bad point.
    """
    rows = []
    for hull in hulls:
        for amp in amplitudes_deg:
            for period in ([None] if periods is None else periods):
                try:
                    amplitude = math.radians(rdc._positive("amplitude_deg", amp))
                    omega = None if periods is None else 2.0 * math.pi / rdc._positive("period", period)
                    row = evaluate(hull, amplitude, omega, **kwargs).as_row()
                    row["error"] = ""
                except rdc.RollDampingComponentError as exc:
                    row = {"name": hull.name, "amplitude_deg": amp, "period": period, "error": str(exc)}
                rows.append(row)
    return rows
