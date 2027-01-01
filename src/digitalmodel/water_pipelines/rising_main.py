"""Rising-main hydraulics and surge screening, SI units throughout.

What it does
------------
- Head loss by Darcy-Weisbach with the Colebrook-White friction factor
  (Colebrook 1939, J. ICE 11(4):133-156), solved by fixed-point iteration
  on 1/sqrt(f) from the Swamee-Jain (1976) start already in
  ``digitalmodel.common.hydraulics``.
- Head loss by Hazen-Williams, SI form
  h_f = 10.67 L Q^1.852 / (C^1.852 D^4.8704).
- System curve H(Q) = static lift + friction + minor losses, and the pump
  duty point against a tabulated pump curve.
- Velocity screen against caller-supplied limits (no limit is defaulted:
  the governing value depends on the employer's specification).
- Korteweg wave speed for a thin-walled pipe,
  1/a^2 = rho (1/K + c1 D / (E e)), reusing
  ``digitalmodel.subsea.hipps.pressure_surge.wave_speed`` (offshore HIPPS
  surge work). c1 is the axial-restraint factor of Wylie and Streeter (1993).
- Joukowsky head rise dH = a dV / g, pipe period 2L/a, and a screen that
  says when a full transient analysis is needed.

Checked against: COMSOL Pipe Flow Module verification "Water Hammer"
(Application Library, v6.3; steel pipe 797 mm bore, 8 mm wall, E = 210 GPa,
a = 1037 m/s) and closed-form asymptotes of Colebrook-White. See
``tests/water_pipelines/test_rising_main.py`` for each cited value.

Limits
------
The head loss and surge screens use Python floats. Integer inputs to their
scalar checks must be exactly representable to preserve limit comparisons.
Screening only. The surge estimate is frictionless; the limit checks add
the steady friction head as a line-packing bound. No column separation
model, no pump inertia, no air valves. A positive screen result does not
replace a transient analysis where ``SurgeScreen.transient_analysis_needed``
is True. Material moduli in ``MATERIALS`` are typical public values marked
"assumed"; use the manufacturer's value for design.
"""

from __future__ import annotations

import math
from bisect import bisect_left
from collections.abc import Mapping, Set
from dataclasses import dataclass, field
from operator import index
from typing import Sequence

from digitalmodel.common.hydraulics import swamee_jain_friction_factor
from digitalmodel.common.validate import real
from digitalmodel.subsea.hipps.pressure_surge import joukowsky_rise, wave_speed

GRAVITY = 9.80665  # m/s2, standard gravity (CGPM 1901)
HW_SI_CONSTANT = 10.67  # Hazen-Williams SI constant for Q in m3/s, D and L in m
LAMINAR_LIMIT_RE = 2300.0
TURBULENT_LIMIT_RE = 4000.0


@dataclass(frozen=True)
class Fluid:
    """Liquid properties: density kg/m3, bulk modulus Pa, kinematic viscosity m2/s."""

    density: float
    bulk_modulus: float
    kinematic_viscosity: float


# Fresh water at 20 degC. Density 998.2 kg/m3 (IAPWS-95 thermodynamic
# properties, as tabulated by NIST) and kinematic viscosity
# nu = mu / rho = 1.004e-6 m2/s (dynamic viscosity per IAPWS R12-08; the
# rounded 20 degC value as tabulated in USGS FISP / St Anthony Falls
# Laboratory Report M-168, p. 18, which also gives 998.20 kg/m3). Bulk
# modulus 2.19 GPa is the usual textbook value (Wylie & Streeter 1993,
# assumed). Replace for sewage or temperature.
WATER_20C = Fluid(density=998.2, bulk_modulus=2.19e9, kinematic_viscosity=1.004e-6)


@dataclass(frozen=True)
class PipeMaterial:
    """Short-term elastic modulus [Pa] and Poisson's ratio for wave speed."""

    name: str
    elastic_modulus: float
    poisson_ratio: float
    basis: str


# Typical public values. All marked "assumed": confirm against the product
# standard or manufacturer before design use. PE and PVC moduli fall with
# temperature and load duration; surge uses the short-term value.
MATERIALS: dict[str, PipeMaterial] = {
    "steel": PipeMaterial("steel", 207e9, 0.30,
                          "assumed; 30e6 psi as used in AWWA M11"),
    "ductile_iron": PipeMaterial("ductile_iron", 172e9, 0.28,
                                 "assumed; 172 GPa per Bentley HAMMER help "
                                 "Table 14-2 and Sydney Water D0002125 v1 "
                                 "Table 1"),
    "pvc": PipeMaterial("pvc", 3.0e9, 0.45,
                        "assumed; typical short-term PVC-U modulus; nu 0.45 "
                        "per Bentley HAMMER help Table 14-2 and Sydney "
                        "Water D0002125 v1 Table 1"),
    "pe": PipeMaterial("pe", 1.0e9, 0.45,
                       "assumed; typical short-term PE100 value at 20 degC"),
}


def _real(value: object) -> float | None:
    """Return a real scalar as a float, refusing lossy integer conversions."""
    try:
        number = real("value", value)
    except (TypeError, ValueError):
        return None
    # Converting adjacent large integers to the same float can erase a breach.
    if abs(number) >= 2**53:
        try:
            integer = index(value)  # includes zero-dimensional integer arrays
        except TypeError:
            return number
        if integer != number:
            return None
    return number


# The checks below validate first (bool, str and None are refused) and then
# return the values as Python floats, in argument order. Callers must compute
# with the returned floats: NumPy integer scalars keep their dtype in
# arithmetic, so int8 100 x 2 wraps to -56 and uint8 40 - 50 to 246.


def _positive(**values: float) -> tuple[float, ...]:
    out = []
    for name, value in values.items():
        number = _real(value)
        if number is None or not math.isfinite(number) or number <= 0:
            raise ValueError(f"{name} must be finite and > 0")
        out.append(number)
    return tuple(out)


def _finite(**values: float) -> tuple[float, ...]:
    out = []
    for name, value in values.items():
        number = _real(value)
        if number is None or not math.isfinite(number):
            raise ValueError(f"{name} must be finite")
        out.append(number)
    return tuple(out)


def _nonnegative(**values: float) -> tuple[float, ...]:
    out = []
    for name, value in values.items():
        number = _real(value)
        if number is None or not math.isfinite(number) or number < 0:
            raise ValueError(f"{name} must be finite and >= 0")
        out.append(number)
    return tuple(out)


# --------------------------------------------------------------------------
# Head loss
# --------------------------------------------------------------------------


def colebrook_white_friction_factor(reynolds: float, relative_roughness: float) -> float:
    """Darcy friction factor from the Colebrook-White equation.

    1/sqrt(f) = -2 log10( (k/D)/3.7 + 2.51 / (Re sqrt(f)) )

    Below Re = 2300 returns the laminar 64/Re. Between 2300 and 4000 the
    Colebrook value is returned but the flow is transitional; ``HeadLoss``
    carries a warning.

    Args:
        reynolds: Reynolds number V D / nu [-].
        relative_roughness: k / D [-], 0 <= k/D < 0.1.
    """
    (reynolds,) = _positive(reynolds=reynolds)
    rr = _real(relative_roughness)
    if rr is None or not math.isfinite(rr) or not 0 <= rr < 0.1:
        raise ValueError("relative_roughness must be finite and in [0, 0.1)")
    relative_roughness = rr
    if reynolds < LAMINAR_LIMIT_RE:
        (factor,) = _positive(friction_factor=64.0 / reynolds)
        return factor
    x = 1.0 / math.sqrt(swamee_jain_friction_factor(reynolds, relative_roughness))
    for _ in range(100):
        x_new = -2.0 * math.log10(relative_roughness / 3.7 + 2.51 * x / reynolds)
        if abs(x_new - x) < 1e-13 * x:
            x = x_new
            break
        x = x_new
    else:  # pragma: no cover - the map is a contraction for Re >= 2300
        raise RuntimeError("Colebrook-White iteration did not converge")
    return 1.0 / (x * x)


@dataclass(frozen=True)
class HeadLoss:
    """Head loss result for one flow rate."""

    method: str
    flow_m3_s: float
    velocity_m_s: float
    friction_head_m: float
    minor_head_m: float
    reynolds: float | None = None
    friction_factor: float | None = None
    warnings: tuple[str, ...] = ()

    @property
    def total_head_m(self) -> float:
        return self.friction_head_m + self.minor_head_m


def _area(diameter: float) -> float:
    (diameter,) = _positive(diameter_m=diameter)
    (area,) = _positive(area_m2=math.pi / 4.0 * diameter * diameter)
    return area


def darcy_weisbach_head_loss(
    flow_m3_s: float,
    diameter_m: float,
    length_m: float,
    roughness_m: float,
    *,
    minor_loss_k: float = 0.0,
    fluid: Fluid = WATER_20C,
) -> HeadLoss:
    """Friction and minor head loss with the Colebrook-White friction factor.

    Args:
        flow_m3_s: Volumetric flow [m3/s], >= 0.
        diameter_m: Internal (bore) diameter [m].
        length_m: Pipe length [m].
        roughness_m: Equivalent sand roughness k_s [m], k_s/D < 0.1. Design values for
            aged mains are set by the employer's specification.
        minor_loss_k: Sum of fitting loss coefficients [-].
        fluid: Liquid properties.
    """
    diameter_m, length_m = _positive(diameter_m=diameter_m, length_m=length_m)
    flow_m3_s, roughness_m, minor_loss_k = _nonnegative(
        flow_m3_s=flow_m3_s, roughness_m=roughness_m, minor_loss_k=minor_loss_k)
    velocity = flow_m3_s / _area(diameter_m)
    if not isinstance(fluid, Fluid):
        raise ValueError("fluid must be a Fluid")
    (viscosity,) = _positive(kinematic_viscosity=fluid.kinematic_viscosity)
    velocity_head = velocity * velocity / (2.0 * GRAVITY)
    if flow_m3_s == 0:
        if roughness_m / diameter_m >= 0.1:
            raise ValueError("relative_roughness must be finite and in [0, 0.1)")
        return HeadLoss("colebrook_white", 0.0, 0.0, 0.0, 0.0, 0.0, None)
    reynolds = velocity * diameter_m / viscosity
    f = colebrook_white_friction_factor(reynolds, roughness_m / diameter_m)
    warnings: list[str] = []
    if LAMINAR_LIMIT_RE <= reynolds < TURBULENT_LIMIT_RE:
        warnings.append(f"transitional flow, Re = {reynolds:.0f}; friction factor uncertain")
    friction = f * length_m / diameter_m * velocity_head
    minor = minor_loss_k * velocity_head
    _positive(friction_head_m=friction, total_head_m=friction + minor)
    return HeadLoss(
        method="colebrook_white",
        flow_m3_s=flow_m3_s,
        velocity_m_s=velocity,
        friction_head_m=friction,
        minor_head_m=minor,
        reynolds=reynolds,
        friction_factor=f,
        warnings=tuple(warnings),
    )


def hazen_williams_head_loss(
    flow_m3_s: float,
    diameter_m: float,
    length_m: float,
    c_factor: float,
    *,
    minor_loss_k: float = 0.0,
) -> HeadLoss:
    """Hazen-Williams friction head, SI form, plus minor losses.

    h_f = 10.67 L Q^1.852 / (C^1.852 D^4.8704). Valid only for water at
    ordinary temperatures in turbulent flow. The laminar exclusion uses
    water viscosity at 20 °C (Re < 2300).
    """
    result = _hazen_williams_power_law(
        flow_m3_s, diameter_m, length_m, c_factor, minor_loss_k=minor_loss_k)
    reynolds = result.velocity_m_s * float(diameter_m) / WATER_20C.kinematic_viscosity
    if result.flow_m3_s > 0 and reynolds < LAMINAR_LIMIT_RE:
        raise ValueError("Hazen-Williams excludes laminar water flow at 20 °C; use Darcy-Weisbach")
    return result


def _hazen_williams_power_law(
    flow_m3_s: float, diameter_m: float, length_m: float, c_factor: float, *,
    minor_loss_k: float = 0.0,
) -> HeadLoss:
    """Evaluate the continuous pipe law, including trial flows in loop balancing."""
    diameter_m, length_m, c_factor = _positive(
        diameter_m=diameter_m, length_m=length_m, c_factor=c_factor)
    flow_m3_s, minor_loss_k = _nonnegative(flow_m3_s=flow_m3_s, minor_loss_k=minor_loss_k)
    velocity = flow_m3_s / _area(diameter_m)
    if flow_m3_s == 0:
        return HeadLoss("hazen_williams", 0.0, 0.0, 0.0, 0.0)
    try:
        friction = (
            HW_SI_CONSTANT * length_m * flow_m3_s**1.852
            / (c_factor**1.852 * diameter_m**4.8704)
        )
        minor = minor_loss_k * velocity**2 / (2.0 * GRAVITY)
    except (OverflowError, ZeroDivisionError) as exc:
        raise ValueError("Hazen-Williams head loss outside float range") from exc
    _positive(friction_head_m=friction, total_head_m=friction + minor)
    warnings = ()
    if velocity > 3.0:
        warnings = ("velocity above 3 m/s; Hazen-Williams is outside its usual range",)
    return HeadLoss(
        method="hazen_williams",
        flow_m3_s=flow_m3_s,
        velocity_m_s=velocity,
        friction_head_m=friction,
        minor_head_m=minor,
        warnings=warnings,
    )


# --------------------------------------------------------------------------
# System curve and duty point
# --------------------------------------------------------------------------


@dataclass(frozen=True)
class SystemCurve:
    """Static lift plus pipe losses for one rising main.

    ``method`` is "colebrook_white" (needs ``roughness_m``) or
    "hazen_williams" (needs ``c_factor``).
    """

    static_head_m: float
    diameter_m: float
    length_m: float
    method: str = "colebrook_white"
    roughness_m: float | None = None
    c_factor: float | None = None
    minor_loss_k: float = 0.0
    fluid: Fluid = field(default=WATER_20C)

    def __post_init__(self) -> None:
        (head,) = _finite(static_head_m=self.static_head_m)
        object.__setattr__(self, "static_head_m", head)
        if self.method == "colebrook_white":
            if self.roughness_m is None:
                raise ValueError("colebrook_white needs roughness_m")
        elif self.method == "hazen_williams":
            if self.c_factor is None:
                raise ValueError("hazen_williams needs c_factor")
        else:
            raise ValueError("method must be 'colebrook_white' or 'hazen_williams'")

    def loss(self, flow_m3_s: float) -> HeadLoss:
        if self.method == "colebrook_white":
            return darcy_weisbach_head_loss(
                flow_m3_s, self.diameter_m, self.length_m, self.roughness_m,
                minor_loss_k=self.minor_loss_k, fluid=self.fluid)
        return hazen_williams_head_loss(
            flow_m3_s, self.diameter_m, self.length_m, self.c_factor,
            minor_loss_k=self.minor_loss_k)

    def head(self, flow_m3_s: float) -> float:
        """Required pump head [m] at ``flow_m3_s``."""
        return self.static_head_m + self.loss(flow_m3_s).total_head_m

    def _trial_head(self, flow_m3_s: float) -> float:
        """Head for solver trial flows: Hazen-Williams uses its continuous law.

        The laminar exclusion applies to the answer, not to bisection trials,
        so ``pump_duty_point`` checks the duty point with ``head`` afterwards.
        """
        if self.method == "colebrook_white":
            return self.head(flow_m3_s)
        return self.static_head_m + _hazen_williams_power_law(
            flow_m3_s, self.diameter_m, self.length_m, self.c_factor,
            minor_loss_k=self.minor_loss_k).total_head_m

    def curve(self, flows_m3_s: Sequence[float]) -> list[tuple[float, float]]:
        """(Q, H) pairs for plotting or tabulation."""
        return [(q, self.head(q)) for q in flows_m3_s]


def _interp(points: Sequence[tuple[float, float]], q: float) -> float:
    qs = [p[0] for p in points]
    i = min(max(bisect_left(qs, q), 1), len(points) - 1)
    (q0, h0), (q1, h1) = points[i - 1], points[i]
    if q == q1:  # a supplied point: its own head, not a rounded recomputation
        return h1
    return h0 + (h1 - h0) * (q - q0) / (q1 - q0)


def pump_duty_point(
    system: SystemCurve,
    pump_curve: Sequence[tuple[float, float]],
) -> tuple[float, float]:
    """Intersection of a tabulated pump curve with the system curve.

    Args:
        system: The system curve.
        pump_curve: (Q [m3/s], H [m]) points, Q strictly increasing, H
            non-increasing. Linear interpolation between points.

    Returns:
        (Q, H) at the duty point. H is the system head at the returned Q;
        the two curves agree there within 1e-6 x max(1 m, H) (about 1e-5 m
        at 10 m), so a pump curve that lies inside a system-curve step by
        less than that is accepted at the step edge (an approximation).
        Q is the bracket end with the smaller residual; when bisection
        reaches adjacent floats it is within one float step of the crossing.
        A supplied pump point is used with its own head, so an exact end
        point is not lost to rounding.

    Raises:
        ValueError: if the curves do not cross inside the pump-curve range,
            or if the system curve jumps over the pump curve without meeting
            it (the laminar 64/Re to Colebrook switch at Re = 2300 is a step),
            or if a Hazen-Williams duty point is laminar (Re < 2300 at 20 °C).
            Bisection trials use the continuous Hazen-Williams law; only the
            returned duty point is held to the laminar exclusion.
    """
    pts = sorted(_finite(pump_curve_flow=q, pump_curve_head=h) for q, h in pump_curve)
    if len(pts) < 2:
        raise ValueError("pump_curve needs at least two points")
    if any(b[0] <= a[0] for a, b in zip(pts, pts[1:])):
        raise ValueError("pump_curve flows must be strictly increasing")
    if any(b[1] > a[1] for a, b in zip(pts, pts[1:])):
        raise ValueError("pump_curve head must not rise with flow")

    # Other system curves (process-piping networks) offer only ``head``.
    trial_head = getattr(system, "_trial_head", system.head)

    def gap(q: float) -> float:
        return _interp(pts, q) - trial_head(q)

    lo, hi = pts[0][0], pts[-1][0]
    g_lo, g_hi = gap(lo), gap(hi)
    if g_lo < 0:
        raise ValueError("pump shut-off head is below the system curve: no flow")
    if g_hi > 0:
        raise ValueError("curves do not cross within the pump curve; extend it")
    for _ in range(200):
        mid = 0.5 * (lo + hi)
        if mid <= lo or mid >= hi:  # bracket is down to adjacent floats
            break
        if gap(mid) > 0:
            lo = mid
        else:
            hi = mid
    # Bisection brackets a sign change, not a root: a step in the system
    # curve also changes sign. Return the bracket end where the heads meet
    # (an exact root at either end counts, even beside the step); reject the
    # crossing only when neither end meets.
    g_lo, g_hi = gap(lo), gap(hi)
    q = lo if abs(g_lo) <= abs(g_hi) else hi
    h = trial_head(q)
    if min(abs(g_lo), abs(g_hi)) > 1e-6 * max(1.0, abs(h)):
        step = abs(trial_head(hi) - trial_head(lo))
        raise ValueError(
            f"curves do not meet: the system curve steps by {step:.4f} m "
            f"past the pump curve near Q = {q:.6g} m3/s (laminar/turbulent switch)")
    # Validate the duty point itself: a laminar Hazen-Williams duty is refused.
    return q, system.head(q)


def velocity_screen(
    velocity_m_s: float, minimum_m_s: float, maximum_m_s: float
) -> tuple[bool, str]:
    """Compare a velocity with caller limits (self-cleansing minimum, maximum).

    Returns (within_limits, message). The limits come from the employer's
    specification; none is defaulted here.
    """
    velocity_m_s, minimum_m_s = _nonnegative(
        velocity_m_s=velocity_m_s, minimum_m_s=minimum_m_s)
    (maximum_m_s,) = _positive(maximum_m_s=maximum_m_s)
    if minimum_m_s >= maximum_m_s:
        raise ValueError("minimum_m_s must be below maximum_m_s")
    if velocity_m_s < minimum_m_s:
        return False, f"{velocity_m_s:.2f} m/s below minimum {minimum_m_s:.2f} m/s"
    if velocity_m_s > maximum_m_s:
        return False, f"{velocity_m_s:.2f} m/s above maximum {maximum_m_s:.2f} m/s"
    return True, f"{velocity_m_s:.2f} m/s within {minimum_m_s:.2f}-{maximum_m_s:.2f} m/s"


# --------------------------------------------------------------------------
# Surge
# --------------------------------------------------------------------------

_SUPPORTS = ("expansion_joints", "anchored_upstream", "anchored_throughout")


def restraint_factor(support: str, poisson_ratio: float) -> float:
    """Axial-restraint factor c1 for a thin-walled pipe (Wylie & Streeter 1993).

    - "expansion_joints": free axially, c1 = 1
    - "anchored_upstream": anchored at the upstream end only, c1 = 1 - nu/2
    - "anchored_throughout": no axial movement (typical buried, fully
      end-load-bearing joints), c1 = 1 - nu^2
    """
    if not 0 <= poisson_ratio < 0.5:
        raise ValueError("poisson_ratio must be in [0, 0.5)")
    if support == "expansion_joints":
        return 1.0
    if support == "anchored_upstream":
        return 1.0 - poisson_ratio / 2.0
    if support == "anchored_throughout":
        return 1.0 - poisson_ratio**2
    raise ValueError(f"support must be one of {_SUPPORTS}")


def korteweg_wave_speed(
    diameter_m: float,
    wall_m: float,
    elastic_modulus_pa: float,
    *,
    c1: float = 1.0,
    fluid: Fluid = WATER_20C,
) -> float:
    """Pressure wave speed [m/s] in a liquid-filled thin-walled elastic pipe.

    a = sqrt( (K/rho) / (1 + c1 K D / (E e)) ). Delegates to the HIPPS
    ``wave_speed`` so offshore and onshore use one implementation.
    """
    return wave_speed(
        density=fluid.density,
        bulk_modulus=fluid.bulk_modulus,
        diameter=diameter_m,
        wall_thickness=wall_m,
        elastic_modulus=elastic_modulus_pa,
        restraint_factor=c1,
    )


def joukowsky_head_rise(wave_speed_m_s: float, velocity_change_m_s: float) -> float:
    """Joukowsky head rise dH = a dV / g [m] for an instantaneous flow stop."""
    (wave_speed_m_s,) = _positive(wave_speed_m_s=wave_speed_m_s)
    (velocity_change_m_s,) = _nonnegative(velocity_change_m_s=velocity_change_m_s)
    if velocity_change_m_s == 0:
        return 0.0
    (rise,) = _positive(joukowsky_head_m=wave_speed_m_s / GRAVITY * velocity_change_m_s)
    return rise


def pipe_period(length_m: float, wave_speed_m_s: float) -> float:
    """Pipe period 2L/a [s]: the time for a wave to travel to the end and back."""
    length_m, wave_speed_m_s = _positive(length_m=length_m, wave_speed_m_s=wave_speed_m_s)
    (period,) = _positive(pipe_period_s=2.0 * (length_m / wave_speed_m_s))
    return period


@dataclass(frozen=True)
class SurgeScreen:
    """Surge screening result. Heads in m of the pumped liquid."""

    wave_speed_m_s: float
    pipe_period_s: float
    joukowsky_head_m: float
    joukowsky_pressure_pa: float
    closure_class: str
    estimated_head_rise_m: float
    max_head_m: float | None
    min_head_m: float | None
    transient_analysis_needed: bool
    reasons: tuple[str, ...]
    material_basis: str


def surge_screen(
    *,
    length_m: float,
    diameter_m: float,
    wall_m: float,
    material: str | PipeMaterial,
    support: str,
    velocity_change_m_s: float,
    closure_time_s: float,
    steady_head_m: float | None = None,
    allowable_head_m: float | None = None,
    head_profile: Sequence[tuple[float, float | None]] | None = None,
    min_allowed_head_m: float = -5.0,
    friction_head_m: float | None = None,
    closure_verified: bool = False,
    fluid: Fluid = WATER_20C,
) -> SurgeScreen:
    """Screen a rising main for surge and say whether a full analysis is needed.

    Rapid closure (closure_time <= 2L/a): head rise is the Joukowsky value.
    Slow closure: the estimate 2 L dV / (g t_c) (Michaud's formula) is
    reported but it is not bounding for non-linear valve characteristics:
    an equal-percentage valve closing in 60 s on a 3 km main can give twice
    the estimate. A transient analysis is therefore flagged when the
    estimate exceeds half the Joukowsky value, and, unless
    ``closure_verified`` is True, when the full Joukowsky rise would breach
    either head limit at any point (with friction, see below).

    Up-surge and down-surge are checked at every point given, each against
    its own limit: the lowest steady head governs down-surge, the least
    margin (allowable - steady) governs up-surge.

    A full transient analysis is flagged when any check cannot be made or
    fails: missing steady head, allowable head or friction head, a slow
    closure estimate above half the Joukowsky value, friction above 10% of
    the Joukowsky head, or a head limit breached by the estimate or by the
    bound. The bound is the full Joukowsky rise (or the estimate, when the
    closure is rapid or ``closure_verified`` is True) plus the steady
    friction head, applied to both limits: line packing raises the head
    after a downstream closure and lowers it at the inlet after an upstream
    stop, and the event direction is not an input. ``max_head_m`` and
    ``min_head_m`` report the estimate without friction.

    A pump trip is a rapid event for almost every rising main: pass
    ``closure_time_s`` equal to the pump run-down time, or 0 if unknown.

    Args:
        length_m: Main length [m].
        diameter_m: Internal diameter [m].
        wall_m: Wall thickness [m].
        material: Key in ``MATERIALS`` or a ``PipeMaterial``.
        support: Axial restraint, see ``restraint_factor``.
        velocity_change_m_s: Steady velocity destroyed by the event [m/s].
        closure_time_s: Effective valve closure or pump stop time [s], >= 0.
        steady_head_m: Steady piezometric head above pipe crown at one point
            [m]. Shorthand for a one-point ``head_profile``; it clears the
            main only if that point governs both checks.
        allowable_head_m: Allowable head (e.g. PMA expressed as head) [m]
            at the same point as ``steady_head_m``.
        head_profile: (steady head, allowable head) [m] at each point along
            the main; allowable may be None where unknown (flagged). Both
            surge checks are made at every point.
        min_allowed_head_m: Lowest head before column separation risk
            [m gauge]; default -5 m leaves a margin above vapour pressure
            at sea level for water at 20 °C. The screen enforces that vapour
            pressure floor even with a lower input. Supply a stricter limit
            for higher temperatures or lower atmospheric pressures.
        friction_head_m: Steady friction head over the main [m]. Omitted
            means the line-packing check is not made, which is flagged; pass
            0 for a frictionless case.
        closure_verified: True when the effective closure time has been
            established for the actual valve law or pump run-down, so the
            slow-closure estimate may be relied on. Must be a bool; any
            other value (a string from configuration, NaN) raises TypeError.
        fluid: Liquid properties.
    """
    if not isinstance(closure_verified, bool):
        raise TypeError(
            f"closure_verified must be True or False, not {closure_verified!r}")
    mat = MATERIALS.get(material) if isinstance(material, str) else material
    if not isinstance(mat, PipeMaterial):
        raise ValueError("material must be a known material key or PipeMaterial")
    diameter_m, wall_m, modulus = _positive(
        diameter_m=diameter_m, wall_m=wall_m, elastic_modulus=mat.elastic_modulus)
    (poisson,) = _nonnegative(poisson_ratio=mat.poisson_ratio)
    if not isinstance(fluid, Fluid):
        raise ValueError("fluid must be a Fluid")
    density, bulk = _positive(density=fluid.density, bulk_modulus=fluid.bulk_modulus)
    fluid = Fluid(density, bulk, fluid.kinematic_viscosity)
    (length_m,) = _positive(length_m=length_m)
    (closure_time_s,) = _nonnegative(closure_time_s=closure_time_s)
    (velocity_change_m_s,) = _nonnegative(velocity_change_m_s=velocity_change_m_s)
    (min_allowed_head_m,) = _finite(min_allowed_head_m=min_allowed_head_m)
    # Gauge head at water vapour pressure at standard atmosphere. 2,339 Pa at
    # 20 °C: P. F. Egan (NIST), Precision Engineering 77 (2022) 46-64, p. 9.
    vapour_head = (2339.0 - 101325.0) / (density * GRAVITY)
    min_allowed_head_m = max(min_allowed_head_m, math.nextafter(vapour_head, math.inf))
    if head_profile is None:
        head_profile = ()
    if not isinstance(head_profile, Sequence) or isinstance(head_profile, (str, bytes, bytearray)):
        raise ValueError("head_profile must be a sequence of head pairs")
    raw = list(head_profile)
    if steady_head_m is not None:
        raw.append((steady_head_m, allowable_head_m))
    elif allowable_head_m is not None:
        _finite(allowable_head_m=allowable_head_m)  # unused without a steady head
    # Validate each head before converting (float() would take "50" and True),
    # then keep the floats: margins below are differences of these heads.
    points: list[tuple[float, float | None]] = []
    for i, row in enumerate(raw):
        if isinstance(row, (str, bytes, bytearray, Mapping, Set)):
            raise ValueError(f"head_profile point {i} must be a head pair")
        try:
            sh, ah = row
        except (TypeError, ValueError) as exc:
            raise ValueError(f"head_profile point {i} must be a head pair") from exc
        (sh,) = _finite(**{f"steady head at point {i}": sh})
        if ah is not None:
            (ah,) = _finite(**{f"allowable head at point {i}": ah})
        points.append((sh, ah))
    c1 = restraint_factor(support, poisson)
    a = korteweg_wave_speed(diameter_m, wall_m, modulus, c1=c1, fluid=fluid)
    period = pipe_period(length_m, a)
    dh_j = joukowsky_head_rise(a, velocity_change_m_s)
    dp_j = joukowsky_rise(density, a, velocity_change_m_s)
    _finite(joukowsky_pressure_pa=dp_j)

    notes: list[str] = []
    triggers: list[str] = []
    if closure_time_s <= period:
        closure_class = "rapid"
        dh = dh_j
        notes.append(
            f"closure {closure_time_s:.2f} s <= pipe period {period:.2f} s: full Joukowsky surge")
    else:
        closure_class = "slow"
        # Michaud: use the time ratio to avoid overflow in g times closure time.
        dh = dh_j * (period / closure_time_s)
        if dh_j > 0 and dh == 0:  # the time ratio alone can underflow
            (dh,) = _positive(estimated_head_rise_m=dh_j * period / closure_time_s)
        if dh > 0.5 * dh_j:
            triggers.append(
                f"slow-closure estimate {dh:.1f} m exceeds half the Joukowsky head {dh_j:.1f} m")

    if mat.name == "pe" or (diameter_m / wall_m) < 25:
        notes.append("thick or viscoelastic wall: thin-wall Korteweg speed is approximate")

    if friction_head_m is None:
        triggers.append("friction head not given: line packing not checked")
    else:
        (friction_head_m,) = _nonnegative(friction_head_m=friction_head_m)
        if friction_head_m > 0.1 * dh_j:
            triggers.append(
                f"friction head {friction_head_m:.1f} m > 10% of Joukowsky head: "
                "line packing can raise the surge above the Joukowsky value")

    # Bounding rise for the limit checks: the full Joukowsky value unless the
    # closure is rapid or its time is verified, plus the steady friction head
    # (line packing after the initial jump; also the down-surge at the inlet
    # after an upstream stop, as the event direction is not an input).
    # The reported max/min heads keep the estimate.
    unverified = closure_class == "slow" and not closure_verified
    fric = friction_head_m or 0.0
    bound = (dh_j if unverified else dh) + fric
    _finite(bound_m=bound)
    why = "; ".join(
        ([f"slow closure not verified: full Joukowsky rise {dh_j:.1f} m used, establish "
          "the effective closure time for the valve law or pump run-down"]
         if unverified else [])
        + ([f"friction {fric:.1f} m added for line packing"] if fric > 0 else []))

    max_head = min_head = None
    if not points:
        triggers.append("steady head not given: down-surge and up-surge not checked")
    else:
        max_head = max(sh for sh, _ in points) + dh
        lowest = min(range(len(points)), key=lambda i: points[i][0])
        low = points[lowest][0]
        min_head = low - dh
        _finite(max_head_m=max_head, min_head_m=min_head)
        # A positive change breaches a zero margin even when the sum rounds
        # back to the steady head. Otherwise the reported limits are inclusive.
        if min_head < min_allowed_head_m or (low == min_allowed_head_m and dh > 0):
            triggers.append(
                f"down-surge head {min_head:.1f} m at point {lowest} below "
                f"{min_allowed_head_m:.1f} m: column separation risk")
        elif low - bound < min_allowed_head_m or (low == min_allowed_head_m and bound > 0):
            triggers.append(
                f"down-surge bound {low - bound:.1f} m at point {lowest} "
                f"below {min_allowed_head_m:.1f} m ({why})")
        if any(ah is None for _, ah in points):
            triggers.append("allowable head not given at every point: up-surge not checked")
        checked = [(i, sh, ah) for i, (sh, ah) in enumerate(points) if ah is not None]
        if checked:
            i, sh, ah = min(checked, key=lambda p: p[2] - p[1])  # least margin
            if sh + dh > ah or (sh == ah and dh > 0):
                triggers.append(
                    f"up-surge head {sh + dh:.1f} m at point {i} above allowable {ah:.1f} m")
            elif sh + bound > ah or (sh == ah and bound > 0):
                triggers.append(
                    f"up-surge bound {sh + bound:.1f} m at point {i} above allowable "
                    f"{ah:.1f} m ({why})")

    needed = bool(triggers)
    reasons = tuple(triggers + notes)
    return SurgeScreen(
        wave_speed_m_s=a,
        pipe_period_s=period,
        joukowsky_head_m=dh_j,
        joukowsky_pressure_pa=dp_j,
        closure_class=closure_class,
        estimated_head_rise_m=dh,
        max_head_m=max_head,
        min_head_m=min_head,
        transient_analysis_needed=needed,
        reasons=reasons,
        material_basis=mat.basis,
    )
