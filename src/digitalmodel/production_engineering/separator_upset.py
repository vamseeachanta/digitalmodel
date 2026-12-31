"""Separator upset screen: oil and water level against time when a valve sticks.

A two-phase liquid balance (oil and water, inflow minus valve outflow) for a
horizontal or vertical cylindrical separator, integrated in time. It answers
how long an operator has before an alarm, a trip, liquid carry-over, water over
the weir or gas blow-by through a liquid outlet when a level control valve
sticks, closes, opens fully or the inflow steps (digitalmodel #9657).

Geometry (derived here, no external data)
-----------------------------------------
Levels are measured from the lowest point of the vessel shell.

* Horizontal cylinder, radius R, length L between tangent lines. Liquid
  cross-section at level h is the circular segment
  ``A(h) = R^2 acos((R - h)/R) - (R - h) sqrt(2 R h - h^2)``, so the shell
  volume is ``A(h) L``. The two 2:1 ellipsoidal heads (depth D/4 each)
  together form an ellipsoid with semi-axes R, R and R/2; integrating its
  horizontal slices gives
  ``V_heads(h) = (pi/2) (R^2 h - ((h - R)^3 + R^3)/3)``, which is
  ``2 pi R^3 / 3`` when full.
* Vertical cylinder, heads ignored or 2:1 ellipsoidal (depth c = D/4). The
  bottom head holds ``(pi R^2 / c^2) (c^2 z - (c^3 - (c - z)^3)/3)`` up to
  level z <= c; the top head mirrors it.
* With a weir (horizontal vessels only) the inlet compartment holds the shell
  from the inlet tangent line to the weir plus the inlet head; the oil bucket
  holds the rest of the shell plus the outlet head.

Valve
-----
Liquid flow through each control valve follows the incompressible-fluid,
turbulent-flow sizing equation of IEC 60534-2-1:2011 (ANSI/ISA-75.01.01) in
its Kv form, solved for flow:

    Q [m3/h] = Kv f(x) sqrt( (dp [bar]) / (rho / rho_0) ),  rho_0 = 1000 kg/m3

Kv is the user's rated coefficient (m3/h of water at 1 bar pressure drop);
Cv users convert with the numerical constants N1 in Table 1 of that standard.
No coefficient is built in. f(x) is the inherent characteristic: linear
``f = x`` or equal percentage ``f = R^(x - 1)`` with the user's rangeability R,
shut at x = 0. The piping geometry factor F_P is taken as 1 (valve size equal
to the line). When the liquid pressure recovery factor F_L, vapour pressure
and critical pressure are all given, the pressure drop is limited to the
choked value ``F_L^2 (p_1 - F_F p_v)`` with
``F_F = 0.96 - 0.28 sqrt(p_v / p_c)`` (IEC 60534-2-1:2011, choked flow);
otherwise the result says the choked-flow limit was not checked.

The valve inlet pressure is the separator pressure plus the hydrostatic
pressure of the layers above the outlet nozzle. A nozzle takes whatever phase
sits at its elevation: an uncovered liquid outlet passes gas (gas blow-by),
which this screen does not model, so its liquid flow stops. No reverse flow
(a valve with a negative pressure drop passes nothing).

Numerics
--------
Classical fourth-order Runge-Kutta on the phase volumes, the controller
integrals and the cumulative outflows, with a fixed time step. Spill over the
weir is a rate in the right-hand side that holds the inlet compartment at the
crest (oil first, then water); any remaining overshoot after a step, and any
volume driven below zero, is corrected as an exact transfer. The mass balance
therefore closes to round-off at every step and is reported.
Event times are interpolated linearly within the step.

Limits
------
A screen, not a HAZOP, a relief design or a trip-setting study. Not modelled:
slugging, foam, emulsion and separation time, vessel pressure change, gas
flow, level-instrument lag and the water-in-oil content of each layer. The
oil bucket is treated as well mixed if water spills into it.
"""

from __future__ import annotations

import math
from dataclasses import dataclass, field
from typing import Literal, Optional

GRAVITY_M_S2 = 9.80665  # standard gravity (CGPM 1901, ISO 80000-3)
KV_REFERENCE_DENSITY_KG_M3 = 1000.0  # rho_0 of the Kv definition, IEC 60534-2-1
PA_PER_BAR = 1.0e5

METHOD_REFERENCES = (
    "IEC 60534-2-1:2011 (ANSI/ISA-75.01.01), incompressible-fluid sizing "
    "equations for turbulent flow, Kv form; choked-flow pressure drop "
    "F_L^2 (p1 - F_F pv) with F_F = 0.96 - 0.28 sqrt(pv/pc); Table 1 "
    "numerical constants for Cv conversion",
    "Vessel volume against level: circular-segment area and 2:1 ellipsoidal "
    "head integrals derived in the module docstring",
    "Time integration: classical fourth-order Runge-Kutta, fixed step",
)

LIMITS = (
    "Screen only: not a HAZOP, a relief design or a trip-setting study.",
    "Not modelled: slugging, foam, emulsion, separation time, vessel "
    "pressure change, gas flow and level-instrument lag.",
    "Gas blow-by is reported when a liquid outlet is uncovered; the gas flow "
    "that follows is not calculated.",
    "Each layer is treated as pure oil or pure water; the oil bucket is "
    "well mixed if water spills over the weir.",
)

Orientation = Literal["horizontal", "vertical"]
Heads = Literal["ignored", "2:1 ellipsoidal"]
Characteristic = Literal["linear", "equal_percentage"]
UpsetKind = Literal["none", "stuck_at", "stuck_closed", "stuck_open", "inflow_step"]
Measurement = Literal["liquid", "interface", "bucket"]
Direction = Literal["rising", "falling"]


# --------------------------------------------------------------------------
# Inputs
# --------------------------------------------------------------------------


@dataclass(frozen=True)
class Vessel:
    """Separator shell. Weir position is measured from the inlet tangent line."""

    orientation: Orientation
    inside_diameter_m: float
    tangent_length_m: float
    heads: Heads = "ignored"
    weir_position_m: Optional[float] = None
    weir_height_m: Optional[float] = None


@dataclass(frozen=True)
class LevelController:
    """Proportional-integral level controller, direct acting on its valve.

    opening = bias + gain (level - setpoint) + (gain / Ti) * integral(error),
    clamped to 0..1, with the integral held while the output is saturated in
    the direction of the error (anti-windup). ``integral_time_s=None`` gives
    proportional control only.
    """

    setpoint_m: float
    gain_per_m: float
    bias_opening: float
    integral_time_s: Optional[float] = None


@dataclass(frozen=True)
class ControlValve:
    """Liquid outlet valve. Give either a controller or a fixed opening."""

    kv_m3_per_h: float
    characteristic: Characteristic
    downstream_pressure_pa_abs: float
    outlet_level_m: float = 0.0
    rangeability: Optional[float] = None
    controller: Optional[LevelController] = None
    fixed_opening: Optional[float] = None
    pressure_recovery_factor_fl: Optional[float] = None
    vapour_pressure_pa_abs: Optional[float] = None
    critical_pressure_pa_abs: Optional[float] = None


@dataclass(frozen=True)
class Upset:
    """The failure applied from ``start_s``.

    ``stuck_at`` with ``opening=None`` freezes the valve at the opening it has
    when the upset starts. ``inflow_step`` changes the inflows to the given
    rates; ``None`` keeps a rate unchanged.
    """

    kind: UpsetKind
    valve: Optional[Literal["oil", "water"]] = None
    opening: Optional[float] = None
    start_s: float = 0.0
    oil_inflow_after_m3_s: Optional[float] = None
    water_inflow_after_m3_s: Optional[float] = None


@dataclass(frozen=True)
class LevelSwitch:
    """An alarm or trip level and the direction that sets it off."""

    name: str
    measurement: Measurement
    level_m: float
    direction: Direction


# --------------------------------------------------------------------------
# Outputs
# --------------------------------------------------------------------------


@dataclass(frozen=True)
class EventTime:
    name: str
    reached: bool
    time_s: Optional[float]
    time_after_upset_s: Optional[float]
    status: str


@dataclass(frozen=True)
class SeparatorUpsetResult:
    events: tuple[EventTime, ...]
    times_s: tuple[float, ...]
    liquid_level_m: tuple[float, ...]
    interface_level_m: tuple[float, ...]
    bucket_level_m: tuple[Optional[float], ...]
    oil_valve_opening: tuple[float, ...]
    water_valve_opening: tuple[float, ...]
    oil_retention_initial_s: Optional[float]
    oil_retention_minimum_s: Optional[float]
    water_retention_initial_s: Optional[float]
    water_retention_minimum_s: Optional[float]
    mass_balance_max_residual_kg: float
    mass_balance_max_relative: float
    choked_flow_checked: dict
    time_step_s: float
    duration_s: float
    stopped_early_s: Optional[float]
    warnings: tuple[str, ...]
    limits: tuple[str, ...] = LIMITS
    method_references: tuple[str, ...] = METHOD_REFERENCES

    def event(self, name: str) -> EventTime:
        for item in self.events:
            if item.name == name:
                return item
        raise KeyError(name)


# --------------------------------------------------------------------------
# Geometry
# --------------------------------------------------------------------------


def horizontal_segment_area_m2(level_m: float, radius_m: float) -> float:
    """Circular-segment area below ``level_m`` in a circle of ``radius_m``."""
    h = min(max(level_m, 0.0), 2.0 * radius_m)
    r = radius_m
    return r * r * math.acos((r - h) / r) - (r - h) * math.sqrt(
        max(2.0 * r * h - h * h, 0.0)
    )


def horizontal_head_pair_volume_m3(level_m: float, radius_m: float) -> float:
    """Liquid in both 2:1 ellipsoidal heads of a horizontal vessel."""
    h = min(max(level_m, 0.0), 2.0 * radius_m)
    r = radius_m
    return 0.5 * math.pi * (r * r * h - ((h - r) ** 3 + r**3) / 3.0)


class _Compartment:
    """Volume against level for one liquid compartment."""

    def __init__(
        self, kind: str, radius_m: float, length_m: float, head_fraction: float
    ):
        # kind: "horizontal" (shell length + head_fraction of a head pair)
        #       "vertical" (shell length, heads if head_fraction > 0)
        self.kind = kind
        self.r = radius_m
        self.length = length_m
        self.head_fraction = head_fraction
        if kind == "horizontal":
            self.height = 2.0 * radius_m
        else:
            self.c = 0.5 * radius_m if head_fraction > 0 else 0.0
            self.height = length_m + 2.0 * self.c
        self.full_volume = self.volume(self.height)

    def _vertical_cap(self, z: float) -> float:
        c, r = self.c, self.r
        z = min(max(z, 0.0), c)
        return math.pi * r * r / (c * c) * (c * c * z - (c**3 - (c - z) ** 3) / 3.0)

    def volume(self, level_m: float) -> float:
        h = min(max(level_m, 0.0), self.height)
        if self.kind == "horizontal":
            return horizontal_segment_area_m2(
                h, self.r
            ) * self.length + self.head_fraction * (
                horizontal_head_pair_volume_m3(h, self.r)
            )
        area = math.pi * self.r * self.r
        if self.c == 0.0:
            return area * h
        cap_full = self._vertical_cap(self.c)
        if h <= self.c:
            return self._vertical_cap(h)
        if h <= self.c + self.length:
            return cap_full + area * (h - self.c)
        return 2.0 * cap_full + area * self.length - self._vertical_cap(self.height - h)

    def area(self, level_m: float) -> float:
        h = min(max(level_m, 0.0), self.height)
        r = self.r
        if self.kind == "horizontal":
            chord = 2.0 * math.sqrt(max(h * (2.0 * r - h), 0.0))
            return chord * self.length + self.head_fraction * 0.5 * math.pi * h * (
                2.0 * r - h
            )
        full = math.pi * r * r
        if self.c == 0.0:
            return full
        if h < self.c:
            return full * (1.0 - ((self.c - h) / self.c) ** 2)
        if h <= self.c + self.length:
            return full
        return full * (1.0 - ((h - self.c - self.length) / self.c) ** 2)

    def level(self, volume_m3: float) -> float:
        if volume_m3 <= 0.0:
            return 0.0
        if volume_m3 >= self.full_volume:
            return self.height
        lo, hi = 0.0, self.height
        h = self.height * volume_m3 / self.full_volume
        for _ in range(100):
            f = self.volume(h) - volume_m3
            if f > 0.0:
                hi = h
            else:
                lo = h
            if abs(f) <= 1e-13 * max(self.full_volume, 1.0) or hi - lo < 1e-13:
                break
            a = self.area(h)
            step = h - f / a if a > 0.0 else -1.0
            h = step if lo < step < hi else 0.5 * (lo + hi)
        return h


# --------------------------------------------------------------------------
# Valve
# --------------------------------------------------------------------------


def valve_liquid_flow_m3_s(
    *,
    kv_m3_per_h: float,
    opening: float,
    characteristic: Characteristic,
    pressure_drop_pa: float,
    density_kg_m3: float,
    rangeability: Optional[float] = None,
    inlet_pressure_pa_abs: Optional[float] = None,
    pressure_recovery_factor_fl: Optional[float] = None,
    vapour_pressure_pa_abs: Optional[float] = None,
    critical_pressure_pa_abs: Optional[float] = None,
) -> tuple[float, bool]:
    """Liquid flow [m3/s] and a choked flag, IEC 60534-2-1 Kv form (F_P = 1)."""
    x = min(max(opening, 0.0), 1.0)
    if x <= 0.0 or pressure_drop_pa <= 0.0:
        return 0.0, False
    if characteristic == "linear":
        f = x
    elif characteristic == "equal_percentage":
        if rangeability is None or not rangeability > 1.0:
            raise ValueError("equal_percentage needs rangeability > 1")
        f = rangeability ** (x - 1.0)
    else:
        raise ValueError(f"unknown characteristic {characteristic!r}")
    dp = pressure_drop_pa
    choked = False
    if None not in (
        pressure_recovery_factor_fl,
        vapour_pressure_pa_abs,
        critical_pressure_pa_abs,
        inlet_pressure_pa_abs,
    ):
        ff = 0.96 - 0.28 * math.sqrt(vapour_pressure_pa_abs / critical_pressure_pa_abs)
        dp_choked = pressure_recovery_factor_fl**2 * (
            inlet_pressure_pa_abs - ff * vapour_pressure_pa_abs
        )
        if dp > dp_choked:
            dp = max(dp_choked, 0.0)
            choked = True
    q_m3_h = (
        kv_m3_per_h
        * f
        * math.sqrt((dp / PA_PER_BAR) / (density_kg_m3 / KV_REFERENCE_DENSITY_KG_M3))
    )
    return q_m3_h / 3600.0, choked


# --------------------------------------------------------------------------
# Engine
# --------------------------------------------------------------------------

# A liquid outlet counts as uncovered when the liquid stands within this height of it
_UNCOVERED_TOL_M = 1.0e-9

# State vector indices
_VW, _VO, _BO, _BW, _IO, _IW, _OUT_O, _OUT_W, _IN_O, _IN_W = range(10)


def _finite_positive(**kw: float) -> None:
    for k, v in kw.items():
        if not (isinstance(v, (int, float)) and math.isfinite(v) and v > 0):
            raise ValueError(f"{k} must be a finite positive number, got {v!r}")


def _finite_nonneg(**kw: float) -> None:
    for k, v in kw.items():
        if not (isinstance(v, (int, float)) and math.isfinite(v) and v >= 0):
            raise ValueError(f"{k} must be a finite non-negative number, got {v!r}")


@dataclass
class _Model:
    sep: _Compartment
    bucket: Optional[_Compartment]
    crest_m: Optional[float]
    crest_volume: Optional[float]
    rho_o: float
    rho_w: float
    p_sep: float
    oil_valve: ControlValve
    water_valve: ControlValve
    upset: Upset
    q_oil: float
    q_water: float
    frozen: dict = field(default_factory=dict)
    choked_seen: dict = field(default_factory=lambda: {"oil": False, "water": False})
    stage_seen: set = field(default_factory=set)

    # ----- levels
    def levels(self, y: list[float]) -> tuple[float, float, Optional[float]]:
        h_w = self.sep.level(y[_VW])
        h_t = self.sep.level(y[_VW] + y[_VO])
        h_b = self.bucket.level(y[_BO] + y[_BW]) if self.bucket is not None else None
        return h_t, h_w, h_b

    def inflows(self, t: float) -> tuple[float, float]:
        u = self.upset
        if u.kind == "inflow_step" and t >= u.start_s:
            qo = (
                self.q_oil
                if u.oil_inflow_after_m3_s is None
                else u.oil_inflow_after_m3_s
            )
            qw = (
                self.q_water
                if u.water_inflow_after_m3_s is None
                else u.water_inflow_after_m3_s
            )
            return qo, qw
        return self.q_oil, self.q_water

    # ----- openings
    def _measured(self, which: str, levels) -> float:
        h_t, h_w, h_b = levels
        if which == "water":
            return h_w
        return h_b if self.bucket is not None else h_t

    def opening(
        self, which: str, t: float, y: list[float], levels
    ) -> tuple[float, float]:
        """Return (opening, d(integral)/dt) for the oil or water valve."""
        valve = self.oil_valve if which == "oil" else self.water_valve
        u = self.upset
        if (
            u.valve == which
            and u.kind in ("stuck_at", "stuck_closed", "stuck_open")
            and t >= u.start_s
        ):
            if u.kind == "stuck_closed":
                return 0.0, 0.0
            if u.kind == "stuck_open":
                return 1.0, 0.0
            if which in self.frozen:
                return self.frozen[which], 0.0
            # stuck_at before the freeze is captured: the healthy opening applies
        if valve.controller is None:
            return float(valve.fixed_opening), 0.0
        c = valve.controller
        err = self._measured(which, levels) - c.setpoint_m
        integral = y[_IO] if which == "oil" else y[_IW]
        raw = c.bias_opening + c.gain_per_m * err
        if c.integral_time_s is not None:
            raw += c.gain_per_m / c.integral_time_s * integral
        x = min(max(raw, 0.0), 1.0)
        d_int = 0.0
        if c.integral_time_s is not None:
            windup = (raw >= 1.0 and err > 0.0) or (raw <= 0.0 and err < 0.0)
            d_int = 0.0 if windup else err
        return x, d_int

    # ----- outlets
    def _nozzle(self, which: str, levels) -> tuple[str, float]:
        """(phase at the nozzle, hydrostatic pressure above it) for a valve."""
        h_t, h_w, h_b = levels
        valve = self.oil_valve if which == "oil" else self.water_valve
        z = valve.outlet_level_m
        if which == "oil" and self.bucket is not None:
            if h_b <= z + _UNCOVERED_TOL_M:
                return "gas", 0.0
            return "bucket", 0.0  # pressure added by caller with mixed density
        if h_t <= z + _UNCOVERED_TOL_M:
            return "gas", 0.0
        oil_above = h_t - max(h_w, z)
        water_above = max(h_w - z, 0.0)
        p = (
            self.rho_o * GRAVITY_M_S2 * oil_above
            + self.rho_w * GRAVITY_M_S2 * water_above
        )
        return ("water" if h_w > z else "oil"), p

    def outflow(
        self, which: str, opening: float, y: list[float], levels
    ) -> tuple[float, float]:
        """Volumetric outflow split (oil, water) through one valve [m3/s]."""
        valve = self.oil_valve if which == "oil" else self.water_valve
        phase, p_head = self._nozzle(which, levels)
        self.stage_seen.add((which, "oil" if phase == "bucket" else phase))
        if phase == "gas" or opening <= 0.0:
            return 0.0, 0.0
        if phase == "bucket":
            vol = y[_BO] + y[_BW]
            if vol <= 0.0:
                return 0.0, 0.0
            frac_w = min(max(y[_BW] / vol, 0.0), 1.0)
            rho = self.rho_o * (1.0 - frac_w) + self.rho_w * frac_w
            p_head = rho * GRAVITY_M_S2 * (levels[2] - valve.outlet_level_m)
        else:
            frac_w = 1.0 if phase == "water" else 0.0
            rho = self.rho_w if phase == "water" else self.rho_o
        p_in = self.p_sep + p_head
        q, choked = valve_liquid_flow_m3_s(
            kv_m3_per_h=valve.kv_m3_per_h,
            opening=opening,
            characteristic=valve.characteristic,
            pressure_drop_pa=p_in - valve.downstream_pressure_pa_abs,
            density_kg_m3=rho,
            rangeability=valve.rangeability,
            inlet_pressure_pa_abs=p_in,
            pressure_recovery_factor_fl=valve.pressure_recovery_factor_fl,
            vapour_pressure_pa_abs=valve.vapour_pressure_pa_abs,
            critical_pressure_pa_abs=valve.critical_pressure_pa_abs,
        )
        if choked:
            self.choked_seen[which] = True
        return q * (1.0 - frac_w), q * frac_w

    # ----- right-hand side
    def rhs(self, t: float, y: list[float]) -> tuple[list[float], float, float]:
        levels = self.levels(y)
        qo_in, qw_in = self.inflows(t)
        x_o, di_o = self.opening("oil", t, y, levels)
        x_w, di_w = self.opening("water", t, y, levels)
        oil_o, oil_w = self.outflow("oil", x_o, y, levels)
        wat_o, wat_w = self.outflow("water", x_w, y, levels)
        d = [0.0] * 10
        if self.bucket is None:
            d[_VW] = qw_in - oil_w - wat_w
            d[_VO] = qo_in - oil_o - wat_o
        else:
            # the water valve draws on the inlet compartment, the oil valve on the bucket
            d[_VW] = qw_in - wat_w
            d[_VO] = qo_in - wat_o
            d[_BO] = -oil_o
            d[_BW] = -oil_w
            # at the crest, whatever the inlet compartment gains spills into the bucket:
            # oil while an oil layer remains, then the arriving oil and the water
            net = d[_VW] + d[_VO]
            if net > 0.0 and y[_VW] + y[_VO] >= self.crest_volume * (1.0 - 1e-12):
                if y[_VO] > 1e-12 * self.crest_volume:
                    spill_o, spill_w = net, 0.0
                else:
                    spill_o = min(max(d[_VO], 0.0), net)
                    spill_w = net - spill_o
                d[_VO] -= spill_o
                d[_VW] -= spill_w
                d[_BO] += spill_o
                d[_BW] += spill_w
        d[_IO], d[_IW] = di_o, di_w
        d[_OUT_O] = oil_o + wat_o
        d[_OUT_W] = oil_w + wat_w
        d[_IN_O], d[_IN_W] = qo_in, qw_in
        return d, x_o, x_w


def _rk4(model: _Model, t: float, y: list[float], dt: float) -> list[float]:
    k1, _, _ = model.rhs(t, y)
    y2 = [a + 0.5 * dt * b for a, b in zip(y, k1)]
    k2, _, _ = model.rhs(t + 0.5 * dt, y2)
    y3 = [a + 0.5 * dt * b for a, b in zip(y, k2)]
    k3, _, _ = model.rhs(t + 0.5 * dt, y3)
    y4 = [a + dt * b for a, b in zip(y, k3)]
    k4, _, _ = model.rhs(t + dt, y4)
    return [
        a + dt / 6.0 * (b1 + 2 * b2 + 2 * b3 + b4)
        for a, b1, b2, b3, b4 in zip(y, k1, k2, k3, k4)
    ]


def _project(model: _Model, y: list[float]) -> float:
    """Weir spill and non-negative volumes, as exact transfers.

    Returns the water volume spilled over the weir in this step.
    """
    water = 0.0
    for vol, out in ((_VW, _OUT_W), (_VO, _OUT_O), (_BO, _OUT_O), (_BW, _OUT_W)):
        if y[vol] < 0.0:
            y[out] += y[vol]  # the overshoot never left the vessel
            y[vol] = 0.0
    if model.crest_volume is not None:
        excess = y[_VW] + y[_VO] - model.crest_volume
        if excess > 0.0:
            oil = min(excess, y[_VO])
            y[_VO] -= oil
            y[_BO] += oil
            water = excess - oil
            y[_VW] -= water
            y[_BW] += water
    return water


def _mass(model: _Model, y: list[float]) -> float:
    return model.rho_o * (y[_VO] + y[_BO]) + model.rho_w * (y[_VW] + y[_BW])


def separator_upset(
    *,
    vessel: Vessel,
    oil_inflow_m3_s: float,
    water_inflow_m3_s: float,
    oil_density_kg_m3: float,
    water_density_kg_m3: float,
    separator_pressure_pa_abs: float,
    initial_liquid_level_m: float,
    initial_interface_level_m: float,
    oil_valve: ControlValve,
    water_valve: ControlValve,
    upset: Upset,
    duration_s: float,
    time_step_s: float,
    initial_bucket_level_m: Optional[float] = None,
    level_switches: tuple[LevelSwitch, ...] = (),
    carry_over_level_m: Optional[float] = None,
) -> SeparatorUpsetResult:
    """Integrate the oil and water levels and report the time to each event.

    ``initial_liquid_level_m`` and ``initial_interface_level_m`` are the total
    liquid level and the oil-water interface in the inlet compartment (the
    whole vessel without a weir). ``carry_over_level_m`` is the liquid level
    at which liquid reaches the gas outlet or mist extractor; it defaults to
    the top of the vessel. Each event is reported with the time from the start
    of the run and from the start of the upset, or as not reached.
    """
    _finite_positive(
        inside_diameter_m=vessel.inside_diameter_m,
        tangent_length_m=vessel.tangent_length_m,
        oil_density_kg_m3=oil_density_kg_m3,
        water_density_kg_m3=water_density_kg_m3,
        separator_pressure_pa_abs=separator_pressure_pa_abs,
        duration_s=duration_s,
        time_step_s=time_step_s,
    )
    _finite_nonneg(
        oil_inflow_m3_s=oil_inflow_m3_s,
        water_inflow_m3_s=water_inflow_m3_s,
        initial_liquid_level_m=initial_liquid_level_m,
        initial_interface_level_m=initial_interface_level_m,
        upset_start_s=upset.start_s,
    )
    if vessel.orientation not in ("horizontal", "vertical"):
        raise ValueError("orientation must be 'horizontal' or 'vertical'")
    if vessel.heads not in ("ignored", "2:1 ellipsoidal"):
        raise ValueError("heads must be 'ignored' or '2:1 ellipsoidal'")
    if water_density_kg_m3 <= oil_density_kg_m3:
        raise ValueError("water density must exceed oil density for a layered balance")
    if time_step_s > duration_s:
        raise ValueError("time_step_s must not exceed duration_s")

    r = 0.5 * vessel.inside_diameter_m
    heads = vessel.heads == "2:1 ellipsoidal"
    weir = vessel.weir_position_m is not None or vessel.weir_height_m is not None
    bucket = None
    crest_m = crest_volume = None
    if vessel.orientation == "horizontal":
        if weir:
            if vessel.weir_position_m is None or vessel.weir_height_m is None:
                raise ValueError("a weir needs both weir_position_m and weir_height_m")
            _finite_positive(
                weir_position_m=vessel.weir_position_m,
                weir_height_m=vessel.weir_height_m,
            )
            if vessel.weir_position_m >= vessel.tangent_length_m:
                raise ValueError("weir_position_m must lie inside the tangent length")
            if vessel.weir_height_m >= vessel.inside_diameter_m:
                raise ValueError("weir_height_m must be below the top of the shell")
            half = 0.5 if heads else 0.0
            sep = _Compartment("horizontal", r, vessel.weir_position_m, half)
            bucket = _Compartment(
                "horizontal", r, vessel.tangent_length_m - vessel.weir_position_m, half
            )
            crest_m = vessel.weir_height_m
            crest_volume = sep.volume(crest_m)
        else:
            sep = _Compartment(
                "horizontal", r, vessel.tangent_length_m, 1.0 if heads else 0.0
            )
    else:
        if weir:
            raise ValueError("a weir is supported for horizontal vessels only")
        sep = _Compartment(
            "vertical", r, vessel.tangent_length_m, 1.0 if heads else 0.0
        )

    if initial_interface_level_m > initial_liquid_level_m:
        raise ValueError("initial interface level must not exceed the liquid level")
    if initial_liquid_level_m > sep.height:
        raise ValueError("initial liquid level is above the top of the vessel")
    if crest_m is not None:
        if initial_liquid_level_m > crest_m:
            raise ValueError(
                "initial liquid level in the inlet compartment exceeds the weir crest"
            )
        if initial_bucket_level_m is None:
            raise ValueError("a weir needs initial_bucket_level_m")
        _finite_nonneg(initial_bucket_level_m=initial_bucket_level_m)
        if initial_bucket_level_m >= crest_m:
            raise ValueError("initial bucket level must be below the weir crest")
    carry = sep.height if carry_over_level_m is None else carry_over_level_m
    _finite_positive(carry_over_level_m=carry)
    if carry > sep.height:
        raise ValueError("carry_over_level_m is above the top of the vessel")

    for name, valve in (("oil", oil_valve), ("water", water_valve)):
        _finite_positive(**{f"{name}_valve kv_m3_per_h": valve.kv_m3_per_h})
        _finite_positive(
            **{
                f"{name}_valve downstream_pressure_pa_abs": valve.downstream_pressure_pa_abs
            }
        )
        _finite_nonneg(**{f"{name}_valve outlet_level_m": valve.outlet_level_m})
        if (valve.controller is None) == (valve.fixed_opening is None):
            raise ValueError(
                f"{name} valve needs exactly one of controller or fixed_opening"
            )
        if valve.fixed_opening is not None and not 0.0 <= valve.fixed_opening <= 1.0:
            raise ValueError(f"{name} valve fixed_opening must lie in 0..1")
        if (
            valve.characteristic == "equal_percentage"
            and not (valve.rangeability or 0) > 1.0
        ):
            raise ValueError(f"{name} valve: equal_percentage needs rangeability > 1")
        if valve.controller is not None:
            c = valve.controller
            _finite_positive(**{f"{name} controller gain_per_m": c.gain_per_m})
            if not 0.0 <= c.bias_opening <= 1.0:
                raise ValueError(f"{name} controller bias_opening must lie in 0..1")
            if c.integral_time_s is not None:
                _finite_positive(
                    **{f"{name} controller integral_time_s": c.integral_time_s}
                )

    if upset.kind not in (
        "none",
        "stuck_at",
        "stuck_closed",
        "stuck_open",
        "inflow_step",
    ):
        raise ValueError(f"unknown upset kind {upset.kind!r}")
    if upset.kind in ("stuck_at", "stuck_closed", "stuck_open") and upset.valve not in (
        "oil",
        "water",
    ):
        raise ValueError("a stuck-valve upset names the valve: 'oil' or 'water'")
    if upset.opening is not None and not 0.0 <= upset.opening <= 1.0:
        raise ValueError("upset opening must lie in 0..1")
    for q in (upset.oil_inflow_after_m3_s, upset.water_inflow_after_m3_s):
        if q is not None:
            _finite_nonneg(inflow_after_m3_s=q)

    for sw in level_switches:
        if sw.measurement not in ("liquid", "interface", "bucket"):
            raise ValueError(f"level switch {sw.name!r}: unknown measurement")
        if sw.direction not in ("rising", "falling"):
            raise ValueError(
                f"level switch {sw.name!r}: direction must be 'rising' or 'falling'"
            )
        if sw.measurement == "bucket" and bucket is None:
            raise ValueError(f"level switch {sw.name!r}: no bucket without a weir")
        _finite_nonneg(**{f"level switch {sw.name}": sw.level_m})

    model = _Model(
        sep=sep,
        bucket=bucket,
        crest_m=crest_m,
        crest_volume=crest_volume,
        rho_o=oil_density_kg_m3,
        rho_w=water_density_kg_m3,
        p_sep=separator_pressure_pa_abs,
        oil_valve=oil_valve,
        water_valve=water_valve,
        upset=upset,
        q_oil=oil_inflow_m3_s,
        q_water=water_inflow_m3_s,
    )

    y = [0.0] * 10
    y[_VW] = sep.volume(initial_interface_level_m)
    y[_VO] = sep.volume(initial_liquid_level_m) - y[_VW]
    if bucket is not None:
        y[_BO] = bucket.volume(initial_bucket_level_m)
    # controller integrals start at zero: the opening starts at bias + gain * error
    levels = model.levels(y)
    m0 = _mass(model, y)
    warnings: list[str] = []

    def phases(lv) -> dict:
        return {k: model._nozzle(k, lv)[0] for k in ("oil", "water")}

    ph = phases(levels)
    if ph["oil"] == "gas":
        warnings.append("oil outlet is uncovered at the start")
    if ph["water"] != "water":
        warnings.append(f"water outlet sees {ph['water']} at the start")
    if ph["oil"] == "water":
        warnings.append("oil outlet sees water at the start")

    # Event bookkeeping
    switches = list(level_switches)
    switches.append(LevelSwitch("liquid carry-over", "liquid", carry, "rising"))
    if crest_m is not None:
        switches.append(
            LevelSwitch("bucket full to weir crest", "bucket", crest_m, "rising")
        )
    hit: dict[str, Optional[float]] = {s.name: None for s in switches}

    def vol_of(measurement: str, yv: list[float]) -> float:
        if measurement == "liquid":
            return yv[_VW] + yv[_VO]
        if measurement == "interface":
            return yv[_VW]
        return yv[_BO] + yv[_BW]

    threshold = {
        s.name: (bucket if s.measurement == "bucket" else sep).volume(s.level_m)
        for s in switches
    }
    phase_events = {
        ("oil", "gas"): "gas blow-by at oil outlet",
        ("water", "gas"): "gas blow-by at water outlet",
        ("water", "oil"): "oil to water outlet",
        ("oil", "water"): "water to oil outlet",
    }
    for name in phase_events.values():
        hit[name] = None
    if crest_m is not None:
        hit["water over weir"] = None

    times = [0.0]
    lvl_t, lvl_i, lvl_b = [levels[0]], [levels[1]], [levels[2]]
    _, x_o0, x_w0 = model.rhs(0.0, y)
    op_o, op_w = [x_o0], [x_w0]

    def retention(yv, t) -> tuple[Optional[float], Optional[float]]:
        qo, qw = model.inflows(t)
        ro = (yv[_VO] + yv[_BO]) / qo if qo > 0 else None
        rw = yv[_VW] / qw if qw > 0 else None
        return ro, rw

    ro0, rw0 = retention(y, 0.0)
    ro_min, rw_min = ro0, rw0
    max_res = 0.0
    t = 0.0
    stopped = None
    n_steps = int(math.ceil(duration_s / time_step_s - 1e-9))
    for _ in range(n_steps):
        dt = min(time_step_s, duration_s - t)
        # split the step at the upset start so the change lands on a step boundary
        if t < upset.start_s < t + dt - 1e-12:
            dt = upset.start_s - t
        if (
            upset.kind == "stuck_at"
            and upset.valve not in model.frozen
            and t + 1e-12 >= upset.start_s
        ):
            if upset.opening is not None:
                model.frozen[upset.valve] = upset.opening
            else:
                _, xo, xw = model.rhs(t, y)
                model.frozen[upset.valve] = xo if upset.valve == "oil" else xw
        model.stage_seen.clear()
        y_new = _rk4(model, t, y, dt)
        spilled_water = _project(model, y_new)
        if hit.get("water over weir", 1.0) is None and (
            spilled_water > 0.0 or y_new[_BW] > y[_BW] + 1e-12 * sep.full_volume
        ):
            hit["water over weir"] = t + dt
        t_new = t + dt
        lv_new = model.levels(y_new)

        for s in switches:
            if hit[s.name] is not None:
                continue
            # interpolate on the integrated volume, which is smooth in time
            a, b = vol_of(s.measurement, y), vol_of(s.measurement, y_new)
            v_th = threshold[s.name]
            tol = 1e-12 * sep.full_volume
            if s.direction == "rising":
                crossed = a < v_th - tol and b >= v_th - tol
            else:
                crossed = a > v_th + tol and b <= v_th + tol
            if crossed:
                frac = min(max((v_th - a) / (b - a), 0.0), 1.0) if b != a else 1.0
                hit[s.name] = t + frac * dt
        # a phase change at an outlet seen by any stage of the step, or at its end,
        # is reported at the end of the step (one-step resolution)
        ph_new = phases(lv_new)
        seen = set(model.stage_seen) | {(k, v) for k, v in ph_new.items()}
        for valve_name, phase in sorted(seen):
            if phase != ph[valve_name]:
                key = (valve_name, phase)
                if key in phase_events and hit[phase_events[key]] is None:
                    hit[phase_events[key]] = t_new
        ph = ph_new

        m_in = model.rho_o * y_new[_IN_O] + model.rho_w * y_new[_IN_W]
        # outflow mass by phase: oil volume at oil density, water volume at water density
        m_out = model.rho_o * y_new[_OUT_O] + model.rho_w * y_new[_OUT_W]
        res = abs(m0 + m_in - m_out - _mass(model, y_new))
        max_res = max(max_res, res)

        y, t, levels = y_new, t_new, lv_new
        _, xo, xw = model.rhs(t, y)
        times.append(t)
        lvl_t.append(levels[0])
        lvl_i.append(levels[1])
        lvl_b.append(levels[2])
        op_o.append(xo)
        op_w.append(xw)
        ro, rw = retention(y, t)
        if ro is not None:
            ro_min = ro if ro_min is None else min(ro_min, ro)
        if rw is not None:
            rw_min = rw if rw_min is None else min(rw_min, rw)
        if hit.get("bucket full to weir crest") is not None:
            stopped = t
            warnings.append(
                "the oil bucket filled to the weir crest; the two-compartment model ends here"
            )
            break
        if t >= duration_s - 1e-12:
            break

    for name in ("gas blow-by at oil outlet", "gas blow-by at water outlet"):
        if hit.get(name) is not None:
            warnings.append(
                f"{name} at {hit[name]:.6g} s: after it the liquid stands at the outlet and "
                "the gas flow that follows is not calculated"
            )
    events = []
    for name, when in hit.items():
        if when is None:
            events.append(
                EventTime(name, False, None, None, f"not reached within {t:.6g} s")
            )
        else:
            after = when - upset.start_s if upset.kind != "none" else None
            events.append(EventTime(name, True, when, after, "reached"))

    choked = {}
    for name, valve in (("oil", oil_valve), ("water", water_valve)):
        given = None not in (
            valve.pressure_recovery_factor_fl,
            valve.vapour_pressure_pa_abs,
            valve.critical_pressure_pa_abs,
        )
        choked[name] = (
            (
                "choked during the run"
                if model.choked_seen[name]
                else "checked, not choked"
            )
            if given
            else "not checked: F_L, vapour pressure and critical pressure not given"
        )

    scale = max(m0, model.rho_w * sep.full_volume * 1e-6, 1e-12)
    return SeparatorUpsetResult(
        events=tuple(events),
        times_s=tuple(times),
        liquid_level_m=tuple(lvl_t),
        interface_level_m=tuple(lvl_i),
        bucket_level_m=tuple(lvl_b),
        oil_valve_opening=tuple(op_o),
        water_valve_opening=tuple(op_w),
        oil_retention_initial_s=ro0,
        oil_retention_minimum_s=ro_min,
        water_retention_initial_s=rw0,
        water_retention_minimum_s=rw_min,
        mass_balance_max_residual_kg=max_res,
        mass_balance_max_relative=max_res / scale,
        choked_flow_checked=choked,
        time_step_s=time_step_s,
        duration_s=duration_s,
        stopped_early_s=stopped,
        warnings=tuple(warnings),
    )


__all__ = [
    "ControlValve",
    "EventTime",
    "LevelController",
    "LevelSwitch",
    "SeparatorUpsetResult",
    "Upset",
    "Vessel",
    "horizontal_head_pair_volume_m3",
    "horizontal_segment_area_m2",
    "separator_upset",
    "valve_liquid_flow_m3_s",
]
