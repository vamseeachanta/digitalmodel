"""Drilling-riser DP drift-off screen (twin C #1375, epic #1372).

A CONSERVATIVE quasi-static screen of the vessel's drift-off after thruster /
station-keeping loss: the net environmental force drives the vessel off station
until it reaches the flex-joint-limited watch circle. Reports the **time-to-limit**
and the **point-of-disconnect** (the EDS — emergency-disconnect-sequence — window).

Design (per the #1375 T2 review — conservative in the failure regime):
  * ONE :class:`EnvironmentalConditions` drives BOTH the watch-circle limit
    (``watch_circle_limit`` scans :func:`compute_operating_envelope`) AND the
    environmental force (reusing the public Newman/flat-plate/wind model in
    :mod:`digitalmodel.subsea.mooring_analysis.designer`) — a higher current
    shrinks the circle AND raises the force.
  * SI throughout: the environmental model returns kN; converted to newtons at the
    boundary (``* 1000``) to combine with :class:`DPState` thrust (N).
  * The drift is budgeted from the ACTUAL measured offset ``x0`` (the vessel is
    already off-station when thrusters fail) using the vessel's velocity at EDS
    initiation, NOT the full watch circle from rest.
  * Thrust credit is conservative: :class:`DPState` is scalar (no direction), so
    surviving thrust is credited only through a low ``thrust_efficiency`` (default
    0) and reported separately as a margin — never full opposition.
  * The effective mass uses the LOW end of its band (time-to-limit ``~ sqrt(m)``).
  * Every result self-marks ``tier="quasi_static_screening"`` + a disclaimer; the
    full time-domain (added mass, recoil, thruster ramp-down) is the deferred
    solver tier (a ``solver.licensed=False`` #1346-style stub).

Limits stay the cited getters (:func:`resolve_envelope_criteria`); this module
constructs NO ``Citation`` / ``CitedValue`` — ``m_eff`` / ``t_eds`` /
``thrust_efficiency`` / the environmental coefficients are plain config values,
never a standard.
"""
from __future__ import annotations

import math
from dataclasses import dataclass
from pathlib import Path
from typing import Optional

import numpy as np
import yaml

from digitalmodel.drilling_riser.envelope import (
    EnvelopeCriteria,
    OperatingMode,
    RiserSection,
    SeaState,
    compute_operating_envelope,
)
from digitalmodel.drilling_riser.operability import watch_circle_radius_m
from digitalmodel.drilling_riser.telemetry_inputs import DPState
from digitalmodel.subsea.mooring_analysis.designer import MooringDesigner
from digitalmodel.subsea.mooring_analysis.models import (
    EnvironmentalConditions,
    MooringSystem,
    MooringType,
    VesselParticulars,
)
from digitalmodel.common import validate as _v

CONFIG_PATH = Path(__file__).with_name("drift_off_config.yml")

SCREENING_DISCLAIMER = (
    "Quasi-static drift-off screen: a constant-acceleration LOWER BOUND on "
    "time-to-limit (ignores hull drag/damping, riser lateral restoring and the "
    "thruster ramp-down — all conservative). NOT a time-domain dynamic result; "
    "added mass, recoil and coupled vessel-riser dynamics are the deferred "
    "solver tier (a licensed OrcaFlex run)."
)

#: status values
STATION_HELD = "station_held"
DRIFT_OFF = "drift_off"
ESCALATE = "escalate"


def load_config(path: Path = CONFIG_PATH) -> dict:
    return yaml.safe_load(Path(path).read_text())


@dataclass(frozen=True)
class DriftOffResult:
    """A drift-off screen result. ``time_to_limit_s`` is ``inf`` when station is
    held. ``status``: ``station_held`` | ``drift_off`` | ``escalate`` (escalate =
    already at/over the limit, or the EDS window is non-positive).

    ``point_of_disconnect_m`` is the offset at which the EDS starts, on the
    model's constant-acceleration path from ``x0`` at thruster loss:

    * ``drift_off``: the offset at ``t_limit - t_eds`` (the last start time).
    * ``escalate``: the offset at ``t_now_s`` (disconnect now), that is
      ``x0 + v0 t_now + a t_now^2 / 2``; ``x0`` when ``t_now_s`` is 0 (F35,
      #7102). ``provenance["point_of_disconnect_past_watch_circle"]`` is True
      when that offset is at or beyond ``r_watch_m``.
    * ``station_held``: ``r_watch_m`` (no disconnect is needed).
    """

    r_watch_m: float
    governing_limit: Optional[str]
    f_env_n: float
    surviving_thrust_n: float
    f_net_n: float
    time_to_limit_s: float
    point_of_disconnect_m: float
    lead_time_margin_s: float
    status: str
    provenance: dict


def _check_inputs(condition: EnvironmentalConditions, config: dict) -> None:
    """Refuse NaN and non-physical environment and vessel inputs (#5364).

    Directions are signed angles and are not checked for sign.
    """
    for name in ("current_direction", "wave_direction", "wind_direction"):
        _v.finite(f"condition.{name}", getattr(condition, name))
    for name in ("current_speed", "wave_hs", "wind_speed"):
        _v.non_negative(f"condition.{name}", getattr(condition, name))
    for name in ("wave_tp", "return_period"):
        _v.positive(f"condition.{name}", getattr(condition, name))
    for name in ("length_m", "beam_m", "draft_m", "displacement_t", "windage_area_m2"):
        if name in config.get("vessel", {}):
            _v.positive(f"config.vessel.{name}", config["vessel"][name])
    for name in ("m_eff_low_kg", "m_eff_high_kg", "t_eds_s", "water_depth_ref_m"):
        if name in config:
            _v.positive(f"config.{name}", config[name])
    if "thrust_efficiency" in config:
        _v.in_range("config.thrust_efficiency", config["thrust_efficiency"], 0.0, 1.0)


def environmental_force_n(
    condition: EnvironmentalConditions, config: dict
) -> tuple[float, dict]:
    """Total environmental force on the vessel [N], reusing the public
    wave-drift/flat-plate/wind model in ``mooring_analysis.designer`` (kN → N).
    The mean wave drift is ``rho g Hs² B R² / 16`` with the reflection
    coefficient ``R`` from ``config["vessel"]["wave_drift_reflection"]``
    (default 1.0, the full-reflection bound; #4864).

    Returns ``(f_env_n, components_kn)``. Raises on a non-positive force (a units
    slip must never silently read as 'station held')."""
    _check_inputs(condition, config)
    v = config["vessel"]
    vessel = VesselParticulars(
        vessel_type="generic",
        length=float(v["length_m"]),
        beam=float(v["beam_m"]),
        draft=float(v["draft_m"]),
        displacement=float(v["displacement_t"]),
        windage_area=float(v["windage_area_m2"]),
    )
    designer = MooringDesigner(
        MooringSystem(
            system_type=MooringType.SPREAD,
            water_depth=float(config.get("water_depth_ref_m", 1500.0)),
            lines=[],
            vessel=vessel,
        )
    )
    loads = designer.calculate_environmental_loads(
        condition,
        vessel,
        wave_drift_reflection=float(v.get("wave_drift_reflection", 1.0)),
    )
    f_env_n = float(loads.total_force) * 1000.0  # kN -> N (SI boundary)
    if not (f_env_n > 0):
        raise ValueError(f"environmental force must be > 0 N, got {f_env_n}")
    components_kn = {
        "wave_drift_kn": float(loads.wave_drift_force),
        "current_kn": float(loads.current_force),
        "wind_kn": float(loads.wind_force),
    }
    return f_env_n, components_kn


def watch_circle_limit(
    condition: EnvironmentalConditions,
    *,
    section: RiserSection,
    water_depth_m: float,
    length_m: float,
    tension_n: float,
    criteria: EnvelopeCriteria,
    mode: OperatingMode = OperatingMode.DRILLING,
    offsets_pct=None,
    bottom_tension_n: Optional[float] = None,
    constant_tension: bool = False,
) -> tuple[float, Optional[str]]:
    """The largest allowable vessel offset (governing UC <= 1) at THIS condition,
    as a watch-circle radius [m], plus the governing limit name.

    When every offset of the sweep is allowable no limit is reached: the radius
    is the sweep end (a lower bound on the watch circle) and the name is
    ``None`` (#7102, F16).

    The current in ``condition`` drives both this limit (via the flex-joint angle
    the offset produces) AND the drift force in ``drift_off_screen`` — one design
    condition. The angle limits come fail-closed from the cited getters through
    ``criteria`` (caller-supplied; this module cites nothing)."""
    if offsets_pct is None:
        offsets_pct = [round(x, 4) for x in np.arange(0.0, 20.0001, 0.25)]
    seastate = SeaState(hs_m=condition.wave_hs, tp_s=condition.wave_tp)
    result = compute_operating_envelope(
        section=section,
        water_depth_m=water_depth_m,
        length_m=length_m,
        tension_n=tension_n,
        criteria=criteria,
        offsets_pct=offsets_pct,
        current_speeds_mps=[condition.current_speed],
        seastates=[seastate],
        mode=mode,
        bottom_tension_n=bottom_tension_n,
        constant_tension=constant_tension,
    )
    mask = result.allowable_mask[:, 0, 0]
    allowable_idx = np.nonzero(mask)[0]
    if allowable_idx.size == 0:
        # even zero offset is over the limit at this condition
        gov = str(result.governing_limit[0, 0, 0])
        return 0.0, gov
    last = int(allowable_idx.max())
    r_watch_m = watch_circle_radius_m(float(offsets_pct[last]), water_depth_m)
    if last == len(offsets_pct) - 1:
        # The whole sweep is allowable: no limit is reached, so the radius is the
        # sweep end, a lower bound on the watch circle, and no limit governs
        # (review finding F16, #7102).
        return r_watch_m, None
    # the limit that first bites just outside the allowable region
    governing = str(result.governing_limit[last + 1, 0, 0])
    return r_watch_m, governing


def drift_off_screen(
    dp_state: DPState,
    condition: EnvironmentalConditions,
    *,
    section: RiserSection,
    water_depth_m: float,
    length_m: float,
    tension_n: float,
    criteria: EnvelopeCriteria,
    config: Optional[dict] = None,
    x0_m: float = 0.0,
    v0_mps: float = 0.0,
    t_now_s: float = 0.0,
    mode: OperatingMode = OperatingMode.DRILLING,
    bottom_tension_n: Optional[float] = None,
    constant_tension: bool = False,
) -> DriftOffResult:
    """Conservative quasi-static drift-off screen. See the module docstring.

    ``bottom_tension_n`` (#4860) is the lower flex-joint effective tension [N];
    with it ``tension_n`` is the top tension and the watch circle uses tension
    varying along the riser. ``constant_tension=True`` is the explicit choice of
    the constant-tension model, which understates the lower flex-joint angle
    and so overstates the watch circle. Exactly one of the two is required.

    ``lead_time_margin_s = time_to_limit_s - t_eds - t_now_s``; the status is
    ``escalate`` when it is at or below 0 s (#7102, F15). Times count from
    thruster loss, when the vessel is at ``x0_m`` with velocity ``v0_mps``.
    See :class:`DriftOffResult` for ``point_of_disconnect_m`` (F35).

    Accepted inputs (each a real scalar; booleans, NaN, inf, None, complex,
    text, timedelta and datetime are refused through
    :mod:`digitalmodel.common.validate`): ``x0_m`` and ``v0_mps`` finite;
    ``t_now_s`` >= 0; ``water_depth_m``, ``length_m``, ``tension_n``, the
    criteria angles and von Mises factor > 0; ``bottom_tension_n`` > 0 or
    None; ``dp_state.total_available_thrust_n`` >= 0 or None (None: not
    reported, so no thrust credit). ``config`` None reads the generic config;
    a given config must hold ``m_eff_low_kg``, ``m_eff_high_kg`` and
    ``t_eds_s`` > 0 and ``thrust_efficiency`` in [0, 1], so an empty dict is
    refused instead of read as the default.
    """
    config = load_config() if config is None else config
    _check_inputs(condition, config)
    x0_m = _v.finite("x0_m", x0_m)
    v0_mps = _v.finite("v0_mps", v0_mps)
    t_now_s = _v.non_negative("t_now_s", t_now_s)
    _v.positive("water_depth_m", water_depth_m)
    _v.positive("length_m", length_m)
    _v.positive("tension_n", tension_n)
    if bottom_tension_n is not None:
        _v.positive("bottom_tension_n", bottom_tension_n)
    if dp_state.total_available_thrust_n is not None:  # None: no thrust credit
        _v.non_negative("dp_state.total_available_thrust_n", dp_state.total_available_thrust_n)
    _v.positive("criteria.flexjoint_angle_mean_deg", criteria.flexjoint_angle_mean_deg)
    _v.positive("criteria.flexjoint_angle_max_deg", criteria.flexjoint_angle_max_deg)
    _v.positive("criteria.von_mises_design_factor", criteria.von_mises_design_factor)
    m_eff_low = _v.positive("config.m_eff_low_kg", config.get("m_eff_low_kg"))
    m_eff_high = _v.positive("config.m_eff_high_kg", config.get("m_eff_high_kg"))
    t_eds = _v.positive("config.t_eds_s", config.get("t_eds_s"))
    eta = _v.in_range("config.thrust_efficiency", config.get("thrust_efficiency"), 0.0, 1.0)

    r_watch_m, governing = watch_circle_limit(
        condition, section=section, water_depth_m=water_depth_m,
        length_m=length_m, tension_n=tension_n, criteria=criteria, mode=mode,
        bottom_tension_n=bottom_tension_n, constant_tension=constant_tension,
    )
    f_env_n, components_kn = environmental_force_n(condition, config)
    surviving_thrust_n = float(dp_state.total_available_thrust_n or 0.0)
    f_net_n = f_env_n - eta * surviving_thrust_n

    provenance = {
        "tier": "quasi_static_screening",
        "dynamic": False,
        "m_eff_band_kg": [m_eff_low, m_eff_high],
        "m_eff_used_kg": m_eff_low,
        "thrust_efficiency": eta,
        "governing_limit": governing,
        # "sweep_end": no limit within the offset sweep; r_watch_m is a lower bound
        "watch_circle_basis": "limit" if governing is not None else "sweep_end",
        "environmental_force_components_kn": components_kn,
        "standards": [
            {"id": "API-RP-16Q", "note": "flex-joint angle limit (cited getter)"},
            {"id": "API-STD-2RD", "note": "von Mises design factor (cited getter)"},
        ],
        "disclaimer": SCREENING_DISCLAIMER,
    }

    def _result(status, time_to_limit_s, point_of_disconnect_m, lead_time_margin_s):
        provenance["point_of_disconnect_past_watch_circle"] = bool(
            status == ESCALATE and point_of_disconnect_m >= r_watch_m)
        return DriftOffResult(
            r_watch_m=r_watch_m, governing_limit=governing, f_env_n=f_env_n,
            surviving_thrust_n=surviving_thrust_n, f_net_n=f_net_n,
            time_to_limit_s=time_to_limit_s,
            point_of_disconnect_m=point_of_disconnect_m,
            lead_time_margin_s=lead_time_margin_s, status=status,
            provenance=provenance,
        )

    # station held: net drift force does not push the vessel off station
    if f_net_n <= 0.0:
        return _result(STATION_HELD, math.inf, r_watch_m, math.inf)

    a = f_net_n / m_eff_low  # LOW m_eff -> higher accel -> shorter time (conservative)
    # Escalate means disconnect now, so the point of disconnect is the offset at
    # t_now_s on the same path; x0_m is the offset at thruster loss (F35, #7102).
    offset_now_m = x0_m + v0_mps * t_now_s + 0.5 * a * t_now_s * t_now_s
    # finite inputs whose offset leaves the float range raise ValueError, not inf
    _v.finite("offset at t_now_s", offset_now_m)

    remaining = r_watch_m - x0_m
    if remaining <= 0.0:
        # already at/over the limit — must disconnect now
        return _result(ESCALATE, 0.0, offset_now_m, -t_eds - t_now_s)

    # remaining = v0*t + 1/2 a t^2  ->  t_limit
    t_limit = (-v0_mps + math.sqrt(v0_mps**2 + 2.0 * a * remaining)) / a

    t_disc = t_limit - t_eds
    lead_time_margin_s = t_limit - t_eds - t_now_s
    if t_disc <= 0.0 or lead_time_margin_s <= 0.0:
        # cannot complete an EDS before the limit — escalate (disconnect now).
        # The status follows the reported margin, which also subtracts t_now_s
        # (review finding F15, #7102: a negative margin was reported as drift_off).
        return _result(ESCALATE, t_limit, offset_now_m, lead_time_margin_s)

    # velocity at EDS initiation is v0 + a*t_disc (nonzero) -> disconnect offset
    point_of_disconnect_m = x0_m + v0_mps * t_disc + 0.5 * a * t_disc**2
    return _result(DRIFT_OFF, t_limit, point_of_disconnect_m, lead_time_margin_s)
