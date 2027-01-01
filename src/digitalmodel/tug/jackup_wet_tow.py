"""Deterministic wet-tow screen for one tug or two identical independent tugs.

References to DNV-ST-N001 are to December 2023. Pull, drift, line and
forecast assumptions are separate. The choice applies only to these inputs.
"""

import math
from collections.abc import Sequence
from dataclasses import dataclass

from digitalmodel.common.limits import within_limit
from digitalmodel.common.validate import finite, in_range, non_negative, positive
from digitalmodel.data_systems.drift_trajectory import (
    ConstantDriftCase,
    advective_displacement_m,
)
from digitalmodel.marine_operations.towing.towline_analysis import solve_towline
from digitalmodel.tug._inputs import _number
from digitalmodel.tug.bollard_pull import (
    _effective_wind_area,
    RequiredBollardPull,
    WindPart,
    required_bollard_pull,
)
from digitalmodel.tug.constants import GRAVITY_M_S2
from digitalmodel.tug.towline import TowlineLoadResult, towline_load
from digitalmodel.weather_window.workflow import window_spans


@dataclass(frozen=True, kw_only=True)
class WetTow:
    """Design envelope, speed over ground and distance to first hazard on the drift track."""

    wind_parts: tuple[WindPart, ...]
    bow_area_m2: float
    drag_coefficient: float
    beam_m: float
    reflection_coefficient: float
    hs_m: float
    flow: ConstantDriftCase
    wave_east_m_s: float
    wave_north_m_s: float
    hazard_distance_m: float
    route_m: float
    speed_m_s: float


@dataclass(frozen=True, kw_only=True)
class Line:
    """Per-line breaking load in tf, amplification, payout, submerged weight and axial rigidity."""

    mbl_t: float
    dynamic_factor: float
    length_m: float
    weight_n_m: float
    ea_kn: float


@dataclass(frozen=True, kw_only=True)
class Tug:
    """Continuous BP per tug and fractions delivered in the specified sea state.

    Response includes time from parting until drift is arrested, including
    emergency pickup for one tug or takeover on the surviving line for two.
    """

    bp_t: float
    transit_efficiency: float
    hold_efficiency: float
    main: Line
    emergency: Line
    response_min: float


@dataclass(frozen=True)
class LineCheck:
    """Class load, selected MBL/design load and tangent stiffnesses in kN/m."""

    load: TowlineLoadResult
    available_factor: float
    catenary_kn_m: float
    elastic_kn_m: float
    combined_kn_m: float


def line_check(line: Line, *, bp_t: float) -> LineCheck:
    """Screen each wire at rated BP under DNVGL-RU-SHIP (2020) Pt.5 Ch.10 Sec.11 [3.6.3].

    DNV-ST-N001 §§11.13.3 and 11.13.13 distinguish main and emergency
    arrangements. Apply the same class screen to both with separate input
    amplification. Stiffness is a diagnostic from the level, free catenary
    at rated horizontal pull H, with linear axial compliance in series.
    """
    positive("bp_t", bp_t)
    positive("mbl_t", line.mbl_t)
    positive("ea_kn", line.ea_kn)
    load = towline_load(
        bp_t, dynamic_factor=line.dynamic_factor, selected_mbl_t=line.mbl_t
    )
    h = bp_t * GRAVITY_M_S2 * 1000
    cable = solve_towline(
        length_m=line.length_m, weight_n_m=line.weight_n_m, horizontal_pull_n=h
    )
    # Differentiate the solver's span at fixed payout L. For equal end
    # elevations dx/dH = x/H - L/T_end (m/N). Convert to m/kN.
    # Roundoff can cancel the two terms for a nearly straight wire.
    geometric = max(
        0.0, 1000 * (cable.span_m / h - line.length_m / cable.max_tension_n)
    )
    elastic = line.length_m / line.ea_kn
    return LineCheck(
        load=load,
        available_factor=line.mbl_t / load.design_load_t,
        catenary_kn_m=1 / geometric if geometric else math.inf,
        elastic_kn_m=1 / elastic,
        combined_kn_m=1 / (elastic + geometric),
    )


@dataclass(frozen=True)
class DriftTrack:
    """Constant ground velocity, bearing towards (clockwise from north) and arrival time."""

    east_m_s: float
    north_m_s: float
    speed_m_s: float
    bearing_deg: float | None
    hazard_min: float


def drift_to_hazard(
    flow: ConstantDriftCase,
    *,
    wave_east_m_s: float,
    wave_north_m_s: float,
    hazard_distance_m: float,
) -> DriftTrack:
    """Screen time available for recovery (DNV-ST-N001 §11.13.13 context).

    Use constant advection plus an independent wave drift velocity. The
    distance is along this track. Neither leeway nor a recovery time is
    prescribed here. Zero speed gives infinite time and no bearing.
    """
    positive("hazard_distance_m", hazard_distance_m)
    dx, dy = advective_displacement_m(flow)
    east = dx / flow.duration_s + finite("wave_east_m_s", wave_east_m_s)
    north = dy / flow.duration_s + finite("wave_north_m_s", wave_north_m_s)
    speed = finite("drift speed", math.hypot(east, north))
    bearing = math.degrees(math.atan2(east, north)) % 360 if speed else None
    arrival = hazard_distance_m / (60 * speed) if speed else math.inf
    return DriftTrack(east, north, speed, bearing, arrival)


@dataclass(frozen=True)
class WeatherWindow:
    """Forecast ceilings, passage time, longest spell, time surplus and earliest start."""

    hs_limit_m: float
    wind_limit_m_s: float
    tow_h: float
    longest_h: float
    margin_h: float
    first_start_h: float | None


def weather_window(
    tow: WetTow,
    *,
    forecast: Sequence[tuple[float, float]],
    step_h: float,
    hs_alpha: float,
    wind_alpha: float,
    contingency_h: float,
) -> WeatherWindow:
    """DNV-ST-N001 §§2.6.2.1, 2.6.9.2–3. Reduce both limits with caller-supplied alphas.

    Each (Hs in m, wind speed in m/s) pair covers a whole interval. Include
    gaps as NaN. Start hours are relative to the first forecast interval.
    """
    positive("route_m", tow.route_m)
    positive("speed_m_s", tow.speed_m_s)
    positive("hs_m", tow.hs_m)
    positive("step_h", step_h)
    non_negative("contingency_h", contingency_h)
    hs_limit = tow.hs_m * in_range("hs_alpha", hs_alpha, 0, 1, low_inclusive=False)
    wind = math.hypot(tow.flow.wind_east_m_s, tow.flow.wind_north_m_s)
    wind_limit = wind * in_range("wind_alpha", wind_alpha, 0, 1, low_inclusive=False)
    heights = []
    for hs, wind_speed in forecast:
        v = _number("forecast wind", wind_speed)
        heights.append(hs if v >= 0 and within_limit(v, wind_limit) else math.nan)
    spans = window_spans(heights, hs_limit, step_h)
    tow_h = tow.route_m / tow.speed_m_s / 3600
    required_h = tow_h + contingency_h
    longest = max((span["duration_hours"] for span in spans), default=0.0)
    first = next(
        (
            span["start_hours"]
            for span in spans
            if within_limit(required_h, span["duration_hours"])
        ),
        None,
    )
    return WeatherWindow(
        hs_limit, wind_limit, tow_h, longest, longest - required_h, first
    )


@dataclass(frozen=True)
class TowOption:
    """Rated BP margins before failure and effective pull after one line parts.

    Recovery margin compares available pull after response with hold load.
    Time and clearance are signed free-drift margins at that response time.
    The mechanical verdict excludes the shared weather and stability checks.
    """

    transit: RequiredBollardPull
    hold: RequiredBollardPull
    transit_margin_t: float
    hold_margin_t: float
    main: LineCheck
    emergency: LineCheck
    remaining_pull_t: float
    survivor_can_hold: bool
    recovery_margin_t: float
    time_margin_min: float
    clearance_m: float
    passes: bool


def _pull(tow: WetTow, speed: float, efficiency: float) -> RequiredBollardPull:
    """DNV-ST-N001 §11.12.2.8. Assume head seas and adverse wind and current.

    Add ground speed to both fluid speeds for transit. Retain the zero-speed
    wave force of DNV-RP-H103 (2011) §7.2.6.4 as a low-speed approximation.
    """
    flow = tow.flow
    return required_bollard_pull(
        wind_parts=tow.wind_parts,
        wind_speed_m_s=math.hypot(flow.wind_east_m_s, flow.wind_north_m_s) + speed,
        current_speed_m_s=math.hypot(flow.current_east_m_s, flow.current_north_m_s)
        + speed,
        bow_area_m2=tow.bow_area_m2,
        drag_coefficient=tow.drag_coefficient,
        beam_m=tow.beam_m,
        hs_m=tow.hs_m,
        reflection_coefficient=tow.reflection_coefficient,
        tug_efficiency=efficiency,
    )


def _assess(tow: WetTow, tug: Tug, count: int, drift: DriftTrack) -> TowOption:
    """DNV-ST-N001 §§11.12.2, 11.13.13 context. Require control strictly before contact.

    Require both lines per tug to meet the selected screen. After parting,
    credit only one tug, reconnected or still attached. Give no extra time
    for partial restraint when the surviving tug cannot hold.
    """
    non_negative("response_min", tug.response_min)
    main = line_check(tug.main, bp_t=tug.bp_t)
    emergency = line_check(tug.emergency, bp_t=tug.bp_t)
    transit = _pull(tow, tow.speed_m_s, tug.transit_efficiency)
    hold = _pull(tow, 0, tug.hold_efficiency)
    rated = count * tug.bp_t
    one_effective = tug.bp_t * tug.hold_efficiency
    can_hold = within_limit(hold.tow_force_t, one_effective)
    passes = (
        within_limit(transit.required_bp_t, rated)
        and can_hold
        and main.load.adequate is True
        and emergency.load.adequate is True
        and not within_limit(drift.hazard_min, tug.response_min)
    )
    return TowOption(
        transit=transit,
        hold=hold,
        transit_margin_t=rated - transit.required_bp_t,
        hold_margin_t=rated - hold.required_bp_t,
        main=main,
        emergency=emergency,
        remaining_pull_t=(count - 1) * one_effective,
        survivor_can_hold=count == 2 and can_hold and main.load.adequate is True,
        recovery_margin_t=one_effective - hold.tow_force_t,
        time_margin_min=drift.hazard_min - tug.response_min,
        clearance_m=tow.hazard_distance_m - drift.speed_m_s * 60 * tug.response_min,
        passes=passes,
    )


@dataclass(frozen=True)
class WetTowComparison:
    """Two mechanical options and the shared drift, weather and stability checks."""

    single: TowOption
    pair: TowOption
    drift: DriftTrack
    window: WeatherWindow
    stability_basis_met: bool | None
    decision: str


def compare_wet_tow(
    tow: WetTow,
    *,
    single: Tug,
    pair: Tug,
    forecast: Sequence[tuple[float, float]],
    step_h: float,
    hs_alpha: float,
    wind_alpha: float,
    contingency_h: float,
    intact_verified_kn: float | None,
    damaged_verified_kn: float | None,
) -> WetTowComparison:
    """Choose the fewest tugs meeting the screen (DNV-ST-N001 §§2.6, 11.12–11.13).

    Supply wind speeds covered by separate stability checks. Compare only
    their basis to IMO 2009 MODU Code §§3.2.4.1 and 3.4.2 (70 kn normal
    intact, 50 kn damaged). Neither value defines a forecast limit.
    """
    if not isinstance(tow.wind_parts, tuple) or not tow.wind_parts:
        raise ValueError("supply a nonempty tuple of wind parts for the jackup")
    positive("effective wind area", _effective_wind_area(tow.wind_parts))
    positive("bow_area_m2", tow.bow_area_m2)
    positive("drag_coefficient", tow.drag_coefficient)
    window = weather_window(
        tow,
        forecast=forecast,
        step_h=step_h,
        hs_alpha=hs_alpha,
        wind_alpha=wind_alpha,
        contingency_h=contingency_h,
    )
    drift = drift_to_hazard(
        tow.flow,
        wave_east_m_s=tow.wave_east_m_s,
        wave_north_m_s=tow.wave_north_m_s,
        hazard_distance_m=tow.hazard_distance_m,
    )
    one = _assess(tow, single, 1, drift)
    two = _assess(tow, pair, 2, drift)

    if intact_verified_kn is not None:
        non_negative("intact_verified_kn", intact_verified_kn)
    if damaged_verified_kn is not None:
        non_negative("damaged_verified_kn", damaged_verified_kn)
    if intact_verified_kn is None or damaged_verified_kn is None:
        stability = None
        decision = "not established"
    else:
        stability = within_limit(70, intact_verified_kn) and within_limit(
            50, damaged_verified_kn
        )
        decision = "neither"
        if stability and window.first_start_h is not None:
            if one.passes:
                decision = "one tug"
            elif two.passes:
                decision = "two tugs"
    return WetTowComparison(one, two, drift, window, stability, decision)
