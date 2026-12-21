"""Rig-site calculations for a uniform fluid and a piecewise cylindrical well.

Use one set of units per calculation. With units="field" (default), diameters
and pump stroke are in inches, distances in ft, volumes in petroleum bbl, flow
in US gal/min, pressure in psi and density in ppg. With units="si" these are
mm, m, m³, L/min, kPa and kg/m³. Angles are degrees. Both use minutes and SPM.

References used in the formulas below
* [F] Fluid Facts Engineering Handbook, ch. 5, equations 5-8 to 5-14
  (cylindrical volumes, pump displacement and circulation).
* [H] Bourgoyne et al., Applied Drilling Engineering, ch. 4 (hydraulics).
* [M] Navi-Drill Motor Handbook, 13th ed., Technical Basics (positive
  displacement motor speed and torque). Table interpolation is an assumption.
* [S] Sawaryn & Thorogood, SPE 84246-PA (2005), minimum curvature and toolface.
* [U] NIST SP 811, Appendix B.8 and Handbook 44, Appendix C (US liquid units).
"""

from __future__ import annotations

import math
from collections.abc import Iterable, Sequence
from dataclasses import dataclass
from itertools import pairwise
from typing import Literal, NamedTuple

from digitalmodel.common.validate import finite, in_range, non_negative, positive
from digitalmodel.units import Q_
from digitalmodel.well.drilling import hydraulics
from digitalmodel.well.hydrostatics import STANDARD_GRAVITY_M_S2
from digitalmodel.well.wellpath.workflow import _dogleg_angle, _ratio_factor

Units = Literal["field", "si"]

# [U] The shared registry defines ppg and the 42 US gallon petroleum bbl.
_SI_FACTORS = {
    "ppg": Q_(1, "ppg").to("kg/m^3").magnitude,
    "psi/ft": Q_(1, "psi/ft").to("kPa/m").magnitude,
    "bbl": Q_(1, "bbl").to("m^3").magnitude,
    "gpm": Q_(1, "gallon/min").to("liter/min").magnitude,
    "spm": Q_(1, "1/min").to("1/s").magnitude,
    "psi": Q_(1, "psi").to("kPa").magnitude,
    "ft*lbf": Q_(1, "ft*lbf").to("N*m").magnitude,
    "ft": Q_(1, "ft").to("m").magnitude,
    "in": Q_(1, "in").to("mm").magnitude,
}


def _si(units: Units) -> bool:
    if units not in ("field", "si"):
        raise ValueError("units must be 'field' or 'si'")
    return units == "si"


def _factor(field_unit: str) -> float:
    if field_unit not in _SI_FACTORS:
        raise ValueError(f"unknown field unit {field_unit!r}")
    return _SI_FACTORS[field_unit]


def to_si(value: float, field_unit: str) -> float:
    """Multiply by the [U] factor for the named field unit.

    ppg → kg/m³, psi/ft → kPa/m, bbl → m³, gpm → L/min, spm → strokes/s,
    psi → kPa, ft*lbf → N·m, ft → m, in → mm.
    """
    return finite("SI value", non_negative("value", value) * _factor(field_unit))


def from_si(value: float, field_unit: str) -> float:
    """Divide by the [U] factor in to_si to recover the named field unit."""
    return finite("field value", non_negative("value", value) / _factor(field_unit))


class PumpOutput(NamedTuple):
    """Delivered bbl/stroke and gpm, or m³/stroke and L/min."""

    volume_per_stroke: float
    flow_rate: float


def flow_from_spm(
    volume_per_stroke: float, spm: float, *, units: Units = "field"
) -> float:
    """Flow = delivered volume/stroke × SPM × (42 gal/bbl or 1000 L/m³) [F, U]."""
    volume = positive("volume_per_stroke", volume_per_stroke)
    rate = non_negative("spm", spm)
    return finite("flow rate", volume * rate * (1000 if _si(units) else 42))


def pump_output(
    liner: float,
    stroke: float,
    efficiency: float,
    spm: float,
    *,
    kind: Literal["triplex", "duplex"] = "triplex",
    rod_diameter: float | None = None,
    units: Units = "field",
) -> PumpOutput:
    """Return delivered volume per cycle and flow [F, eqs. 5-9 and 5-10].

    Multiply stroke and volumetric efficiency (fraction) by swept area.
    For piston area A and rod area R, single-acting triplex sweeps 3A,
    double-acting duplex sweeps 2(2A − R). A duplex requires the rod OD.
    """
    si = _si(units)
    liner = positive("liner", liner)
    stroke = positive("stroke", stroke)
    efficiency = in_range("efficiency", efficiency, 0, 1, low_inclusive=False)
    if kind == "triplex":
        if rod_diameter is not None:
            raise ValueError("rod_diameter only applies to a duplex")
        squared_diameters = 3 * liner * liner
    elif kind == "duplex":
        if rod_diameter is None:
            raise ValueError("duplex requires rod_diameter")
        rod = in_range(
            "rod_diameter",
            rod_diameter,
            0,
            liner,
            low_inclusive=False,
            high_inclusive=False,
        )
        squared_diameters = 2 * (2 * liner * liner - rod * rod)
    else:
        raise ValueError("kind must be 'triplex' or 'duplex'")
    swept = math.pi / 4 * squared_diameters * stroke * efficiency
    volume = swept / (1e9 if si else 42 * 231)
    return PumpOutput(volume, flow_from_spm(volume, spm, units=units))


@dataclass(frozen=True)
class Section:
    """One measured-length interval. Split at each hole or pipe size change.

    hole_diameter is nominal hole diameter or casing ID. washout_factor is
    actual gross hole volume / nominal volume (1 for gauge hole or casing).
    """

    length: float
    hole_diameter: float
    pipe_od: float
    pipe_id: float
    washout_factor: float = 1.0


class SystemVolumes(NamedTuple):
    """Gross hole, pipe bore, annulus, both displacements and active system."""

    hole: float
    pipe: float
    annulus: float
    open_end: float
    closed_end: float
    total: float


def _capacity(
    diameter: float, units: Units, inner: float = 0.0, washout_factor: float = 1.0
) -> float:
    # [F, U] Circular area converted to volume per unit length. Factoring
    # the difference of squares retains accuracy at small clearances.
    factor = finite("washout_factor", washout_factor)
    if factor < 1:
        raise ValueError("washout_factor must be >= 1")
    scale = 1e-6 if _si(units) else 12 / (42 * 231)
    nominal = (diameter - inner) * (diameter + inner)
    excess = (factor - 1) * diameter * diameter
    return positive("capacity", math.pi / 4 * (nominal + excess) * scale)


def pipe_capacity(pipe_id: float, *, units: Units = "field") -> float:
    """Pipe bore volume per length = π ID²/4 in bbl/ft or m³/m [F]."""
    return _capacity(positive("pipe_id", pipe_id), units)


def open_hole_capacity(
    hole_diameter: float, *, washout_factor: float = 1.0, units: Units = "field"
) -> float:
    """Gross capacity = π D²/4 × volume multiplier (≥1) [F, cylindrical area]."""
    hole = positive("hole_diameter", hole_diameter)
    return _capacity(hole, units, washout_factor=washout_factor)


def annular_capacity(
    hole_diameter: float,
    pipe_od: float,
    *,
    washout_factor: float = 1.0,
    units: Units = "field",
) -> float:
    """Return π (washout_factor × D² − OD²)/4 per length [F, eq. 5-8].

    Pipe clearance is required even at nominal gauge. Washout adds gross hole
    volume and leaves the string displacement unchanged.
    """
    hole = positive("hole_diameter", hole_diameter)
    od = positive("pipe_od", pipe_od)
    if od >= hole:
        raise ValueError("pipe_od must be less than hole_diameter")
    return _capacity(hole, units, od, washout_factor)


def pipe_displacement(
    pipe_od: float, pipe_id: float, *, closed_end: bool = False, units: Units = "field"
) -> float:
    """Displacement per length = π (OD² − ID²)/4 open, π OD²/4 closed [F]."""
    if not isinstance(closed_end, bool):
        raise TypeError("closed_end must be boolean")
    od = positive("pipe_od", pipe_od)
    bore = positive("pipe_id", pipe_id)
    if bore >= od:
        raise ValueError("pipe_id must be less than pipe_od")
    return _capacity(od, units, 0 if closed_end else bore)


def system_volumes(
    sections: Iterable[Section], *, surface_volume: float = 0.0, units: Units = "field"
) -> SystemVolumes:
    """Sum capacity × measured length for each row [F, eqs. 5-13 and 5-14].

    Total circulating volume = pipe bore + annulus + active surface volume.
    Open and closed displacements are alternative tripping quantities.
    """
    surface = non_negative("surface_volume", surface_volume)
    pipe = annulus = steel = 0.0
    for row in sections:
        length = positive("length", row.length)
        steel += length * pipe_displacement(row.pipe_od, row.pipe_id, units=units)
        pipe += length * pipe_capacity(row.pipe_id, units=units)
        annulus += length * annular_capacity(
            row.hole_diameter,
            row.pipe_od,
            washout_factor=row.washout_factor,
            units=units,
        )
    if not pipe:
        raise ValueError("sections must contain a positive pipe volume")
    positive("annular volume", annulus)
    positive("open-end displacement", steel)
    hole = finite("hole volume", annulus + steel + pipe)
    total = finite("total volume", pipe + annulus + surface)
    return SystemVolumes(hole, pipe, annulus, steel, steel + pipe, total)


class Transit(NamedTuple):
    """Ideal fluid transit. Strokes are unrounded."""

    strokes: float
    minutes: float


class CirculationTimes(NamedTuple):
    """Down the pipe, up the annulus and from bit to sampling point."""

    surface_to_bit: Transit
    bottoms_up: Transit
    lag: Transit


def circulation_times(
    pipe_volume: float,
    annular_volume: float,
    volume_per_stroke: float,
    spm: float,
    *,
    return_line_volume: float = 0.0,
) -> CirculationTimes:
    """Strokes = V / delivered volume per stroke, minutes = strokes / SPM [F].

    Use bbl throughout or m³ throughout. Lag includes the return line from
    wellhead to sample point. Assumes constant flow and no cuttings slip.
    """
    pipe = positive("pipe_volume", pipe_volume)
    annulus = positive("annular_volume", annular_volume)
    line = non_negative("return_line_volume", return_line_volume)
    displacement = positive("volume_per_stroke", volume_per_stroke)
    speed = positive("spm", spm)

    def transit(volume: float) -> Transit:
        strokes = positive("strokes", volume / displacement)
        return Transit(strokes, positive("minutes", strokes / speed))

    return CirculationTimes(transit(pipe), transit(annulus), transit(annulus + line))


def _gradient_factor(units: Units) -> float:
    if _si(units):
        return STANDARD_GRAVITY_M_S2 / 1000  # Pa to kPa
    return hydraulics.FIELD_GRADIENT_FACTOR


def pressure_gradient(mud_weight: float, *, units: Units = "field") -> float:
    """Static gradient G = 0.052 MW psi/ft or ρ g/1000 kPa/m [H, U].

    The field factor is rounded by convention. SI uses standard gravity.
    """
    density = positive("mud_weight", mud_weight)
    return positive("pressure gradient", density * _gradient_factor(units))


def hydrostatic_pressure(
    mud_weight: float, tvd: float, *, units: Units = "field"
) -> float:
    """Gauge pressure rise = gradient × true vertical depth [H]."""
    depth = non_negative("tvd", tvd)
    return finite(
        "hydrostatic pressure", pressure_gradient(mud_weight, units=units) * depth
    )


def equivalent_mud_weight(
    pressure: float, tvd: float, *, units: Units = "field"
) -> float:
    """EMW = pressure / (gradient factor × TVD) in ppg or kg/m³ [H]."""
    head = positive("pressure", pressure)
    depth = positive("tvd", tvd)
    scale = positive("pressure per unit density", _gradient_factor(units) * depth)
    return positive("equivalent mud weight", head / scale)


def ecd(
    mud_weight: float,
    tvd: float,
    annular_pressure_loss: float,
    *,
    units: Units = "field",
) -> float:
    """ECD = MW + annular loss / (gradient factor × TVD) [H].

    Uses the same calculation as WellboreHydraulics.ecd. Supply annular
    friction loss alone, excluding bit and motor pressure drops.
    """
    density = positive("mud_weight", mud_weight)
    depth = positive("tvd", tvd)
    loss = non_negative("annular_pressure_loss", annular_pressure_loss)
    return finite("ECD", hydraulics._ecd(density, depth, loss, _gradient_factor(units)))


# Synthetic (psi, ft·lbf) pairs for the worked example only. Actual motor
# performance is not established without a motor-specific curve.
EXAMPLE_TORQUE_TABLE_PSI_FT_LBF = ((0, 0), (200, 1000), (400, 1800))


def bit_rpm(rotary_rpm: float, flow_rate: float, rev_per_volume: float) -> float:
    """Bit rpm = rotary rpm + flow × motor revolutions per unit volume [M].

    Pair gpm with rev/US gal or L/min with rev/L. Assumes co-rotation
    and a constant speed factor at the specified flow through the motor.
    """
    rotary = non_negative("rotary_rpm", rotary_rpm)
    flow = non_negative("flow_rate", flow_rate)
    factor = positive("rev_per_volume", rev_per_volume)
    return finite("bit rpm", rotary + flow * factor)


def motor_torque(
    differential_pressure: float, torque_table: Sequence[tuple[float, float]]
) -> float:
    """Interpolate a motor curve T = T₁ + (T₂−T₁)(p−p₁)/(p₂−p₁) [M].

    Use psi and (psi, ft·lbf) rows or kPa and (kPa, N·m) rows. The working
    branch requires increasing pressures and nondecreasing torque. No extrapolation.
    """
    pressure = non_negative("differential_pressure", differential_pressure)
    if len(torque_table) < 2:
        raise ValueError("torque_table requires at least two points")
    points = [
        (non_negative("table pressure", p), non_negative("torque", t))
        for p, t in torque_table
    ]
    for (p1, t1), (p2, t2) in pairwise(points):
        if p2 <= p1 or t2 < t1:
            raise ValueError(
                "table pressures must increase and torque must not decrease"
            )
    for (p1, t1), (p2, t2) in pairwise(points):
        if p1 <= pressure <= p2:
            return t1 + (t2 - t1) * ((pressure - p1) / (p2 - p1))
    raise ValueError("differential_pressure is outside the torque table")


@dataclass(frozen=True)
class SurveyStation:
    """MD and coordinates in ft or m. TVD is positive down, azimuth clockwise
    from north. Coordinate offsets use the caller's datum.
    """

    md: float
    inclination_deg: float
    azimuth_deg: float
    tvd: float = 0.0
    north: float = 0.0
    east: float = 0.0

    def __post_init__(self) -> None:
        non_negative("md", self.md)
        in_range("inclination_deg", self.inclination_deg, 0, 180)
        in_range("azimuth_deg", self.azimuth_deg, 0, 360)
        finite("tvd", self.tvd)
        finite("north", self.north)
        finite("east", self.east)


class SlidePlan(NamedTuple):
    """Length in ft or m and initial clockwise toolface from high side."""

    length: float
    toolface_deg: float


def _compass_radians(name: str, degrees: float) -> float:
    """Treat the two permitted representations of north as identical."""
    return math.radians(in_range(name, degrees, 0, 360) % 360)


def _yield_per_length(motor_yield: float, units: Units) -> float:
    interval = 30 if _si(units) else 100
    return positive("yield per length", positive("motor_yield", motor_yield) / interval)


def _bearing(angle_rad: float) -> float:
    # Modulo can round a tiny negative angle up to exactly 360.
    angle = math.degrees(angle_rad) % 360
    return 0.0 if angle == 360 else angle


def project_slide(
    start: SurveyStation,
    motor_yield: float,
    toolface_deg: float,
    slide_length: float,
    *,
    units: Units = "field",
) -> SurveyStation:
    """Project a single constant-curvature arc with initial toolface F [S].

    Dogleg d = yield × length / (100 ft or 30 m), in degrees. Rotate the
    tangent t toward high side H (0° build) and right R (90° turn) to get
    t₂ = t cos d + (H cos F + R sin F) sin d. Displacement is the mean
    tangent times length and the wellpath ratio factor. At vertical the
    supplied azimuth defines the reference plane. Arcs must be under 180°.
    """
    rate = _yield_per_length(motor_yield, units)
    length = non_negative("slide_length", slide_length)
    face = _compass_radians("toolface_deg", toolface_deg)
    if length == 0:
        return start
    dogleg = math.radians(rate * length)
    if dogleg >= math.pi:
        raise ValueError("slide dogleg must be less than 180 degrees")

    inc = math.radians(start.inclination_deg)
    azi = _compass_radians("azimuth_deg", start.azimuth_deg)
    sin_i, cos_i = math.sin(inc), math.cos(inc)
    # Resolve the final tangent in the initial azimuth plane, right and down.
    along = math.cos(dogleg)
    build = math.sin(dogleg) * math.cos(face)
    right = math.sin(dogleg) * math.sin(face)
    forward = sin_i * along + cos_i * build
    down = cos_i * along - sin_i * build
    horizontal = math.hypot(forward, right)
    new_azi = azi if horizontal < 1e-14 else azi + math.atan2(right, forward)
    scale = length * _ratio_factor(dogleg) / 2
    # In t₁ + t₂, write 1 + cos(d) as 2 cos²(d/2) to avoid cancellation
    # for an arc approaching a half circle.
    along_sum = 2 * math.cos(dogleg / 2) ** 2
    plane = sin_i * along_sum + cos_i * build
    vertical = cos_i * along_sum - sin_i * build
    return SurveyStation(
        md=start.md + length,
        inclination_deg=math.degrees(math.atan2(horizontal, down)),
        azimuth_deg=_bearing(new_azi),
        tvd=start.tvd + scale * vertical,
        north=start.north + scale * (plane * math.cos(azi) - right * math.sin(azi)),
        east=start.east + scale * (plane * math.sin(azi) + right * math.cos(azi)),
    )


def inverse_slide(
    start: SurveyStation,
    target_inclination_deg: float,
    target_azimuth_deg: float,
    motor_yield: float,
    *,
    units: Units = "field",
) -> SlidePlan:
    """Return the shortest single-arc slide to a target direction [S].

    Length = wellpath dogleg / yield per length. Initial toolface is
    atan2(t₂·R, t₂·H). An unchanged direction uses zero length and a
    conventional zero toolface. Opposite tangents have no unique arc.
    """
    rate = _yield_per_length(motor_yield, units)
    inc = math.radians(start.inclination_deg)
    azi = _compass_radians("azimuth_deg", start.azimuth_deg)
    target_i = math.radians(
        in_range("target_inclination_deg", target_inclination_deg, 0, 180)
    )
    target_a = _compass_radians("target_azimuth_deg", target_azimuth_deg)
    dogleg = _dogleg_angle(inc, target_i, azi, target_a)
    delta = target_a - azi
    right = math.sin(target_i) * math.sin(delta)
    build = math.cos(inc) * math.sin(target_i) * math.cos(delta) - math.sin(
        inc
    ) * math.cos(target_i)
    sine = math.hypot(right, build)
    if sine < 1e-14:
        if dogleg > math.pi / 2:
            raise ValueError("opposite directions have no unique toolface")
        return SlidePlan(0.0, 0.0)
    # acos loses resolution for almost parallel or antiparallel tangents.
    if sine < 1e-4:
        dogleg = math.atan2(sine, math.cos(dogleg))
    length = positive("slide length", math.degrees(dogleg) / rate)
    return SlidePlan(length, _bearing(math.atan2(right, build)))
