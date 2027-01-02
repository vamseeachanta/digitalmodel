# ABOUTME: Sail aerodynamic forces from the apparent-wind triangle: thrust, side
# ABOUTME: force and heeling moment from user lift/drag coefficients per rig.
"""Sail thrust, side force and heeling moment (concept-design screening).

This module turns a rig's lift and drag coefficients into ship-frame forces.
It complements :mod:`digitalmodel.alt_fuel_ship_sizing.wind_assist`, which
applies a thrust matrix over a route wind rose: :func:`thrust_matrix_from_sail`
builds that matrix from the coefficients here.

No rig coefficients are built in. Lift and drag coefficients against apparent
wind angle are user inputs (wind-tunnel, CFD or vendor data); air density is
also an input. The module only does geometry and dynamic pressure.

Conventions
-----------
* Ship speed ``V`` [m/s] along its heading; no leeway, no current.
* True wind speed ``TWS`` [m/s] and true wind angle ``TWA`` [deg] measured
  off the bow, 0 = wind from dead ahead, 180 = wind from dead astern.
* Apparent wind, seen on board, from the velocity triangle::

      u = V + TWS cos(TWA)          (component from ahead)
      v = TWS sin(TWA)              (component from the beam)
      AWS = sqrt(u^2 + v^2),  AWA = atan2(v, u)

* Lift ``L`` acts normal to the apparent wind, drag ``D`` along it
  (downwind), both ``0.5 rho AWS^2 A C``. Resolved on ship axes::

      thrust (forward)   X = L sin(AWA) - D cos(AWA)
      side force         Y = L cos(AWA) + D sin(AWA)

* Heeling moment = ``Y * z_ce`` with ``z_ce`` the height of the centre of
  effort above the chosen heel reference (for example the hydrodynamic
  centre of lateral resistance). The reference is the caller's choice.

The angles are folded to [0, 180] deg by port/starboard symmetry, so side
force and heeling moment do not say which side of the ship the wind is on.
They keep their sign about the wind instead: positive to leeward (away from
the side the wind comes from), negative to windward. A negative lift
coefficient, or a broad apparent wind angle where ``L cos(AWA)`` outweighs
``D sin(AWA)``, gives a windward side force (finding F5 of the module report,
#7115; earlier revisions reported ``abs(Y)``).

Limits
------
Steady flow, uniform wind over the rig height (no wind gradient or twist),
no interaction between rigs, no hull or superstructure windage. These are
screening forces, not a performance prediction.
"""

from __future__ import annotations

import math
from dataclasses import dataclass

from digitalmodel.alt_fuel_ship_sizing.wind_assist import ThrustMatrix, fold_twa_deg
from digitalmodel.common import validate


@dataclass(frozen=True)
class SailCoefficients:
    """Lift and drag coefficients of one rig against apparent wind angle.

    ``awa_deg`` must be strictly increasing in [0, 180]. The coefficients are
    referenced to the rig's sail area. Between points the values are
    interpolated linearly; outside the range a ``ValueError`` is raised so
    that a missing part of the polar never becomes a silent number.
    """

    rig: str
    awa_deg: tuple[float, ...]
    cl: tuple[float, ...]
    cd: tuple[float, ...]
    source: str

    def __post_init__(self) -> None:
        if not self.rig.strip():
            raise ValueError("SailCoefficients.rig must be named")
        if not self.source.strip():
            raise ValueError(
                "SailCoefficients.source must name where the data came from"
            )
        if len(self.awa_deg) < 2:
            raise ValueError("SailCoefficients needs at least 2 apparent wind angles")
        if len(self.cl) != len(self.awa_deg) or len(self.cd) != len(self.awa_deg):
            raise ValueError("SailCoefficients.cl and .cd must match awa_deg in length")
        if any(b <= a for a, b in zip(self.awa_deg, self.awa_deg[1:])):
            raise ValueError("SailCoefficients.awa_deg must be strictly increasing")
        if self.awa_deg[0] < 0.0 or self.awa_deg[-1] > 180.0:
            raise ValueError("SailCoefficients.awa_deg must lie in [0, 180]")
        if any(not math.isfinite(v) for v in (*self.cl, *self.cd)):
            raise ValueError("SailCoefficients values must be finite")
        if any(v < 0.0 for v in self.cd):
            raise ValueError("SailCoefficients.cd must be non-negative")

    @staticmethod
    def from_lists(
        rig: str, awa_deg: list[float], cl: list[float], cd: list[float], source: str
    ) -> "SailCoefficients":
        return SailCoefficients(
            rig=rig,
            awa_deg=tuple(float(v) for v in awa_deg),
            cl=tuple(float(v) for v in cl),
            cd=tuple(float(v) for v in cd),
            source=source,
        )

    def at(self, awa_deg: float) -> tuple[float, float]:
        """(CL, CD) at an apparent wind angle, folded to [0, 180] deg."""
        awa = fold_twa_deg(awa_deg)
        lo, hi = self.awa_deg[0], self.awa_deg[-1]
        if awa < lo - 1e-9 or awa > hi + 1e-9:
            raise ValueError(
                f"apparent wind angle {awa:.3f} deg is outside the {self.rig} polar "
                f"[{lo:.3f}, {hi:.3f}] deg"
            )
        awa = min(max(awa, lo), hi)
        for i in range(len(self.awa_deg) - 1):
            a0, a1 = self.awa_deg[i], self.awa_deg[i + 1]
            if awa <= a1:
                f = (awa - a0) / (a1 - a0)
                cl = self.cl[i] + f * (self.cl[i + 1] - self.cl[i])
                cd = self.cd[i] + f * (self.cd[i + 1] - self.cd[i])
                return cl, cd
        return self.cl[-1], self.cd[-1]  # pragma: no cover - guarded above


@dataclass(frozen=True)
class ApparentWind:
    aws_mps: float
    awa_deg: float


@dataclass(frozen=True)
class SailForces:
    """Sail forces on ship axes for one wind condition.

    ``side_force_n`` and ``heeling_moment_nm`` are positive to leeward and
    negative to windward; ``awa_deg`` is folded to [0, 180] deg.
    """

    aws_mps: float
    awa_deg: float
    cl: float
    cd: float
    lift_n: float
    drag_n: float
    thrust_n: float
    side_force_n: float
    heeling_moment_nm: float


def apparent_wind(
    ship_speed_mps: float, tws_mps: float, twa_deg: float
) -> ApparentWind:
    """Apparent wind speed and angle (deg off the bow, [0, 180])."""
    _check_non_negative("ship_speed_mps", ship_speed_mps)
    _check_non_negative("tws_mps", tws_mps)
    _check_finite("twa_deg", twa_deg)
    twa = math.radians(fold_twa_deg(twa_deg))
    u = ship_speed_mps + tws_mps * math.cos(twa)
    v = tws_mps * math.sin(twa)
    aws = math.hypot(u, v)
    awa = math.degrees(math.atan2(v, u)) if aws > 0.0 else 0.0
    return ApparentWind(aws_mps=aws, awa_deg=awa)


def sail_forces_apparent(
    coefficients: SailCoefficients,
    sail_area_m2: float,
    aws_mps: float,
    awa_deg: float,
    air_density_kg_m3: float,
    centre_of_effort_height_m: float = 0.0,
) -> SailForces:
    """Sail forces from apparent wind speed and angle."""
    _check_positive("sail_area_m2", sail_area_m2)
    _check_positive("air_density_kg_m3", air_density_kg_m3)
    _check_non_negative("aws_mps", aws_mps)
    _check_non_negative("centre_of_effort_height_m", centre_of_effort_height_m)
    _check_finite("awa_deg", awa_deg)
    awa = fold_twa_deg(awa_deg)
    cl, cd = coefficients.at(awa)
    q_area = 0.5 * air_density_kg_m3 * aws_mps**2 * sail_area_m2
    lift = q_area * cl
    drag = q_area * cd
    beta = math.radians(awa)
    thrust = lift * math.sin(beta) - drag * math.cos(beta)
    # Signed about the wind: + to leeward, - to windward (F5, #7115).
    side = lift * math.cos(beta) + drag * math.sin(beta)
    return SailForces(
        aws_mps=aws_mps,
        awa_deg=awa,
        cl=cl,
        cd=cd,
        lift_n=lift,
        drag_n=drag,
        thrust_n=thrust,
        side_force_n=side,
        heeling_moment_nm=side * centre_of_effort_height_m,
    )


def sail_forces_true(
    coefficients: SailCoefficients,
    sail_area_m2: float,
    ship_speed_mps: float,
    tws_mps: float,
    twa_deg: float,
    air_density_kg_m3: float,
    centre_of_effort_height_m: float = 0.0,
) -> SailForces:
    """Sail forces from ship speed and true wind (via the apparent wind)."""
    aw = apparent_wind(ship_speed_mps, tws_mps, twa_deg)
    return sail_forces_apparent(
        coefficients,
        sail_area_m2,
        aw.aws_mps,
        aw.awa_deg,
        air_density_kg_m3,
        centre_of_effort_height_m,
    )


def thrust_per_area_table(
    coefficients: SailCoefficients,
    aws_mps: list[float],
    awa_deg: list[float],
    air_density_kg_m3: float,
) -> list[list[float]]:
    """Thrust per m^2 of sail [N/m^2], rows = apparent wind speed, cols = angle.

    ``0.5 rho AWS^2 (CL sin(AWA) - CD cos(AWA))``. Negative entries mean the
    rig adds drag at that angle.
    """
    _check_positive("air_density_kg_m3", air_density_kg_m3)
    if any(s < 0.0 for s in aws_mps):
        raise ValueError("aws_mps entries must be non-negative")
    table = []
    for aws in aws_mps:
        row = []
        for awa in awa_deg:
            forces = sail_forces_apparent(
                coefficients, 1.0, aws, awa, air_density_kg_m3
            )
            row.append(forces.thrust_n)
        table.append(row)
    return table


def thrust_matrix_from_sail(
    coefficients: SailCoefficients,
    sail_area_m2: float,
    ship_speed_mps: float,
    tws_mps: list[float],
    twa_deg: list[float],
    air_density_kg_m3: float,
) -> ThrustMatrix:
    """Build a :class:`ThrustMatrix` [kN] vs true wind for one ship speed.

    Supply a SailCoefficients polar covering the apparent wind angles, positive
    area and air density, and a nonnegative ship speed. The two finite axes
    must each increase over at least two points, with nonnegative wind speeds
    and angles in [0, 180] degrees. Regenerate the table if ship speed changes.
    """
    if not isinstance(coefficients, SailCoefficients):
        raise ValueError("coefficients must be SailCoefficients")
    sail_area_m2 = validate.positive("sail_area_m2", sail_area_m2)
    ship_speed_mps = validate.non_negative("ship_speed_mps", ship_speed_mps)
    air_density_kg_m3 = validate.positive("air_density_kg_m3", air_density_kg_m3)
    speeds = validate.non_negative_values("tws_mps", tws_mps)
    angles = validate.finite_values("twa_deg", twa_deg)
    if speeds.ndim != 1 or angles.ndim != 1:
        raise ValueError("tws_mps and twa_deg must be one-dimensional")
    tws_mps, twa_deg = speeds.tolist(), angles.tolist()
    rows = []
    for tws in tws_mps:
        row = []
        for twa in twa_deg:
            forces = sail_forces_true(
                coefficients, sail_area_m2, ship_speed_mps, tws, twa, air_density_kg_m3
            )
            row.append(forces.thrust_n / 1000.0)
        rows.append(row)
    return ThrustMatrix(tws_mps, twa_deg, rows, ship_speed_mps=ship_speed_mps)


def _check_finite(name: str, value: float) -> None:
    """NaN or infinity gave NaN or infinite forces (#7115)."""
    if isinstance(value, bool) or not math.isfinite(value):
        raise ValueError(f"{name} must be finite")


def _check_non_negative(name: str, value: float) -> None:
    _check_finite(name, value)
    if value < 0.0:
        raise ValueError(f"{name} must be non-negative")


def _check_positive(name: str, value: float) -> None:
    if not (math.isfinite(value) and value > 0.0):
        raise ValueError(f"{name} must be positive and finite")
