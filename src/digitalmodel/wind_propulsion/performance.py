# ABOUTME: Net thrust against hull resistance (speed estimate), route power and
# ABOUTME: fuel saved over a wind rose, and the MEPC.1/Circ.896 f_eff*P_eff value.
"""Performance of a wind-assisted ship.

Speed estimate
    Calm-water resistance ``R(V)`` is a caller input (model test, CFD or
    an empirical method, with its source). The speed at which
    ``T_sail(V) + T_prop = R(V)`` is found by bisection; ``T_prop = 0``
    gives the sail-only speed. Added resistance from leeway, heel and
    rudder is not modelled (as MEPC.1/Circ.896 para 2.1.2).

Route saving at fixed speed
    Per wind-rose bin::

        T     = min(max(T_sail, 0), R(V))       Circ.896 2.4.3.1.6 item .8
        dP_B  = T V / eta_D - P_drive           (shaft-power equivalent)
        fuel  = dP_B * hours * SFOC

    Negative thrust bins (head winds) give no credit; their added drag
    is reported in ``drag_penalty_kw`` and not subtracted unless
    ``count_drag_penalty=True`` (Circ.896 2.4.3.1.6 item .7 asks for it
    to be accounted for).

MEPC.1/Circ.896 para 2.3.1
    ``f_eff P_eff = (1/sum_q W) * (0.5144 V_ref/eta_D * sum_q F W - sum_q P W)``
    with the force elements sorted in descending order and ``q`` the
    smallest count whose cumulative probability reaches 1/2.
"""

from __future__ import annotations

import csv
import math
from bisect import bisect_right
from dataclasses import dataclass, field, replace
from importlib import resources
from typing import Sequence

from digitalmodel.wind_propulsion.aero import (
    RHO_AIR_CIRC896,
    Rig,
    fold_angle,
    sail_forces_true_wind,
    side_sign,
)
from digitalmodel.wind_propulsion.sources import Source

KNOT_MPS = 1852.0 / 3600.0
#: Conversion factor printed in MEPC.1/Circ.896 para 2.3.1.2.
KNOT_MPS_CIRC896 = 0.5144
#: Default eta_D, MEPC.1/Circ.896 para 2.3.1.4.
ETA_D_CIRC896 = 0.7


def _finite(name: str, value: float, minimum: float | None = 0.0) -> float:
    """Return ``value`` as float; refuse NaN, infinity and values below ``minimum``."""
    x = float(value)
    if not math.isfinite(x) or (minimum is not None and x < minimum):
        bound = "" if minimum is None else f" and >= {minimum:g}"
        raise ValueError(f"{name} must be finite{bound}, got {value!r}")
    return x


@dataclass(frozen=True)
class HullResistance:
    """Calm-water total resistance [kN] against ship speed [m/s]."""

    speed_mps: tuple[float, ...]
    resistance_kn: tuple[float, ...]
    source: Source

    def __post_init__(self) -> None:
        for i, (v, r) in enumerate(zip(self.speed_mps, self.resistance_kn)):
            _finite(f"speed_mps[{i}]", v)
            _finite(f"resistance_kn[{i}]", r)
        if len(self.speed_mps) < 2 or any(b <= a for a, b in zip(self.speed_mps, self.speed_mps[1:])):
            raise ValueError("speed_mps needs at least 2 strictly increasing points")
        if len(self.resistance_kn) != len(self.speed_mps):
            raise ValueError("speed_mps and resistance_kn must have the same length")
        if not isinstance(self.source, Source):
            raise TypeError("source must be a Source")

    def at(self, v_mps: float) -> float:
        xs, ys = self.speed_mps, self.resistance_kn
        if v_mps <= xs[0]:
            # R ~ V^2 below the first point, zero at rest.
            return ys[0] * (v_mps / xs[0]) ** 2 if xs[0] > 0 else ys[0]
        if v_mps > xs[-1] + 1e-9:
            raise ValueError(f"speed {v_mps:.3f} m/s above the resistance curve ({xs[-1]:.3f})")
        i = min(bisect_right(xs, v_mps) - 1, len(xs) - 2)
        f = (v_mps - xs[i]) / (xs[i + 1] - xs[i])
        return ys[i] + f * (ys[i + 1] - ys[i])


@dataclass(frozen=True)
class SpeedEstimate:
    speed_mps: float
    sail_thrust_kn: float
    resistance_kn: float
    side_force_kn: float
    heel_moment_knm: float
    converged: bool

    @property
    def speed_kn(self) -> float:
        return self.speed_mps / KNOT_MPS


def speed_estimate(
    rig: Rig,
    resistance: HullResistance,
    tws10_mps: float,
    twa_deg: float,
    propeller_thrust_kn: float = 0.0,
    rho: float = RHO_AIR_CIRC896,
    tol_mps: float = 1e-6,
) -> SpeedEstimate:
    """Steady speed where sail thrust plus propeller thrust equals resistance.

    The search runs over [0, top of resistance curve]; if the surplus is
    still positive at the top, the top speed is returned with
    ``converged=False``.
    """

    propeller_thrust_kn = _finite("propeller_thrust_kn", propeller_thrust_kn, None)
    tol_mps = _finite("tol_mps", tol_mps)
    if tol_mps == 0:
        raise ValueError("tol_mps must be positive")

    def surplus(v: float) -> tuple[float, object]:
        f = sail_forces_true_wind(rig, v, tws10_mps, twa_deg, rho)
        return f.thrust_n / 1000.0 + propeller_thrust_kn - resistance.at(v), f

    lo, hi = 0.0, resistance.speed_mps[-1]
    s_lo, f_lo = surplus(lo)
    s_hi, f_hi = surplus(hi)
    if s_lo <= 0.0:
        v, f, ok = 0.0, f_lo, s_lo == 0.0
    elif s_hi >= 0.0:
        v, f, ok = hi, f_hi, s_hi == 0.0
    else:
        while True:
            v = 0.5 * (lo + hi)
            residual, f = surplus(v)
            # A stowage step can bracket zero without a force balance.
            ok = abs(residual) <= 1e-8 * max(1.0, resistance.at(v))
            if (hi - lo <= tol_mps and ok) or v in (lo, hi) or residual == 0.0:
                break
            if residual > 0.0:
                lo = v
            else:
                hi = v
    return SpeedEstimate(v, f.thrust_n / 1000.0, resistance.at(v), f.side_force_n / 1000.0,  # type: ignore[attr-defined]
                         f.heel_moment_nm / 1000.0, ok)  # type: ignore[attr-defined]


@dataclass(frozen=True)
class WindBin:
    """True wind at 10 m relative to the ship heading, with probability."""

    tws10_mps: float
    twa_deg: float
    probability: float

    def __post_init__(self) -> None:
        _finite("tws10_mps", self.tws10_mps)
        _finite("twa_deg", self.twa_deg, minimum=None)
        if self.tws10_mps < 0.0 or not 0.0 <= self.probability <= 1.0:
            raise ValueError("tws10_mps must be >= 0 and probability in [0, 1]")


@dataclass(frozen=True)
class BinSaving:
    tws10_mps: float
    twa_deg: float
    probability: float
    thrust_kn: float
    side_force_kn: float
    heel_moment_knm: float
    drive_power_kw: float
    power_saving_kw: float


@dataclass(frozen=True)
class RouteSaving:
    ship_speed_mps: float
    required_shaft_power_kw: float
    expected_power_saving_kw: float
    saving_fraction: float
    drag_penalty_kw: float
    fuel_saved_t: float | None
    hours: float | None
    max_heel_moment_knm: float
    bins: list[BinSaving] = field(default_factory=list)


def route_saving(
    rig: Rig,
    wind_rose: Sequence[WindBin],
    ship_speed_mps: float,
    resistance: HullResistance,
    eta_d: float,
    hours: float | None = None,
    sfoc_g_per_kwh: float | None = None,
    rho: float = RHO_AIR_CIRC896,
    count_drag_penalty: bool = False,
    switch_off_when_negative: bool = True,
) -> RouteSaving:
    """Expected shaft-power saving (and fuel saved) over a route wind rose.

    ``eta_d`` (quasi-propulsive efficiency) is an input; MEPC.1/Circ.896
    para 2.3.1.4 uses 0.7 when no verified value exists
    (:data:`ETA_D_CIRC896`). Probability not covered by the rose is calm.
    With ``switch_off_when_negative`` a bin whose drive power exceeds the
    propulsive gain is taken as device idle (no gain, no drive power).
    """
    if ship_speed_mps <= 0.0 or not 0.0 < eta_d <= 1.0:
        raise ValueError("ship_speed_mps must be positive and eta_d in (0, 1]")
    total_p = math.fsum(b.probability for b in wind_rose)
    if not wind_rose or total_p > 1.0 + 1e-6:
        raise ValueError(f"wind rose must be non-empty with probabilities summing <= 1 (got {total_p:.6f})")
    r_kn = resistance.at(ship_speed_mps)
    p_req = r_kn * ship_speed_mps / eta_d
    bins: list[BinSaving] = []
    expected = penalty = max_heel = 0.0
    if total_p < 1.0:
        wind_rose = [*wind_rose, WindBin(0.0, 0.0, 1.0 - total_p)]
    for b in wind_rose:
        f = sail_forces_true_wind(rig, ship_speed_mps, b.tws10_mps, b.twa_deg, rho)
        t_kn = f.thrust_n / 1000.0
        credit = min(max(t_kn, 0.0), r_kn)
        drive_kw = f.drive_power_w / 1000.0
        saving = credit * ship_speed_mps / eta_d - drive_kw
        if saving < 0.0 and switch_off_when_negative:
            idle = replace(rig, spin_ratio=0.0)
            f = sail_forces_true_wind(idle, ship_speed_mps, b.tws10_mps, b.twa_deg, rho)
            t_kn = f.thrust_n / 1000.0
            saving, drive_kw = 0.0, 0.0
        if t_kn < 0.0:
            penalty += b.probability * (-t_kn) * ship_speed_mps / eta_d
            if count_drag_penalty:
                saving += t_kn * ship_speed_mps / eta_d
        expected += b.probability * saving
        max_heel = max(max_heel, abs(f.heel_moment_nm) / 1000.0)
        bins.append(BinSaving(b.tws10_mps, b.twa_deg, b.probability, t_kn,
                              f.side_force_n / 1000.0, f.heel_moment_nm / 1000.0, drive_kw, saving))
    fuel = None
    if hours is not None:
        _finite("hours", hours)
    if sfoc_g_per_kwh is not None:
        _finite("sfoc_g_per_kwh", sfoc_g_per_kwh)
    if hours is not None and sfoc_g_per_kwh is not None:
        fuel = expected * hours * sfoc_g_per_kwh / 1e6
    return RouteSaving(ship_speed_mps, p_req, expected, expected / p_req if p_req else 0.0,
                       penalty, fuel, hours, max_heel, bins)


# --- MEPC.1/Circ.896 -------------------------------------------------------


@dataclass(frozen=True)
class WindMatrixCell:
    tws10_mps: float  # bin-centre speed (Circ.896 2.4.3.1.2)
    twa_deg: float
    probability: float


def load_circ896_wind_matrix() -> list[WindMatrixCell]:
    """Global wind probability matrix W_k, MEPC.1/Circ.896 Appendix 2 Table 1.

    Speed bins are 1 m/s wide; the bin centre is used (para 2.4.3.1.2).
    The open top bin (>= 25 m/s) is given centre 25.5 m/s (to verify: the
    circular states the rule only for closed bins; every printed entry of
    that row is 0.0000, so the choice changes no matrix result). See
    ``REFERENCES["open_top_bin_centre_25p5"]``; the CSV is re-read against
    the circular in ``data/circ896_matrix_reread.json``.
    """
    text = resources.files("digitalmodel.wind_propulsion").joinpath(
        "data/imo_circ896_global_wind_matrix.csv").read_text(encoding="utf-8")
    rows = list(csv.DictReader(text.splitlines()))
    cells: list[WindMatrixCell] = []
    for row in rows:
        lo = float(row["lower_mps"])
        centre = lo + 0.5
        for key, value in row.items():
            if key.startswith("a"):
                cells.append(WindMatrixCell(centre, float(key[1:]), float(value)))
    return cells


@dataclass(frozen=True)
class ForceCell:
    tws10_mps: float
    twa_deg: float
    probability: float
    force_kn: float
    power_kw: float


def force_matrix(
    rig: Rig,
    v_ref_kn: float,
    cells: Sequence[WindMatrixCell],
    rho: float = RHO_AIR_CIRC896,
    resistance_kn: float | None = None,
) -> list[ForceCell]:
    """F(V_ref)_k and P(V_ref)_k per Circ.896 para 2.4.3.1 steps .1-.6.

    Height correction (.3), apparent wind (.4), F = CFx 0.5 rho Vk^2 A (.6),
    zero outside the operating limit (item .6, 2.4.4.2), and F limited to the
    ship resistance when ``resistance_kn`` is given (item .8).
    """
    v = v_ref_kn * KNOT_MPS_CIRC896
    out: list[ForceCell] = []
    for c in cells:
        f = sail_forces_true_wind(rig, v, c.tws10_mps, c.twa_deg, rho)
        fk = f.thrust_n / 1000.0
        if resistance_kn is not None:
            fk = min(fk, resistance_kn)
        out.append(ForceCell(c.tws10_mps, c.twa_deg, c.probability, fk, f.drive_power_w / 1000.0))
    return out


@dataclass(frozen=True)
class AvailableEffectivePower:
    feff_peff_kw: float
    q: int
    probability_used: float
    v_ref_kn: float
    eta_d: float


def available_effective_power(
    cells: Sequence[ForceCell], v_ref_kn: float, eta_d: float = ETA_D_CIRC896
) -> AvailableEffectivePower:
    """(f_eff * P_eff) [kW], MEPC.1/Circ.896 para 2.3.1.

    Elements sorted by force, descending; q is the smallest count with
    cumulative W >= 1/2 (and the cumulative W of q-1 elements < 1/2).
    """
    if not cells:
        raise ValueError("cells must be non-empty")
    if _finite("v_ref_kn", v_ref_kn) <= 0.0:
        raise ValueError(f"v_ref_kn must be > 0, got {v_ref_kn!r}")
    if not 0.0 < _finite("eta_d", eta_d) <= 1.0:
        raise ValueError(f"eta_d must be in (0, 1], got {eta_d!r}")
    ordered = sorted(cells, key=lambda c: c.force_kn, reverse=True)
    cum = 0.0
    q = 0
    for c in ordered:
        q += 1
        cum += c.probability
        if cum >= 0.5:
            break
    else:
        raise ValueError("matrix probabilities sum below 1/2")
    used = ordered[:q]
    sw = sum(c.probability for c in used)
    fore = KNOT_MPS_CIRC896 * v_ref_kn / eta_d * sum(c.force_kn * c.probability for c in used)
    aft = sum(c.power_kw * c.probability for c in used)
    return AvailableEffectivePower((fore - aft) / sw, q, sw, v_ref_kn, eta_d)


# --- lookup table ----------------------------------------------------------


def thrust_per_m2_table(
    rig: Rig,
    aws_mps: Sequence[float],
    awa_deg: Sequence[float],
    rho: float = RHO_AIR_CIRC896,
) -> list[dict[str, float]]:
    """Thrust, side force and drive power per m^2 of rig area by AWS and AWA."""
    from digitalmodel.wind_propulsion.aero import sail_forces

    rows = []
    for s in aws_mps:
        for a in awa_deg:
            f = sail_forces(rig, s, a, rho)
            area = rig.area_m2 * rig.count
            rows.append({
                "aws_mps": float(s),
                "awa_deg": float(fold_angle(a)),
                "cl": f.cl,
                "cd": f.cd,
                "thrust_n_per_m2": f.thrust_n / area,
                "side_force_n_per_m2": f.side_force_n / area,
                "drive_power_w_per_m2": f.drive_power_w / area,
            })
    return rows


def unit_coefficient_table(
    aws_mps: Sequence[float], awa_deg: Sequence[float], rho: float = RHO_AIR_CIRC896
) -> list[dict[str, float]]:
    """Thrust and side force per m^2 per unit CL and per unit CD.

    For any rig: ``X/A = CL * thrust_per_cl + CD * thrust_per_cd`` and
    ``Y/A = CL * side_per_cl + CD * side_per_cd`` [N/m^2]. No coefficient
    is built in, so the table holds for every polar. ``awa_deg`` is folded
    to [0, 180]; the side columns carry ``side_sign`` of the input angle,
    as ``sail_forces`` does.
    """
    if not math.isfinite(rho) or rho <= 0:
        raise ValueError(f"rho must be finite and > 0, got {rho}")
    if any(not math.isfinite(s) or s < 0 for s in aws_mps):
        raise ValueError("aws_mps must hold finite speeds >= 0")
    if any(not math.isfinite(a) for a in awa_deg):
        raise ValueError("awa_deg must hold finite angles")
    rows = []
    for s in aws_mps:
        q = 0.5 * rho * s * s
        for a in awa_deg:
            r = math.radians(fold_angle(a))
            sign = side_sign(a)
            rows.append({
                "aws_mps": float(s),
                "awa_deg": float(fold_angle(a)),
                "q_pa": q,
                "thrust_per_cl_n_m2": q * math.sin(r),
                "thrust_per_cd_n_m2": -q * math.cos(r),
                "side_per_cl_n_m2": sign * q * math.cos(r),
                "side_per_cd_n_m2": sign * q * math.sin(r),
            })
    return rows


def write_table_csv(rows: Sequence[dict[str, float]], path: str, header_lines: Sequence[str] = ()) -> None:
    """Write table rows to CSV; ``header_lines`` become leading ``#`` comments."""
    if not rows:
        raise ValueError("rows must be non-empty")
    with open(path, "w", encoding="utf-8", newline="\n") as fh:
        for line in header_lines:
            fh.write(f"# {line}\n")
        w = csv.DictWriter(fh, fieldnames=list(rows[0]), lineterminator="\n")
        w.writeheader()
        for r in rows:
            w.writerow({k: (round(v, 4) if isinstance(v, float) and not math.isnan(v) else v) for k, v in r.items()})
