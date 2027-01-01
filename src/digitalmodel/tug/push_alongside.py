"""Tug push needed to hold a ship alongside in beam wind and current (issue 7718).

First slice, shaped for the Deckhand tool ``tug_push_alongside``. The ship is
held by pushing tugs at a forward and an aft position. Beam wind and current
act toward the tugs. F and M are the resisting force and moment required
from the tugs, opposite to the environmental loads:

    F = 1/2 rho V^2 A_L C_y        M = 1/2 rho V^2 A_L L C_n

Here A_L is the lateral projected area (windage, or the underwater lateral
area for current), L is the ship length, and the yaw moment M is taken about
midships, positive bow away from the tugs. Two-support statics share the load
between the positions x_fwd and x_aft (from midships, forward positive):

    F_fwd = (M - F x_aft) / (x_fwd - x_aft),     F_aft = F - F_fwd

Push capacity per tug = push fraction x bollard pull. A push fraction within
1e-9 relative of 1 counts as 1. Tugs needed is the fewest tugs whose
utilisation passes, by the same 1e-9 relative rule as the verdict
(``common.limits.within_limit``). The capacity bound of the feasible wind
range uses the same rule: a current load within it of capacity counts as at
capacity (issue 9641). Where the feasible range is one wind speed, the bounds
from the two positions can cross by rounding; each crossed bound is then
tested, as a wind speed, at both positions with the verdict's rule, and a
bound that passes is the range (issue 9680).

The force and moment coefficients and the push fraction are inputs. The source
of each value is not established here: ROM 3.1 coefficients, published tug
push-mode factors and their reductions in waves and with speed have not yet
been transcribed and checked. Each such gap is named in ``gaps``.
"""

from __future__ import annotations

import math

import numpy as np

from digitalmodel.common.limits import LIMIT_REL_TOL, within_limit
from digitalmodel.common import validate
from digitalmodel.tug._inputs import _checked, _is_bool
from digitalmodel.tug.constants import (
    AIR_DENSITY_T_M3,
    GRAVITY_M_S2,
    SEAWATER_DENSITY_T_M3,
)

#: Standard gravity, m/s^2; 1 tonne-force = 9.80665 kN (exact).
G = GRAVITY_M_S2
TF_N = 1000.0 * G

#: Densities shared with ``required_bollard_pull`` (tug toolkit constants), so
#: the same wind or current gives the same force in tf: air 1.222 kg/m^3 as in
#: DNV-OS-C301 (April 2011) Ch. 2 Sec. 1 B101, p. 12, sea water 1025 kg/m^3.
#: B101 reads "P = the air mass density (1.222 kg/m3)", checked on 31 Dec 2026 in
#: https://rules.dnv.com/docs/pdf/DNVPM/codes/docs/2011-04/Os-C301.pdf#page=12
DEFAULT_AIR_DENSITY_KG_M3 = AIR_DENSITY_T_M3 * 1000.0
DEFAULT_WATER_DENSITY_KG_M3 = SEAWATER_DENSITY_T_M3 * 1000.0


def _num(name: str, value, *, positive: bool = False, non_negative: bool = False) -> float:
    """Finite (or positive, or non-negative) Python or NumPy real scalar, also in a 0-d array.

    Other types are refused with ValueError (``tug._inputs._checked``).
    """
    check = validate.positive if positive else validate.non_negative if non_negative else validate.finite
    return _checked(check, name, value)


def _count(name: str, value) -> int | None:
    """None, or a Python or NumPy integer of 0 or more; booleans, floats and arrays are refused."""
    if value is None:
        return None
    # numpy.timedelta64 is a numpy.signedinteger subclass; refuse it by name.
    if (_is_bool(value) or isinstance(value, np.timedelta64)
            or not isinstance(value, (int, np.integer)) or value < 0):
        raise ValueError(f"{name} must be a non-negative integer, got {value!r}")
    return int(value)


#: Most tugs one position may need; above it the push is refused (issue 9023),
#: as in the website port. It keeps the count loop below short.
MAX_TUGS_PER_POSITION = 1_000_000


def _tugs_needed(req_tf: float, capacity_tf: float) -> int:
    """Fewest tugs whose utilisation passes ``within_limit(util, 1.0)``.

    ``req_tf`` is finite and non-negative, ``capacity_tf`` finite and positive
    (both checked by the caller). The count uses the same rule as the verdict,
    so a row never reads "pass" with fewer tugs available than needed. A count
    above ``MAX_TUGS_PER_POSITION`` raises ValueError.
    """
    if req_tf <= 0:
        return 0
    ratio = req_tf / capacity_tf
    if not math.isfinite(ratio):
        raise ValueError("tugs needed is not finite: push required over capacity per tug "
                         f"overflows a float ({req_tf!r} tf over {capacity_tf!r} tf)")
    too_many = ValueError(
        f"tugs needed exceeds {MAX_TUGS_PER_POSITION} tugs at one position "
        f"({req_tf!r} tf over {capacity_tf!r} tf per tug)")
    # Above the bound by more than the tolerance: refuse before counting, as
    # stepping down from ceil(ratio) takes about ratio x 1e-9 steps.
    if ratio > MAX_TUGS_PER_POSITION * (1 + 2 * LIMIT_REL_TOL) + 1:
        raise too_many
    needed = math.ceil(ratio)
    while needed > 1 and within_limit(req_tf / ((needed - 1) * capacity_tf), 1.0):
        needed -= 1
    if needed > MAX_TUGS_PER_POSITION:
        raise too_many
    return needed


def tug_push_alongside(
    *,
    ship_length_m: float,
    wind_speed_m_s: float,
    wind_lateral_area_m2: float,
    wind_lateral_coefficient: float,
    wind_yaw_moment_coefficient: float,
    current_speed_m_s: float,
    current_lateral_area_m2: float,
    current_lateral_coefficient: float,
    current_yaw_moment_coefficient: float,
    tug_forward_position_m: float,
    tug_aft_position_m: float,
    tug_bollard_pull_tf: float,
    push_fraction_of_bollard_pull: float,
    tugs_forward: int | None = None,
    tugs_aft: int | None = None,
    air_density_kg_per_m3: float = DEFAULT_AIR_DENSITY_KG_M3,
    water_density_kg_per_m3: float = DEFAULT_WATER_DENSITY_KG_M3,
) -> dict:
    """Size the pushes and give the feasible wind interval for a specified fleet.

    Supply finite real scalars. Length, bollard pull and densities are positive.
    Speeds, areas and lateral coefficients are non-negative. Yaw coefficients
    are signed about midships (positive for bow away from the tugs). Positions
    lie on the ship, forward ahead of aft. Push fraction is in (0, 1] within
    the limit tolerance. Tug counts are non-negative integers or None.

    A calm load just over capacity within the verdict tolerance counts as
    capacity for the wind bound. Both bounds are None for an unspecified
    fleet or, with a warning, an infeasible fleet.
    """
    length = _num("ship_length_m", ship_length_m, positive=True)
    vw = _num("wind_speed_m_s", wind_speed_m_s, non_negative=True)
    aw = _num("wind_lateral_area_m2", wind_lateral_area_m2, non_negative=True)
    cyw = _num("wind_lateral_coefficient", wind_lateral_coefficient, non_negative=True)
    cnw = _num("wind_yaw_moment_coefficient", wind_yaw_moment_coefficient)
    vc = _num("current_speed_m_s", current_speed_m_s, non_negative=True)
    ac = _num("current_lateral_area_m2", current_lateral_area_m2, non_negative=True)
    cyc = _num("current_lateral_coefficient", current_lateral_coefficient, non_negative=True)
    cnc = _num("current_yaw_moment_coefficient", current_yaw_moment_coefficient)
    x_f = _num("tug_forward_position_m", tug_forward_position_m)
    x_a = _num("tug_aft_position_m", tug_aft_position_m)
    bp = _num("tug_bollard_pull_tf", tug_bollard_pull_tf, positive=True)
    frac = _num("push_fraction_of_bollard_pull", push_fraction_of_bollard_pull, positive=True)
    rho_a = _num("air_density_kg_per_m3", air_density_kg_per_m3, positive=True)
    rho_w = _num("water_density_kg_per_m3", water_density_kg_per_m3, positive=True)
    n_fwd = _count("tugs_forward", tugs_forward)
    n_aft = _count("tugs_aft", tugs_aft)
    if x_f > length / 2 or x_a < -length / 2:
        raise ValueError("tug_forward_position_m and tug_aft_position_m must lie on the ship")
    if x_f <= x_a:
        raise ValueError("tug_forward_position_m must be forward of tug_aft_position_m")
    if not within_limit(frac, 1.0):  # within 1e-9 relative of 1 counts as 1
        raise ValueError(f"push_fraction_of_bollard_pull must not exceed 1, got {frac}")
    frac = min(frac, 1.0)  # on the limit counts as 1, as speed fraction and T/d do

    span = x_f - x_a
    # Wind per V^2 and the current part, so the limiting wind speed is exact.
    # As in required_bollard_pull (#6400): an input that overflows a float
    # raises ValueError, never OverflowError or an infinite push.
    try:
        qw = 0.5 * rho_a * aw  # N per (m/s)^2 per unit coefficient
        fw_unit, mw_unit = qw * cyw, qw * length * cnw
        fc = 0.5 * rho_w * vc**2 * ac * cyc
        mc = 0.5 * rho_w * vc**2 * ac * length * cnc
        fw, mw = fw_unit * vw**2, mw_unit * vw**2
        force, moment = fw + fc, mw + mc
        finite = all(math.isfinite(v) for v in (
            fw_unit, mw_unit, fc, mc, fw, mw, force, moment,
            (moment - force * x_a) / (x_f - x_a)))
    except OverflowError:
        finite = False
    if not finite:
        raise ValueError(
            "push required is not finite: the inputs overflow a float")

    def share(f: float, m: float) -> tuple[float, float]:
        # Cancel only roundoff when the resultant passes through a station.
        def reaction(left: float, right: float) -> float:
            if math.isclose(left, right, rel_tol=4 * math.ulp(1.0)):
                return 0.0
            return (left - right) / span

        return reaction(m, f * x_a), reaction(f * x_f, m)

    f_fwd, f_aft = share(force, moment)
    a_fwd, a_aft = share(fw_unit, mw_unit)  # wind share per V^2
    b_fwd, b_aft = share(fc, mc)  # current share
    capacity_tf = frac * bp
    warnings: list[str] = []
    positions = {}
    for name, req, n in (("forward", f_fwd, n_fwd), ("aft", f_aft, n_aft)):
        req_tf = req / TF_N
        row = {"push_required_tf": req_tf, "push_capacity_per_tug_tf": capacity_tf}
        if req < 0:
            row.update(tugs_needed=None, utilisation=None, status="not established")
            warnings.append(
                f"{name} position needs a pull of {-req_tf:.3f} tf, not a push: "
                "pulling tugs are outside this screen"
            )
        else:
            needed = _tugs_needed(req_tf, capacity_tf)
            row["tugs_needed"] = needed
            if n is not None:
                util = req_tf / (n * capacity_tf) if n else (math.inf if req_tf > 0 else 0.0)
                row.update(tugs_available=n, utilisation=util,
                           status="pass" if within_limit(util, 1.0) else "fail")
            else:
                row.update(utilisation=req_tf / (needed * capacity_tf) if needed else 0.0,
                           status="sized")
        positions[name] = row

    def fleet_passes(v: float) -> bool:
        """Both positions pass at wind speed ``v`` by the verdict's rule.

        Push 0 or more (a reaction within 4 ulp of zero is zero, ``share``)
        and utilisation passing ``within_limit(util, 1.0)``, as the rows.
        """
        fwd, aft = share(fw_unit * v**2 + fc, mw_unit * v**2 + mc)
        for req, n in ((fwd, n_fwd), (aft, n_aft)):
            req_tf = req / TF_N
            if req < 0:
                return False
            util = req_tf / (n * capacity_tf) if n else (math.inf if req_tf > 0 else 0.0)
            if not within_limit(util, 1.0):
                return False
        return True

    minimum = limiting = None
    if n_fwd is not None and n_aft is not None:
        # Intersect 0 <= a V² + b <= cap at both positions with V² >= 0.
        low, high = 0.0, math.inf
        for a, b, n in ((a_fwd, b_fwd, n_fwd), (a_aft, b_aft, n_aft)):
            cap_tf = n * capacity_tf
            # Match the verdict's division order at the tolerance boundary.
            calm_fits = within_limit((b / TF_N) / cap_tf, 1.0) if cap_tf else b <= 0
            if a == 0:
                if b < 0 or not calm_fits:
                    high = -1.0
                    break
                continue
            # A current load within the verdict's 1e-9 tolerance of capacity
            # counts as at capacity, so a passing fleet keeps V = 0 in its
            # range (#9641, as in the website port, aceengineer-website #680).
            # Only the capacity bound is clamped; the zero-push bound uses b.
            cap = cap_tf * TF_N
            b_cap = min(b, cap) if calm_fits else b
            lower, upper = sorted((-b / a, (cap - b_cap) / a))
            low, high = max(low, lower), min(high, upper)
        if low <= high:
            minimum, limiting = math.sqrt(low), math.sqrt(high)
        else:
            # The bounds come from different positions and can cross by
            # rounding where the feasible range is one wind speed (#9680).
            # Test each bound, as a wind speed, at both positions with the
            # verdict's rule; a bound that passes is the range.
            speed = next((v for v in (math.sqrt(x) for x in (low, high) if 0.0 <= x < math.inf)
                          if fleet_passes(v)), None)
            if speed is not None:
                minimum = limiting = speed
            else:
                warnings.append("no feasible wind speed for push alone with this fleet")

    needed_total = None
    if all(p["tugs_needed"] is not None for p in positions.values()):
        needed_total = sum(p["tugs_needed"] for p in positions.values())

    return {
        "lateral_force_kn": force / 1000.0,
        "yaw_moment_kn_m": moment / 1000.0,
        "wind_force_kn": fw / 1000.0,
        "current_force_kn": fc / 1000.0,
        "positions": positions,
        "tugs_needed_total": needed_total,
        "minimum_wind_speed_m_s": minimum,
        "limiting_wind_speed_m_s": limiting,
        "warnings": warnings,
        "gaps": [
            "wind and current force and yaw coefficients are caller inputs; their "
            "values from ROM 3.1 or published coefficient papers are not established",
            "push fraction of bollard pull, and its reduction in waves and with "
            "speed, is a caller input; published values are not established",
            "the spread between coefficient sources is not established",
        ],
        "assumptions": [
            "steady beam wind and current act toward the tugs",
            "required push acts away from the tugs, positive resisting yaw turns the bow "
            "away from the tugs about midships",
            f"air density {rho_a} kg/m^3 (default 1.222, DNV-OS-C301 April 2011, Ch. 2 "
            f"Sec. 1 B101, p. 12, as in required_bollard_pull), water density "
            f"{rho_w} kg/m^3",
            "1 tf = 9.80665 kN",
        ],
        "method": "drag-form wind and current loads with two-support statics",
    }
