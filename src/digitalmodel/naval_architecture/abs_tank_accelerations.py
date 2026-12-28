"""Ship motions and the vertical acceleration at a point, ABS oil-carrier rule approach.

Source: ABS Rules for Building and Classing Steel Vessels, July 2014, Part 5C,
Chapter 1 (vessels intended to carry oil in bulk, 150 m or more), Section 3:

- 5C-1-3/5.7.1(a) pitch amplitude and period, p. 29;
- 5C-1-3/5.7.1(b) roll amplitude and period, pp. 29-30;
- 5C-1-3/5.7.1(c) vertical, longitudinal and transverse accelerations, pp. 30-31;
- 5C-1-3/5.7.2(a) effective angles 0.71 C_theta theta and 0.71 C_phi phi, the
  effective resultant acceleration a_i = 0.71 C_dp (w_v a_v + ...) and the added
  head Delta h_i from pitch and roll, pp. 31-32;
- 5C-1-3/Table 1A, combined load cases for yielding and buckling, p. 39.

The ABS Rules for Building and Classing Marine Vessels, January 2023, Part 5C-1-3/5.7
give the same formulas. The July 2024 edition moves them to 5C-1-4/7.5.1, swaps the
names of the vertical and transverse coordinates, makes y positive to port and takes
g = 9.807 m/s2. This module follows the 2014 clause and its g = 9.8 m/s2.

Vertical acceleration at a point
--------------------------------
For one load case the downward acceleration felt at a point, in ship axes, is

    a_z = g cos(phi_e) cos(theta_e) + 0.71 C_dp w_v a_v

- The first term is the component of gravity normal to the deck when the ship is
  pitched by phi_e and rolled by theta_e. It is the vertical-head term
  eta_e cos(theta_e) cos(phi_e) of Delta h_i in 5C-1-3/5.7.2(a).
- The second term is the vertical part of a_i in 5C-1-3/5.7.2(a). a_v is from
  5C-1-3/5.7.1(c), and w_v is from Table 1A. C_dp = 1.0 is the rectangular-tank
  value of 5C-1-3/5.7.2(d), used for a point that is not in a J- or U-shaped tank.
- The July 2024 container-load clause 5C-1-4/7.5.2(b) has the same structure,
  cos(phi_e) cos(theta_e) + a_ve/g, with a_ve = 0.71 c_v a_v.

Why the pitch term is not multiplied by cos(roll)
-------------------------------------------------
- The pitch part of the dynamic acceleration is in a_v. It enters through the
  longitudinal factor k_v(x) and the head-sea term cos(mu) of C_v. 5C-1-3/5.7.1(c)
  applies no factor of the roll angle to a_v, and a_i in 5.7.2(a) applies none
  either. Multiplying it by cos(theta) would lower a_v at every point and depart
  from the rule.
- Roll and pitch angles meet only in the gravity projection. For pitch applied
  before roll, the unit gravity vector in ship axes (forward, starboard, down) is
  (-sin phi_e, sin theta_e cos phi_e, cos theta_e cos phi_e). Its longitudinal
  component carries no cos(theta_e). ``gravity_components`` returns this signed
  vector, so bow up (phi_e > 0) gives a negative, aft component.
- For the added pressure head Delta h_i, the tank shape factor C_ru scales
  the combined transverse and vertical correction. ABS Marine Vessel Rules,
  January 2024, 5C-1-3/5.7.2(a), pp. 35-36, gives two cases.

  Bow down and starboard down (phi_e < 0, theta_e > 0)

    Delta h_i = xi sin(-phi_e) + C_ru (zeta_e sin(theta_e) cos(phi_e)
                + eta_e cos(theta_e) cos(phi_e) - eta)

  Bow up and starboard up (phi_e > 0, theta_e < 0)

    Delta h_i = (l - xi) sin(phi_e) + C_ru (zeta_e sin(-theta_e) cos(phi_e)
                + eta_e cos(theta_e) cos(phi_e) - eta)

  Here l is the tank length and xi is measured forward from the aft boundary
  (origin O in Figure 7). ``longitudinal_head_m`` returns only the first term.
  For a U-shaped tank, C_ru = 0.7 under 5C-1-3/5.7.2(d)(iii), p. 37.
  With l = 10 m, xi = zeta_e = 2 m, eta_e = eta = 10 m, phi_e = +5 deg
  and theta_e = -10 deg, the longitudinal head is 0.697246 m and the added
  head is 0.806850 m.
- So cos(theta_e) multiplies only the gravity component normal to the deck, and
  pitch carries no cos(roll) term. ``gravity_components`` returns all three
  components so that a reader can check this.
- The IACS Common Structural Rules give the same structure. Pt 1, Ch 4, Sec 3,
  [3.2] has a_Z = C_ZH a_heave + C_ZR a_roll y - C_ZP a_pitch (x - 0.45 L), with no
  cos factor on either angular term, and puts gravity in a_X and a_Y.

Coordinates and signs follow 5C-1-3/5.7.1(c) (2014):
- x is the distance forward of the aft perpendicular, in m.
- ``height_above_waterline_m`` is the clause's y: vertical, measured from the
  waterline of the loading condition, positive up.
- ``offset_starboard_m`` is the clause's z: transverse, measured from the
  centreline, positive to starboard.
- Pitch phi is positive bow up. Roll theta is positive starboard down.
- a_v is positive downward. Heading mu is 0 deg in head seas and 90 deg in beam
  seas from starboard.

The result is a rule-based design value, not a seakeeping prediction. The clause
allows these formulas "when a direct calculation is not available".
"""

from __future__ import annotations

from dataclasses import dataclass
from math import cos, isclose, isfinite, radians, sin, sqrt
from typing import Literal

from digitalmodel.common import validate

G_M_S2 = 9.8  # 5C-1-3/5.7.1(c), 2014: acceleration of gravity, 9.8 m/s2.
COMBINATION_FACTOR = 0.71  # 5C-1-3/5.7.2(a): factor on a_i, theta_e and phi_e.

#: 5C-1-3/5.7.1(b): GM as a multiple of GM (full) at the tabulated drafts.
_GM_FACTORS = ((1.0, 1.0), (0.9, 1.1), (2.0 / 3.0, 1.5), (0.5, 2.0))

Formulation = Literal["strength", "fatigue"]
Condition = Literal["full", "ballast"]


def _positive(name: str, value: float) -> float:
    value = float(value)
    if not isfinite(value) or value <= 0:
        raise ValueError(f"{name} must be finite and positive, got {value}")
    return value


@dataclass(frozen=True)
class LoadCase:
    """One column of 5C-1-3/Table 1A, internal tank pressure rows (p. 39)."""

    name: str
    heading_deg: float  # mu
    w_v: float
    c_phi: float  # pitch
    c_theta: float  # roll


#: 5C-1-3/Table 1A (July 2005), load cases 1-8. LC 9 and 10 are static.
TABLE_1A = {
    "LC1": LoadCase("LC1", 0.0, 0.75, -0.35, 0.0),
    "LC2": LoadCase("LC2", 0.0, -0.75, 0.35, 0.0),
    "LC3": LoadCase("LC3", 0.0, 0.75, -0.7, 0.0),
    "LC4": LoadCase("LC4", 0.0, -0.75, 0.7, 0.0),
    "LC5": LoadCase("LC5", 90.0, 0.25, 0.0, 1.0),
    "LC6": LoadCase("LC6", 90.0, -0.25, 0.0, -1.0),
    "LC7": LoadCase("LC7", 60.0, 0.4, -0.3, 0.3),
    "LC8": LoadCase("LC8", 60.0, -0.4, 0.3, -0.3),
}


@dataclass(frozen=True)
class ShipParticulars:
    """Inputs of 5C-1-3/5.7.1 in SI units.

    ``scantling_draft_m`` is d_f (3-1-1/9). ``draft_m`` is d_i, the draft amidships
    for the loading condition. ``gm_full_m`` is GM at the full draft. When it is
    None, the clause's estimate of 0.12 B is used. ``gm_m`` overrides the GM of the
    condition. Otherwise GM is taken from the clause's table, which covers only
    d_i/d_f = 1, 0.9, 2/3 and 1/2.
    """

    length_m: float
    beam_m: float
    block_coefficient: float
    scantling_draft_m: float
    draft_m: float
    design_speed_kn: float
    condition: Condition = "full"
    gm_full_m: float | None = None
    gm_m: float | None = None

    def __post_init__(self) -> None:
        for name in ("length_m", "beam_m", "scantling_draft_m", "draft_m"):
            _positive(name, getattr(self, name))
        if not 0 < self.block_coefficient <= 1:
            raise ValueError("block_coefficient must be in (0, 1]")
        if not isfinite(self.design_speed_kn) or self.design_speed_kn < 0:
            raise ValueError("design_speed_kn must be finite and non-negative")
        if self.condition not in ("full", "ballast"):
            raise ValueError("condition must be 'full' or 'ballast'")
        for name in ("gm_full_m", "gm_m"):
            if getattr(self, name) is not None:
                _positive(name, getattr(self, name))

    @property
    def speed_kn(self) -> float:
        """V = 0.75 V_d, not less than 10 kn (5C-1-3/5.7.1(a))."""
        return max(0.75 * self.design_speed_kn, 10.0)

    @property
    def gm(self) -> float:
        """GM for the loading condition (5C-1-3/5.7.1(b))."""
        if self.gm_m is not None:
            return self.gm_m
        gm_full = self.gm_full_m if self.gm_full_m is not None else 0.12 * self.beam_m
        ratio = self.draft_m / self.scantling_draft_m
        for fraction, factor in _GM_FACTORS:
            if isclose(ratio, fraction, rel_tol=1e-6):
                return factor * gm_full
        raise ValueError(
            f"d_i/d_f = {ratio:.4f} is not one of the tabulated drafts (1, 0.9, 2/3, 1/2); "
            "supply gm_m for this condition"
        )


@dataclass(frozen=True)
class Motions:
    """Rule pitch and roll amplitudes (deg) and natural periods (s)."""

    pitch_deg: float
    pitch_period_s: float
    roll_deg: float
    roll_period_s: float


def motions(ship: ShipParticulars) -> Motions:
    """5C-1-3/5.7.1(a) and (b), metric constants k1 = 1030, k2 = 3.5, k4 = 2."""
    L, B, cb = ship.length_m, ship.beam_m, ship.block_coefficient
    v = ship.speed_kn
    pitch = min(1030.0 * (v / cb) ** 0.25 / L, 10.0)
    pitch_period = 3.5 * sqrt(cb * ship.draft_m)

    radius = (0.35 if ship.condition == "full" else 0.45) * B
    roll_period = 2.0 * radius / sqrt(ship.gm)
    c_r = 1.3 - 0.025 * v
    c_di = 1.06 * ship.draft_m / ship.scantling_draft_m - 0.06
    displacement_kn = 10.05 * L * B * ship.scantling_draft_m * cb
    base = c_r * (35.0 - 0.005 * c_di * displacement_kn / 1000.0)
    if roll_period > 20.0:
        roll = base
    elif roll_period >= 12.5:
        roll = base * (1.5375 - 0.027 * roll_period)
    else:
        roll = base * (0.8625 + 0.027 * roll_period)
    return Motions(pitch, pitch_period, min(roll, 30.0), roll_period)


@dataclass(frozen=True)
class PointAccelerations:
    """5C-1-3/5.7.1(c) accelerations at a point, m/s2, and their factors."""

    a0: float
    k_v: float
    c_v: float
    vertical: float  # a_v, positive down
    longitudinal: float  # a_l, positive forward
    transverse: float  # a_t, positive starboard


def point_accelerations(
    ship: ShipParticulars,
    x_m: float,
    height_above_waterline_m: float,
    offset_starboard_m: float,
    heading_deg: float,
    formulation: Formulation = "strength",
) -> PointAccelerations:
    """a_v = C_v k_v a_0 g, a_l = C_l k_l a_0 g and a_t = C_t k_t a_0 g (5C-1-3/5.7.1(c))."""
    for name, value in (
        ("x_m", x_m),
        ("height_above_waterline_m", height_above_waterline_m),
        ("offset_starboard_m", offset_starboard_m),
        ("heading_deg", heading_deg),
    ):
        if not isfinite(value):
            raise ValueError(f"{name} must be finite")
    L, B, cb = float(ship.length_m), ship.beam_m, ship.block_coefficient
    if formulation == "strength":
        k0 = 1.3 - 0.47 * cb
    elif formulation == "fatigue":
        k0 = 0.86 + 0.048 * ship.speed_kn - 0.47 * cb
    else:
        raise ValueError("formulation must be 'strength' or 'fatigue'")
    a0 = k0 * (2.4 / sqrt(L) + 34.0 / L - 600.0 / L**2)
    station = x_m / L - 0.45
    k_v = sqrt(1.0 + 0.65 * (5.3 - 45.0 / L) ** 2 * station**2)
    mu = radians(heading_deg)
    c_v = cos(mu) + (1.0 + 2.4 * offset_starboard_m / B) * sin(mu) / k_v
    c_l = 0.35 - 0.0005 * (L - 200.0)
    k_l = 0.5 + 8.0 * height_above_waterline_m / L
    c_t = 1.27 * sqrt(1.0 + 1.52 * station**2)
    k_t = 0.35 + height_above_waterline_m / B
    return PointAccelerations(
        a0=a0,
        k_v=k_v,
        c_v=c_v,
        vertical=c_v * k_v * a0 * G_M_S2,
        longitudinal=c_l * k_l * a0 * G_M_S2,
        transverse=c_t * k_t * a0 * G_M_S2,
    )


def effective_angles(motion: Motions, case: LoadCase) -> tuple[float, float]:
    """(phi_e, theta_e) in degrees: 0.71 C_phi phi and 0.71 C_theta theta (5C-1-3/5.7.2(a))."""
    return (
        COMBINATION_FACTOR * case.c_phi * motion.pitch_deg,
        COMBINATION_FACTOR * case.c_theta * motion.roll_deg,
    )


def gravity_components(phi_e_deg: float, theta_e_deg: float) -> tuple[float, float, float]:
    """Gravity in ship axes, m/s2: (forward, starboard, down).

    These are the direction factors of Delta h_i in 5C-1-3/5.7.2(a):
    sin(-phi_e) for the longitudinal head, with no cos(theta_e);
    sin(theta_e) cos(phi_e) for the transverse head; and
    cos(theta_e) cos(phi_e) for the vertical head. Bow down (phi_e < 0) gives a
    forward component. Starboard down (theta_e > 0) gives a starboard component.
    """
    phi, theta = radians(phi_e_deg), radians(theta_e_deg)
    return (
        G_M_S2 * sin(-phi),
        G_M_S2 * sin(theta) * cos(phi),
        G_M_S2 * cos(theta) * cos(phi),
    )


def longitudinal_head_m(tank_length_m: float, xi_m: float, phi_e_deg: float) -> float:
    """Longitudinal part of Delta h_i in 5C-1-3/5.7.2(a), in m.

    Bow down (phi_e < 0): xi sin(-phi_e), the head above the aft boundary.
    Bow up (phi_e > 0): (l - xi) sin(phi_e), the head above the forward boundary.
    Level (phi_e = 0): 0. The result is never negative.

    Accepted inputs: ``tank_length_m`` real, finite and positive;
    ``xi_m`` real and finite in [0, tank_length_m], measured forward from the
    tank's aft boundary; ``phi_e_deg`` real and finite in [-90, 90] degrees,
    positive bow up. Booleans, NaN, None, complex, datetime and timedelta values
    and text are refused.
    """
    length = validate.positive("tank_length_m", tank_length_m)
    xi = validate.in_range("xi_m", xi_m, 0.0, length)
    phi = validate.in_range("phi_e_deg", phi_e_deg, -90.0, 90.0)
    if phi > 0:
        return (length - xi) * sin(radians(phi))
    return xi * sin(radians(-phi))


@dataclass(frozen=True)
class VerticalAcceleration:
    """Downward acceleration at a point for one load case, m/s2."""

    case: str
    phi_e_deg: float
    theta_e_deg: float
    gravity: float  # g cos(phi_e) cos(theta_e)
    dynamic: float  # 0.71 C_dp w_v a_v
    a_v: float  # 5C-1-3/5.7.1(c) at the case heading

    @property
    def total(self) -> float:
        return self.gravity + self.dynamic

    @property
    def total_g(self) -> float:
        return self.total / G_M_S2


def vertical_acceleration(
    ship: ShipParticulars,
    x_m: float,
    height_above_waterline_m: float,
    offset_starboard_m: float,
    case: LoadCase | str,
    formulation: Formulation = "strength",
    c_dp: float = 1.0,
) -> VerticalAcceleration:
    """g cos(phi_e) cos(theta_e) + 0.71 C_dp w_v a_v at a point, for one Table 1A case."""
    case = TABLE_1A[case] if isinstance(case, str) else case
    if not 0 < c_dp <= 1:
        raise ValueError("c_dp must be in (0, 1] (5C-1-3/5.7.2(d))")
    motion = motions(ship)
    phi_e, theta_e = effective_angles(motion, case)
    acc = point_accelerations(
        ship, x_m, height_above_waterline_m, offset_starboard_m, case.heading_deg, formulation
    )
    return VerticalAcceleration(
        case=case.name,
        phi_e_deg=phi_e,
        theta_e_deg=theta_e,
        gravity=gravity_components(phi_e, theta_e)[2],
        dynamic=COMBINATION_FACTOR * c_dp * case.w_v * acc.vertical,
        a_v=acc.vertical,
    )


def vertical_acceleration_cases(
    ship: ShipParticulars,
    x_m: float,
    height_above_waterline_m: float,
    offset_starboard_m: float,
    formulation: Formulation = "strength",
    c_dp: float = 1.0,
) -> dict[str, VerticalAcceleration]:
    """All eight dynamic Table 1A cases at one point."""
    return {
        name: vertical_acceleration(
            ship, x_m, height_above_waterline_m, offset_starboard_m, case, formulation, c_dp
        )
        for name, case in TABLE_1A.items()
    }
