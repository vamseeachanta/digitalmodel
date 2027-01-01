"""Ship motions and the vertical acceleration at a point, IACS CSR (BC&OT) Part 1 approach.

Source: IACS Common Structural Rules for Bulk Carriers and Oil Tankers, Part 1, as
reprinted free of charge in the ABS Rules for Building and Classing Marine Vessels,
July 2024, Part 5A ("General Hull Requirements (IACS CSR Part 1)"). Clauses are cited
by the reprint's numbering, with the IACS numbering in brackets, and printed pages:

- 5A-1-4 symbols, g = 9.81 m/s2, p. 37; 5A-1-4/3.6.1 reference coordinate system, p. 46;
- 5A-4-1/1.2.2 sign convention for ship motions, pp. 186-187;
- 5A-4-2/1.1.1 definition of the dynamic load cases, pp. 190-191;
- 5A-4-2/Tables 4, 5 and 6, load combination factors for strength, pp. 195-198;
- 5A-4-3 symbols (a_0, f_T, f_ps), p. 205 [Pt 1 Ch 4 Sec 3];
- 5A-4-3/2.1.1 roll motion, p. 206, and Table 1 (k_r and GM for oil tankers), p. 207;
- 5A-4-3/2.1.2 pitch motion, p. 208;
- 5A-4-3/2.2.3 to 2.2.5 heave, roll and pitch accelerations, pp. 208-209;
- 5A-4-3/3.2.4 [3.2.4] vertical acceleration for a dynamic load case, p. 210;
- 5A-4-6/1.2.1 and 1.3.1 static and dynamic liquid pressure, pp. 259-260.

Vertical acceleration at a point
--------------------------------
For one dynamic load case 5A-4-3/3.2.4 gives

    a_Z = C_ZH a_heave + C_ZR a_roll y - C_ZP a_pitch (x - 0.45 L)

- There is no cos factor on either angular term. Gravity enters a_X as
  -C_XG g sin(phi) and a_Y as C_YG g sin(theta) (3.2.2, 3.2.3) and not a_Z.
- 5A-4-6/1.3.1 takes the dynamic tank pressure as rho_L a_Z (z_0 - z) beside the
  static rho_L g (z_top - z) of 1.2.1. A positive a_Z therefore acts in the sense
  of gravity, so the downward acceleration felt at the point is g + a_Z. That is
  the quantity ``vertical_acceleration`` returns as ``total``. It is comparable
  with ABS g cos(phi_e) cos(theta_e) + 0.71 w_v a_v
  (``naval_architecture.abs_tank_accelerations``).

Coordinates and signs follow 5A-1-4/3.6.1 and 5A-4-1/1.2.2:
- the origin is on the centreline at the aft end of L, on the baseline;
- x is positive forward, y positive to port, z positive up;
- roll is positive starboard down, pitch positive bow down.
The ABS 2014 module measures x from the aft perpendicular, takes the vertical
coordinate from the waterline and the transverse coordinate positive to starboard,
with pitch positive bow up. So CSR y = -(ABS offset to starboard). a_Z does not use z.

Scope: strength assessment (f_p = f_ps) with the load combination factors of
Tables 4 to 6. The fatigue f_p expressions are coded for the motions, but the
fatigue load cases of Tables 7 to 9 are not. The result is a rule design value,
not a seakeeping prediction.

Reprint note: in Table 5 and Table 6 the second block of rows on pp. 196 and
197-198 repeats the header of the first block (BSR-1P ... BSR-2S and
OST-1P ... OST-2S). 2.2.1 states that Table 5 holds the BSR and BSP cases and
Table 6 the OST and OSA cases, and 1.1.1 lists BSP after BSR and OSA after OST.
The second blocks are therefore taken as BSP and OSA.
"""

from __future__ import annotations

from dataclasses import dataclass
from math import isfinite, pi, sqrt
from numbers import Real
from typing import Callable, Literal

G_M_S2 = 9.81  # 5A-1-4 symbols, p. 37.

Assessment = Literal["strength", "fatigue"]

#: f_ps by design load scenario, 5A-4-3 symbols, pp. 205-206.
F_PS = {"extreme_sea": 1.0, "ballast_water_exchange": 0.8, "accidental_flooded": 0.8, "harbour": 0.4}


def _positive(name: str, value: float) -> float:
    if isinstance(value, bool) or not isinstance(value, Real):
        raise ValueError(f"{name} must be numeric")
    value = float(value)
    if not isfinite(value) or value <= 0:
        raise ValueError(f"{name} must be finite and positive, got {value}")
    return value


def oil_tanker_kr_gm(beam_m: float, draft_m: float, scantling_draft_m: float,
                     ballast: bool = False) -> tuple[float, float]:
    """(k_r, GM) in m from 5A-4-3/Table 1, oil tankers, p. 207.

    Full load and drafts of 0.9 T_SC or more: 0.35 B and 0.12 B. Partial load at
    0.6 T_SC or less: 0.40 B and 0.24 B. Between 0.6 and 0.9 T_SC: linear in the
    draft (note 1). Ballast condition (``ballast=True``): 0.45 B and 0.33 B.
    """
    B = _positive("beam_m", beam_m)
    ratio = _positive("draft_m", draft_m) / _positive("scantling_draft_m", scantling_draft_m)
    if not isinstance(ballast, bool):
        raise ValueError("ballast must be boolean")
    if ballast:
        return 0.45 * B, 0.33 * B
    if ratio >= 0.9:
        return 0.35 * B, 0.12 * B
    if ratio <= 0.6:
        return 0.40 * B, 0.24 * B
    t = (ratio - 0.6) / 0.3
    return (0.40 + t * (0.35 - 0.40)) * B, (0.24 + t * (0.12 - 0.24)) * B


@dataclass(frozen=True)
class CsrShip:
    """Inputs of 5A-4-3 in SI units.

    ``roll_radius_m`` (k_r) and ``gm_m`` are for the loading condition; take them
    from Table 1 or 2 (``oil_tanker_kr_gm``) or the loading manual.
    """

    length_m: float
    beam_m: float
    block_coefficient: float
    scantling_draft_m: float
    draft_m: float
    roll_radius_m: float
    gm_m: float
    bilge_keel: bool = True
    design_load_scenario: str = "extreme_sea"

    def __post_init__(self) -> None:
        for name in ("length_m", "beam_m", "scantling_draft_m", "draft_m", "roll_radius_m", "gm_m"):
            _positive(name, getattr(self, name))
        if not isinstance(self.bilge_keel, bool):
            raise ValueError("bilge_keel must be boolean")
        if _positive("block_coefficient", self.block_coefficient) > 1:
            raise ValueError("block_coefficient must be in (0, 1]")
        if self.design_load_scenario not in F_PS:
            raise ValueError(f"design_load_scenario must be one of {sorted(F_PS)}")

    @property
    def f_t(self) -> float:
        """f_T = T_LC / T_SC, not less than 0.5 (5A-4-3 symbols, p. 205)."""
        return max(self.draft_m / self.scantling_draft_m, 0.5)

    @property
    def f_bk(self) -> float:
        """1.0 with bilge keels, 1.2 without (5A-4-3/2.1.1, p. 206)."""
        return 1.0 if self.bilge_keel else 1.2

    @property
    def f_ps(self) -> float:
        return F_PS[self.design_load_scenario]


@dataclass(frozen=True)
class CsrMotions:
    """Motions with f_p = 1 (deg, s), accelerations with the assessment's f_p."""

    roll_deg: float  # theta with f_p = 1
    roll_period_s: float
    pitch_deg: float  # phi with f_p = 1
    pitch_period_s: float
    a0: float
    heave: float  # m/s2
    roll_acc: float  # rad/s2
    pitch_acc: float  # rad/s2
    f_p_heave: float
    f_p_roll: float
    f_p_pitch: float


def _f_p(ship: CsrShip, assessment: Assessment) -> dict[str, float]:
    """f_p of 5A-4-3/2.1 and 2.2, pp. 206-209; f_fa = 0.9 for fatigue (p. 206)."""
    if assessment == "strength":
        return dict.fromkeys(("roll", "pitch", "heave", "roll_acc", "pitch_acc"), ship.f_ps)
    if assessment != "fatigue":
        raise ValueError("assessment must be 'strength' or 'fatigue'")
    L, B, fT = ship.length_m, ship.beam_m, ship.f_t
    f_fa = 0.9
    return {
        "roll": f_fa * (0.23 - 4 * fT * B * 1e-4),
        "pitch": f_fa * ((0.27 - 0.02 * fT) - (13 - 5 * fT) * L * 1e-5),
        "heave": f_fa * ((0.27 + 0.02 * fT) - 17 * L * 1e-5),
        "roll_acc": f_fa * (0.23 - 4 * fT * B * 1e-4),
        "pitch_acc": f_fa * (0.28 - (5 + 6 * fT) * L * 1e-5),
    }


def motions(ship: CsrShip, assessment: Assessment = "strength") -> CsrMotions:
    """5A-4-3/2.1.1, 2.1.2 and 2.2.3 to 2.2.5 (pp. 206-209)."""
    L, B, cb, g = ship.length_m, ship.beam_m, ship.block_coefficient, G_M_S2
    fp = _f_p(ship, assessment)
    roll_period = 2.3 * pi * ship.roll_radius_m / sqrt(g * ship.gm_m)
    roll = 9000.0 * (1.25 - 0.025 * roll_period) * ship.f_bk / ((B + 75.0) * pi)  # f_p = 1
    pitch_period = sqrt(2.0 * pi * 0.6 * (1.0 + ship.f_t) * L / g)
    pitch = 1350.0 * L**-0.94 * (1.0 + (2.57 / sqrt(g * L)) ** 1.2)  # f_p = 1
    a0 = (1.58 - 0.47 * cb) * (2.4 / sqrt(L) + 34.0 / L - 600.0 / L**2)
    return CsrMotions(
        roll_deg=roll,
        roll_period_s=roll_period,
        pitch_deg=pitch,
        pitch_period_s=pitch_period,
        a0=a0,
        heave=fp["heave"] * a0 * g,
        roll_acc=fp["roll_acc"] * roll * pi / 180.0 * (2.0 * pi / roll_period) ** 2,
        pitch_acc=fp["pitch_acc"] * (3.1 / sqrt(g * L) + 1.0) * pitch * pi / 180.0
        * (2.0 * pi / pitch_period) ** 2,
        f_p_heave=fp["heave"],
        f_p_roll=fp["roll"],
        f_p_pitch=fp["pitch"],
    )


@dataclass(frozen=True)
class VerticalFactors:
    """C_ZH, C_ZR and C_ZP of one dynamic load case."""

    name: str
    c_zh: float
    c_zr: float
    c_zp: float


_Lcf = Callable[[float], tuple[float, float, float]]

#: Vertical-acceleration rows of 5A-4-2/Tables 4-6 (strength), as functions of f_T.
#: Table 4, p. 195: HSM, HSA, FSM. Table 5, pp. 195-196: BSR, BSP.
#: Table 6, pp. 197-198: OST, OSA. Order of each tuple: (C_ZH, C_ZR, C_ZP).
STRENGTH_VERTICAL_LCF: dict[str, _Lcf] = {
    "HSM-1": lambda f: (0.5 * f - 0.15, 0.0, -0.7),
    "HSM-2": lambda f: (0.15 - 0.5 * f, 0.0, 0.7),
    "HSA-1": lambda f: (0.4 * f - 0.1, 0.0, -0.4 * f - 0.4),
    "HSA-2": lambda f: (0.1 - 0.4 * f, 0.0, 0.4 * f + 0.4),
    "FSM-1": lambda f: (0.0, 0.0, 0.15),
    "FSM-2": lambda f: (0.0, 0.0, -0.15),
    "BSR-1P": lambda f: (0.7 - 0.4 * f, 1.0, 0.0),
    "BSR-2P": lambda f: (0.4 * f - 0.7, -1.0, 0.0),
    "BSR-1S": lambda f: (0.7 - 0.4 * f, -1.0, 0.0),
    "BSR-2S": lambda f: (0.4 * f - 0.7, 1.0, 0.0),
    "BSP-1P": lambda f: (1.0, 0.3, 0.1 - 0.3 * f),
    "BSP-2P": lambda f: (-1.0, -0.3, 0.3 * f - 0.1),
    "BSP-1S": lambda f: (1.0, -0.3, 0.1 - 0.3 * f),
    "BSP-2S": lambda f: (-1.0, 0.3, 0.3 * f - 0.1),
    "OST-1P": lambda f: (0.2 * f - 0.05, 0.4 * f - 0.25, 0.7 - 0.3 * f),
    "OST-2P": lambda f: (0.05 - 0.2 * f, 0.25 - 0.4 * f, 0.3 * f - 0.7),
    "OST-1S": lambda f: (0.2 * f - 0.05, 0.25 - 0.4 * f, 0.7 - 0.3 * f),
    "OST-2S": lambda f: (0.05 - 0.2 * f, 0.4 * f - 0.25, 0.3 * f - 0.7),
    "OSA-1P": lambda f: (-0.2 * f, 0.3 - 0.2 * f, 1.0),
    "OSA-2P": lambda f: (0.2 * f, 0.2 * f - 0.3, -1.0),
    "OSA-1S": lambda f: (-0.2 * f, 0.2 * f - 0.3, 1.0),
    "OSA-2S": lambda f: (0.2 * f, 0.3 - 0.2 * f, -1.0),
}

#: Load cases by wave direction (5A-4-2/1.1.1, pp. 190-191).
HEAD_SEA = ("HSM-1", "HSM-2", "HSA-1", "HSA-2")
FOLLOWING_SEA = ("FSM-1", "FSM-2")
BEAM_SEA = ("BSR-1P", "BSR-2P", "BSR-1S", "BSR-2S", "BSP-1P", "BSP-2P", "BSP-1S", "BSP-2S")
OBLIQUE_SEA = ("OST-1P", "OST-2P", "OST-1S", "OST-2S", "OSA-1P", "OSA-2P", "OSA-1S", "OSA-2S")


def vertical_factors(case: str, f_t: float) -> VerticalFactors:
    """C_ZH, C_ZR and C_ZP of a strength load case at f_T."""
    if case not in STRENGTH_VERTICAL_LCF:
        raise ValueError(f"unknown load case {case!r}; choose one of {sorted(STRENGTH_VERTICAL_LCF)}")
    f_t = max(.5, _positive("f_t", f_t))
    return VerticalFactors(case, *STRENGTH_VERTICAL_LCF[case](f_t))


@dataclass(frozen=True)
class CsrVerticalAcceleration:
    """Vertical acceleration at a point for one dynamic load case, m/s2."""

    case: str
    factors: VerticalFactors
    heave_part: float  # C_ZH a_heave
    roll_part: float  # C_ZR a_roll y
    pitch_part: float  # -C_ZP a_pitch (x - 0.45 L)
    gravity: float = G_M_S2

    @property
    def a_z(self) -> float:
        """5A-4-3/3.2.4, positive in the sense of gravity (5A-4-6/1.3.1)."""
        return self.heave_part + self.roll_part + self.pitch_part

    @property
    def total(self) -> float:
        """g + a_Z: downward acceleration felt at the point."""
        return self.gravity + self.a_z

    @property
    def total_g(self) -> float:
        return self.total / G_M_S2


def vertical_acceleration(ship: CsrShip, x_m: float, y_port_m: float, case: str) -> CsrVerticalAcceleration:
    """a_Z = C_ZH a_heave + C_ZR a_roll y - C_ZP a_pitch (x - 0.45 L) (5A-4-3/3.2.4, p. 210).

    ``x_m`` is forward of the aft end of L; ``y_port_m`` is from the centreline,
    positive to port (5A-1-4/3.6.1). Strength load cases only.
    """
    for name, value in (("x_m", x_m), ("y_port_m", y_port_m)):
        if not isfinite(value):
            raise ValueError(f"{name} must be finite")
    m = motions(ship, "strength")
    f = vertical_factors(case, ship.f_t)
    return CsrVerticalAcceleration(
        case=case,
        factors=f,
        heave_part=f.c_zh * m.heave,
        roll_part=f.c_zr * m.roll_acc * y_port_m,
        pitch_part=-f.c_zp * m.pitch_acc * (x_m - 0.45 * ship.length_m),
    )


def vertical_acceleration_cases(ship: CsrShip, x_m: float, y_port_m: float,
                                cases: tuple[str, ...] | None = None) -> dict[str, CsrVerticalAcceleration]:
    """The strength load cases at one point (all 22 when ``cases`` is None)."""
    names = tuple(STRENGTH_VERTICAL_LCF) if cases is None else cases
    return {c: vertical_acceleration(ship, x_m, y_port_m, c) for c in names}
