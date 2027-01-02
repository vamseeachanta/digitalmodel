"""AISC 360-22 member strength of rolled, doubly symmetric W-shapes (#5945).

Chapters covered, for hot-rolled W-shapes in US customary units (kip, in, ksi):

* **Chapter E, compression.** Flexural buckling about each axis (Sec. E3,
  Eqs. E3-1 to E3-4) and torsional buckling of a doubly symmetric member
  (Sec. E4, Eq. E4-2). Members with a slender element in compression
  (Table B4.1a cases 1 and 5) need Sec. E7 and are refused.
* **Chapter F, strong-axis flexure.** Compact web with a compact flange
  (Sec. F2: yielding, Eq. F2-1, and lateral-torsional buckling, Eqs. F2-2 to
  F2-6) or with a noncompact flange (Sec. F3, Eq. F3-1). Slender flanges
  (Eq. F3-2) and noncompact or slender webs (Secs. F4 and F5) are refused.
* **Chapter F, weak-axis flexure.** Sec. F6, yielding (Eq. F6-1) and flange
  local buckling of a noncompact flange (Eq. F6-2). A slender flange is
  refused.
* **Chapter H, combined force.** Eqs. H1-1a and H1-1b.

Width-to-thickness limits are Table B4.1a (compression) and Table B4.1b
(flexure). For a rolled shape ``h`` is the clear web depth less the fillets,
taken here as ``d - 2 k_des``. Shear-centre constants follow the
specification: ``h_o = d - t_f``, ``r_ts**2 = sqrt(I_y C_w) / S_x``
(Eq. F2-7) and ``c = 1`` for a doubly symmetric I-shape (Eq. F2-8a).
Resistance factors are those of Secs. E1, F1 and H1: LRFD ``phi = 0.90``,
ASD ``Omega = 1.67`` for compression and flexure.

The section properties come from the caller (for example the AISC Shapes
Database); no shape table is embedded here. Clause and equation numbers are
the 2022 edition's. ``clauses_verified`` is False in every result because
the numbering is not confirmed against the licensed 2022 text in this
repository; the equations are the same as in the 2016 edition.

Comparator: closed-form hand checks and continuity at the limit-state
boundaries (``tests/structural/test_aisc_360_w_shape.py``). A comparison with
a published AISC Design Examples case is not established: the examples were
not reachable from the session that wrote this module.
"""

from __future__ import annotations

import math
from dataclasses import dataclass
from typing import Any

from digitalmodel.common import validate
from digitalmodel.common.limits import within_limit

EDITION = "AISC 360-22"
E_STEEL = 29_000.0  # ksi, Sec. B1 / user note on E
G_STEEL = 11_200.0  # ksi, shear modulus used in Chapter E
PHI = 0.90  # LRFD, Secs. E1, F1
OMEGA = 1.67  # ASD, Secs. E1, F1
METHODS = ("LRFD", "ASD")


@dataclass(frozen=True)
class WShape:
    """Rolled W-shape properties (in, in^2, in^3, in^4, in^6).

    ``Zy`` and ``Sy`` are optional; without them weak-axis flexure is not
    evaluated.
    """

    d: float
    bf: float
    tf: float
    tw: float
    k_des: float
    A: float
    Ix: float
    Iy: float
    Sx: float
    Zx: float
    J: float
    Cw: float
    Zy: float | None = None
    Sy: float | None = None

    def __post_init__(self) -> None:
        for name in ("d", "bf", "tf", "tw", "k_des", "A", "Ix", "Iy", "Sx",
                     "Zx", "J", "Cw"):  # fmt: skip
            validate.positive(name, getattr(self, name))
        for name in ("Zy", "Sy"):
            if getattr(self, name) is not None:
                validate.positive(name, getattr(self, name))
        if (self.Zy is None) != (self.Sy is None):
            raise ValueError("give both Zy and Sy, or neither")
        if 2 * self.k_des >= self.d:
            raise ValueError(f"2 k_des ({2 * self.k_des}) must be below d ({self.d})")
        if 2 * self.tf >= self.d:
            raise ValueError(f"2 tf ({2 * self.tf}) must be below d ({self.d})")

    @property
    def rx(self) -> float:
        return math.sqrt(self.Ix / self.A)

    @property
    def ry(self) -> float:
        return math.sqrt(self.Iy / self.A)

    @property
    def ho(self) -> float:
        """Distance between flange centroids, ``d - t_f``."""
        return self.d - self.tf

    @property
    def rts(self) -> float:
        """Effective radius of gyration, Eq. F2-7."""
        return math.sqrt(math.sqrt(self.Iy * self.Cw) / self.Sx)

    @property
    def flange_ratio(self) -> float:
        """``b / t = b_f / (2 t_f)``, Table B4.1 cases 1 and 10."""
        return self.bf / (2 * self.tf)

    @property
    def web_ratio(self) -> float:
        """``h / t_w`` with ``h = d - 2 k_des``, Table B4.1 cases 5 and 15."""
        return (self.d - 2 * self.k_des) / self.tw


def _factor(nominal: float, method: str) -> float:
    if method not in METHODS:
        raise ValueError(f"method must be one of {METHODS}, got {method!r}")
    return PHI * nominal if method == "LRFD" else nominal / OMEGA


def _material(Fy: float, E: float) -> tuple[float, float]:
    return validate.positive("Fy", Fy), validate.positive("E", E)


def compression_strength(
    shape: WShape,
    Fy: float,
    Lcx: float,
    Lcy: float,
    Lcz: float | None = None,
    *,
    E: float = E_STEEL,
    G: float = G_STEEL,
    method: str = "LRFD",
) -> dict[str, Any]:
    """Available axial compression strength, Secs. E3 and E4 (kip).

    ``Lcx`` and ``Lcy`` are the effective lengths for flexural buckling about
    the strong and weak axes (in). ``Lcz`` is the effective length for
    torsional buckling; it defaults to ``max(Lcx, Lcy)`` only when not given,
    and that default is stated in the result.
    """
    Fy, E = _material(Fy, E)
    G = validate.positive("G", G)
    Lcx = validate.positive("Lcx", Lcx)
    Lcy = validate.positive("Lcy", Lcy)
    assumed_lcz = Lcz is None
    Lcz = max(Lcx, Lcy) if assumed_lcz else validate.positive("Lcz", Lcz)

    root = math.sqrt(E / Fy)
    flange_limit = 0.56 * root  # Table B4.1a case 1
    web_limit = 1.49 * root  # Table B4.1a case 5
    if shape.flange_ratio > flange_limit or shape.web_ratio > web_limit:
        raise ValueError(
            "slender element in compression: b/t "
            f"{shape.flange_ratio:.3f} (limit {flange_limit:.3f}), h/tw "
            f"{shape.web_ratio:.3f} (limit {web_limit:.3f}); Sec. E7 is not "
            "implemented"
        )

    slenderness = {"x": Lcx / shape.rx, "y": Lcy / shape.ry}
    fe = {axis: math.pi**2 * E / lam**2 for axis, lam in slenderness.items()}
    # Eq. E4-2, doubly symmetric member twisting about the shear centre.
    fe["torsional"] = (math.pi**2 * E * shape.Cw / Lcz**2 + G * shape.J) / (
        shape.Ix + shape.Iy
    )
    mode = min(fe, key=fe.get)
    Fe = fe[mode]
    if Fy / Fe <= 2.25:
        Fcr = 0.658 ** (Fy / Fe) * Fy  # Eq. E3-2
        equation = "E3-2"
    else:
        Fcr = 0.877 * Fe  # Eq. E3-3
        equation = "E3-3"
    Pn = Fcr * shape.A  # Eq. E3-1 (E4-1)
    warnings = []
    if max(slenderness.values()) > 200:
        warnings.append(
            "Lc/r exceeds 200, above the limit the Sec. E2 user note recommends"
        )
    if assumed_lcz:
        warnings.append("Lcz not given; taken as max(Lcx, Lcy)")
    return {
        "Pn": Pn,
        "available": _factor(Pn, method),
        "method": method,
        "Fcr": Fcr,
        "Fe": Fe,
        "Fe_by_mode": fe,
        "governing_mode": "flexural_" + mode if mode != "torsional" else mode,
        "slenderness": slenderness,
        "equation": equation,
        "Lcz": Lcz,
        "reference": f"{EDITION} Secs. E3, E4; Table B4.1a",
        "clauses_verified": False,
        "warnings": warnings,
    }


def strong_axis_flexure(
    shape: WShape,
    Fy: float,
    Lb: float,
    Cb: float = 1.0,
    *,
    E: float = E_STEEL,
    method: str = "LRFD",
) -> dict[str, Any]:
    """Available strong-axis flexural strength, Secs. F2 and F3 (kip-in).

    ``Lb`` is the unbraced length for lateral-torsional buckling (in) and
    ``Cb`` the modification factor of Sec. F1, supplied by the caller
    (Eq. F1-1 or 1.0). ``Cb`` below 1.0 is refused.
    """
    Fy, E = _material(Fy, E)
    Lb = validate.non_negative("Lb", Lb)
    Cb = validate.positive("Cb", Cb)
    if Cb < 1.0:
        raise ValueError(f"Cb must be at least 1.0 (Sec. F1), got {Cb}")
    root = math.sqrt(E / Fy)
    web_p = 3.76 * root  # Table B4.1b case 15
    if shape.web_ratio > web_p:
        raise ValueError(
            f"web h/tw {shape.web_ratio:.3f} exceeds the compact limit "
            f"{web_p:.3f}; Secs. F4 and F5 are not implemented"
        )
    flange_p = 0.38 * root  # Table B4.1b case 10
    flange_r = 1.0 * root
    lam = shape.flange_ratio
    if lam > flange_r:
        raise ValueError(
            f"flange b/t {lam:.3f} is slender (limit {flange_r:.3f}); "
            "Eq. F3-2 is not implemented"
        )

    Mp = Fy * shape.Zx  # Eq. F2-1
    Sx, ho, rts = shape.Sx, shape.ho, shape.rts
    c = 1.0  # Eq. F2-8a
    Lp = 1.76 * shape.ry * root  # Eq. F2-5
    jc = shape.J * c / (Sx * ho)
    Lr = (
        1.95
        * rts
        * E
        / (0.7 * Fy)
        * math.sqrt(jc + math.sqrt(jc**2 + 6.76 * (0.7 * Fy / E) ** 2))
    )  # Eq. F2-6

    if Lb <= Lp:
        Mltb, ltb_eq = Mp, "F2-1 (Lb <= Lp)"
    elif Lb <= Lr:
        Mltb = Cb * (Mp - (Mp - 0.7 * Fy * Sx) * (Lb - Lp) / (Lr - Lp))  # F2-2
        Mltb, ltb_eq = min(Mltb, Mp), "F2-2"
    else:
        Fcr = (
            Cb
            * math.pi**2
            * E
            / (Lb / rts) ** 2
            * math.sqrt(1 + 0.078 * jc * (Lb / rts) ** 2)
        )  # Eq. F2-4
        Mltb, ltb_eq = min(Fcr * Sx, Mp), "F2-3"

    limit_states = {"lateral_torsional_buckling": Mltb}
    if lam <= flange_p:
        limit_states["yielding"] = Mp
        section = "F2"
        flange = "compact"
    else:
        # Eq. F3-1, flange local buckling of a noncompact flange.
        limit_states["flange_local_buckling"] = Mp - (Mp - 0.7 * Fy * Sx) * (
            lam - flange_p
        ) / (flange_r - flange_p)
        section = "F3"
        flange = "noncompact"
    governing = min(limit_states, key=limit_states.get)
    Mn = limit_states[governing]
    return {
        "Mn": Mn,
        "available": _factor(Mn, method),
        "method": method,
        "Mp": Mp,
        "Lp": Lp,
        "Lr": Lr,
        "rts": rts,
        "ho": ho,
        "limit_states": limit_states,
        "governing_limit_state": governing,
        "ltb_equation": ltb_eq,
        "flange": flange,
        "section": section,
        "reference": f"{EDITION} Sec. {section}; Table B4.1b",
        "clauses_verified": False,
        "warnings": [],
    }


def weak_axis_flexure(
    shape: WShape, Fy: float, *, E: float = E_STEEL, method: str = "LRFD"
) -> dict[str, Any]:
    """Available weak-axis flexural strength, Sec. F6 (kip-in)."""
    Fy, E = _material(Fy, E)
    if shape.Zy is None:
        raise ValueError("weak-axis flexure needs Zy and Sy")
    root = math.sqrt(E / Fy)
    flange_p, flange_r = 0.38 * root, 1.0 * root
    lam = shape.flange_ratio
    if lam > flange_r:
        raise ValueError(
            f"flange b/t {lam:.3f} is slender (limit {flange_r:.3f}); "
            "Eqs. F6-3 and F6-4 are not implemented"
        )
    Mp = min(Fy * shape.Zy, 1.6 * Fy * shape.Sy)  # Eq. F6-1
    limit_states = {"yielding": Mp}
    if lam > flange_p:
        limit_states["flange_local_buckling"] = Mp - (Mp - 0.7 * Fy * shape.Sy) * (
            lam - flange_p
        ) / (flange_r - flange_p)  # Eq. F6-2
    governing = min(limit_states, key=limit_states.get)
    Mn = limit_states[governing]
    return {
        "Mn": Mn,
        "available": _factor(Mn, method),
        "method": method,
        "limit_states": limit_states,
        "governing_limit_state": governing,
        "reference": f"{EDITION} Sec. F6; Table B4.1b",
        "clauses_verified": False,
        "warnings": [],
    }


# Distinguish an omitted weak-axis strength from an invalid supplied value.
_MISSING = object()


def combined_interaction(
    Pr: float,
    Pc: float,
    Mrx: float,
    Mcx: float,
    Mry: float = 0.0,
    Mcy: float | object = _MISSING,
) -> dict[str, Any]:
    """Unity check for combined compression and flexure, Eqs. H1-1a and H1-1b.

    Use finite real scalars in consistent units and one method (LRFD or ASD).
    Demands Pr, Mrx and Mry are nonnegative magnitudes. Available strengths
    Pc, Mcx and Mcy are positive. Omit Mcy only when Mry is zero.
    An axial ratio within 1e-9 relative of 0.2 takes H1-1a. The same
    interaction applies to submitted tension strengths under H1.2, with
    the caller responsible for the section reference.
    """
    Pr = validate.non_negative("Pr", Pr)
    Pc = validate.positive("Pc", Pc)
    Mrx = validate.non_negative("Mrx", Mrx)
    Mcx = validate.positive("Mcx", Mcx)
    Mry = validate.non_negative("Mry", Mry)
    moment = Mrx / Mcx
    if Mcy is not _MISSING:
        moment += Mry / validate.positive("Mcy", Mcy)
    elif Mry > 0:
        raise ValueError("Mry is non-zero, so Mcy is required")
    ratio = Pr / Pc
    if within_limit(0.2, ratio):
        value, equation = ratio + 8.0 / 9.0 * moment, "H1-1a"
    else:
        value, equation = ratio / 2.0 + moment, "H1-1b"
    return {
        "unity_check": validate.finite("H1 interaction", value),
        "passes": within_limit(value, 1.0),
        "equation": equation,
        "axial_ratio": ratio,
        "reference": f"{EDITION} Sec. H1.1",
        "clauses_verified": False,
    }
