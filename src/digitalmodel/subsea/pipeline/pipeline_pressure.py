"""Pipeline pressure containment checks — DNV-ST-F101 and API RP 1111 (WRK-355).

Implements core functions:
- Wall thickness sizing (minimum required wall thickness)
- System pressure test validation
- MAOP (Maximum Allowable Operating Pressure)
- DNV-ST-F101 burst resistance and pressure containment
- API RP 1111 external collapse and propagating buckle

Extended functions (imported for backward-compatibility):
- DNV-ST-F101 collapse, propagating buckle, combined loading: see pipeline_pressure_dnv
- API RP 1111 internal pressure, combined loading, workflow: see pipeline_pressure_workflow

All pressures in MPa; all dimensions in metres (SI throughout).
"""
from __future__ import annotations

import math
import sys
import warnings
from dataclasses import dataclass

import numpy as np

from digitalmodel.code_checks.dnv_os_f101 import PropagationValidityWarning
from digitalmodel.common.limits import within_limit
from digitalmodel.common.validate import finite, non_negative, positive
from digitalmodel.materials import smts_mpa, smys_mpa
from digitalmodel.common import validate as _v


# ---------------------------------------------------------------------------
# Design constants — DNV-OS-F101 (October 2013), the edition they were checked
# against (tests/subsea/pipeline/test_pipeline_pressure.py); DNV-ST-F101 (2021)
# was not checked (#1588).
# ---------------------------------------------------------------------------

#: Safety class resistance factors, pressure containment (DNV-OS-F101, October
#: 2013, Table 5-3)
GAMMA_SC: dict[str, float] = {
    "low": 1.046,
    "normal": 1.138,
    "high": 1.308,
}

#: Safety class resistance factors for the other limit states, the buckling row
#: ("Other") of DNV-OS-F101 (January 2000, amended October 2005) Table 5-5; the
#: October 2013 edition keeps the same row in Table 5-3. The propagating-buckle
#: check uses this row, not the pressure containment row ``GAMMA_SC`` (#5713).
GAMMA_SC_BUCKLING: dict[str, float] = {
    "low": 1.04,
    "normal": 1.14,
    "high": 1.26,
}

#: System pressure test factor alpha_spt for safety class low (DNV-OS-F101,
#: October 2013, Table 5-9). The local test pressure is at least this factor
#: times the local incidental pressure.
ALPHA_SPT_LOW: float = 1.03

#: System pressure test factor alpha_spt by safety class (DNV-OS-F101, October
#: 2013, Table 5-9): 1.03 for low, 1.05 for medium (``normal``) and high.
#: The values and the table number are assumed pending verification against
#: the licensed text.
ALPHA_SPT: dict[str, float] = {
    "low": ALPHA_SPT_LOW,
    "normal": 1.05,
    "high": 1.05,
}

#: Material resistance factor (DNV-ST-F101 Section 5.3)
GAMMA_M: float = 1.15

#: Incidental-to-design pressure ratio (DNV-ST-F101 Section 5.2)
GAMMA_INC: float = 1.1

#: Material strength / usage factor (DNV-ST-F101 Section 5.3)
ALPHA_U: float = 0.96

# ---------------------------------------------------------------------------
# Design constants — API RP 1111 (4th Edition)
# ---------------------------------------------------------------------------

#: Collapse design factor for external pressure (API RP 1111 Section 4.3.3)
DF_COLLAPSE: float = 0.7

_MANUFACTURING_FACTORS = {"seamless": 0.7, "erw": 0.7, "dsaw": 0.6}
_BENDING_FACTORS = {"installation": 3.33, "in-place": 2.00}

# DF_PROPAGATION (1.3, no source in API RP 1111 1999 or 2009) was removed in
# #5704: ``from ... import DF_PROPAGATION`` now raises ImportError. Use
# FP_ARRESTOR, a factor on p_p, not a divisor.

#: Propagating buckle design factor f_p, API RP 1111 (2009) 4.3.2.3.2, Eq. (18)
FP_ARRESTOR: float = 0.80

# ---------------------------------------------------------------------------
# Material constants
# ---------------------------------------------------------------------------

#: Steel Young's modulus [MPa]
_E_STEEL: float = 207000.0

#: Steel Poisson's ratio
_NU_STEEL: float = 0.3

#: Seawater density [kg/m3]
_RHO_SW: float = 1025.0

#: Gravitational acceleration [m/s2]
_G: float = 9.81

_VALID_SAFETY_CLASSES = frozenset(GAMMA_SC)


# ---------------------------------------------------------------------------
# Data structures
# ---------------------------------------------------------------------------

@dataclass
class PipeGeometry:
    """Pipe cross-section geometry.

    Args:
        OD:  Nominal outside diameter [m]. Must be > 0.
        WT:  Nominal wall thickness [m]. Must be > 0 and < OD/2.
    """

    OD: float
    WT: float

    def __post_init__(self) -> None:
        finite("OD", self.OD)
        finite("WT", self.WT)
        if self.OD <= 0.0:
            raise ValueError(f"OD must be > 0, got {self.OD}")
        if self.WT <= 0.0:
            raise ValueError(f"WT must be > 0, got {self.WT}")
        if self.WT >= self.OD / 2.0:
            raise ValueError(
                f"WT ({self.WT}) must be < OD/2 ({self.OD / 2.0:.6f})"
            )

    @property
    def D_over_t(self) -> float:
        """Outside diameter to wall-thickness ratio."""
        return self.OD / self.WT


@dataclass
class PipeMaterial:
    """Pipeline material properties.

    Args:
        name:  Material grade label (e.g. ``"X65"``).
        SMYS:  Specified Minimum Yield Strength [MPa]. Must be > 0.
        SMTS:  Specified Minimum Tensile Strength [MPa]. Must be >= SMYS.
    """

    name: str
    SMYS: float
    SMTS: float

    def __post_init__(self) -> None:
        finite("SMYS", self.SMYS)
        finite("SMTS", self.SMTS)
        if self.SMYS <= 0.0:
            raise ValueError(f"SMYS must be > 0, got {self.SMYS}")
        if self.SMTS < self.SMYS:
            raise ValueError(
                f"SMTS ({self.SMTS}) must be >= SMYS ({self.SMYS})"
            )


# ---------------------------------------------------------------------------
# Material library
# ---------------------------------------------------------------------------

#: Pipeline grades with canonical yield and PSL2 tensile strengths in MPa.
MATERIAL_LIBRARY: dict[str, PipeMaterial] = {
    name: PipeMaterial(name=name, SMYS=smys_mpa(name), SMTS=smts_mpa(name, psl="PSL2"))
    for name in ("X52", "X60", "X65", "X70")
}


# ---------------------------------------------------------------------------
# Internal helpers
# ---------------------------------------------------------------------------

def _validate_safety_class(safety_class: str) -> None:
    """Raise ValueError for unrecognised safety class strings."""
    if safety_class not in _VALID_SAFETY_CLASSES:
        raise ValueError(
            f"safety_class must be one of {sorted(_VALID_SAFETY_CLASSES)}, "
            f"got {safety_class!r}"
        )


def dnv_containment_resistance_factor(safety_class: str) -> float:
    """Resistance factor on p_b / gamma_m, with the system pressure test included.

    DNV-OS-F101 (October 2013) Sec. 5, Equation (5.6) limits the incidental
    pressure by the containment criterion and by the system pressure test. In
    safety class low the test governs (Table 5-3, note 2): the test pressure is
    ``ALPHA_SPT_LOW`` = 1.03 times the incidental pressure, so the effective
    factor is 1.046 x 1.03 = 1.07738. In the normal (medium) and high classes
    gamma_SC is larger than the test term and stays.

    Note 3 of the same table allows alpha_U = 1.00 for the test itself. That
    credit is not taken: note 2 states the 3 % as the minimum increase.

    Raises:
        ValueError: If safety_class is invalid.
    """
    _validate_safety_class(safety_class)
    factor = GAMMA_SC[safety_class]
    return factor * ALPHA_SPT_LOW if safety_class == "low" else factor


def _validate_sizing_allowances(
    t_corr: float, fab_tol_pct: float,
) -> tuple[float, float]:
    """Normalize sizing allowances and reject values that could credit steel."""
    corrosion_error = "t_corr (corrosion_allowance_m) must be finite and >= 0"
    tolerance_error = "fab_tol_pct must be finite and satisfy 0 <= fab_tol_pct < 100"
    try:
        # Configuration files also allow numeric strings. Bare float()
        # accepts booleans and can discard a NumPy scalar's imaginary part.
        t_corr = float(t_corr) if isinstance(t_corr, str) else _v.real("t_corr", t_corr)
    except (TypeError, ValueError, OverflowError) as exc:
        raise ValueError(corrosion_error) from exc
    if not math.isfinite(t_corr) or t_corr < 0.0:
        raise ValueError(corrosion_error)
    try:
        fab_tol_pct = (
            float(fab_tol_pct) if isinstance(fab_tol_pct, str)
            else _v.real("fab_tol_pct", fab_tol_pct)
        )
    except (TypeError, ValueError, OverflowError) as exc:
        raise ValueError(tolerance_error) from exc
    if not math.isfinite(fab_tol_pct) or not 0.0 <= fab_tol_pct < 100.0:
        raise ValueError(tolerance_error)
    return t_corr, fab_tol_pct


def _remaining_fraction(tol_pct: float) -> float:
    """Fraction of nominal wall left by a validated fabrication tolerance."""
    # Above 50%, subtraction is exact (Sterbenz). Dividing first loses
    # 21.875% of the remaining fraction at the last float below 100%.
    if tol_pct > 50.0:
        return (100.0 - tol_pct) / 100.0
    return 1.0 - tol_pct / 100.0


# ---------------------------------------------------------------------------
# DNV-ST-F101: wall thickness sizing
# ---------------------------------------------------------------------------

def dnv_wall_thickness(
    p_d: float,
    p_e: float,
    D: float,
    mat: PipeMaterial,
    safety_class: str = "normal",
    t_corr: float = 0.001,
    fab_tol_pct: float = 12.5,
) -> float:
    """Minimum required wall thickness per DNV-ST-F101 pressure containment limit state.

    Derived from the limit state check (DNV-ST-F101 Eq. 5.6)
    p_li - p_e <= p_b(t1) / (gamma_m * gamma_SC), with p_li = gamma_inc * p_d,
    gamma_SC from :func:`dnv_containment_resistance_factor` (which includes the
    system pressure test in class low), t1 = t * (1 - fab_tol_pct/100) - t_corr and the burst resistance of
    :func:`dnv_burst_resistance` (no temperature de-rating)::

        p_req  = max(gamma_inc * p_d - p_e, 0) * gamma_m * gamma_SC
        f_cb   = min(SMYS * alpha_U, SMTS * alpha_U / 1.15)
        t1     = p_req * D / (4 / sqrt(3) * f_cb + p_req)
        t_min  = (t1 + t_corr) / (1 - fab_tol_pct/100)

    ``t1`` inverts p_b = 2 t1 / (D - t1) * 2 / sqrt(3) * f_cb exactly.

    A higher safety class (larger gamma_SC) requires a thicker wall.

    Args:
        p_d:           Finite, nonnegative design pressure [MPa]. Zero is
                       allowed and returns the allowance-only wall.
        p_e:           Finite, nonnegative external (hydrostatic) pressure [MPa].
        D:             Finite, positive nominal outside diameter [m].
        mat:           Pipeline material.
        safety_class:  ``"low"``, ``"normal"``, or ``"high"``.
        t_corr:        Finite, nonnegative corrosion allowance [m]. Default 0.001 m.
        fab_tol_pct:   Finite negative fabrication tolerance magnitude [%],
                       in [0, 100). Default 12.5 %.

    Returns:
        Minimum nominal wall thickness t_min [m].

    Raises:
        ValueError: If safety_class or either sizing allowance is invalid; if
            p_d or p_e is not a finite nonnegative number or D is not a finite
            positive number; or if the required wall reaches D/2, is not
            finite, or underflows to zero for a positive demand, so that no
            representable hollow pipe of diameter D meets the criterion.
    """
    _validate_safety_class(safety_class)
    try:
        p_d = non_negative("p_d", p_d)
        p_e = non_negative("p_e", p_e)
        D = positive("D", D)
    except TypeError as exc:  # bool, None, str: same ValueError as the allowances
        raise ValueError(str(exc)) from exc
    t_corr, fab_tol_pct = _validate_sizing_allowances(t_corr, fab_tol_pct)
    gsc = dnv_containment_resistance_factor(safety_class)

    # Only the incidental internal pressure carries gamma_inc; p_e is credited once.
    p_req = max(p_d * GAMMA_INC - p_e, 0.0) * GAMMA_M * gsc
    f_cb = _characteristic_burst_strength(mat)
    # Invert p_b = 2 t1 / (D - t1) * 2 / sqrt(3) * f_cb for t1:
    # t1 = p_req D / (k + p_req), k = 4 / sqrt(3) f_cb. No ratio k / p_req is
    # formed: it overflows for a tiny p_req and gave a zero wall (#6260 read).
    # A p_req that overflowed to inf takes the limit t1 = D (inf/inf = NaN);
    # a product p_req D that overflows is scaled as D * (p_req / (k + p_req)).
    k = 4.0 / math.sqrt(3.0) * f_cb
    if p_req <= 0.0:
        t_bare = 0.0
    elif math.isinf(p_req):
        t_bare = D
    else:
        demand_x_d = p_req * D
        if math.isfinite(demand_x_d):
            t_bare = demand_x_d / (k + p_req)
        else:
            t_bare = D * (p_req / (k + p_req))
    # Invert t1 = t * (1 - fab_tol_pct/100) - t_corr (as in dnv_burst_resistance):
    # the mill tolerance applies to the whole nominal wall, corrosion allowance included.
    t_min = (t_bare + t_corr) / _remaining_fraction(fab_tol_pct)
    # The checking functions refuse t_nom >= D/2; no hollow pipe meets the criterion.
    # A nonfinite wall is refused too, never returned, and so is a positive
    # demand whose wall underflowed to zero.
    if (
        not math.isfinite(t_min)
        or 2.0 * t_min >= D
        or (p_req > 0.0 and t_min <= 0.0)
    ):
        raise ValueError(
            f"required wall t_min={t_min} is not finite, is zero for a positive "
            f"demand, or reaches D/2 ({D / 2.0}); "
            f"no pipe of this diameter meets the criterion (p_d={p_d}, p_e={p_e}, D={D}, "
            f"SMYS={mat.SMYS}, SMTS={mat.SMTS}, safety_class={safety_class!r}, "
            f"t_corr={t_corr}, fab_tol_pct={fab_tol_pct})"
        )
    return t_min


# ---------------------------------------------------------------------------
# DNV-ST-F101: burst resistance
# ---------------------------------------------------------------------------

def _characteristic_burst_strength(
    mat: PipeMaterial, temp_derating: float = 0.0,
) -> float:
    """f_cb = min(f_y, f_u / 1.15), f_y = (SMYS - f_temp) alpha_U, f_u = (SMTS - f_temp) alpha_U."""
    f_y = (float(mat.SMYS) - temp_derating) * ALPHA_U
    f_u = (float(mat.SMTS) - temp_derating) * ALPHA_U
    return min(f_y, f_u / 1.15)


# A remaining wall below this many times its first-order rounding bound is
# rounding noise, not steel. The bound (see _t1_rounding_bound) already takes
# a full eps per rounding, about twice the half-ulp worst case; 8 is a margin.
_CANCEL_ULPS = 8.0


def _representation_eps(value: object) -> float:
    """Relative rounding allowance for a validated operand, including subnormals."""
    dtype = getattr(value, "dtype", None)
    if isinstance(value, int) or (dtype is not None and dtype.kind in "iu"):
        return 0.0
    magnitude = abs(float(value))
    if not magnitude:
        return 0.0
    # Below the smallest normal value the spacing is constant. Relative
    # epsilon alone would understate the error of a small corrosion allowance.
    info = np.finfo(dtype if dtype is not None and dtype.kind == "f" else float)
    return max(sys.float_info.epsilon, float(info.eps), float(info.smallest_subnormal) / magnitude)


def _t1_rounding_bound(
    t_nom: float, tol_frac: float, t_corr: float,
    eps_t: float, eps_tol: float, eps_corr: float,
) -> float:
    """First-order bound on the error of t1 = t*(1 - tol/100) - t_corr in float64.

    Each operand's representation error is scaled by its own share of the
    subtraction, so an exact operand (an integer, or zero) adds nothing::

        a = tol/100        |da| <= a (eps_tol + eps)
        f = 1 - a          |df| <= |da| + eps f
        t f                |d|  <= t |df| + t f (eps_t + eps)
        t f - t_corr       |d|  += t_corr eps_corr  (the difference itself is
                                    exact near cancellation, Sterbenz)

    Above 50%, _remaining_fraction subtracts exactly before dividing.
    The same bound covers the input error a eps_tol and division error eps f.
    """
    eps = sys.float_info.epsilon
    f = 1.0 - tol_frac
    df = tol_frac * (eps_tol + eps) + eps * f
    return t_nom * df + t_nom * f * (eps_t + eps) + t_corr * eps_corr


def dnv_burst_resistance(
    D: float,
    t_nom: float,
    mat: PipeMaterial,
    t_fab_neg: float = 0.0,
    t_corr: float = 0.0,
    temp_derating: float = 0.0,
) -> float:
    """Pressure-containment burst resistance p_b(t1), DNV-ST-F101 Section 5.

    Same form as ``structural.analysis.wall_thickness`` (issue #4636 item 1)::

        f_y  = (SMYS - temp_derating) * alpha_U
        f_u  = (SMTS - temp_derating) * alpha_U
        f_cb = min(f_y, f_u / 1.15)
        t1   = t_nom * (1 - t_fab_neg/100) - t_corr
        p_b  = 2 * t1 / (D - t1) * f_cb * 2 / sqrt(3)

    The t1 form follows DNV-OS-F101 (2013) Sec.5 C401 Table 5-6, p.71,
    and Sec.13 D300 Eq. (13.1), p.209 (percentage tolerance on the nominal
    wall), checked for #4182; the DNV-ST-F101 edition is not held.

    Args:
        D:             Nominal outside diameter [m].
        t_nom:         Nominal wall thickness [m].
        mat:           Pipeline material.
        t_fab_neg:     Negative fabrication tolerance [% of t_nom]. Default 0.0.
        t_corr:        Corrosion/erosion allowance [m]. Default 0.0.
        temp_derating: Temperature de-rating applied to SMYS and SMTS [MPa]. Default 0.0.

    Returns:
        Burst resistance p_b [MPa].

    Raises:
        ValueError: If the remaining wall is consumed or within the rounding
            margin, or de-rating or arithmetic leaves no positive finite resistance.
    """
    D = positive("D", D)
    t_nom_f = positive("t_nom", t_nom)
    if 2.0 * t_nom_f >= D:
        raise ValueError(f"t_nom ({t_nom}) must be < D/2 ({D / 2.0})")
    temp_derating = non_negative("temp_derating", temp_derating)
    if temp_derating >= float(mat.SMYS):
        raise ValueError("temp_derating must be less than SMYS")
    raw_corr, raw_tol = t_corr, t_fab_neg
    t_corr, t_fab_neg = _validate_sizing_allowances(t_corr, t_fab_neg)
    f_cb = _characteristic_burst_strength(mat, temp_derating)
    t1 = t_nom_f * _remaining_fraction(t_fab_neg) - t_corr
    # Issue #6187: a consumed wall gave a negative p_b and MAOP. When the
    # subtraction nearly cancels, rounding can leave a remainder of a few ulps
    # (1.7e-18 m for 15.9 mm, 12.5 %, 13.9125 mm), so trust the sign above the
    # rounding bound of its operands. Exact zero allowances add no noise. With
    # no corrosion the true t1 = t*(1 - tol/100) is positive for any accepted
    # tol < 100, so its sign is certain and any positive t1 stands.
    t1_noise = 0.0
    if t_corr > 0.0:
        t1_noise = _CANCEL_ULPS * _t1_rounding_bound(
            t_nom_f, t_fab_neg / 100.0, t_corr, _representation_eps(t_nom),
            _representation_eps(raw_tol), _representation_eps(raw_corr),
        )
    if not t1 > t1_noise:
        raise ValueError(
            f"wall after deductions t1 = t_nom*(1 - t_fab_neg/100) - t_corr must be > 0, "
            f"got t1={t1}, rounding margin {t1_noise:.3g} m "
            f"(t_nom={t_nom}, t_fab_neg={t_fab_neg}, t_corr={t_corr})"
        )
    p_b = 2.0 * t1 / (D - t1) * f_cb * 2.0 / math.sqrt(3.0)
    return positive("burst resistance", p_b)


# ---------------------------------------------------------------------------
# DNV-ST-F101: pressure containment check
# ---------------------------------------------------------------------------

def dnv_pressure_containment_check(
    p_li: float,
    D: float,
    t_nom: float,
    mat: PipeMaterial,
    safety_class: str = "normal",
    p_e: float = 0.0,
    **kwargs: float,
) -> dict[str, object]:
    """Check the local incidental pressure against the containment limit.

    Condition (DNV-OS-F101, October 2013, Sec. 5 D201, Eq. 5.6, first term)::

        p_li - p_e <= p_b(t1) / (gamma_m * gamma_SC)

    The system pressure test term of Eq. 5.6 governs in safety class low and is
    included through :func:`dnv_containment_resistance_factor`. The mill test
    term is not evaluated.
    ``gamma_inc`` is not a resistance factor: the caller applies it to a
    design pressure to obtain ``p_li``.

    Args:
        p_li:          Local incidental pressure [MPa], finite and nonnegative.
        D:             Nominal outside diameter [m].
        t_nom:         Nominal wall thickness [m].
        mat:           Pipeline material.
        safety_class:  One of ``"low"``, ``"normal"``, ``"high"``.
        p_e:           External pressure credited against ``p_li`` [MPa],
                       finite and nonnegative. Default 0.0 gives no credit.
        **kwargs:      Forwarded to :func:`dnv_burst_resistance`
                       (``t_fab_neg``, ``t_corr``, ``temp_derating``).

    Returns:
        Dict with keys:
        - ``pass`` (bool): True when criterion is satisfied.
        - ``utilization`` (float): (p_li - p_e) / p_b_allowable, not below 0.
        - ``p_b`` (float): Burst resistance [MPa].
        - ``p_b_allowable`` (float): p_b / (gamma_m * gamma_SC) [MPa], the
          limit on the net incidental pressure. In class low gamma_SC is
          multiplied by 1.03 for the system pressure test.

    Raises:
        ValueError: If safety_class is invalid, or a pressure is negative or
            not finite.
    """
    _validate_safety_class(safety_class)
    if not math.isfinite(p_li) or p_li < 0.0:
        raise ValueError(f"p_li must be finite and nonnegative, got {p_li}")
    if not math.isfinite(p_e) or p_e < 0.0:
        raise ValueError(f"p_e must be finite and nonnegative, got {p_e}")

    p_b = dnv_burst_resistance(D=D, t_nom=t_nom, mat=mat, **kwargs)
    p_b_allowable = p_b / (GAMMA_M * dnv_containment_resistance_factor(safety_class))
    p_net = max(p_li - p_e, 0.0)
    utilization = p_net / p_b_allowable if p_b_allowable > 0.0 else float("inf")

    return {
        # A wall sized exactly to the limit must pass its own check.
        "pass": within_limit(utilization, 1.0),
        "utilization": utilization,
        "p_b": p_b,
        "p_b_allowable": p_b_allowable,
    }


# ---------------------------------------------------------------------------
# DNV-OS-F101 (October 2013) model: system pressure test
# ---------------------------------------------------------------------------

def dnv_system_pressure_test(
    p_d: float,
    factor: float | None = None,
    safety_class: str = "normal",
) -> float:
    """Minimum system pressure test, DNV-OS-F101 (October 2013) Sec. 5 B200.

    The local test pressure is p_lt = alpha_spt * p_li (Table 5-9), with the
    local incidental pressure p_li = gamma_inc * p_d (gamma_inc = 1.10,
    Table 3-1) at the reference height, so by default

        p_test = alpha_spt(safety_class) * gamma_inc * p_d

    alpha_spt is 1.03 for low and 1.05 for normal (medium) and high, so the
    normal-class test is 1.155 p_d (#5791; the earlier default was an
    unsourced 1.25 p_d). Elevation head between the reference height and the
    test point is not included.

    ASSUMED, pending verification against the licensed 2013 text: the
    requirement itself, alpha_spt, gamma_inc and their clause and table
    numbers; only the edition is confirmed. With these assumed factors the
    normal-class test pressure of 1.155 p_d is not an established DNV minimum.

    Args:
        p_d:          Design pressure [MPa]. Must be > 0.
        factor:       Optional caller-supplied test-to-design pressure ratio;
                      when given it replaces alpha_spt * gamma_inc.
        safety_class: "low", "normal" or "high" (ignored when ``factor`` is
                      given).

    Returns:
        Minimum required test pressure p_test [MPa].

    Raises:
        ValueError: If p_d or factor is not finite and positive, or the
            safety class is unknown.
    """
    if factor is None:
        if safety_class not in ALPHA_SPT:
            raise ValueError(
                f"safety_class must be one of {sorted(ALPHA_SPT)}, got {safety_class!r}"
            )
        factor = ALPHA_SPT[safety_class] * GAMMA_INC
    _v.positive("factor", factor)
    p_d = _v.positive("p_d", p_d)  # issue #6320: NaN and inf p_d gave NaN or inf
    return factor * p_d


# ---------------------------------------------------------------------------
# DNV-ST-F101: MAOP
# ---------------------------------------------------------------------------

def dnv_maop(
    D: float,
    t_nom: float,
    mat: PipeMaterial,
    safety_class: str = "normal",
    **kwargs: float,
) -> float:
    """Maximum Allowable Operating Pressure per DNV-ST-F101 Section 5.

    MAOP = p_b / (gamma_inc * gamma_m * gamma_sc), with gamma_sc multiplied by
    1.03 in safety class low, where the system pressure test governs
    (:func:`dnv_containment_resistance_factor`).

    Args:
        D:             Nominal outside diameter [m].
        t_nom:         Nominal wall thickness [m].
        mat:           Pipeline material.
        safety_class:  One of ``"low"``, ``"normal"``, ``"high"``.
        **kwargs:      Forwarded to :func:`dnv_burst_resistance`.

    Returns:
        MAOP [MPa].

    Raises:
        ValueError: If safety_class is invalid, or the wall t1 left after the
            deductions is consumed (see :func:`dnv_burst_resistance`).
    """
    _validate_safety_class(safety_class)
    gsc = dnv_containment_resistance_factor(safety_class)

    p_b = dnv_burst_resistance(D=D, t_nom=t_nom, mat=mat, **kwargs)
    return p_b / (GAMMA_INC * GAMMA_M * gsc)


# ---------------------------------------------------------------------------
# API RP 1111: hydrostatic water pressure
# ---------------------------------------------------------------------------

def api_water_pressure(
    depth: float,
    rho_sw: float = _RHO_SW,
    g: float = _G,
) -> float:
    """Hydrostatic pressure at a given water depth.

    p = rho_sw * g * depth / 1e6

    Args:
        depth:   Water depth [m], finite and nonnegative.
        rho_sw:  Seawater density [kg/m3]. Default 1025 kg/m3.
        g:       Gravitational acceleration [m/s2]. Default 9.81 m/s2.

    Returns:
        Hydrostatic pressure [MPa].
    """
    _v.positive("rho_sw", rho_sw)
    _v.positive("g", g)
    non_negative("depth", depth)
    return rho_sw * g * depth / 1.0e6


# ---------------------------------------------------------------------------
# API RP 1111: elastic collapse pressure
# ---------------------------------------------------------------------------

def api_elastic_collapse_pressure(
    D: float,
    t: float,
    E: float = _E_STEEL,
    nu: float = _NU_STEEL,
) -> float:
    """Elastic collapse pressure per Timoshenko ring formula.

    p_e = 2 * E * (t/D)^3 / (1 - nu^2)

    Used in API RP 1111 Section 4.3.3 interaction equation.

    Args:
        D:   Outside diameter [m].
        t:   Wall thickness [m].
        E:   Young's modulus [MPa]. Default 207000 MPa.
        nu:  Poisson's ratio. Default 0.3.

    Returns:
        Elastic collapse pressure p_e [MPa].
    """
    _v.positive("D", D)
    _v.positive("t", t)
    _v.positive("E", E)
    _v.in_range("nu", nu, -1.0, 0.5, low_inclusive=False)
    return 2.0 * E * (t / D) ** 3 / (1.0 - nu ** 2)


# ---------------------------------------------------------------------------
# API RP 1111: collapse pressure (interaction equation Eq. 4.3.3)
# ---------------------------------------------------------------------------

def _require_pipe_wall(D: float, t: float) -> None:
    """Require a finite positive D and t with t < D/2 (a hollow pipe).

    A wall of D/2 or more is a solid bar or no geometry at all; t/D then
    inflates the collapse and propagation pressures and turns a FAIL into a PASS.
    """
    _v.positive("D", D)
    _v.positive("t", t)
    if 2.0 * t >= D:
        raise ValueError(f"t must be less than D/2, got t={t}, D={D}")


def api_collapse_pressure(
    D: float,
    t: float,
    SMYS: float,
    E: float = _E_STEEL,
    nu: float = _NU_STEEL,
) -> float:
    """Characteristic collapse pressure per API RP 1111 4th Ed Eq. (10).

    Uses the "Shell" formula to interpolate between elastic and plastic collapse::

        p_c = (p_y * p_e) / sqrt(p_y^2 + p_e^2)

    where::
        p_y = 2 * SMYS * (t/D)
        p_e = 2 * E * (t/D)^3 / (1 - nu^2)

    Args:
        D:     Nominal outside diameter [m].
        t:     Nominal wall thickness [m].
        SMYS:  Specified Minimum Yield Strength [MPa].
        E:     Young's modulus [MPa]. Default 207000 MPa.
        nu:    Poisson's ratio. Default 0.3.

    Returns:
        Characteristic collapse pressure p_c [MPa].
    """
    _require_pipe_wall(D, t)
    _v.positive("SMYS", SMYS)
    _v.positive("E", E)
    _v.in_range("nu", nu, -1.0, 0.5, low_inclusive=False)
    p_y = 2.0 * SMYS * (t / D)
    p_e = api_elastic_collapse_pressure(D=D, t=t, E=E, nu=nu)
    return (p_y * p_e) / math.sqrt(p_y ** 2 + p_e ** 2)


# ---------------------------------------------------------------------------
# API RP 1111: external collapse check
# ---------------------------------------------------------------------------

def _api_factor(name: str, value: str, factors: dict[str, float]) -> float:
    if isinstance(value, str):
        key = value.strip().lower()
        if key in factors:
            return factors[key]
    raise ValueError(f"{name} must be one of {', '.join(factors)}, got {value!r}")


def api_external_collapse_check(
    depth: float,
    D: float,
    t: float,
    SMYS: float,
    ovality: float = 0.0,
    manufacturing: str = "seamless",
    rho_sw: float = _RHO_SW,
) -> dict[str, object]:
    """Check external hydrostatic pressure against API RP 1111 collapse limit.

    Criterion (Section 4.3.3.1)::

        p_water <= f_o * p_c * g(delta)

    Factors (f_o):
    - 0.7 for seamless or ERW.
    - 0.6 for DSAW (cold expanded).

    Args:
        depth:         Water depth [m].
        D:             Outside diameter [m].
        t:             Wall thickness [m].
        SMYS:          SMYS at temperature [MPa].
        ovality:       Pipe ovality delta. Default 0.0.
        manufacturing: "seamless", "ERW", or "DSAW". Default "seamless".
        rho_sw:        Seawater density [kg/m3]. Default 1025 kg/m3.

    Returns:
        Dict with keys: ``pass``, ``utilization``, ``p_water``, ``p_c``,
        ``p_allowable``.
    """
    _v.positive("D", D)
    _v.positive("t", t)
    _v.positive("SMYS", SMYS)
    _v.positive("rho_sw", rho_sw)
    f_o = _api_factor("manufacturing", manufacturing, _MANUFACTURING_FACTORS)
    g_delta = api_ovality_reduction_factor(ovality)

    p_water = api_water_pressure(depth=depth, rho_sw=rho_sw)
    p_c = api_collapse_pressure(D=D, t=t, SMYS=SMYS)
    p_allowable = f_o * p_c * g_delta
    utilization = p_water / p_allowable if p_allowable > 0.0 else float("inf")

    return {
        "pass": within_limit(utilization, 1.0),
        "utilization": utilization,
        "p_water": p_water,
        "p_c": p_c,
        "p_allowable": p_allowable,
    }


def api_ovality_reduction_factor(ovality: float) -> float:
    """Collapse reduction factor due to ovality per API RP 1111 Eq. (13).

    g(delta) = 1 / (1 + 20*delta)

    Args:
        ovality: Pipe ovality delta = (D_max - D_min) / (D_max + D_min), >= 0.

    Returns:
        Reduction factor g(delta), at most 1.

    Raises:
        ValueError: If ovality is negative or not finite; a negative value
            would raise the collapse resistance.
    """
    non_negative("ovality", ovality)
    return 1.0 / (1.0 + 20.0 * ovality)


# ---------------------------------------------------------------------------
# API RP 1111 (2009): Combined Bending and External Pressure (Section 4.3.2.2)
# ---------------------------------------------------------------------------

def _require_api_inputs(finite: dict[str, float], positive: dict[str, float]) -> None:
    """Refuse NaN everywhere, and zero or negative sizes and strengths.

    A NaN or negative diameter or wall makes ``epsilon_b`` or ``p_c`` not
    positive, and the bending or pressure term would then drop to zero.
    """
    for name, value in finite.items():
        if not math.isfinite(value):
            raise ValueError(f"{name} must be finite, got {value}")
    for name, value in positive.items():
        if not math.isfinite(value) or value <= 0.0:
            raise ValueError(f"{name} must be finite and > 0, got {value}")


#: Largest D/t for Equation (13), API RP 1111 (2009) Section 4.3.2.2.
API_EQ13_MAX_D_OVER_T: float = 50.0


def api_combined_loading_external_check(
    epsilon: float,
    p_e: float,
    p_i: float,
    D: float,
    t: float,
    SMYS: float,
    ovality: float = 0.0,
    condition: str = "installation",
    manufacturing: str = "seamless",
) -> dict[str, object]:
    """Bending with external pressure, API RP 1111 (2009) Section 4.3.2.2, Eq. (13).

    Interaction formula::

        (f_i * abs(epsilon) / epsilon_b) + ((p_e - p_i) / (f_o * p_c)) <= g(delta)

    where::
        epsilon_b = t / (2 * D)

    Factors (f_i), as used in the Annex D example of the 2009 edition:
    - 3.33 for installation.
    - 2.00 for in-place.

    Section 4.3.2.2 suggests 2.0 for both and leaves the choice to the designer.

    The collapse factor f_o is 0.7 (seamless, ERW) or 0.6 (DSAW), as printed in
    the 2009 edition. The May 2011 errata replaces it with f_o / g(delta), which
    lowers the pressure term. This check keeps the printed value, so its
    utilization is never below the errata value. D/t above 50
    (``API_EQ13_MAX_D_OVER_T``), the limit of Eq. (13), raises ValueError, as in
    ``api_rp_1111_installation.slay_bending_check``.

    Args:
        epsilon:       Signed bending strain. The check uses its magnitude.
        p_e:           External pressure [MPa].
        p_i:           Internal pressure [MPa].
        D:             Outside diameter [m].
        t:             Wall thickness [m].
        SMYS:          SMYS at temperature [MPa].
        ovality:       Pipe ovality. Default 0.0.
        condition:     "installation" or "in-place".
        manufacturing: "seamless", "ERW" or "DSAW".

    Returns:
        Dict with keys: ``pass``, ``utilization``, ``epsilon_b``, ``p_c``.
    """
    _v.non_negative("p_i", p_i)
    _require_api_inputs(
        {"epsilon": epsilon, "p_e": p_e, "p_i": p_i, "ovality": ovality},
        {"D": D, "t": t, "SMYS": SMYS},
    )
    if t >= D / 2.0:
        raise ValueError(f"t must be less than D/2, got t={t}, D={D}")
    if D / t > API_EQ13_MAX_D_OVER_T * (1.0 + 1e-9):
        raise ValueError(
            f"D/t must not exceed {API_EQ13_MAX_D_OVER_T:g}, the limit of Equation (13); "
            f"got D/t={D / t:g}"
        )
    f_i = _api_factor("condition", condition, _BENDING_FACTORS)
    f_o = _api_factor("manufacturing", manufacturing, _MANUFACTURING_FACTORS)
    g_delta = api_ovality_reduction_factor(ovality)

    epsilon_b = t / (2.0 * D)
    p_c = api_collapse_pressure(D=D, t=t, SMYS=SMYS)

    for name, value in (("epsilon", epsilon), ("p_e", p_e), ("p_i", p_i)):
        finite(name, value)
    p_net = max(0.0, p_e - p_i)

    bending_term = (f_i * abs(epsilon) / epsilon_b) if epsilon_b > 0.0 else 0.0
    pressure_term = (p_net / (f_o * p_c)) if p_c > 0.0 else 0.0

    utilization = (bending_term + pressure_term) / g_delta if g_delta > 0.0 else float("inf")

    return {
        "pass": within_limit(utilization, 1.0),
        "utilization": utilization,
        "epsilon_b": epsilon_b,
        "p_c": p_c,
    }


# ---------------------------------------------------------------------------
# API RP 1111: Combined Bending, Tension, and Internal Pressure (Section 4.3.1.2)
# ---------------------------------------------------------------------------

def _require_net_internal_pressure(p_i: float, p_e: float) -> None:
    if not p_i >= p_e:
        raise ValueError(
            f"p_i must be at least p_e, got p_i={p_i!r} and p_e={p_e!r}: "
            "net external pressure needs a collapse check, not a burst ratio"
        )


def api_combined_loading_internal_check(
    p_i: float,
    p_e: float,
    T_e: float,
    M: float,
    D: float,
    t: float,
    mat: PipeMaterial,
    phi: float = 0.9,
) -> dict[str, object]:
    """Pressure and tension per API RP 1111 (2009) Section 4.3.1.2, Eq. (8).

    Equation (8) has the pressure and effective tension terms only. The moment
    term is an addition made here and is not part of the standard: with ``M=0``
    the check is exactly Equation (8).

    Interaction used here::

        sqrt( ((p_i - p_e) / p_b)^2 + (T_e / T_y)^2 + (M / M_p)^2 ) <= phi

    Reference quantities::
        T_y = SMYS * pi * (D - t) * t
        M_p = SMYS * (D - t)^2 * t

    Args:
        p_i:    Internal pressure [MPa].
        p_e:    External pressure [MPa].
        T_e:    Effective tension [N].
        M:      Bending moment [N·m]. Not in Equation (8); 0 gives the code check.
        D:      Outside diameter [m].
        t:      Wall thickness [m].
        mat:    Pipeline material (SMYS/SMTS).
        phi:    Limit on the root. Equation (8) gives 0.90 for operational
                loads (default) and 0.96 for extreme and hydrotest loads.

    Returns:
        Dict with keys: ``pass``, ``utilization``, ``p_b``, ``T_y``, ``M_p``.

    Raises:
        ValueError: If ``p_i`` is below ``p_e`` or ``T_e`` or ``M`` is not finite.
    """
    _v.positive("D", D)
    _v.positive("t", t)
    _v.non_negative("p_e", p_e)
    _require_net_internal_pressure(p_i, p_e)
    _v.finite("T_e", T_e)  # issue #6188: NaN tension gave a NaN utilisation
    _v.finite("M", M)
    smys_pa = mat.SMYS * 1.0e6
    T_y = smys_pa * math.pi * (D - t) * t
    M_p = smys_pa * (D - t) ** 2 * t

    # The workflow also imports this module. Resolve the helper at call time.
    from digitalmodel.subsea.pipeline.pipeline_pressure_workflow import api_burst_pressure

    p_b = api_burst_pressure(D, t, mat)

    p_term = ((p_i - p_e) / p_b) ** 2 if p_b > 0.0 else 0.0
    t_term = (abs(T_e) / T_y) ** 2 if T_y > 0.0 else 0.0
    m_term = (abs(M) / M_p) ** 2 if M_p > 0.0 else 0.0

    utilization = math.sqrt(p_term + t_term + m_term) / phi if phi > 0.0 else float("inf")

    return {
        "pass": within_limit(utilization, 1.0),
        "utilization": utilization,
        "p_b": p_b,
        "T_y": T_y,
        "M_p": M_p,
    }


# ---------------------------------------------------------------------------
# API RP 1111: propagating buckle pressure
# ---------------------------------------------------------------------------

def api_propagating_buckle_pressure(
    D: float,
    t: float,
    SMYS: float,
) -> float:
    """Buckle propagation pressure per API RP 1111 (2009) Sec. 4.3.2.3.2, Equation (18).

    p_p = 24 * SMYS * (t/D)^2.4

    Validity (issue #6357): a propagating buckle cannot need more pressure
    than collapse (DNV-OS-F101 2005 Sec. 5 D510 and 2013 Sec. 5 D500 state
    p_c > p_init > p_pr). Below D/t 5.90 to 5.92 (SMYS 245 to 555 MPa) this
    formula exceeds :func:`api_collapse_pressure` of the same pipe. The value
    is still returned; :func:`api_propagating_buckle_above_collapse` tests it
    and a ``PropagationValidityWarning`` is issued. A D/t range stated by API
    RP 1111 is not established; its text was not available.

    Args:
        D:     Outside diameter [m].
        t:     Wall thickness [m].
        SMYS:  Specified Minimum Yield Strength [MPa].

    Returns:
        Propagating buckle pressure p_p [MPa].
    """
    _require_pipe_wall(D, t)
    _v.positive("SMYS", SMYS)
    p_p = 24.0 * SMYS * (t / D) ** 2.4
    p_c = api_collapse_pressure(D=D, t=t, SMYS=SMYS)
    if p_p >= p_c:
        _warn_api_above_collapse(D, t, p_p, p_c)
    return p_p


def _warn_api_above_collapse(D: float, t: float, p_p: float, p_c: float) -> None:
    warnings.warn(
        f"API RP 1111 p_p = {p_p:.6g} MPa >= p_c = {p_c:.6g} MPa at D/t = {D / t:.4g} "
        f"(E {_E_STEEL:g} MPa, nu {_NU_STEEL:g}); p_c > p_p is required, the "
        "propagation pressure is extrapolated (issue #6357)",
        PropagationValidityWarning,
        stacklevel=3,
    )


def api_propagating_buckle_above_collapse(
    D: float,
    t: float,
    SMYS: float,
    E: float = _E_STEEL,
    nu: float = _NU_STEEL,
) -> bool:
    """True when the API RP 1111 p_p is at or above ``api_collapse_pressure``.

    p_c > p_pr is required (DNV-OS-F101 2005 Sec. 5 D510; 2013 Sec. 5 D500
    Guidance note 1). True means p_p is extrapolated beyond a physical bound
    (issue #6357); for steel this holds below D/t of about 5.9.
    """
    _require_pipe_wall(D, t)
    _v.positive("SMYS", SMYS)
    p_p = 24.0 * SMYS * (t / D) ** 2.4
    return p_p >= api_collapse_pressure(D=D, t=t, SMYS=SMYS, E=E, nu=nu)


def api_transition_water_depth(
    D: float,
    t: float,
    SMYS: float,
    rho_sw: float = _RHO_SW,
    g: float = _G,
) -> float:
    """Water depth at which hydrostatic pressure equals the unfactored p_p.

    This is not the depth limit for buckle arrestors. Use :func:`api_arrestor_limit`.

    Args:
        D:       Outside diameter [m].
        t:       Wall thickness [m].
        SMYS:    SMYS at temperature [MPa].
        rho_sw:  Seawater density [kg/m3]. Default 1025 kg/m3.
        g:       Gravitational acceleration [m/s2]. Default 9.81 m/s2.

    Returns:
        Transition water depth [m].
    """
    _v.positive("SMYS", SMYS)
    _v.positive("rho_sw", rho_sw)
    _v.positive("g", g)
    p_p = api_propagating_buckle_pressure(D=D, t=t, SMYS=SMYS)
    return p_p * 1.0e6 / (rho_sw * g)


def api_arrestor_limit(
    D: float,
    t: float,
    SMYS: float,
    rho_sw: float = _RHO_SW,
    g: float = _G,
) -> dict[str, float]:
    """Net external pressure from which buckle arrestors come into question.

    API RP 1111 (2009) Section 4.3.2.3.2, Equation (18): arrestors may be used
    where ``p_o - p_i >= f_p p_p`` with ``f_p`` = 0.80.

    Args:
        D:       Outside diameter [m].
        t:       Wall thickness [m].
        SMYS:    Specified minimum yield strength [MPa].
        rho_sw:  Seawater density [kg/m3]. Default 1025 kg/m3.
        g:       Gravitational acceleration [m/s2]. Default 9.81 m/s2.

    Returns:
        Dict with ``design_factor`` f_p, ``pressure`` f_p p_p [MPa] and
        ``water_depth`` [m], the depth at which an empty pipe reaches it.

    The helper takes no pressure. To test a case, compare the net pressure
    ``p_o - p_i`` [MPa] with ``pressure``: the condition is met (arrestors come
    into question) when ``p_o - p_i >= pressure``, equality included. Positive
    internal pressure delays the trigger; contents alone do not establish p_i.
    """
    _v.positive("D", D)
    _v.positive("t", t)
    _v.positive("SMYS", SMYS)
    _v.positive("rho_sw", rho_sw)
    _v.positive("g", g)
    pressure = FP_ARRESTOR * api_propagating_buckle_pressure(D=D, t=t, SMYS=SMYS)
    return {
        "design_factor": FP_ARRESTOR,
        "pressure": pressure,
        "water_depth": pressure * 1.0e6 / (rho_sw * g),
    }


# ---------------------------------------------------------------------------
# API RP 1111: propagating buckle check
# ---------------------------------------------------------------------------

def api_propagating_buckle_check(
    depth: float,
    D: float,
    t: float,
    SMYS: float,
    rho_sw: float = _RHO_SW,
) -> dict[str, object]:
    """Check external pressure against propagating buckle initiation pressure.

    Criterion used here::

        p_water < f_p * p_p,  f_p = FP_ARRESTOR = 0.80

    API RP 1111 (2009) 4.3.2.3.2, Eq. (18) and the 3rd edition (1999) Eq. (9)
    both state the arrestor condition as ``p_o - p_i >= f_p p_p``, equality
    included. The check therefore passes only strictly below the limit; a
    utilisation within 1e-9 relative of 1.0 (``common.limits.within_limit``)
    counts as at the limit and fails. Before #5704 the check divided p_p by
    1.3, a divisor with no source in either edition.

    Internal pressure is taken as zero (empty pipe, as during installation),
    so p_o - p_i = p_water. For a pipe with a known internal pressure, form
    the net pressure ``p_o - p_i`` [MPa] yourself and compare it with
    ``api_arrestor_limit(D, t, SMYS)["pressure"]`` [MPa]; that helper takes
    no pressure argument. Positive internal pressure delays the trigger to a
    greater depth. Contents alone do not establish p_i: use a pressure that is
    actually maintained, or take p_i = 0.

    ``arrestors_required`` is this module's decision rule, not a requirement
    of the standard: the 2009 clause permits arrestors ("may be used") once
    the condition is met. True means the pipe is flagged for an arrestor
    assessment: arrestor spacing, or a heavier wall that clears the limit.

    Args:
        depth:   Water depth [m].
        D:       Outside diameter [m].
        t:       Wall thickness [m].
        SMYS:    SMYS at temperature [MPa].
        rho_sw:  Seawater density [kg/m3]. Default 1025 kg/m3.

    Returns:
        Dict with keys:
        - ``pass`` (bool): True when criterion is satisfied.
        - ``utilization`` (float): p_water / p_p_allowable.
        - ``p_water`` (float): Hydrostatic pressure at depth [MPa].
        - ``p_p`` (float): Propagating buckle pressure [MPa].
        - ``p_p_allowable`` (float): FP_ARRESTOR * p_p [MPa].
        - ``arrestors_required`` (bool): True when the check fails, that is
          when p_water >= f_p p_p; the pipe is flagged for arrestor assessment.
        - ``p_c`` (float): ``api_collapse_pressure`` of the same pipe [MPa].
        - ``p_p_above_collapse`` (bool): True when p_p >= p_c, so p_p and the
          verdict rest on an extrapolated formula (issue #6357).
        - ``validity`` (str): ``"in_range"``, or the reason p_p is flagged.
    """
    _require_api_inputs({}, {"D": D, "t": t, "SMYS": SMYS, "rho_sw": rho_sw})
    # api_water_pressure returns 0 for a depth <= 0, which would pass any pipe.
    if not math.isfinite(depth) or depth < 0.0:
        raise ValueError(f"depth must be finite and >= 0 m, got {depth}")
    p_water = api_water_pressure(depth=depth, rho_sw=rho_sw)
    p_p = api_propagating_buckle_pressure(D=D, t=t, SMYS=SMYS)
    p_p_allowable = FP_ARRESTOR * p_p
    utilization = p_water / p_p_allowable if p_p_allowable > 0.0 else float("inf")
    # Strictly below: Eq. (18) includes equality in the arrestor condition.
    check_passes = not within_limit(1.0, utilization)
    p_c = api_collapse_pressure(D=D, t=t, SMYS=SMYS)
    above_collapse = p_p >= p_c

    return {
        "pass": check_passes,
        "utilization": utilization,
        "p_water": p_water,
        "p_p": p_p,
        "p_p_allowable": p_p_allowable,
        "arrestors_required": not check_passes,
        "p_c": p_c,
        "p_p_above_collapse": above_collapse,
        "validity": (
            f"p_p = {p_p:.6g} MPa >= p_c = {p_c:.6g} MPa at D/t = {D / t:.4g} "
            "(p_c > p_p required); p_p extrapolated"
            if above_collapse
            else "in_range"
        ),
    }


def api_propagation_required_wall(
    depth: float,
    D: float,
    SMYS: float,
    t_corr: float = 0.0,
    rho_sw: float = _RHO_SW,
) -> dict[str, object]:
    """Limit wall of :func:`api_propagating_buckle_check` (website #1007).

    Solves ``p_water = f_p p_p`` with ``p_p = 24 SMYS (t/D)^2.4`` (API RP 1111
    2009, 4.3.2.3.2, Eq. (18); ``f_p = FP_ARRESTOR = 0.80``)::

        t_limit = D (p_water / (f_p 24 SMYS))^(1 / 2.4)

    The check passes only for a wall strictly above ``t_limit``: Eq. (18)
    includes equality in the arrestor condition, so the limit wall itself
    fails. The nominal limit adds the corrosion allowance; no rounding to a
    listed wall is done. Internal pressure is zero (empty pipe), as in the
    check. The collapse flag of the check at ``t_limit`` (issue #6357) is
    carried, and a ``PropagationValidityWarning`` is issued when it is set.

    Args:
        depth:  Water depth [m], finite and positive (no pressure, no wall).
        D:      Outside diameter [m].
        SMYS:   SMYS at temperature [MPa].
        t_corr: Corrosion allowance [m], finite and nonnegative. Default 0.
        rho_sw: Seawater density [kg/m3]. Default 1025 kg/m3.

    Returns:
        Dict with ``t_limit``, ``nominal_wall_limit``, ``t_corr``,
        ``D_over_t``, ``p_water``, ``p_p``, ``p_p_allowable``, ``p_c``,
        ``p_p_above_collapse`` and ``validity`` at ``t_limit``.

    Raises:
        ValueError: depth is not positive, an input is out of its domain, or
            the limit wall reaches D/2.
    """
    depth = _v.positive("depth", depth)
    D = _v.positive("D", D)
    SMYS = _v.positive("SMYS", SMYS)
    t_corr = _v.non_negative("t_corr", t_corr)
    p_water = api_water_pressure(depth=depth, rho_sw=rho_sw)
    t_limit = D * (p_water / (FP_ARRESTOR * 24.0 * SMYS)) ** (1.0 / 2.4)
    if not t_limit < D / 2.0:
        raise ValueError(
            f"the propagation limit wall {t_limit:.6g} m reaches D/2 "
            f"({D / 2.0:.6g} m) at depth {depth:g} m"
        )
    p_p = api_propagating_buckle_pressure(D=D, t=t_limit, SMYS=SMYS)
    p_c = api_collapse_pressure(D=D, t=t_limit, SMYS=SMYS)
    above_collapse = p_p >= p_c
    return {
        "t_limit": t_limit,
        "nominal_wall_limit": t_limit + t_corr,
        "t_corr": t_corr,
        "D_over_t": D / t_limit,
        "p_water": p_water,
        "p_p": p_p,
        "p_p_allowable": FP_ARRESTOR * p_p,
        "p_c": p_c,
        "p_p_above_collapse": above_collapse,
        "validity": (
            f"p_p = {p_p:.6g} MPa >= p_c = {p_c:.6g} MPa at D/t = {D / t_limit:.4g} "
            "(p_c > p_p required); p_p extrapolated"
            if above_collapse
            else "in_range"
        ),
    }


# ---------------------------------------------------------------------------
# Extended checks — re-exported for backward compatibility
# ---------------------------------------------------------------------------
# DNV collapse (the DNV-OS-F101 (2013) model of pipeline_pressure_dnv; DNV-ST-F101
# qualification not established) / propagating buckle / combined loading, and
# the API RP 1111 internal pressure / combined loading + config workflow.
# pipeline_pressure_dnv and pipeline_pressure_workflow both import this module,
# so their names are resolved on first access (PEP 562) instead of at import
# time; an eager import here made ``import pipeline_pressure_workflow`` (#5044)
# and ``import pipeline_pressure_dnv`` (#5797) fail in a fresh interpreter.
_DNV_NAMES = frozenset({
    "dnv_collapse_pressure",
    "dnv_external_collapse_check",
    "dnv_propagating_buckle_pressure",
    "dnv_propagating_buckle_check",
    "dnv_combined_loading_check",
})

_WORKFLOW_NAMES = frozenset({
    "DF_BURST",
    "api_burst_pressure",
    "api_internal_pressure_check",
    "api_combined_loading_check",
    "WallThicknessSizingWorkflow",
    "run_sizing_from_yaml",
})

from typing import TYPE_CHECKING  # noqa: E402

if TYPE_CHECKING:  # names for linters and type checkers; resolved lazily below
    from digitalmodel.subsea.pipeline.pipeline_pressure_dnv import (
        dnv_collapse_pressure,
        dnv_combined_loading_check,
        dnv_external_collapse_check,
        dnv_propagating_buckle_check,
        dnv_propagating_buckle_pressure,
    )
    from digitalmodel.subsea.pipeline.pipeline_pressure_workflow import (
        DF_BURST,
        WallThicknessSizingWorkflow,
        api_burst_pressure,
        api_combined_loading_check,
        api_internal_pressure_check,
        run_sizing_from_yaml,
    )


def __getattr__(name: str):
    if name in _DNV_NAMES:
        from digitalmodel.subsea.pipeline import pipeline_pressure_dnv

        value = getattr(pipeline_pressure_dnv, name)
        globals()[name] = value
        return value
    if name in _WORKFLOW_NAMES:
        from digitalmodel.subsea.pipeline import pipeline_pressure_workflow

        value = getattr(pipeline_pressure_workflow, name)
        globals()[name] = value
        return value
    raise AttributeError(f"module {__name__!r} has no attribute {name!r}")

__all__ = [
    # Constants
    "GAMMA_SC", "GAMMA_SC_BUCKLING", "GAMMA_M", "GAMMA_INC", "ALPHA_U", "ALPHA_SPT_LOW", "ALPHA_SPT",
    "DF_COLLAPSE", "FP_ARRESTOR", "DF_BURST",
    # Data classes
    "PipeGeometry", "PipeMaterial",
    # Material library
    "MATERIAL_LIBRARY",
    # DNV-ST-F101
    "dnv_wall_thickness", "dnv_burst_resistance",
    "dnv_pressure_containment_check", "dnv_system_pressure_test", "dnv_maop",
    "dnv_containment_resistance_factor",
    "dnv_collapse_pressure", "dnv_external_collapse_check",
    "dnv_propagating_buckle_pressure", "dnv_propagating_buckle_check",
    "dnv_combined_loading_check",
    # API RP 1111
    "api_water_pressure", "api_elastic_collapse_pressure",
    "api_collapse_pressure", "api_external_collapse_check",
    "api_ovality_reduction_factor",
    "api_propagating_buckle_pressure", "api_propagating_buckle_check",
    "api_propagating_buckle_above_collapse",
    "api_transition_water_depth", "api_arrestor_limit",
    "api_burst_pressure", "api_internal_pressure_check",
    "api_combined_loading_check",
    "api_combined_loading_external_check",
    "api_combined_loading_internal_check",
    # Workflow
    "WallThicknessSizingWorkflow", "run_sizing_from_yaml",
]
