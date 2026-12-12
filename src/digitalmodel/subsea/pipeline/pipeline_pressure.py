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
from dataclasses import dataclass

from digitalmodel.code_checks.dnv_os_f101 import pressure_containment_resistance
from digitalmodel.materials import legacy_pipeline_material_library_mpa


# ---------------------------------------------------------------------------
# Design constants — DNV-ST-F101 (2021)
# ---------------------------------------------------------------------------

#: Pressure containment factors (DNV-ST-F101 Table 5-2, normal = medium)
GAMMA_SC: dict[str, float] = {
    "low": 1.046,
    "normal": 1.138,
    "high": 1.308,
}

#: Material resistance factor (DNV-ST-F101 Section 5.3)
GAMMA_M: float = 1.15

#: Incidental-to-design pressure ratio (DNV-ST-F101 Table 3-1)
GAMMA_INC: float = 1.1

#: Material strength factor without supplementary requirement U (Table 5-3)
ALPHA_U: float = 0.96

# ---------------------------------------------------------------------------
# Design constants — API RP 1111 (4th Edition)
# ---------------------------------------------------------------------------

#: Collapse design factor for external pressure (API RP 1111 Section 4.3.3)
DF_COLLAPSE: float = 0.7

#: Safety factor against propagating buckle initiation (API RP 1111 Section 4.3.2)
DF_PROPAGATION: float = 1.3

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
        if self.SMYS <= 0.0:
            raise ValueError(f"SMYS must be > 0, got {self.SMYS}")
        if self.SMTS < self.SMYS:
            raise ValueError(
                f"SMTS ({self.SMTS}) must be >= SMYS ({self.SMYS})"
            )


# ---------------------------------------------------------------------------
# Material library
# ---------------------------------------------------------------------------

#: Standard pipeline material grades: name -> PipeMaterial.
#: Sourced from the canonical grade matrix (issue #1089). Strengths are the
#: legacy snapshot (X52 358, X60 413, X70 482 vs canonical ISO 360/415/485);
#: preserved verbatim pending the convergence sign-off in
#: docs/domains/grade-table-migration-2026-06-28.md.
MATERIAL_LIBRARY: dict[str, PipeMaterial] = {
    name: PipeMaterial(name=name, SMYS=v["smys"], SMTS=v["smts"])
    for name, v in legacy_pipeline_material_library_mpa().items()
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


def _nonnegative(value: float, name: str) -> float:
    """Accept numeric configuration strings, but never YAML booleans."""
    error = f"{name} must be finite and >= 0"
    if isinstance(value, bool):
        raise ValueError(error)
    try:
        value = float(value)
    except (TypeError, ValueError, OverflowError) as exc:
        raise ValueError(error) from exc
    if not math.isfinite(value) or value < 0:
        raise ValueError(error)
    return value


def _validate_sizing_allowances(
    t_corr: float, fab_tol_pct: float,
) -> tuple[float, float]:
    """Normalize sizing allowances and reject values that could credit steel."""
    t_corr = _nonnegative(t_corr, "t_corr (corrosion_allowance_m)")
    fab_tol_pct = _nonnegative(fab_tol_pct, "fab_tol_pct (t_fab_neg)")
    if fab_tol_pct >= 100.0:
        raise ValueError("fab_tol_pct (t_fab_neg) must be < 100")
    return t_corr, fab_tol_pct


def _burst_coefficient(mat: PipeMaterial, temp_derating: float = 0.0) -> float:
    """Coefficient of t1/(D-t1) in DNV-ST-F101 (2021) Eq. 5.9 [MPa]."""
    temp_derating = _nonnegative(temp_derating, "temp_derating")
    if not temp_derating < mat.SMYS <= mat.SMTS < math.inf:
        raise ValueError("Burst requires finite strengths and positive derated yield")
    # Evaluate the shared F101 expression at unit ratio t1/(D-t1) = 1.
    return pressure_containment_resistance(
        diameter=2.0, t=1.0, f_y=(mat.SMYS - temp_derating) * ALPHA_U,
        f_u=(mat.SMTS - temp_derating) * ALPHA_U,
    )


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

    Derived from the burst term of DNV-ST-F101 (2021) Eq. 5.7:
    p_li - p_e <= p_b(t1) / (gamma_m * gamma_SC), with p_li = gamma_inc * p_d,
    p_b = K * t1 / (D - t1) and t1 = t * (1 - fab_tol_pct/100) - t_corr::

        demand     = max(gamma_inc * p_d - p_e, 0) * gamma_m * gamma_SC
        t_nom_bare = D * demand / (K + demand)
        t_min      = (t_nom_bare + t_corr) / (1 - fab_tol_pct/100)

    A higher safety class (larger gamma_SC) requires a thicker wall.

    Args:
        p_d:           Design pressure [MPa].
        p_e:           External (hydrostatic) pressure [MPa].
        D:             Nominal outside diameter [m].
        mat:           Pipeline material.
        safety_class:  ``"low"``, ``"normal"``, or ``"high"``.
        t_corr:        Finite, nonnegative corrosion allowance [m]. Default 0.001 m.
        fab_tol_pct:   Finite negative fabrication tolerance magnitude [%],
                       in [0, 100). Default 12.5 %.

    Returns:
        Burst-only nominal requirement [m]. The selected wall must also
        leave a positive bore and meet the collapse requirement.

    Raises:
        ValueError: For invalid pressure, diameter, strength, class or allowances.
    """
    _validate_safety_class(safety_class)
    t_corr, fab_tol_pct = _validate_sizing_allowances(t_corr, fab_tol_pct)
    D = _nonnegative(D, "D")
    if D == 0:
        raise ValueError("D must be positive")
    net = max(_nonnegative(p_d, "p_d") * GAMMA_INC - _nonnegative(p_e, "p_e"), 0.0)
    factor = GAMMA_M * GAMMA_SC[safety_class]
    demand = net * factor
    coefficient = _burst_coefficient(mat)
    t_bare = D * demand / (coefficient + demand)
    retained = 1.0 - fab_tol_pct / 100.0
    t_min = (t_bare + t_corr) / retained
    if not math.isfinite(t_min):
        raise ValueError("Nonfinite burst wall requirement")
    if net == 0 or t_min >= D / 2:
        return t_min
    # Round upward by a few ulps if needed, keeping the check strict at unity.
    for _ in range(8):
        t1 = t_min * retained - t_corr
        if coefficient * t1 / (D - t1) / factor >= net:
            return t_min
        t_min = math.nextafter(t_min, math.inf)
    raise ValueError("Cannot resolve a wall at the burst pressure limit")


# ---------------------------------------------------------------------------
# DNV-ST-F101: burst resistance
# ---------------------------------------------------------------------------

def dnv_burst_resistance(
    D: float,
    t_nom: float,
    mat: PipeMaterial,
    t_fab_neg: float = 0.0,
    t_corr: float = 0.0,
    temp_derating: float = 0.0,
) -> float:
    """Burst resistance p_b(t1) per DNV-ST-F101 (2021) Eq. 5.9.

    Formula::

        f_cb   = alpha_U * min(SMYS - temp_derating, (SMTS - temp_derating) / 1.15)
        t1     = t_nom * (1 - t_fab_neg/100) - t_corr
        p_b    = (4 / sqrt(3)) * f_cb * t1 / (D - t1)

    Args:
        D:             Nominal outside diameter [m].
        t_nom:         Nominal wall thickness [m].
        mat:           Pipeline material.
        t_fab_neg:     Negative fabrication tolerance [% of t_nom]. Default 0.0.
        t_corr:        Corrosion/erosion allowance [m]. Default 0.0.
        temp_derating: Temperature de-rating applied to SMYS and SMTS [MPa]. Default 0.0.

    Returns:
        Burst resistance p_b [MPa].
    """
    D = _nonnegative(D, "D")
    t_nom = _nonnegative(t_nom, "t_nom")
    PipeGeometry(D, t_nom)
    t_corr, t_fab_neg = _validate_sizing_allowances(t_corr, t_fab_neg)
    t1 = t_nom * (1.0 - t_fab_neg / 100.0) - t_corr
    if t1 <= 0:
        raise ValueError("Allowances must leave positive effective wall thickness")
    return _burst_coefficient(mat, temp_derating) * t1 / (D - t1)


# ---------------------------------------------------------------------------
# DNV-ST-F101: pressure containment check
# ---------------------------------------------------------------------------

def dnv_pressure_containment_check(
    p_li: float,
    D: float,
    t_nom: float,
    mat: PipeMaterial,
    safety_class: str = "normal",
    *,
    p_e: float = 0.0,
    **kwargs: float,
) -> dict[str, object]:
    """Check local incidental pressure against allowable burst resistance.

    Burst term only (DNV-ST-F101 2021 Eq. 5.7). Mill and system test
    limits require separate checks::

        p_li - p_e <= p_b(t1) / (gamma_m * gamma_SC)

    Args:
        p_li:          Local incidental pressure [MPa].
        p_e:           External pressure at the same location [MPa].
        D:             Nominal outside diameter [m].
        t_nom:         Nominal wall thickness [m].
        mat:           Pipeline material.
        safety_class:  One of ``"low"``, ``"normal"``, ``"high"``.
        **kwargs:      Forwarded to :func:`dnv_burst_resistance`
                       (``t_fab_neg``, ``t_corr``, ``temp_derating``).

    Returns:
        Dict with keys:
        - ``pass`` (bool): True when criterion is satisfied.
        - ``utilization`` (float): max(p_li - p_e, 0) / p_b_allowable.
        - ``p_b`` (float): Burst resistance [MPa].
        - ``p_b_allowable`` (float): allowable differential pressure [MPa].
    """
    _validate_safety_class(safety_class)

    p_b = dnv_burst_resistance(D=D, t_nom=t_nom, mat=mat, **kwargs)
    p_b_allowable = p_b / (GAMMA_M * GAMMA_SC[safety_class])
    net = max(_nonnegative(p_li, "p_li") - _nonnegative(p_e, "p_e"), 0.0)
    utilization = net / p_b_allowable if p_b_allowable > 0.0 else float("inf")

    return {
        "pass": utilization <= 1.0,
        "utilization": utilization,
        "p_b": p_b,
        "p_b_allowable": p_b_allowable,
    }


# ---------------------------------------------------------------------------
# DNV-ST-F101: system pressure test
# ---------------------------------------------------------------------------

def dnv_system_pressure_test(p_d: float, factor: float = 1.25) -> float:
    """Minimum system pressure test requirement per DNV-ST-F101 Eq. (5.16).

    p_test >= factor * p_d   (minimum factor = 1.25 for offshore pipelines)

    Args:
        p_d:     Design pressure [MPa]. Must be > 0.
        factor:  Test-to-design pressure ratio. Default 1.25.

    Returns:
        Minimum required test pressure p_test [MPa].

    Raises:
        ValueError: If p_d is not positive.
    """
    if p_d <= 0.0:
        raise ValueError(f"p_d must be > 0, got {p_d}")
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

    MAOP = p_b / (gamma_inc * gamma_m * gamma_sc)

    Args:
        D:             Nominal outside diameter [m].
        t_nom:         Nominal wall thickness [m].
        mat:           Pipeline material.
        safety_class:  One of ``"low"``, ``"normal"``, ``"high"``.
        **kwargs:      Forwarded to :func:`dnv_burst_resistance`.

    Returns:
        MAOP [MPa].

    Raises:
        ValueError: If safety_class is invalid.
    """
    _validate_safety_class(safety_class)
    gsc = GAMMA_SC[safety_class]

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
        depth:   Water depth [m]. Zero or negative values return 0.0.
        rho_sw:  Seawater density [kg/m3]. Default 1025 kg/m3.
        g:       Gravitational acceleration [m/s2]. Default 9.81 m/s2.

    Returns:
        Hydrostatic pressure [MPa].
    """
    if depth <= 0.0:
        return 0.0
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
    return 2.0 * E * (t / D) ** 3 / (1.0 - nu ** 2)


# ---------------------------------------------------------------------------
# API RP 1111: collapse pressure (interaction equation Eq. 4.3.3)
# ---------------------------------------------------------------------------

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
    p_y = 2.0 * SMYS * (t / D)
    p_e = api_elastic_collapse_pressure(D=D, t=t, E=E, nu=nu)
    return (p_y * p_e) / math.sqrt(p_y ** 2 + p_e ** 2)


# ---------------------------------------------------------------------------
# API RP 1111: external collapse check
# ---------------------------------------------------------------------------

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
    f_o = 0.6 if manufacturing.upper() == "DSAW" else 0.7
    g_delta = 1.0 / (1.0 + 20.0 * ovality)

    p_water = api_water_pressure(depth=depth, rho_sw=rho_sw)
    p_c = api_collapse_pressure(D=D, t=t, SMYS=SMYS)
    p_allowable = f_o * p_c * g_delta
    utilization = p_water / p_allowable if p_allowable > 0.0 else float("inf")

    return {
        "pass": utilization <= 1.0,
        "utilization": utilization,
        "p_water": p_water,
        "p_c": p_c,
        "p_allowable": p_allowable,
    }


def api_ovality_reduction_factor(ovality: float) -> float:
    """Collapse reduction factor due to ovality per API RP 1111 Eq. (13).

    g(delta) = 1 / (1 + 20*delta)

    Args:
        ovality: Pipe ovality delta = (D_max - D_min) / (D_max + D_min).

    Returns:
        Reduction factor g(delta).
    """
    return 1.0 / (1.0 + 20.0 * ovality)


# ---------------------------------------------------------------------------
# API RP 1111: Combined Bending and External Pressure (Section 4.3.3.2)
# ---------------------------------------------------------------------------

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
    """Combined bending and external pressure check per API RP 1111 Eq. (12).

    Interaction formula::

        (f_i * epsilon / epsilon_b) + ((p_e - p_i) / (f_o * p_c)) <= g(delta)

    where::
        epsilon_b = t / (2 * D)

    Factors (f_i):
    - 3.33 for installation.
    - 2.00 for in-place.

    Args:
        epsilon:       Actual bending strain.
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
    f_i = 3.33 if condition.lower() == "installation" else 2.00
    f_o = 0.6 if manufacturing.upper() == "DSAW" else 0.7
    g_delta = api_ovality_reduction_factor(ovality)

    epsilon_b = t / (2.0 * D)
    p_c = api_collapse_pressure(D=D, t=t, SMYS=SMYS)

    p_net = max(0.0, p_e - p_i)

    bending_term = (f_i * epsilon / epsilon_b) if epsilon_b > 0.0 else 0.0
    pressure_term = (p_net / (f_o * p_c)) if p_c > 0.0 else 0.0

    utilization = (bending_term + pressure_term) / g_delta if g_delta > 0.0 else float("inf")

    return {
        "pass": utilization <= 1.0,
        "utilization": utilization,
        "epsilon_b": epsilon_b,
        "p_c": p_c,
    }


# ---------------------------------------------------------------------------
# API RP 1111: Combined Bending, Tension, and Internal Pressure (Section 4.3.1.2)
# ---------------------------------------------------------------------------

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
    """Combined loading utilization per API RP 1111 Section 4.3.1.2 / Eq. (8).

    Interaction equation::

        sqrt( ((p_i - p_e) / p_b)^2 + (T_e / T_y)^2 + (M / M_p)^2 ) <= phi

    Reference quantities::
        T_y = SMYS * pi * (D - t) * t
        M_p = SMYS * (D - t)^2 * t

    Args:
        p_i:    Internal pressure [MPa].
        p_e:    External pressure [MPa].
        T_e:    Effective tension [N].
        M:      Bending moment [N·m].
        D:      Outside diameter [m].
        t:      Wall thickness [m].
        mat:    Pipeline material (SMYS/SMTS).
        phi:    Combined load design factor. Default 0.9.

    Returns:
        Dict with keys: ``pass``, ``utilization``, ``p_b``, ``T_y``, ``M_p``.
    """
    smys_pa = mat.SMYS * 1.0e6
    T_y = smys_pa * math.pi * (D - t) * t
    M_p = smys_pa * (D - t) ** 2 * t

    d_over_t = D / t
    if d_over_t <= 15.0:
        p_b = 0.45 * (mat.SMYS + mat.SMTS) * math.log(D / (D - 2.0 * t))
    else:
        p_b = 0.90 * (mat.SMYS + mat.SMTS) * t / (D - t)

    p_term = ((p_i - p_e) / p_b) ** 2 if p_b > 0.0 else 0.0
    t_term = (abs(T_e) / T_y) ** 2 if T_y > 0.0 else 0.0
    m_term = (abs(M) / M_p) ** 2 if M_p > 0.0 else 0.0

    utilization = math.sqrt(p_term + t_term + m_term) / phi if phi > 0.0 else float("inf")

    return {
        "pass": utilization <= 1.0,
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
    """Propagating buckle initiation pressure per API RP 1111 Eq. 4.3.2-1.

    p_p = 24 * SMYS * (t/D)^2.4

    Args:
        D:     Outside diameter [m].
        t:     Wall thickness [m].
        SMYS:  Specified Minimum Yield Strength [MPa].

    Returns:
        Propagating buckle pressure p_p [MPa].
    """
    return 24.0 * SMYS * (t / D) ** 2.4


def api_transition_water_depth(
    D: float,
    t: float,
    SMYS: float,
    rho_sw: float = _RHO_SW,
    g: float = _G,
) -> float:
    """Water depth at which hydrostatic pressure equals propagating buckle pressure.

    Args:
        D:       Outside diameter [m].
        t:       Wall thickness [m].
        SMYS:    SMYS at temperature [MPa].
        rho_sw:  Seawater density [kg/m3]. Default 1025 kg/m3.
        g:       Gravitational acceleration [m/s2]. Default 9.81 m/s2.

    Returns:
        Transition water depth [m].
    """
    p_p = api_propagating_buckle_pressure(D=D, t=t, SMYS=SMYS)
    return p_p * 1.0e6 / (rho_sw * g)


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

    Design criterion (API RP 1111 Section 4.3.2)::

        p_water <= p_p / DF_PROPAGATION

    If this check fails, buckle arrestors are required at intervals along
    the pipeline to limit propagation length.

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
        - ``p_p_allowable`` (float): p_p / DF_PROPAGATION [MPa].
        - ``arrestors_required`` (bool): True when check fails.
    """
    p_water = api_water_pressure(depth=depth, rho_sw=rho_sw)
    p_p = api_propagating_buckle_pressure(D=D, t=t, SMYS=SMYS)
    p_p_allowable = p_p / DF_PROPAGATION
    utilization = p_water / p_p_allowable if p_p_allowable > 0.0 else float("inf")
    check_passes = utilization <= 1.0

    return {
        "pass": check_passes,
        "utilization": utilization,
        "p_water": p_water,
        "p_p": p_p,
        "p_p_allowable": p_p_allowable,
        "arrestors_required": not check_passes,
    }


# ---------------------------------------------------------------------------
# Extended checks — re-exported for backward compatibility
# ---------------------------------------------------------------------------
# DNV-ST-F101 collapse / propagating buckle / combined loading
from digitalmodel.subsea.pipeline.pipeline_pressure_dnv import (  # noqa: E402
    dnv_collapse_pressure,
    dnv_external_collapse_check,
    dnv_propagating_buckle_pressure,
    dnv_propagating_buckle_check,
    dnv_combined_loading_check,
)

# The workflow imports this module, so resolve its re-exports on first use.
def __getattr__(name: str):
    if name in {
        "DF_BURST", "api_burst_pressure", "api_internal_pressure_check",
        "api_combined_loading_check", "WallThicknessSizingWorkflow", "run_sizing_from_yaml",
    }:
        from digitalmodel.subsea.pipeline import pipeline_pressure_workflow

        return getattr(pipeline_pressure_workflow, name)
    raise AttributeError(name)

__all__ = [
    # Constants
    "GAMMA_SC", "GAMMA_M", "GAMMA_INC", "ALPHA_U",
    "DF_COLLAPSE", "DF_PROPAGATION", "DF_BURST",
    # Data classes
    "PipeGeometry", "PipeMaterial",
    # Material library
    "MATERIAL_LIBRARY",
    # DNV-ST-F101
    "dnv_wall_thickness", "dnv_burst_resistance",
    "dnv_pressure_containment_check", "dnv_system_pressure_test", "dnv_maop",
    "dnv_collapse_pressure", "dnv_external_collapse_check",
    "dnv_propagating_buckle_pressure", "dnv_propagating_buckle_check",
    "dnv_combined_loading_check",
    # API RP 1111
    "api_water_pressure", "api_elastic_collapse_pressure",
    "api_collapse_pressure", "api_external_collapse_check",
    "api_ovality_reduction_factor",
    "api_propagating_buckle_pressure", "api_propagating_buckle_check",
    "api_transition_water_depth",
    "api_burst_pressure", "api_internal_pressure_check",
    "api_combined_loading_check",
    "api_combined_loading_external_check",
    "api_combined_loading_internal_check",
    # Workflow
    "WallThicknessSizingWorkflow", "run_sizing_from_yaml",
]
