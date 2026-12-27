# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""API RP 1111 internal pressure checks and config-driven sizing workflow.

WRK-355: Pipeline and flexibles module — pressure containment checks.

Implements:
- API RP 1111 burst pressure formula (Section 4.3.1)
- API RP 1111 internal pressure design check
- Legacy moment, tension and pressure interaction (deprecated, not an API RP 1111 equation)
- Config-driven YAML wall thickness sizing workflow

All pressures in MPa; all dimensions in metres (SI throughout).
"""
from __future__ import annotations

import math
import os
import warnings
from typing import Any

from digitalmodel.common import validate as _v
from digitalmodel.common.limits import within_limit
from digitalmodel.subsea.pipeline.pipeline_pressure import (
    MATERIAL_LIBRARY,
    GAMMA_INC,
    DF_COLLAPSE,
    PipeMaterial,
    _E_STEEL,
    _NU_STEEL,
    _require_net_internal_pressure,
    _validate_sizing_allowances,
    dnv_wall_thickness,
    dnv_pressure_containment_check,
    api_water_pressure,
    api_collapse_pressure,
    api_external_collapse_check,
    api_propagating_buckle_check,
)
from digitalmodel.subsea.pipeline.pipeline_pressure_dnv import (
    dnv_external_collapse_check,
    dnv_propagating_buckle_check,
)


# ---------------------------------------------------------------------------
# API RP 1111: internal pressure design factor
# ---------------------------------------------------------------------------

#: Overall factor on p_b for the design pressure of a pipeline: the burst design
#: factor 0.90 times 0.80, API RP 1111 (2009) Section 4.3.1. Risers have 0.75 x 0.80 = 0.60.
DF_BURST: float = 0.72

#: API RP 1111 (2009) Section 4.3.1, Equations (1) to (3). The burst design
#: factor f_d limits the hydrostatic test pressure p_t <= f_d p_b. The design
#: pressure is limited to 0.80 p_t and the incidental overpressure to 0.90 p_t.
PRESSURE_BASIS_FACTORS: dict[str, float] = {
    "hydrostatic_test": 1.0,
    "design": 0.80,
    "incidental": 0.90,
}


# ---------------------------------------------------------------------------
# API RP 1111: burst pressure
# ---------------------------------------------------------------------------

def api_burst_pressure(
    D: float,
    t: float,
    mat: PipeMaterial,
) -> float:
    """Burst pressure per API RP 1111 (2009) Section 4.3.1, Equations (4) and (5).

    Two-range formula based on D/t ratio::

        If D/t <= 15:  p_b = 0.45 * (SMYS + SMTS) * ln(D / (D - 2*t))
        else:          p_b = 0.90 * (SMYS + SMTS) * t / (D - t)

    Args:
        D:    Outside diameter [m].
        t:    Wall thickness [m].
        mat:  Pipeline material (SMYS and SMTS used).

    Returns:
        Burst pressure p_b [MPa].
    """
    _v.positive("D", D)  # issue #6188: NaN or inf D or t gave NaN or 0.0
    _v.positive("t", t)
    if D <= 2 * t:
        raise ValueError("wall thickness and inside diameter must be positive (D > 2t)")
    d_over_t = D / t
    if d_over_t <= 15.0:
        return 0.45 * (mat.SMYS + mat.SMTS) * math.log(D / (D - 2.0 * t))
    return 0.90 * (mat.SMYS + mat.SMTS) * t / (D - t)


# ---------------------------------------------------------------------------
# API RP 1111: internal pressure check
# ---------------------------------------------------------------------------

def api_internal_pressure_check(
    p_i: float,
    p_e: float,
    D: float,
    t: float,
    mat: PipeMaterial,
    df_burst: float | None = None,
    pressure_basis: str | None = None,
) -> dict[str, object]:
    """Check net internal pressure against API RP 1111 (2009) Section 4.3.1.

    The limit depends on which pressure is checked (Equations (1) to (3))::

        hydrostatic_test:  p_i - p_e <= f_d * p_b
        design:            p_i - p_e <= 0.80 * f_d * p_b
        incidental:        p_i - p_e <= 0.90 * f_d * p_b

    The weld joint factor and the temperature derating factor of Equation (1)
    are taken as 1.0.

    Args:
        p_i:             Internal pressure [MPa].
        p_e:             External pressure [MPa].
        D:               Outside diameter [m].
        t:               Wall thickness [m].
        mat:             Pipeline material.
        df_burst:        Burst design factor f_d: 0.90 for pipelines and 0.75 for
                         pipeline risers in the 2009 edition.
        pressure_basis:  Which pressure ``p_i - p_e`` is: "hydrostatic_test",
                         "design" or "incidental".

            Give ``df_burst`` and ``pressure_basis`` together. With neither, the
            check is the design pressure of a pipeline: 0.90 x 0.80 = 0.72.

    Returns:
        Dict with keys: ``pass``, ``utilization``, ``p_b``, ``p_allowable``
        (for the pressure checked), ``pressure_basis``,
        ``p_test_allowable``, ``p_design_allowable`` and ``p_incidental_allowable``.

    Raises:
        ValueError: If only one of ``df_burst`` and ``pressure_basis`` is given,
            or either is invalid, or if p_i or p_e is negative or not finite.
        TypeError: If a pressure or df_burst is not a real number (a bool included).
    """
    # Absolute pressures: NaN, infinite or negative values made the utilisation
    # NaN, -inf or negative and the check passed.
    _v.non_negative("p_i", p_i)
    _v.non_negative("p_e", p_e)
    if df_burst is not None:
        _v.finite("df_burst", df_burst)
    if (df_burst is None) != (pressure_basis is None):
        raise ValueError(
            "df_burst and pressure_basis go together: the burst design factor limits "
            "the hydrostatic test pressure, and the design pressure is limited to 0.80 of that"
        )
    if df_burst is None:
        pressure_basis = "design"
        df_burst = DF_BURST / PRESSURE_BASIS_FACTORS[pressure_basis]
    if pressure_basis not in PRESSURE_BASIS_FACTORS:
        raise ValueError(
            f"pressure_basis must be one of {', '.join(PRESSURE_BASIS_FACTORS)}, got {pressure_basis!r}"
        )
    if not 0.0 < df_burst <= 1.0:
        raise ValueError(f"df_burst must be above 0 and at most 1, got {df_burst!r}")
    p_b = api_burst_pressure(D=D, t=t, mat=mat)
    limits = {name: factor * df_burst * p_b for name, factor in PRESSURE_BASIS_FACTORS.items()}
    p_allowable = limits[pressure_basis]
    p_net = p_i - p_e
    utilization = p_net / p_allowable if p_allowable > 0.0 else float("inf")

    return {
        # A pressure exactly at the limit passes; the tolerance covers rounding only.
        "pass": within_limit(utilization, 1.0),
        "utilization": utilization,
        "p_b": p_b,
        "p_allowable": p_allowable,
        "pressure_basis": pressure_basis,
        "p_test_allowable": limits["hydrostatic_test"],
        "p_design_allowable": limits["design"],
        "p_incidental_allowable": limits["incidental"],
    }


# ---------------------------------------------------------------------------
# Legacy combined loading interaction (not an API RP 1111 equation)
# ---------------------------------------------------------------------------

#: Limit on the pressure ratio in ``api_combined_loading_check``. It equals the
#: operational limit of API RP 1111 (2009) Section 4.3.1.2, Equation (8).
_LEGACY_PRESSURE_LIMIT: float = 0.90


def api_combined_loading_check(
    D: float,
    t: float,
    mat: PipeMaterial,
    M_Sd: float,
    S_Sd: float,
    p_i: float,
    p_e: float,
    df_moment: float = 0.72,
) -> dict[str, object]:
    """Deprecated moment, tension and pressure interaction. Not a code check.

    API RP 1111 has no equation of this form. Its combined load equation is
    Section 4.3.1.2, Equation (8) in the 2009 edition, which has pressure and
    effective tension only. Use ``api_combined_loading_internal_check`` with
    ``M=0`` for Equation (8), and ``api_combined_loading_external_check`` for
    bending with net external pressure (Section 4.3.2.2).

    Interaction used here::

        U = sqrt( (M_Sd / (df_moment * M_p))^2
                 + (S_Sd / (df_moment * S_p))^2
                 + ((p_i - p_e) / (0.90 * p_b))^2 )  <= 1

    Plastic reference quantities::

        M_p = SMYS [Pa] * (D^3 - d_i^3) / 6
        S_p = pi/4 * (D^2 - d_i^2) * SMYS [Pa]

    With the default ``df_moment`` the result is never below the Equation (8)
    utilization for operational loads, because 0.72 is below 0.90.

    Args:
        D:          Outside diameter [m].
        t:          Wall thickness [m].
        mat:        Pipeline material (SMYS in MPa).
        M_Sd:       Design bending moment [N·m].
        S_Sd:       Design effective tension [N].
        p_i:        Internal pressure [MPa].
        p_e:        External pressure [MPa].
        df_moment:  Design factor for moment/tension terms. Default 0.72.

    Returns:
        Dict with keys: ``pass``, ``utilization``, ``M_p``, ``S_p``.

    Raises:
        ValueError: If ``p_i`` is below ``p_e``. Net external pressure needs a
            collapse check, not a comparison with burst pressure.
    """
    warnings.warn(
        "api_combined_loading_check is not an API RP 1111 equation and is "
        "deprecated. Use api_combined_loading_internal_check or "
        "api_combined_loading_external_check.",
        DeprecationWarning,
        stacklevel=2,
    )
    df_moment = _v.in_range("df_moment", df_moment, 0, 1, low_inclusive=False)
    _require_net_internal_pressure(p_i, p_e)
    d_i = D - 2.0 * t
    smys_pa = mat.SMYS * 1.0e6

    M_p = smys_pa * (D ** 3 - d_i ** 3) / 6.0
    S_p = math.pi / 4.0 * (D ** 2 - d_i ** 2) * smys_pa

    p_b = api_burst_pressure(D=D, t=t, mat=mat)

    if M_p > 0.0 and S_p > 0.0 and p_b > 0.0:
        m_ref = df_moment * M_p
        s_ref = df_moment * S_p
        moment_term = (abs(M_Sd) / m_ref) ** 2
        tension_term = (abs(S_Sd) / s_ref) ** 2
        pressure_term = (p_i - p_e) / (_LEGACY_PRESSURE_LIMIT * p_b)
        utilization = math.sqrt(moment_term + tension_term + pressure_term ** 2)
    else:
        utilization = float("inf")

    return {
        "pass": within_limit(utilization, 1.0),
        "utilization": utilization,
        "M_p": M_p,
        "S_p": S_p,
    }


# ---------------------------------------------------------------------------
# Internal helper: minimum WT for API RP 1111 collapse
# ---------------------------------------------------------------------------

def _min_wt_for_api_collapse(
    D: float,
    p_water: float,
    SMYS: float,
    E: float = _E_STEEL,
    nu: float = _NU_STEEL,
    tol: float = 1e-7,
    max_iter: int = 100,
) -> float:
    """Binary-search minimum WT such that API collapse check passes.

    Finds smallest t where p_water <= DF_COLLAPSE * p_c(D, t, SMYS).

    Args:
        D:         Outside diameter [m].
        p_water:   External hydrostatic pressure [MPa].
        SMYS:      Specified Minimum Yield Strength [MPa].
        E:         Young's modulus [MPa].
        nu:        Poisson's ratio.
        tol:       Convergence tolerance [m]. Default 1e-7 m.
        max_iter:  Maximum bisection iterations.

    Returns:
        Minimum required wall thickness [m], or 0.0 if no external pressure.

    Raises:
        ValueError: If even the thickest admissible wall fails the check, so
            no wall in the search bracket meets the demand (#4277 item 5).
    """
    if p_water <= 0.0:
        return 0.0

    lo, hi = 1e-6, D / 2.0 - 1e-6

    def _util(t: float) -> float:
        p_c = api_collapse_pressure(D=D, t=t, SMYS=SMYS, E=E, nu=nu)
        p_allowable = DF_COLLAPSE * p_c
        return p_water / p_allowable if p_allowable > 0.0 else float("inf")

    if not _util(hi) <= 1.0:
        raise ValueError(
            f"API collapse sizing: no wall below D/2 meets {p_water} MPa; "
            f"the upper bracket wall {hi:.6f} m fails the forward check"
        )

    for _ in range(max_iter):
        mid = (lo + hi) / 2.0
        if hi - lo < tol:
            return hi
        if _util(mid) <= 1.0:
            hi = mid
        else:
            lo = mid
    return hi


# ---------------------------------------------------------------------------
# Config-driven wall thickness sizing workflow
# ---------------------------------------------------------------------------

def _config_number(name, value):
    return _v.finite(name, float(value) if isinstance(value, str) else value)


class WallThicknessSizingWorkflow:
    """Config-driven wall thickness sizing workflow.

    Reads pipeline design parameters from a dict (sourced from YAML or
    ASCII config) and returns the governing minimum wall thickness together
    with all pressure containment checks per DNV-ST-F101 and API RP 1111.

    The governing WT is the maximum of:
    - DNV-ST-F101 burst/pressure-containment requirement
    - API RP 1111 external collapse requirement

    Example config structure::

        pipeline:
          outer_diameter_m: 0.3239
          design_pressure_MPa: 20.0
          depth_m: 500.0
          material: "X65"
          safety_class: "normal"
          corrosion_allowance_m: 0.001
          fab_tol_pct: 12.5

    All checks use SI inputs (metres, MPa).
    """

    def __init__(self, config: dict[str, Any]) -> None:
        """Read the pipeline configuration without reducing design pressure.

        Args:
            config: Mapping with a pipeline entry; hipps_setpoint_MPa is an
                optional trip-setpoint screen, not a surge qualification.
        """
        self._cfg = config["pipeline"]

    def run(self) -> dict[str, Any]:
        """Execute sizing workflow and return results dict.

        Raises:
            ValueError: If corrosion_allowance_m is not finite and nonnegative,
                or fab_tol_pct is not finite and in [0, 100).

        Returns:
            Dict with keys: ``t_min_m``, ``t_min_dnv_m``, ``t_min_collapse_m``,
            ``t_dnv_collapse_m`` (minimum wall t1 used by
            ``dnv_external_collapse``), ``governing_mode``, ``material_grade``, ``dnv_pressure_containment``,
            ``api_external_collapse``, ``api_propagating_buckle``,
            ``dnv_external_collapse``, ``dnv_propagating_buckle``.
        """
        cfg = self._cfg
        D = _config_number("outer_diameter_m", cfg["outer_diameter_m"])
        p_d = _config_number("design_pressure_MPa", cfg["design_pressure_MPa"])
        depth = _config_number("depth_m", cfg["depth_m"])
        grade = str(cfg["material"])
        safety_class = str(cfg.get("safety_class", "normal"))
        t_corr, fab_tol = _validate_sizing_allowances(
            cfg.get("corrosion_allowance_m", 0.001), cfg.get("fab_tol_pct", 12.5),
        )
        hipps_check: dict[str, object] | None = None
        if "hipps_setpoint_MPa" in cfg:
            setpoint = _config_number("hipps_setpoint_MPa", cfg["hipps_setpoint_MPa"])
            if not math.isfinite(setpoint) or setpoint <= 0:
                raise ValueError("hipps_setpoint_MPa must be finite and positive")
            if not math.isfinite(p_d) or p_d <= 0:
                raise ValueError("design_pressure_MPa must be finite and positive")
            hipps_check = {
                "pass": within_limit(setpoint, p_d),
                "setpoint_MPa": setpoint,
                "design_pressure_MPa": p_d,
                "margin_MPa": p_d - setpoint,
                "basis": "setpoint screen only; response-time/surge adequacy not established",
            }

        mat = MATERIAL_LIBRARY[grade]
        p_water = api_water_pressure(depth=depth)

        t_min_dnv = dnv_wall_thickness(
            p_d=p_d, p_e=p_water, D=D, mat=mat,
            safety_class=safety_class,
            t_corr=t_corr, fab_tol_pct=fab_tol,
        )
        t_min_collapse = _min_wt_for_api_collapse(
            D=D, p_water=p_water, SMYS=mat.SMYS,
        )

        t_min = max(t_min_dnv, t_min_collapse)
        governing = "collapse" if t_min_collapse > t_min_dnv else "burst"

        dnv_cont = dnv_pressure_containment_check(
            p_li=p_d * GAMMA_INC, D=D, t_nom=t_min, mat=mat,
            safety_class=safety_class, p_e=p_water,
            t_corr=t_corr, t_fab_neg=fab_tol,
        )
        api_collapse_result = api_external_collapse_check(
            depth=depth, D=D, t=t_min, SMYS=mat.SMYS
        )
        api_prop_result = api_propagating_buckle_check(
            depth=depth, D=D, t=t_min, SMYS=mat.SMYS
        )
        # System collapse is checked on the minimum wall t1 = t(1 - f) - c,
        # the basis of dnv_wall_thickness (DNV-OS-F101, October 2013, Sec. 5
        # D401 and Table 5-6, assumed pending verification), not on t_nom.
        t_collapse = t_min * (1.0 - fab_tol / 100.0) - t_corr
        dnv_collapse_result = dnv_external_collapse_check(
            depth=depth, D=D, t=t_collapse, mat=mat, safety_class=safety_class,
        )
        dnv_prop_result = dnv_propagating_buckle_check(
            depth=depth, D=D, t=t_min, mat=mat, safety_class=safety_class,
        )

        return {
            "t_min_m": t_min,
            "t_min_dnv_m": t_min_dnv,
            "t_min_collapse_m": t_min_collapse,
            "t_dnv_collapse_m": t_collapse,
            "governing_mode": governing,
            "material_grade": grade,
            "dnv_pressure_containment": dnv_cont,
            "api_external_collapse": api_collapse_result,
            "api_propagating_buckle": api_prop_result,
            "dnv_external_collapse": dnv_collapse_result,
            "dnv_propagating_buckle": dnv_prop_result,
            "hipps_setpoint_check": hipps_check,
        }


def run_sizing_from_yaml(path: str) -> dict[str, Any]:
    """Load a YAML config file and run the wall thickness sizing workflow.

    Args:
        path:  Absolute or relative path to a YAML config file.

    Returns:
        Sizing result dict from :class:`WallThicknessSizingWorkflow`.

    Raises:
        FileNotFoundError: If the config file does not exist.
    """
    try:
        import yaml
    except ImportError as exc:
        raise ImportError("PyYAML is required for run_sizing_from_yaml") from exc

    if not os.path.exists(path):
        raise FileNotFoundError(f"Config file not found: {path}")

    with open(path, "r", encoding="utf-8") as fh:
        config = yaml.safe_load(fh)

    return WallThicknessSizingWorkflow(config).run()
