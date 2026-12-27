"""Drilling riser stackup calculations — tension, wall thickness, effective tension.

Minimum slip-ring tension basis: ABS Guidance Notes on Drilling Riser Analysis
(2017), Section 3, Subsection 3, item iii), Eq. (3.2); API RP 16Q, Design,
Selection, Operation and Maintenance of Marine Drilling Riser Systems, second
edition (2017). The API clause text shall be confirmed against a held edition
before report use. The 1.25 screen is a project assumption, not this criterion.
"""

from __future__ import annotations
from digitalmodel.common import validate as _v

SAFETY_FACTOR_TENSION: float = 1.25  # [-] min top-tension factor (project default, uncited)
F_WT_DEFAULT: float = 1.05  # [-] submerged weight tolerance factor (ABS 2017, Section 3/3 iii))
F_BT_DEFAULT: float = 0.96  # [-] buoyancy loss and tolerance factor (ABS 2017, Section 3/3 iii))

# ---------------------------------------------------------------------------
# Wall thickness (Barlow's formula)
# ---------------------------------------------------------------------------
SAFETY_FACTOR_BARLOW: float = 1.5  # [-] default wall thickness safety factor


def top_tension_required(
    submerged_weight_kn: float,
    dynamic_factor: float = SAFETY_FACTOR_TENSION,
) -> float:
    """Calculate minimum required top tension for drilling riser.

    Per 2H-TNE-0050-03 §3.1 (project methodology). The default 1.25
    ``dynamic_factor`` has no API RP 16Q provision — see the module header;
    the 16Q-sourced factors are f_wt/f_bt in :func:`minimum_slip_ring_tension`.

    Parameters
    ----------
    submerged_weight_kn : float
        Effective submerged weight of riser string [kN].
    dynamic_factor : float, optional
        Dynamic amplification / safety factor [-]. Default 1.25.

    Returns
    -------
    float
        Required top tension [kN].
    """
    submerged_weight_kn = _v.non_negative("submerged_weight_kn", submerged_weight_kn)
    dynamic_factor = _v.positive("dynamic_factor", dynamic_factor)
    if dynamic_factor < 1:
        raise ValueError("dynamic_factor must be at least 1")
    return submerged_weight_kn * dynamic_factor


def wall_thickness_required(
    od_mm: float,
    design_pressure_mpa: float,
    smys_mpa: float,
    safety_factor: float = SAFETY_FACTOR_BARLOW,
) -> float:
    """Calculate minimum wall thickness using Barlow's formula.

    t = (P * OD * SF) / (2 * SMYS)

    Safety factor SF >= 1 scales the required thickness upward (more conservative).
    Equivalent API design-factor form: t = p*D / (2*SMYS*DF) with DF = 1/SF.

    Parameters
    ----------
    od_mm : float
        Outer diameter [mm].
    design_pressure_mpa : float
        Design internal pressure [MPa].
    smys_mpa : float
        Specified minimum yield strength [MPa].
    safety_factor : float, optional
        Safety factor >= 1 [-]. Higher value → thicker wall. Default 1.5.

    Returns
    -------
    float
        Required wall thickness [mm].
    """
    od_mm = _v.positive("od_mm", od_mm)
    design_pressure_mpa = _v.non_negative("design_pressure_mpa", design_pressure_mpa)
    smys_mpa = _v.positive("smys_mpa", smys_mpa)
    safety_factor = _v.positive("safety_factor", safety_factor)
    if safety_factor < 1:
        raise ValueError("safety_factor must be at least 1")
    return (design_pressure_mpa * od_mm * safety_factor) / (2.0 * smys_mpa)


def effective_tension(
    top_tension_kn: float,
    submerged_weight_kn: float,
    depth_factor: float,
) -> float:
    """Calculate effective tension at a given depth along the riser.

    T_eff = T_top - W_sub * depth_factor

    Parameters
    ----------
    top_tension_kn : float
        Applied top tension [kN].
    submerged_weight_kn : float
        Total submerged weight of riser string [kN].
    depth_factor : float
        Fraction of riser length from surface (0=top, 1=mudline) [-],
        in [0, 1]. A share above 1 would place the point below the
        mudline and is refused (#7102, F3).

    Returns
    -------
    float
        Effective tension at depth [kN].
    """
    top_tension_kn = _v.non_negative("top_tension_kn", top_tension_kn)
    submerged_weight_kn = _v.finite("submerged_weight_kn", submerged_weight_kn)
    depth_factor = _v.in_range("depth_factor", depth_factor, 0.0, 1.0)
    return top_tension_kn - submerged_weight_kn * depth_factor


def minimum_slip_ring_tension(
    submerged_weight_kn: float,
    buoyancy_uplift_kn: float,
    internal_area_m2: float,
    mud_density_kn_m3: float,
    mud_column_m: float,
    seawater_density_kn_m3: float,
    seawater_column_m: float,
    f_wt: float = F_WT_DEFAULT,
    f_bt: float = F_BT_DEFAULT,
) -> float:
    """Minimum tension at the slip ring: ABS Guidance Notes on Drilling Riser
    Analysis (2017), Section 3, Subsection 3, item iii), Eq. (3.2).
    API RP 16Q, second edition (2017), clause text pending held-edition check.
    Ws is flooded steel apparent weight; count fluid head only once.

    T_SRmin = Ws * fwt - Bn * fbt + Ai * (dm * Hm - dw * Hw)

    Parameters
    ----------
    submerged_weight_kn : float
        Submerged riser weight above point of consideration [kN].
    buoyancy_uplift_kn : float
        Net lift of buoyancy material above point of consideration [kN].
    internal_area_m2 : float
        Internal cross-sectional area of riser [m2].
    mud_density_kn_m3 : float
        Drilling fluid weight density [kN/m3].
    mud_column_m : float
        Drilling fluid column height [m].
    seawater_density_kn_m3 : float
        Seawater weight density [kN/m3].
    seawater_column_m : float
        Seawater column height to point of consideration [m].
    f_wt : float, optional
        Submerged weight tolerance factor [-]. Default 1.05.
    f_bt : float, optional
        Buoyancy loss and tolerance factor [-]. Default 0.96.

    Returns
    -------
    float
        Minimum required slip ring tension [kN].
    """
    for _name, _value in (
        ("submerged_weight_kn", submerged_weight_kn), ("buoyancy_uplift_kn", buoyancy_uplift_kn),
        ("internal_area_m2", internal_area_m2), ("mud_column_m", mud_column_m),
        ("seawater_column_m", seawater_column_m), ("mud_density_kn_m3", mud_density_kn_m3),
        ("seawater_density_kn_m3", seawater_density_kn_m3),
    ):
        _v.non_negative(_name, _value)
    _v.positive("f_wt", f_wt)
    _v.non_negative("f_bt", f_bt)  # 0: complete loss of buoyancy
    weight_term = submerged_weight_kn * f_wt
    buoyancy_term = buoyancy_uplift_kn * f_bt
    pressure_term = internal_area_m2 * (
        mud_density_kn_m3 * mud_column_m
        - seawater_density_kn_m3 * seawater_column_m
    )
    return weight_term - buoyancy_term + pressure_term
