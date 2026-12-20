"""API 17J / ISO 13628-2 unbonded flexible pipe design-utilisation checks.

API 17J (ISO 13628-2) specifies a working-stress / utilisation framework for
unbonded flexible pipe layers.  This module encodes the *deterministic*
load-vs-capacity utilisation checks that govern the structural layers of a
dynamic riser, expressed as utilisations ``U = demand / capacity`` that must
stay ``<= 1.0``:

1. **Tensile-armour utilisation** — the effective tension carried by the
   tensile-armour wires generates a wire tensile stress that is checked
   against a factored utilisation of the wire yield strength.

2. **Minimum-bend-radius (MBR) utilisation** — the applied bend radius must
   stay above the storage / operating MBR (curvature utilisation).

3. **Combined tension + curvature utilisation** — API 17J Table-style
   interaction: the tensile-armour wires see both the axial tension stress
   and a bending stress from layer curvature; the combined utilisation is
   checked against the factored yield.

Equations
---------
Mean tensile-armour stress from effective tension ``T`` carried at lay angle
``alpha`` over total armour metallic area ``A_a`` (the axial tension is shared
by the two counter-wound armour packages, each wire inclined at ``alpha`` to
the axis so the wire axial force is ``T / cos(alpha)`` smeared over the area):

    sigma_T = T / (A_a * cos(alpha))                               (1)

Allowable (factored) wire stress for utilisation grouping ``eta``:

    sigma_allow = eta * SMYS                                       (2)

Permissible utilisation ``eta`` of the tensile armours, API Spec 17J Table 6:

    Condition                                     1996    2008
    normal operation, recurrent                   0.55    0.67
    normal operation, extreme                     (a)     0.85
    survival: abnormal operation, or accidental   0.85    0.85
    installation, functional and environmental    0.67    0.67
    installation, with accidental loads           0.85    0.85
    hydrostatic test (FAT and field acceptance)   0.91    0.91

(a) The 1996 table has no extreme column. Its 0.55 column holds every
functional and environmental load combination of normal operation.

The edition has no default, because 2008 allows 1.22 times the 1996 stress in
normal operation. For any other edition give ``utilisation_factor``.

Tensile-armour utilisation:

    U_tension = sigma_T / sigma_allow                              (3)

Curvature / MBR utilisation against the qualified operating MBR:

    U_curv = MBR_required / R_applied                              (4)

(``U_curv <= 1`` requires the applied radius to exceed the required MBR.)

Bending stress in a tensile-armour wire as the pipe bends to curvature
``kappa = 1/R``.  The wire follows the pipe curvature and bends about its own
neutral axis, so the outer fibre of a flat wire of thickness ``t_w`` sees a
strain ``epsilon_b = (t_w / 2) / R`` (the wire half-thickness is the lever,
NOT the armour radius — using the armour radius would grossly overstate the
local wire stress):

    sigma_b = E * (t_w / 2) / R                                    (5)

Combined tension + bending utilisation (linear superposition, API 17J wire
stress check):

    U_combined = (sigma_T + sigma_b) / sigma_allow                 (6)

A layer / load-case PASSES when every utilisation is ``<= 1.0``.

Assumptions / notes
-------------------
* ``smys`` is the structural capacity of 2008 Sec. 6.3.1.4: the yield strength,
  or 0.9 times the ultimate strength where only that can be measured.
* Table 6 applies to the average layer stress, eq. (1). The combined check,
  eq. (6), adds the wire bending stress and is stricter than the table.
* Curvature that is not given is listed in ``not_evaluated``; ``passes`` then
  covers the tension check only.
* Tension sharing (1) assumes both armour packages are intact and share the
  axial load equally through the cross-section — the standard
  small-displacement assumption used for screening.
* MBR (4) is a qualified test value supplied by the manufacturer; this module
  checks the applied radius against it, it does not derive MBR from first
  principles. ``flexible_pipe_mbr_m`` gives the storage and operating MBR that
  1996 Sec. 5.2.2.6 and 5.2.2.7, 2008 Sec. 6.3.1.6 and 6.3.1.7 and the sheath
  strain rows of Table 6 ask for, from a locking radius and a strain lever.

References
----------
* API Spec 17J, Specification for Unbonded Flexible Pipe, 1st edition (1996),
  Table 6 and Sec. 5.2.2.4.
* API Spec 17J / ISO 13628-2, 3rd edition (July 2008), Table 6 and
  Sec. 6.3.1.4. Errata 1 (2009) does not change the armour rows.
* API 17B, Recommended Practice for Flexible Pipe.
"""

from __future__ import annotations

import math
from dataclasses import dataclass
from enum import Enum
from typing import Optional

from digitalmodel.common.limits import within_limit


class LoadCase(str, Enum):
    """Load conditions of API Spec 17J Table 6."""

    NORMAL = "normal"            # normal operation, recurrent
    EXTREME = "extreme"          # normal operation, extreme
    SURVIVAL = "survival"        # abnormal operation, with accidental loads
    INSTALLATION = "installation"
    INSTALLATION_ACCIDENTAL = "installation_accidental"
    HYDROTEST = "hydrotest"      # FAT and field acceptance test


UTILISATION_FACTORS = {
    "1996": {
        LoadCase.NORMAL: 0.55,
        LoadCase.SURVIVAL: 0.85,
        LoadCase.INSTALLATION: 0.67,
        LoadCase.INSTALLATION_ACCIDENTAL: 0.85,
        LoadCase.HYDROTEST: 0.91,
    },
    "2008": {
        LoadCase.NORMAL: 0.67,
        LoadCase.EXTREME: 0.85,
        LoadCase.SURVIVAL: 0.85,
        LoadCase.INSTALLATION: 0.67,
        LoadCase.INSTALLATION_ACCIDENTAL: 0.85,
        LoadCase.HYDROTEST: 0.91,
    },
}
"""Permissible utilisation of the tensile armours, API Spec 17J Table 6, by edition."""

_TABLE_6_COLUMNS = {
    LoadCase.NORMAL: "normal operation, recurrent",
    LoadCase.EXTREME: "normal operation, extreme",
    LoadCase.SURVIVAL: "abnormal operation, with accidental loads",
    LoadCase.INSTALLATION: "installation, functional and environmental loads",
    LoadCase.INSTALLATION_ACCIDENTAL: "installation, with accidental loads",
    LoadCase.HYDROTEST: "hydrostatic pressure test",
}


@dataclass(frozen=True)
class TensileArmour:
    """Tensile-armour package property bundle (SI units)."""

    metallic_area: float       # total net metallic area, both packages [m^2]
    lay_angle_deg: float       # wire lay angle from pipe axis [deg]
    smys: float                # wire specified minimum yield strength [Pa]
    mean_radius: float         # armour mean radius [m]
    wire_thickness: float = 0.0  # flat-wire radial thickness t_w [m] (eq. 5)
    youngs_modulus: float = 207e9

    def __post_init__(self) -> None:
        for name in ("metallic_area", "smys", "mean_radius", "youngs_modulus"):
            value = getattr(self, name)
            if not math.isfinite(value) or value <= 0:
                raise ValueError(f"{name} must be finite and positive")
        if not 0.0 < self.lay_angle_deg < 90.0:
            raise ValueError("lay_angle_deg must be in (0, 90)")
        if not math.isfinite(self.wire_thickness) or self.wire_thickness < 0:
            raise ValueError("wire_thickness must be finite and non-negative")


@dataclass(frozen=True)
class FlexCheckResult:
    """Result of an API 17J utilisation check."""

    armour_stress: float          # sigma_T [Pa] (eq. 1)
    bending_stress: float         # sigma_b [Pa] (eq. 5), 0 if no curvature
    allowable_stress: float       # sigma_allow [Pa] (eq. 2)
    u_tension: float              # eq. 3
    u_curvature: float            # eq. 4, 0 and listed in not_evaluated if no curvature
    u_combined: float             # eq. 6
    governing: str                # name of the highest utilisation
    passes: bool
    utilisation_factor: float     # eta used in eq. 2
    basis: str                    # edition and Table 6 column, or the caller's factor
    not_evaluated: tuple[str, ...] = ()  # checks left out for want of an input

    @property
    def max_utilisation(self) -> float:
        return max(self.u_tension, self.u_curvature, self.u_combined)


def utilisation_basis(
    load_case: LoadCase = LoadCase.NORMAL,
    edition: Optional[str] = None,
    utilisation_factor: Optional[float] = None,
) -> tuple[float, str]:
    """Permissible utilisation ``eta`` and where it comes from.

    Raises
    ------
    ValueError
        When neither ``edition`` nor ``utilisation_factor`` is given, when the
        edition is not held, or when its Table 6 has no such column.
    """
    if utilisation_factor is not None:
        if not 0.0 < utilisation_factor <= 1.0:
            raise ValueError("utilisation_factor must be in (0, 1]")
        return float(utilisation_factor), "utilisation factor given by the caller"
    if edition is None:
        raise ValueError(
            "edition is required: API Spec 17J Table 6 allows 0.55 (1996) or 0.67 (2008) "
            "in normal operation. Give edition or utilisation_factor"
        )
    factors = UTILISATION_FACTORS.get(str(edition))
    if factors is None:
        raise ValueError(
            f"API Spec 17J edition {edition!r} is not held (held: "
            f"{sorted(UTILISATION_FACTORS)}); give its Table value as utilisation_factor"
        )
    load_case = LoadCase(load_case)
    if load_case not in factors:
        raise ValueError(
            f"API Spec 17J ({edition}) Table 6 has no column for {load_case.value!r}; "
            "in 1996 use 'normal' without accidental loads or 'survival' with them"
        )
    return (
        factors[load_case],
        f"API Spec 17J ({edition}) Table 6, tensile armours, {_TABLE_6_COLUMNS[load_case]}",
    )


def allowable_wire_stress(
    smys: float,
    load_case: LoadCase = LoadCase.NORMAL,
    utilisation_factor: Optional[float] = None,
    *,
    edition: Optional[str] = None,
) -> float:
    """Factored allowable tensile-armour wire stress [Pa] (eq. 2)."""
    if not math.isfinite(smys) or smys <= 0:
        raise ValueError("smys must be finite and positive")
    return utilisation_basis(load_case, edition, utilisation_factor)[0] * smys


def armour_tension_stress(armour: TensileArmour, effective_tension: float) -> float:
    """Mean tensile-armour stress from effective tension [Pa] (eq. 1)."""
    if not math.isfinite(effective_tension) or effective_tension < 0:
        raise ValueError("effective_tension must be finite and non-negative")
    alpha = math.radians(armour.lay_angle_deg)
    return effective_tension / (armour.metallic_area * math.cos(alpha))


def armour_bending_stress(armour: TensileArmour, applied_radius: float) -> float:
    """Tensile-armour wire bending stress at applied radius [Pa] (eq. 5).

    Returns 0 when no ``wire_thickness`` was supplied (bending lever unknown).
    """
    if not math.isfinite(applied_radius) or applied_radius <= 0:
        raise ValueError("applied_radius must be finite and positive")
    return armour.youngs_modulus * (armour.wire_thickness / 2.0) / applied_radius


#: Maximum allowable bending strain of the internal pressure sheath, API Spec 17J
#: Table 6, by edition, material and use: (storage, operation). Other polymers:
#: the manufacturer's documented value.
SHEATH_STRAIN_LIMITS = {
    "1996": {  # 3.5 % for PVDF in dynamic use, tied to the 5.2.2.7 MBR factors
        ("PE", "static"): (0.077, 0.077), ("PE", "dynamic"): (0.077, 0.077),
        ("PA", "static"): (0.077, 0.077), ("PA", "dynamic"): (0.077, 0.077),
        ("PVDF", "static"): (0.070, 0.070), ("PVDF", "dynamic"): (0.035, 0.035),
    },
    "2008": {  # 7.0 % for PVDF storage in dynamic use, 3.5 % for its operation
        ("PE", "static"): (0.077, 0.077), ("PE", "dynamic"): (0.077, 0.077),
        ("PA", "static"): (0.077, 0.077), ("PA", "dynamic"): (0.077, 0.077),
        ("PVDF", "static"): (0.070, 0.070), ("PVDF", "dynamic"): (0.070, 0.035),
    },
}

#: Storage MBR over the MBR that locks the interlocked layers: 1996 5.2.2.6, 2008 6.3.1.6.
MBR_OVER_LOCKING_RADIUS = 1.1

#: Operating MBR over storage MBR: 1996 5.2.2.7, 2008 6.3.1.7.
OPERATING_OVER_STORAGE_MBR = {
    "static": 1.0,
    "dynamic": 1.5,
    "dynamic_abnormal_or_accidental": 1.25,  # abnormal operation, or normal with accidental loads
}

_MBR_CLAUSES = {"1996": ("5.2.2.6", "5.2.2.7"), "2008": ("6.3.1.6", "6.3.1.7")}


def flexible_pipe_mbr_m(
    *,
    edition: str,
    application: str,
    sheath_material: str,
    locking_radius_m: float,
    sheath_strain_lever_m: float,
) -> dict:
    """Storage and operating MBR [m] to API Spec 17J, from locking and sheath strain.

    Storage MBR = max(1.1 x locking radius, sheath strain radius at the storage
    strain limit); operating MBR = factor x storage MBR, and in the 2008 edition at
    least the strain radius at the operation strain limit (3.5 % for PVDF in
    dynamic use). The strain radius is ``sheath_strain_lever_m`` / limit, the
    bending strain being lever / R. 17J leaves the strain calculation to the
    manufacturer's verified method (2008 Sec. 6.2): give the lever that reproduces
    it, for example the sheath outer radius for plain bending about the pipe axis.

    The 1996 PVDF dynamic limit of 3.5 %, which Table 6 ties to the 5.2.2.7
    factors, is applied at storage MBR, before the factor. Read at operating MBR
    instead, the 1996 result equals the 2008 one. The basis states this reading.

    ``application`` is "static", "dynamic" or "dynamic_abnormal_or_accidental";
    ``sheath_material`` is "PE", "PA" or "PVDF". Every input is required.
    """
    if edition not in SHEATH_STRAIN_LIMITS:
        raise ValueError(
            f"API Spec 17J edition {edition!r} is not held (held: "
            f"{sorted(SHEATH_STRAIN_LIMITS)}); no edition is assumed"
        )
    if application not in OPERATING_OVER_STORAGE_MBR:
        raise ValueError("application must be one of " + ", ".join(OPERATING_OVER_STORAGE_MBR))
    use = "static" if application == "static" else "dynamic"
    limits = SHEATH_STRAIN_LIMITS[edition].get((sheath_material, use))
    if limits is None:
        raise ValueError(
            "sheath_material must be PE, PA or PVDF; for other polymers API Spec 17J "
            "Table 6 takes the manufacturer's documented strain limit"
        )
    for name, value in (("locking_radius_m", locking_radius_m),
                        ("sheath_strain_lever_m", sheath_strain_lever_m)):
        if isinstance(value, bool) or not isinstance(value, (int, float)) \
                or not math.isfinite(value) or value <= 0.0:
            raise ValueError(f"{name} must be finite and positive")
    storage_strain, operation_strain = limits
    locking_bound = MBR_OVER_LOCKING_RADIUS * locking_radius_m
    storage_strain_radius = sheath_strain_lever_m / storage_strain
    storage = max(locking_bound, storage_strain_radius)
    factor = OPERATING_OVER_STORAGE_MBR[application]
    operating = factor * storage
    operation_strain_radius = sheath_strain_lever_m / operation_strain
    if edition == "2008":
        operating = max(operating, operation_strain_radius)
    storage_clause, operating_clause = _MBR_CLAUSES[edition]
    basis = (
        f"API Spec 17J ({edition}) {storage_clause} and Table 6 (storage, sheath strain "
        f"{storage_strain:.1%}), {operating_clause} (x{factor} for {application})"
    )
    if edition == "2008" and operation_strain != storage_strain:
        basis += f", operation sheath strain {operation_strain:.1%}"
    if edition == "1996" and sheath_material == "PVDF" and use == "dynamic":
        basis += "; 1996 PVDF 3.5 % read as a limit at storage MBR"
    return {
        "storage_mbr_m": storage,
        "operating_mbr_m": operating,
        "storage_governed_by": "locking" if locking_bound >= storage_strain_radius else "sheath strain",
        "locking_bound_m": locking_bound,
        "storage_strain_radius_m": storage_strain_radius,
        "operation_strain_radius_m": operation_strain_radius,
        "operating_over_storage": factor,
        "basis": basis,
    }


def verify_flexible_pipe(
    armour: TensileArmour,
    effective_tension: float,
    applied_radius: Optional[float] = None,
    minimum_bend_radius: Optional[float] = None,
    load_case: LoadCase = LoadCase.NORMAL,
    utilisation_factor: Optional[float] = None,
    *,
    edition: Optional[str] = None,
) -> FlexCheckResult:
    """Run the API 17J tensile-armour utilisation checks for one load case.

    Parameters
    ----------
    armour : TensileArmour
        Tensile-armour property bundle.
    effective_tension : float
        Effective (top/section) tension carried by the armour [N].
    applied_radius : float, optional
        Applied bend radius at the section [m], for the curvature (eq. 4) and
        combined wire-stress (eq. 6) checks.  Give it together with
        ``minimum_bend_radius``, or neither.
    minimum_bend_radius : float, optional
        Qualified operating MBR [m] (manufacturer value).
    load_case : LoadCase
        Column of API Spec 17J Table 6 (eq. 2).
    utilisation_factor : float, optional
        Explicit ``eta`` (takes precedence over ``edition`` and ``load_case``).
    edition : str
        Edition of API Spec 17J the pipe is qualified to, "1996" or "2008".
        Required unless ``utilisation_factor`` is given.

    Returns
    -------
    FlexCheckResult
        Utilisations, the basis of ``eta``, the checks not evaluated, and
        pass/fail.  Passes when every evaluated utilisation <= 1.0.
    """
    eta, basis = utilisation_basis(load_case, edition, utilisation_factor)
    sigma_allow = eta * armour.smys

    sigma_t = armour_tension_stress(armour, effective_tension)
    u_tension = sigma_t / sigma_allow

    if (applied_radius is None) != (minimum_bend_radius is None):
        raise ValueError("give both applied_radius and minimum_bend_radius, or neither")
    not_evaluated = []
    if applied_radius is None:
        not_evaluated += ["curvature (no applied_radius)", "wire bending stress (no applied_radius)"]
    elif armour.wire_thickness == 0.0:
        not_evaluated.append("wire bending stress (no wire_thickness)")

    if applied_radius is not None and minimum_bend_radius is not None:
        if not math.isfinite(minimum_bend_radius) or minimum_bend_radius <= 0:
            raise ValueError("minimum_bend_radius must be finite and positive")
        sigma_b = armour_bending_stress(armour, applied_radius)
        u_curv = minimum_bend_radius / applied_radius
    else:
        sigma_b = u_curv = 0.0
    u_combined = (sigma_t + sigma_b) / sigma_allow

    utilisations = {
        "tension": u_tension,
        "curvature": u_curv,
        "combined": u_combined,
    }
    governing = max(utilisations, key=utilisations.get)
    passes = all(within_limit(u, 1.0) for u in utilisations.values())

    return FlexCheckResult(
        armour_stress=sigma_t,
        bending_stress=sigma_b,
        allowable_stress=sigma_allow,
        u_tension=u_tension,
        u_curvature=u_curv,
        u_combined=u_combined,
        governing=governing,
        passes=passes,
        utilisation_factor=eta,
        basis=basis,
        not_evaluated=tuple(not_evaluated),
    )
