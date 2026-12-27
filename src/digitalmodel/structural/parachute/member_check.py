"""
ABOUTME: Member and connection acceptability checks for frame analysis
ABOUTME: Von Mises, ASME combined stress, unity ratios, bolt/weld/pin checks
"""

import math
from dataclasses import dataclass
from typing import Dict, List

from digitalmodel.common.limits import within_limit
from digitalmodel.common.inputs import require_inputs


@dataclass
class MemberResult:
    """Result of member stress check."""
    member_id: int
    label: str
    von_mises_psi: float
    allowable_psi: float
    unity: float
    passed: bool


def tube_stress(
    axial: float, shear: float, moment: float,
    A: float, I: float, od: float,
) -> Dict[str, float]:
    """
    Compute stress components in a circular hollow tube member.

    Args:
        axial: Axial force (lbs, tension positive)
        shear: Shear force (lbs)
        moment: Bending moment (in-lbs)
        A: Cross-sectional area (in^2)
        I: Moment of inertia (in^4)
        od: Outer diameter (in)

    Returns:
        Dict with axial, bending, shear_avg stresses (psi)
    """
    require_inputs(  # #5364
        axial=(axial, 'finite'),
        shear=(shear, 'finite'),
        moment=(moment, 'finite'),
        A=(A, 'positive'),
        I=(I, 'positive'),
        od=(od, 'positive'),
    )
    sigma_axial = axial / A if A > 0 else 0.0
    sigma_bending = moment * (od / 2) / I if I > 0 else 0.0
    # Average shear on half the cross-section (thin-walled approx)
    tau_avg = 2.0 * shear / A if A > 0 else 0.0

    return {
        "axial": sigma_axial,
        "bending": sigma_bending,
        "shear_avg": tau_avg,
    }


def von_mises_tube(
    sigma_axial: float,
    sigma_bending: float,
    tau: float,
) -> float:
    """
    Von Mises stress for tube under combined axial + bending + shear.

    Worst case: axial and bending stresses add at extreme fiber.
    sigma_vm = sqrt((sigma_a + sigma_b)^2 + 3*tau^2)
    """
    sigma_total = abs(sigma_axial) + abs(sigma_bending)
    return math.sqrt(sigma_total**2 + 3 * tau**2)


def unity_ratio(demand: float, capacity: float) -> float:
    """Unity ratio = demand / capacity. Must be <= 1.0 to pass."""
    if capacity <= 0:
        return float("inf")
    return abs(demand) / capacity


def bolt_shear_check(
    shear_force: float,
    bolt_diameter: float,
    n_bolts: int,
    fv_allowable: float,
) -> Dict[str, float]:
    """
    Single-shear bolt check.

    Basis: average shear on the nominal shank area pi d^2/4 per bolt; no design
    standard, thread reduction or strength factor is applied.

    Args:
        shear_force: Total shear on connection (lbs)
        bolt_diameter: Bolt diameter (in)
        n_bolts: Number of bolts
        fv_allowable: Allowable shear stress (psi)

    Returns:
        Dict with shear_area, demand, capacity, unity
    """
    require_inputs(  # #5364
        shear_force=(shear_force, 'finite'),
        bolt_diameter=(bolt_diameter, 'positive'),
        n_bolts=(n_bolts, 'count'),
        fv_allowable=(fv_allowable, 'positive'),
    )
    bolt_area = math.pi / 4 * bolt_diameter**2
    total_area = bolt_area * n_bolts
    demand = abs(shear_force) / total_area if total_area > 0 else float("inf")
    capacity = fv_allowable

    return {
        "shear_area": total_area,
        "demand_psi": demand,
        "capacity_psi": capacity,
        "unity": demand / capacity if capacity > 0 else float("inf"),
    }


def weld_throat_check(
    force: float,
    weld_length: float,
    throat: float,
    fw_allowable: float,
) -> Dict[str, float]:
    """
    Fillet weld throat stress check.

    Basis: average stress P/(L a) on the effective throat area; no design
    standard or directional strength factor is applied.

    Args:
        force: Force on weld (lbs)
        weld_length: Total weld length (in)
        throat: Effective throat thickness (in)
        fw_allowable: Allowable weld stress (psi)
    """
    require_inputs(  # #5364
        force=(force, 'finite'),
        weld_length=(weld_length, 'positive'),
        throat=(throat, 'positive'),
        fw_allowable=(fw_allowable, 'positive'),
    )
    weld_area = weld_length * throat
    demand = abs(force) / weld_area if weld_area > 0 else float("inf")

    return {
        "weld_area": weld_area,
        "demand_psi": demand,
        "capacity_psi": fw_allowable,
        "unity": demand / fw_allowable if fw_allowable > 0 else float("inf"),
    }


def pin_shear_check(
    shear_force: float,
    pin_diameter: float,
    n_shear_planes: int,
    fv_allowable: float,
) -> Dict[str, float]:
    """
    Pin shear check (single or double shear).

    Args:
        shear_force: Total shear on pin (lbs)
        pin_diameter: Pin diameter (in)
        n_shear_planes: Number of shear planes (1 or 2)
        fv_allowable: Allowable shear stress (psi)
    """
    require_inputs(  # #5364
        shear_force=(shear_force, 'finite'),
        pin_diameter=(pin_diameter, 'positive'),
        n_shear_planes=(n_shear_planes, 'count'),
        fv_allowable=(fv_allowable, 'positive'),
    )
    if isinstance(n_shear_planes, bool) or n_shear_planes not in (1, 2):
        raise ValueError("n_shear_planes must be 1 or 2")
    pin_area = math.pi / 4 * pin_diameter**2
    total_area = pin_area * n_shear_planes
    demand = abs(shear_force) / total_area if total_area > 0 else float("inf")

    return {
        "shear_area": total_area,
        "demand_psi": demand,
        "capacity_psi": fv_allowable,
        "unity": demand / fv_allowable if fv_allowable > 0 else float("inf"),
    }


def check_all_members(
    member_forces: List[Dict],
    section: Dict[str, float],
    material: Dict[str, float],
) -> List[Dict]:
    """
    Run von Mises stress check on all members.

    Args:
        member_forces: List of member force dicts from frame solver
        section: Section properties dict (A, I, OD)
        material: Material dict (fy_psi)

    Returns:
        List of result dicts with unity ratios and pass/fail
    """
    fy = material["fy_psi"]
    allowable = 0.6 * fy  # ASD basis

    results = []
    for mf in member_forces:
        for key in ("axial_i", "axial_j", "shear_i", "shear_j", "moment_i", "moment_j"):
            if mf.get(key) is None or not math.isfinite(mf[key]):
                raise ValueError(f"{key} must be finite")
        # Use worst-case end (max absolute values)
        axial = max(abs(mf["axial_i"]), abs(mf["axial_j"]))
        shear = max(abs(mf["shear_i"]), abs(mf["shear_j"]))
        moment = max(abs(mf["moment_i"]), abs(mf["moment_j"]))

        stresses = tube_stress(
            axial=axial, shear=shear, moment=moment,
            A=section["A"], I=section["I"], od=section["OD"],
        )

        vm = von_mises_tube(
            sigma_axial=stresses["axial"],
            sigma_bending=stresses["bending"],
            tau=stresses["shear_avg"],
        )

        ur = unity_ratio(vm, allowable)

        results.append({
            "id": mf["id"],
            "label": mf.get("label", f"member_{mf['id']}"),
            "axial_psi": stresses["axial"],
            "bending_psi": stresses["bending"],
            "shear_psi": stresses["shear_avg"],
            "von_mises_psi": vm,
            "allowable_psi": allowable,
            "unity_vm": ur,
            "pass": within_limit(ur, 1.0),
        })

    return results
