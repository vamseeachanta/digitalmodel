# ABOUTME: Production tubing design checks — shut-in burst, evacuated collapse,
# ABOUTME: air weight + packer piston tension, composing casing_design.
"""Production tubing design-check layer, composing the casing primitives.

The tubing counterpart of
:mod:`~digitalmodel.well.tubulars.casing_design`: the same
:class:`~digitalmodel.well.tubulars.casing_design.PressureProfile` /
:class:`~digitalmodel.well.tubulars.casing_design.DesignFactors` /
``check_*`` machinery, applied to the production tubing load cases below:

* **Burst** — shut-in tubing: SITP at surface plus the produced-gas gradient
  down the string (internal), backed up by the packer-fluid column in the
  tubing-casing annulus (external; no credit taken for annulus surface
  pressure — conservative).
* **Collapse** — evacuated tubing (zero pressure inside, e.g. blown down or
  gas-lifted dry) against the packer-fluid annulus, optionally with a
  surface casing pressure applied on top of the annulus (conservative).
  The rating is derated per API TR 5C3 for the axial tension of the same
  free-seal balance: air weight below each depth plus the evacuated end
  force (zero tubing pressure, collapse annulus pressure at the packer).
* **Tension** — air weight plus signed end forces at freely moving seals.
  These forces already include the pressure effect of the fluid column.

``check_production_tubing`` orchestrates the three modes and returns
``dict[str, ModeCheckResult]`` exactly like
:func:`~digitalmodel.well.tubulars.casing_design.check_production_casing`.

Casing design background: EPA Hydraulic Fracturing Technical Workshop,
Session 2, 2011, p. 8. The casing pressure exception does not apply to
SITP. Ratings use API 5C3. Free seal forces follow Southwestern Petroleum
Short Course (1975), paper 008, p. 46.

Worked golden example preserved in the tests: 2-7/8" 6.5# N80 — burst
``0.875 * 2 * 80,000 * 0.217 / 2.875 = 10,567 -> 10,570 psi`` (API rounding),
body yield ``80,000 * 1.812 in^2 = 144,962 -> 145,000 lbf``, collapse
``11,160 psi``.
"""
from __future__ import annotations

import math
from dataclasses import dataclass, replace
from typing import Optional

import numpy as np

from digitalmodel.well.tubulars.casing import Casing
from digitalmodel.well.tubulars.casing_design import (
    DEFAULT_GAS_GRADIENT_PSI_FT,
    DesignFactors,
    ModeCheckResult,
    STEEL_DENSITY_PPG,
    PressureProfile,
    check_burst,
    collapse_pressure_under_tension,
    check_collapse,
    check_tension,
    fluid_column_profile,
    shut_in_tubing_pressure,
)
from digitalmodel.common import validate as _v

SOURCE_REFERENCE = (
    "EPA Hydraulic Fracturing Technical Workshop, Session 2, 2011, p. 8, "
    "API 5C3 and Southwestern Petroleum Short Course (1975), paper 008, p. 46"
)


# ---------------------------------------------------------------------------
# Load-case profile builders
# ---------------------------------------------------------------------------
def shut_in_tubing_profile(
    sitp_psi: float,
    td_ft: float,
    gas_gradient_psi_ft: float = DEFAULT_GAS_GRADIENT_PSI_FT,
) -> PressureProfile:
    """Internal shut-in tubing profile: surface SITP + gas gradient down.

    A shut-in producer holds the shut-in tubing pressure at surface with the
    produced-gas column below, so the internal pressure at depth ``z`` is
    ``SITP + G_gas * z``.  Use
    :func:`~digitalmodel.well.tubulars.casing_design.shut_in_tubing_pressure`
    to derive the SITP from a reservoir pressure.
    """
    if td_ft <= 0.0:
        raise ValueError("td_ft must be positive")
    _v.non_negative("sitp_psi", sitp_psi)
    _v.non_negative("gas_gradient_psi_ft", gas_gradient_psi_ft)
    return PressureProfile(
        (0.0, td_ft),
        (sitp_psi, sitp_psi + gas_gradient_psi_ft * td_ft),
        "shut-in tubing (SITP on gas gradient)",
    )


def packer_fluid_annulus_profile(
    packer_fluid_ppg: float,
    td_ft: float,
    surface_pressure_psi: float = 0.0,
) -> PressureProfile:
    """Packer-fluid column in the tubing-casing annulus.

    Optionally pressurized on top by an applied surface casing pressure
    (``surface_pressure_psi``) — used as the collapse load on the tubing.
    """
    p = fluid_column_profile(packer_fluid_ppg, td_ft,
                             surface_pressure_psi=surface_pressure_psi)
    return PressureProfile(p.depths_ft, p.pressures_psi,
                           "packer-fluid annulus")


# ---------------------------------------------------------------------------
# Packer piston force
# ---------------------------------------------------------------------------
def shut_in_piston_force_lbf(
    packer_bore_in: float,
    tubing_product: Casing,
    tubing_pressure_psi: float,
    annulus_pressure_psi: float = 0.0,
) -> float:
    """Shut-in piston force on the tubing at the packer bore, lbf.

    For free seals, positive force adds to surface tension. Annulus pressure
    acts down on the seal area outside the OD and tubing pressure acts up
    on the seal area outside the ID. Use both pressures at packer depth.
    """
    _v.positive("packer_bore_in", packer_bore_in)
    _v.non_negative("tubing_pressure_psi", tubing_pressure_psi)
    _v.non_negative("annulus_pressure_psi", annulus_pressure_psi)
    ap = math.pi / 4.0 * packer_bore_in ** 2
    ai = math.pi / 4.0 * tubing_product.id_in ** 2
    ao = math.pi / 4.0 * tubing_product.od_in ** 2
    return (ap - ao) * annulus_pressure_psi - (ap - ai) * tubing_pressure_psi


# ---------------------------------------------------------------------------
# Orchestrated design check
# ---------------------------------------------------------------------------
@dataclass(frozen=True)
class TubingWell:
    """The well-side inputs for a production tubing design check.

    ``td_ft`` is the tubing setting / packer depth (assumed at the reservoir
    for the gas-column translation).  ``packer_bore_in`` defaults to the
    tubing OD when not given, reducing the piston force to the shut-in
    ``dP * A`` term on the tubing wall.
    """

    td_ft: float
    packer_fluid_ppg: float
    reservoir_pressure_psi: float
    surface_casing_pressure_psi: float = 0.0
    packer_bore_in: Optional[float] = None
    gas_gradient_psi_ft: float = DEFAULT_GAS_GRADIENT_PSI_FT


def check_production_tubing(
    tubing_product: Casing,
    weight_ppf: float,
    well: TubingWell,
    factors: DesignFactors = DesignFactors(),
) -> dict[str, ModeCheckResult]:
    """Run the standard production-tubing design checks for one product.

    Check shut-in burst, evacuated collapse under axial tension and
    free-seal hook load. Use the specified tubing burst factor at any SITP.

    Input domain: ``weight_ppf`` and every design factor finite and
    positive; ``well.packer_fluid_ppg`` in ``[0, 65.4)``; the well pressures
    and depths as checked by the profile and piston builders. Booleans,
    NaN, None, complex and text are refused. The collapse rating is derated
    for the evacuated free-seal axial load (air weight below each depth plus
    the end force at zero tubing pressure). When the surface equivalent
    yield falls below the API 5C3 regime range, collapse is reported as not
    established: ``rating`` and ``min_design_factor`` are NaN and
    ``passes`` is False.
    """
    _v.positive("weight_ppf", weight_ppf)
    # Packer fluid at or above steel density is outside the domain
    # (0 <= ppg < 65.4); the air-weight basis no longer calls buoyancy_factor.
    _v.in_range("mud_ppg (packer_fluid_ppg)", well.packer_fluid_ppg, 0.0,
                STEEL_DENSITY_PPG, high_inclusive=False)
    for mode in ("burst", "collapse", "tension"):
        _v.positive(mode, getattr(factors, mode))
    sitp = shut_in_tubing_pressure(well.reservoir_pressure_psi, well.td_ft,
                                   well.gas_gradient_psi_ft)
    internal = shut_in_tubing_profile(sitp, well.td_ft,
                                      well.gas_gradient_psi_ft)
    burst_backup = packer_fluid_annulus_profile(well.packer_fluid_ppg,
                                                well.td_ft)
    collapse_external = packer_fluid_annulus_profile(
        well.packer_fluid_ppg, well.td_ft,
        surface_pressure_psi=well.surface_casing_pressure_psi)

    bore = (well.packer_bore_in if well.packer_bore_in is not None
            else tubing_product.od_in)
    piston = shut_in_piston_force_lbf(
        bore, tubing_product,
        tubing_pressure_psi=float(internal.at(well.td_ft)),
        annulus_pressure_psi=float(collapse_external.at(well.td_ft)))

    # Evacuated tubing: zero tubing pressure, collapse annulus at the packer.
    evacuated_end_force = shut_in_piston_force_lbf(
        bore, tubing_product, tubing_pressure_psi=0.0,
        annulus_pressure_psi=float(collapse_external.at(well.td_ft)))

    tension = check_tension(tubing_product, weight_ppf, well.td_ft, mud_ppg=0.0,
                            extra_tension_lbf=piston, factors=factors)
    collapse_case = "air weight + evacuated free-seal end force"
    # Axial stress is largest at surface. Where its equivalent yield leaves
    # the API 5C3 regime range (collapse_pressure refuses below ~17,302 psi),
    # collapse resistance is not established, so the check fails closed
    # instead of hiding the burst and tension results behind an exception.
    surface_stress = ((weight_ppf * well.td_ft + evacuated_end_force)
                      / tubing_product.metal_area_in2)
    try:
        collapse_pressure_under_tension(
            tubing_product.od_in, tubing_product.wt_in,
            tubing_product.grade.min_yield_psi, surface_stress)
    except ValueError as exc:
        collapse = ModeCheckResult(
            mode="collapse", rating=math.nan,
            max_load=float(np.max(collapse_external.at(
                np.array([0.0, well.td_ft])))),
            min_design_factor=math.nan, governing_depth_ft=0.0,
            required_design_factor=factors.collapse, passes=False,
            load_case=(f"{collapse_external.label}; {collapse_case}; "
                       f"collapse resistance not established: {exc}"))
    else:
        collapse = check_collapse(
            tubing_product, collapse_external, well.td_ft, factors=factors,
            weight_ppf=weight_ppf, axial_end_force_lbf=evacuated_end_force)
        collapse = replace(
            collapse, load_case=f"{collapse.load_case}; {collapse_case}")
    return {
        "burst": check_burst(tubing_product, internal, burst_backup, well.td_ft, factors),
        "collapse": collapse,
        "tension": replace(tension, load_case="air weight + free-seal pressure forces"),
    }
