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
  API TR 5C3 Addendum §8.4.6 requires at least 24,000 psi equivalent yield.
* **Tension** — air weight plus the largest signed end force at freely
  moving seals. Consider shut-in and evacuation with surface casing
  pressure applied or bled off. Below the tubing OD, the seal bore gives
  an upward annulus force, so only the hydrostatic column remains.

``check_production_tubing`` orchestrates the three modes and returns
``dict[str, ModeCheckResult]`` exactly like
:func:`~digitalmodel.well.tubulars.casing_design.check_production_casing`.

Casing design background: EPA Hydraulic Fracturing Technical Workshop,
Session 2, 2011, p. 8. The casing pressure exception does not apply to
SITP. Ratings use API 5C3. Free seal forces follow Southwestern Petroleum
Short Course (1975), paper 008, p. 46.

Worked golden example preserved in the tests: 2-7/8" 6.5# N80 — burst
``0.875 * 2 * 80,000 * 0.217 / 2.875 = 10,567 -> 10,570 psi`` (API rounding),
body yield ``80,000 * 1.812027 in^2 = 144,962 -> 145,000 lbf``, uniaxial
collapse ``11,165.007 psi`` before API rounding.
"""
from __future__ import annotations

import math
from dataclasses import dataclass, replace
from types import EllipsisType

from digitalmodel.common import validate as _v
from digitalmodel.well.tubulars.casing import Casing
from digitalmodel.well.tubulars.casing_design import (
    DEFAULT_GAS_GRADIENT_PSI_FT,
    DesignFactors,
    ModeCheckResult,
    STEEL_DENSITY_PPG,
    PressureProfile,
    check_burst,
    check_collapse,
    check_tension,
    fluid_column_profile,
    shut_in_tubing_pressure,
)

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
    for the gas-column translation). Omit ``packer_bore_in`` to use the tubing
    OD, where annulus pressure has no effect on the hook load. A supplied
    bore must be a positive finite real in inches. Explicit ``None`` is invalid.
    """

    td_ft: float
    packer_fluid_ppg: float
    reservoir_pressure_psi: float
    surface_casing_pressure_psi: float = 0.0
    packer_bore_in: float | EllipsisType = Ellipsis
    gas_gradient_psi_ft: float = DEFAULT_GAS_GRADIENT_PSI_FT


def check_production_tubing(
    tubing_product: Casing,
    weight_ppf: float,
    well: TubingWell,
    factors: DesignFactors = DesignFactors(),
) -> dict[str, ModeCheckResult]:
    """Run the standard production-tubing design checks for one product.

    Check shut-in burst, evacuated collapse under axial tension and the
    greatest free-seal hook load across shut-in and evacuation with and
    without surface casing pressure. Use the tubing burst factor at any SITP.

    Supply a Casing product, a TubingWell and DesignFactors. All numeric
    inputs must be finite real scalars. Weight, depth, seal bore (default
    OD) and the three mode factors must be positive. Packer fluid must be
    in [0, 65.4) ppg. Pressures, gas gradient and SITP must be nonnegative.

    Below 24,000 psi surface equivalent yield, including exhausted tensile
    yield, collapse is not established. Its rating and design factor are
    NaN and it fails. Burst and tension remain independently assessed.
    """
    if not isinstance(tubing_product, Casing):
        raise TypeError("tubing_product must be a Casing")
    if not isinstance(well, TubingWell):
        raise TypeError("well must be a TubingWell")
    if not isinstance(factors, DesignFactors):
        raise TypeError("factors must be DesignFactors")
    weight_ppf = _v.positive("weight_ppf", weight_ppf)
    td_ft = _v.positive("td_ft", well.td_ft)
    # Packer fluid at or above steel density is outside the domain
    # (0 <= ppg < 65.4); the air-weight basis no longer calls buoyancy_factor.
    fluid_ppg = _v.in_range("mud_ppg (packer_fluid_ppg)", well.packer_fluid_ppg,
                            0.0, STEEL_DENSITY_PPG, high_inclusive=False)
    bore = (tubing_product.od_in if well.packer_bore_in is Ellipsis
            else _v.positive("packer_bore_in", well.packer_bore_in))
    for mode in ("burst", "collapse", "tension"):
        _v.positive(mode, getattr(factors, mode))
    sitp = shut_in_tubing_pressure(well.reservoir_pressure_psi, td_ft,
                                   well.gas_gradient_psi_ft)
    internal = shut_in_tubing_profile(sitp, td_ft,
                                      well.gas_gradient_psi_ft)
    hydrostatic_annulus = packer_fluid_annulus_profile(fluid_ppg, td_ft)
    collapse_external = packer_fluid_annulus_profile(
        fluid_ppg, td_ft, surface_pressure_psi=well.surface_casing_pressure_psi)

    # Maximize the two independent terms in (Ap - Ao) * Po + (Ai - Ap) * Pi.
    # Applied casing pressure adds load above OD, tubing pressure below ID.
    tension_annulus = (hydrostatic_annulus if bore < tubing_product.od_in
                       else collapse_external)
    shut_in = bore < tubing_product.id_in
    tension_end_force = shut_in_piston_force_lbf(
        bore, tubing_product,
        tubing_pressure_psi=float(internal.at(td_ft)) if shut_in else 0.0,
        annulus_pressure_psi=float(tension_annulus.at(td_ft)))
    state = "shut-in" if shut_in else "evacuated"
    tension = check_tension(
        tubing_product, weight_ppf, td_ft, mud_ppg=0.0,
        extra_tension_lbf=tension_end_force, factors=factors)

    # Collapse always uses the applied annulus pressure for both load and force.
    evacuated_end_force = shut_in_piston_force_lbf(
        bore, tubing_product, tubing_pressure_psi=0.0,
        annulus_pressure_psi=float(collapse_external.at(td_ft)))
    collapse = check_collapse(
        tubing_product, collapse_external, td_ft, factors=factors,
        weight_ppf=weight_ppf, axial_end_force_lbf=evacuated_end_force)
    return {
        "burst": check_burst(tubing_product, internal, hydrostatic_annulus, td_ft, factors),
        "collapse": replace(
            collapse, load_case=f"{collapse.load_case}; air weight + evacuated free-seal end force"),
        "tension": replace(
            tension, load_case=f"air weight + {state} free-seal end force"),
    }
