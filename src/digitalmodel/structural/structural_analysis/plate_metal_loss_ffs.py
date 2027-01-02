# ABOUTME: Metal-loss Fitness-For-Service (FFS) layer for plates and stiffened
# ABOUTME: panels: thins the section, re-runs the VALIDATED buckling check, reports verdict.
"""
Plate / Stiffened-Panel Metal-Loss Fitness-For-Service
======================================================

A thin Fitness-For-Service (FFS) layer that sits *on top of* the validated
DNV-RP-C201 buckling solvers in :mod:`digitalmodel.structural.structural_analysis`.
It does **not** re-implement any buckling physics. Instead it:

1. reduces the plate thickness to account for measured metal loss plus a
   future-corrosion allowance (FCA), and
2. re-runs the validated buckling check at the reduced thickness, comparing the
   utilisation and critical (buckling) stress against the un-corroded
   ("nominal") section.

This mirrors the structure of an API 579-1 / ASME FFS-1 assessment (the
controlling buckling utilisation replacing a stress-based RSF):

- **Level 1 (general / uniform metal loss)** -- the whole plate field loses
  thickness uniformly; ``assess_plate_uniform_loss`` /
  ``assess_panel_uniform_loss``.
- **Level 2 (local metal loss)** -- a localized thinned patch;
  ``assess_plate_local_loss``. The patch is idealised as an isolated,
  simply-supported plate field of the patch dimensions at the reduced
  thickness. The intact full plate must also pass.

Key reported quantities (see :class:`MetalLossFFSResult`):

- ``utilization``            -- buckling utilisation at the reduced thickness.
- ``utilization_original``   -- buckling utilisation of the nominal section.
- ``capacity_retained_frac`` -- fraction of buckling capacity retained
  (see each assessment for the load basis).
- ``max_acceptable_loss_mm`` -- the largest *metal loss* (excluding FCA) for
  which the section still passes (utilisation <= 1.0) at the given stress.
- ``not_evaluated``          -- applied inputs the buckling check accepted but
  did not evaluate: ``("sigma_y",)`` for a plate route with nonzero
  ``sigma_y`` (no biaxial interaction, #6739). The numbers above then cover
  only ``sigma_x`` and ``tau``. The panel routes refuse a nonzero ``sigma_y``.

Every stress, thickness, loss, patch and tolerance input, and each material
property the buckling check uses (yield strength, Young's modulus, Poisson's
ratio), is a real, finite scalar (NumPy integers accepted); bool, None, NaN,
infinity, complex, text and masked values are refused. Ultimate strength and
density are not used here and are left to ``MaterialProperties``.

Units are consistent with the rest of ``structural_analysis``: lengths/thickness
in mm, stresses in MPa.
"""

import math
from dataclasses import dataclass, field
from typing import Dict, Optional, Tuple

from digitalmodel.common import validate as _v

from digitalmodel.common.limits import within_limit

from .models import MaterialProperties, PlateGeometry
from .buckling import PlateBucklingAnalyzer
from .panel_buckling import (
    StiffenedPanelBucklingAnalyzer,
    StiffenedPanelGeometry,
    StiffenerGeometry,
)
from digitalmodel.codes import API_579, DNV_RP_C201


# This layer only orchestrates the validated buckling solvers; it adds no new
# (unvalidated) closed-form physics of its own.
PRELIMINARY = False

# FFS framing (API 579-style screening) over the validated DNV-RP-C201 capacity.
_METAL_LOSS_FFS_CODE = f"{API_579.label}; {DNV_RP_C201.label} (capacity basis)"


@dataclass
class MetalLossFFSResult:
    """Result of a metal-loss FFS assessment.

    ``mode`` is populated for a plate assessment; ``governing_mode`` is populated
    for a stiffened-panel assessment (the most-utilised of plate-field / column /
    torsional). The other is left ``None``.
    """

    level: int                          # 1 (uniform) or 2 (local)
    remaining_thickness_mm: float       # t_nominal - metal_loss - FCA
    utilization: float                  # at the reduced thickness
    utilization_original: float         # nominal (un-corroded) section
    capacity_retained_frac: Optional[float]
    passes: bool
    mode: Optional[str] = None              # plate buckling mode
    governing_mode: Optional[str] = None    # panel governing mode
    max_acceptable_loss_mm: Optional[float] = None
    details: Dict = field(default_factory=dict)
    code_reference: str = _METAL_LOSS_FFS_CODE  # FFS framing + capacity basis
    # Applied inputs the buckling check accepted but did not evaluate, e.g.
    # ("sigma_y",) for a plate route with nonzero sigma_y. utilization, passes
    # and max_acceptable_loss_mm then cover only the evaluated inputs (#6739).
    not_evaluated: Tuple[str, ...] = ()


# ---------------------------------------------------------------------------
# Input validation helpers
# ---------------------------------------------------------------------------
def _positive(**values: float) -> None:
    for name, value in values.items():
        _v.positive(name, value)


def _validate_buckling_inputs(geometry, material, sigma_x, sigma_y, tau, gamma_m):
    _positive(yield_strength=material.yield_strength,
              youngs_modulus=material.youngs_modulus, gamma_m=gamma_m)
    # in_range refuses bool: a chained compare read False as nu = 0 (#6885 read).
    _v.in_range("poissons_ratio", material.poissons_ratio, -1, 0.5,
                low_inclusive=False)
    _v.non_negative("sigma_x", sigma_x)
    for name, value in (("sigma_y", sigma_y), ("tau", tau)):
        _v.finite(name, value)
    if isinstance(geometry, StiffenedPanelGeometry):
        stiffener = geometry.stiffener
        _positive(plate_length=geometry.plate_length, plate_thickness=geometry.plate_thickness,
                  spacing=stiffener.spacing, web_height=stiffener.web_height,
                  web_thickness=stiffener.web_thickness,
                  torsional_restraint_spacing=geometry.torsional_restraint_spacing)
        if stiffener.section_type != "flatbar":
            _positive(flange_width=stiffener.flange_width, flange_thickness=stiffener.flange_thickness)
    else:
        _positive(length=geometry.length, width=geometry.width, thickness=geometry.thickness)


def _validate_loss_inputs(t_nominal: float, metal_loss_mm: float, fca_mm: float) -> float:
    """Validate metal-loss inputs and return the remaining thickness (mm).

    Raises ``ValueError`` if any input is negative or if the remaining wall
    thickness (``t_nominal - metal_loss - fca``) is not strictly positive --
    a non-positive remaining wall is a perforation, not a buckling problem.
    """
    t_nominal = _v.positive("t_nominal", t_nominal)
    loss = _v.non_negative("metal_loss_mm", metal_loss_mm)
    allowance = _v.non_negative("fca_mm", fca_mm)
    t_rem = t_nominal - (loss + allowance)
    if t_rem <= math.ulp(t_nominal):
        raise ValueError(
            f"remaining thickness <= 0 (t_nominal={t_nominal}, "
            f"metal_loss={metal_loss_mm}, fca={fca_mm}); the wall is fully "
            "consumed -- buckling FFS does not apply."
        )
    return t_rem


# ---------------------------------------------------------------------------
# Evaluators (thin wrappers returning
# (utilisation, critical_stress, mode, not_evaluated))
# ---------------------------------------------------------------------------
def _plate_eval(material, geometry, t, sigma_x, sigma_y, tau, gamma_m):
    res = PlateBucklingAnalyzer(material).check_plate_buckling(
        PlateGeometry(geometry.length, geometry.width, t),
        sigma_x, sigma_y=sigma_y, tau=tau, gamma_m=gamma_m,
    )
    return (float(res.utilization), float(res.critical_stress), res.mode,
            tuple(res.not_evaluated))


def _panel_eval(material, panel, t, sigma_x, sigma_y, tau, gamma_m):
    thinned = StiffenedPanelGeometry(
        plate_length=panel.plate_length,
        plate_thickness=t,
        stiffener=panel.stiffener,
        torsional_restraint_spacing=panel.torsional_restraint_spacing,
    )
    res = StiffenedPanelBucklingAnalyzer(material).check_panel(
        thinned, sigma_x, sigma_y=sigma_y, tau=tau, gamma_m=gamma_m,
    )
    # check_panel refuses a nonzero sigma_y here (no girder flag is passed),
    # so every input it returns a result for was evaluated.
    return (float(res.utilization), float(res.critical_stress),
            res.governing_mode, ())


# ---------------------------------------------------------------------------
# Level 1 -- uniform / general metal loss
# ---------------------------------------------------------------------------
def assess_plate_uniform_loss(
    geometry: PlateGeometry,
    material: MaterialProperties,
    metal_loss_mm: float,
    fca_mm: float = 0.0,
    sigma_x: float = 0.0,
    sigma_y: float = 0.0,
    tau: float = 0.0,
    gamma_m: float = 1.15,
) -> MetalLossFFSResult:
    """Level-1 (uniform) metal-loss FFS for an unstiffened plate field.

    ``t_rem = thickness - metal_loss_mm - fca_mm`` (raises if <= 0). The
    validated :class:`PlateBucklingAnalyzer` check is re-run at ``t_rem`` and
    compared with the nominal section.

    ``capacity_retained_frac = critical_stress(t_rem) / critical_stress(t_nom)``
    -- the ratio of the (Johnson-Ostenfeld corrected) buckling stresses. Because
    that critical stress is monotonically increasing in thickness, the retained
    fraction is in ``(0, 1]`` and decreases monotonically with metal loss.
    """
    _validate_buckling_inputs(geometry, material, sigma_x, sigma_y, tau, gamma_m)
    t_nom = geometry.thickness
    t_rem = _validate_loss_inputs(t_nom, metal_loss_mm, fca_mm)

    util, sigma_cr, mode, not_eval = _plate_eval(
        material, geometry, t_rem, sigma_x, sigma_y, tau, gamma_m)
    util0, sigma_cr0, _, _ = _plate_eval(
        material, geometry, t_nom, sigma_x, sigma_y, tau, gamma_m)

    capacity_retained = sigma_cr / sigma_cr0 if sigma_cr0 > 0 else 0.0

    max_loss = max_acceptable_loss(
        geometry, material, sigma_x, sigma_y=sigma_y, tau=tau,
        gamma_m=gamma_m, fca_mm=fca_mm, is_panel=False)

    return MetalLossFFSResult(
        level=1,
        remaining_thickness_mm=t_rem,
        utilization=util,
        utilization_original=util0,
        capacity_retained_frac=float(capacity_retained),
        passes=bool(within_limit(util, 1.0)),
        mode=mode,
        governing_mode=None,
        max_acceptable_loss_mm=max_loss["metal_loss_mm"],
        not_evaluated=not_eval,
        details={
            "kind": "plate_uniform",
            "nominal_thickness_mm": t_nom,
            "metal_loss_mm": metal_loss_mm,
            "fca_mm": fca_mm,
            "critical_stress_reduced_MPa": sigma_cr,
            "critical_stress_nominal_MPa": sigma_cr0,
            "max_acceptable_loss_pct": max_loss["metal_loss_pct"],
            "standard": "DNV-RP-C201 (buckling) + ASME FFS-1-style screening",
            "preliminary": PRELIMINARY,
            "not_evaluated": list(not_eval),
        },
    )


def assess_panel_uniform_loss(
    panel: StiffenedPanelGeometry,
    material: MaterialProperties,
    metal_loss_mm: float,
    fca_mm: float = 0.0,
    sigma_x: float = 0.0,
    sigma_y: float = 0.0,
    tau: float = 0.0,
    gamma_m: float = 1.15,
) -> MetalLossFFSResult:
    """Level-1 (uniform) metal-loss FFS for a stiffened panel.

    Only the *plate field* thickness is reduced (the stiffener cross-section is
    assumed protected / not measured here); the validated
    :class:`StiffenedPanelBucklingAnalyzer` re-screens all three modes
    (plate-field, overall column, stiffener tripping) at the reduced plate
    thickness and reports the governing one.

    Retention compares limiting axial forces at constant applied shear to
    axial stress ratio. Pure shear compares limiting shear stresses. With no
    applied load there is no loading direction and the ratio is undefined.
    """
    _validate_buckling_inputs(panel, material, sigma_x, sigma_y, tau, gamma_m)
    t_nom = panel.plate_thickness
    t_rem = _validate_loss_inputs(t_nom, metal_loss_mm, fca_mm)

    util, crit, gov_mode, not_eval = _panel_eval(
        material, panel, t_rem, sigma_x, sigma_y, tau, gamma_m)
    util0, crit0, gov_mode0, _ = _panel_eval(
        material, panel, t_nom, sigma_x, sigma_y, tau, gamma_m)

    capacity_retained = None
    if sigma_x or tau:
        sigma_x = float(sigma_x)
        tau = float(tau)

        def capacity(t):
            # Recheck each mode at proportional load, including the quadratic
            # shear term and the load-dependent restraint against tripping.
            def passes(scale):
                utilization = _panel_eval(material, panel, t, sigma_x * scale,
                                          sigma_y, tau * scale, gamma_m)[0]
                return within_limit(utilization, 1.0)

            # Yield bounds the plate resistance in both compression and shear.
            lo = 0.0
            hi = material.yield_strength / (gamma_m * max(sigma_x, abs(tau)))
            for _ in range(48):
                mid = (lo + hi) / 2
                if passes(mid):
                    lo = mid
                else:
                    hi = mid
            if sigma_x:
                st = panel.stiffener
                area = (st.spacing * t + st.web_height * st.web_thickness
                        + st.flange_width * st.flange_thickness)
                return lo * sigma_x * area
            return lo * abs(tau)

        nominal = capacity(t_nom)
        if nominal > 0:
            capacity_retained = capacity(t_rem) / nominal

    max_loss = max_acceptable_loss(
        panel, material, sigma_x, sigma_y=sigma_y, tau=tau,
        gamma_m=gamma_m, fca_mm=fca_mm, is_panel=True)

    return MetalLossFFSResult(
        level=1,
        remaining_thickness_mm=t_rem,
        utilization=util,
        utilization_original=util0,
        capacity_retained_frac=capacity_retained,
        passes=bool(within_limit(util, 1.0)),
        mode=None,
        governing_mode=gov_mode,
        max_acceptable_loss_mm=max_loss["metal_loss_mm"],
        not_evaluated=not_eval,
        details={
            "kind": "panel_uniform",
            "nominal_plate_thickness_mm": t_nom,
            "metal_loss_mm": metal_loss_mm,
            "fca_mm": fca_mm,
            "governing_mode_nominal": gov_mode0,
            "governing_mode_changed": bool(gov_mode != gov_mode0),
            "critical_stress_reduced_MPa": crit,
            "critical_stress_nominal_MPa": crit0,
            "max_acceptable_loss_pct": max_loss["metal_loss_pct"],
            "standard": "DNV-RP-C201 (buckling) + ASME FFS-1-style screening",
            "preliminary": PRELIMINARY,
            "not_evaluated": list(not_eval),
        },
    )


# ---------------------------------------------------------------------------
# Maximum acceptable metal loss (bisection on the loss giving utilisation = 1)
# ---------------------------------------------------------------------------
def max_acceptable_loss(
    geometry,
    material: MaterialProperties,
    sigma_x: float,
    sigma_y: float = 0.0,
    tau: float = 0.0,
    gamma_m: float = 1.15,
    fca_mm: float = 0.0,
    is_panel: bool = False,
    tol_mm: float = 1e-4,
) -> Dict:
    """Largest *metal loss* (mm, excluding FCA) for which utilisation <= 1.0.

    Bisects on metal loss over ``[0, t_nominal - fca)``. Returns a dict with:

    - ``metal_loss_mm`` -- the acceptable metal loss,
    - ``metal_loss_pct`` -- the same as a percentage of nominal thickness,
    - ``remaining_thickness_mm`` -- ``t_nominal - metal_loss - fca``,
    - ``limited_by`` -- ``"buckling"`` (utilisation limit reached) or
      ``"already_failing"`` (the nominal/zero-loss section already fails) or
      ``"perforation"`` (the section passes right down to the wall limit set by
      FCA, so loss is bounded by geometry not buckling),
    - ``not_evaluated`` -- applied inputs the buckling check did not evaluate
      (``["sigma_y"]`` for a plate with nonzero ``sigma_y``, #6739); the loss
      then covers only the evaluated inputs.

    The plate check is monotone. For panels, scan from the thin end to
    bracket the last passing interval before refining its edge to tol_mm.
    """
    t_nom = geometry.plate_thickness if is_panel else geometry.thickness
    _validate_buckling_inputs(geometry, material, sigma_x, sigma_y, tau, gamma_m)
    _positive(tol_mm=tol_mm)
    fca_mm = _v.non_negative("fca_mm", fca_mm)
    if fca_mm >= t_nom:
        raise ValueError(
            f"fca_mm must be finite and in [0, {t_nom})")

    evaluator = _panel_eval if is_panel else _plate_eval

    def util_at_loss(loss):
        t = t_nom - (loss + fca_mm)
        u, _, _, _ = evaluator(material, geometry, t, sigma_x, sigma_y, tau, gamma_m)
        return u

    # Inputs the buckling check does not evaluate (sigma_y on a plate, #6739);
    # the loss found below covers only the evaluated inputs.
    not_eval = list(evaluator(
        material, geometry, t_nom - fca_mm, sigma_x, sigma_y, tau, gamma_m)[3])

    # Loss budget: from 0 up to (but not including) the perforation limit.
    hi_limit = t_nom - fca_mm
    eps = min(tol_mm, hi_limit * 1e-6)

    lo, hi = 0.0, hi_limit - eps
    if is_panel:
        # A thinning panel can shed axial force faster than its resistance
        # falls. Start at the plate-field limit, beyond which no mode can pass.
        field = PlateGeometry(geometry.plate_length, geometry.stiffener.spacing, t_nom)
        bound = max_acceptable_loss(field, material, sigma_x, sigma_y, tau,
                                    gamma_m, fca_mm, tol_mm=tol_mm)
        # Include the plate crossing itself even for a narrow passing band.
        upper = bound["metal_loss_mm"]
        hi = min(hi, upper + tol_mm)
        for i in range(257):
            lo = upper * (1 - i / 256)
            if util_at_loss(lo) <= 1.0:
                break
            hi = lo

    if util_at_loss(lo) > 1.0:
        return {
            "metal_loss_mm": 0.0,
            "metal_loss_pct": 0.0,
            "remaining_thickness_mm": t_nom - fca_mm,
            "limited_by": "already_failing",
            "not_evaluated": not_eval,
        }

    # Does it still pass right up against the perforation limit?
    if util_at_loss(hi_limit - eps) <= 1.0:
        loss = hi_limit - eps
        return {
            "metal_loss_mm": float(loss),
            "metal_loss_pct": float(100.0 * loss / t_nom),
            "remaining_thickness_mm": float(t_nom - loss - fca_mm),
            "limited_by": "perforation",
            "not_evaluated": not_eval,
        }

    # Bisect for the utilisation = 1 crossing. lo passes, hi fails.
    while hi - lo > tol_mm:
        mid = 0.5 * (lo + hi)
        if util_at_loss(mid) <= 1.0:
            lo = mid
        else:
            hi = mid

    loss = lo  # largest loss that still passes
    return {
        "metal_loss_mm": float(loss),
        "metal_loss_pct": float(100.0 * loss / t_nom),
        "remaining_thickness_mm": float(t_nom - loss - fca_mm),
        "limited_by": "buckling",
        "not_evaluated": not_eval,
    }


# ---------------------------------------------------------------------------
# Level 2 -- local metal-loss patch
# ---------------------------------------------------------------------------
def assess_plate_local_loss(
    geometry: PlateGeometry,
    material: MaterialProperties,
    metal_loss_mm: float,
    patch_length_mm: float,
    patch_width_mm: float,
    fca_mm: float = 0.0,
    sigma_x: float = 0.0,
    sigma_y: float = 0.0,
    tau: float = 0.0,
    gamma_m: float = 1.15,
) -> MetalLossFFSResult:
    """Level-2 (local) metal-loss FFS for an unstiffened plate field.

    A localized thinned patch of plan dimensions ``patch_length_mm`` x
    ``patch_width_mm`` has lost ``metal_loss_mm`` of wall. The patch is modelled
    as an **isolated, simply-supported plate field of the patch dimensions at
    the reduced thickness** ``t_rem = thickness - metal_loss - fca`` and run
    through the validated :class:`PlateBucklingAnalyzer`.

    Screen both the intact full plate and the reduced patch. The higher
    utilisation governs. Retention compares patch critical stresses at the
    two thicknesses. Edge restraint and redistribution are not established.
    """
    _validate_buckling_inputs(geometry, material, sigma_x, sigma_y, tau, gamma_m)
    _positive(patch_length_mm=patch_length_mm, patch_width_mm=patch_width_mm)
    if patch_length_mm > geometry.length:
        raise ValueError("patch_length_mm must not exceed plate length")
    if patch_width_mm > geometry.width:
        raise ValueError("patch_width_mm must not exceed plate width")

    t_nom = geometry.thickness
    t_rem = _validate_loss_inputs(t_nom, metal_loss_mm, fca_mm)

    patch = PlateGeometry(patch_length_mm, patch_width_mm, t_nom)
    util, sigma_cr, mode, not_eval = _plate_eval(
        material, patch, t_rem, sigma_x, sigma_y, tau, gamma_m)
    # Reference: the same patch field, intact (nominal thickness).
    util0, sigma_cr0, _, _ = _plate_eval(
        material, patch, t_nom, sigma_x, sigma_y, tau, gamma_m)
    # The patch cannot provide restraint to a failing full plate.
    full_util0, _, _, _ = _plate_eval(
        material, geometry, t_nom, sigma_x, sigma_y, tau, gamma_m)

    capacity_retained = sigma_cr / sigma_cr0 if sigma_cr0 > 0 else 0.0

    # Max acceptable loss *for this patch geometry* (patch held fixed).
    max_loss = max_acceptable_loss(
        patch, material, sigma_x, sigma_y=sigma_y, tau=tau,
        gamma_m=gamma_m, fca_mm=fca_mm, is_panel=False)

    patch_util = util
    util = max(util, full_util0)
    util0 = max(util0, full_util0)
    if not within_limit(full_util0, 1.0):
        max_loss["metal_loss_mm"] = 0.0

    return MetalLossFFSResult(
        level=2,
        remaining_thickness_mm=t_rem,
        utilization=util,
        utilization_original=util0,
        capacity_retained_frac=float(capacity_retained),
        passes=bool(within_limit(util, 1.0)),
        mode=mode,
        governing_mode=None,
        max_acceptable_loss_mm=max_loss["metal_loss_mm"],
        not_evaluated=not_eval,
        details={
            "kind": "plate_local_patch",
            "nominal_thickness_mm": t_nom,
            "metal_loss_mm": metal_loss_mm,
            "fca_mm": fca_mm,
            "patch_length_mm": patch_length_mm,
            "patch_width_mm": patch_width_mm,
            "full_plate_nominal_utilization": full_util0,
            "model": "isolated simply-supported plate field of patch size at t_rem",
            "patch_utilization": patch_util,
            "model_note": "Full plate and patch checked separately. Edge restraint not established.",
            "critical_stress_reduced_MPa": sigma_cr,
            "critical_stress_nominal_MPa": sigma_cr0,
            "standard": "DNV-RP-C201 (buckling) + ASME FFS-1-style screening",
            "preliminary": PRELIMINARY,
            "not_evaluated": list(not_eval),
        },
    )
