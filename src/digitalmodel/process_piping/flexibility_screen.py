"""Pipe wall thickness and guided-cantilever flexibility screen (#8064).

One straight run between two anchors grows by free thermal expansion. The
growth is taken up by expansion legs perpendicular to the run (an expansion
loop lists both of its legs; a single offset lists one). The screen returns the
required wall and MAWP, the free growth, the guided-cantilever leg length that
keeps the displacement stress range within the allowable, the anchor force, and
a flag where the B31.3 319.4.1 exemption is not met and a formal stress
analysis is needed. Units: mm, m, MPa, bar(g), kN, degC. Screening result only;
a qualified piping engineer checks it before use.

Method
* Wall: ASME B31.3-2024 304.1.2(a) eq. (3a), t = PD/[2(SEW+PY)], through
  ``process_piping.pressure.pressure_thickness`` (this module does not repeat
  the equation). Ordered minimum = (t + c)/(1 - mill undertolerance).
  MAWP inverts eq. (3a) on the available wall t_a = T(1 - mill) - c:
  P = 2SEW t_a / (D - 2Y t_a). MAWP is None outside the inverse limits
  checked by mawp_from_wall (t_a < D/6 and P/(SE) <= 0.385).
* Growth: delta = L alpha (T_design - T_install) through
  ``subsea.pipeline.thermal_expansion.free_thermal_expansion`` (the Deckhand
  ``thermal_growth`` tool ports that function).
* Allowable displacement stress range: ASME B31.3 302.3.5(d) eq. (1a),
  SA = f(1.25 Sc + 0.25 Sh). This screen assumes a 138 MPa cap on each
  stress for displacement only and takes no credit for unused sustained
  margin. Cycle estimates use the 2022 curve by default or the legacy
  2020 curve on request, with a screening ceiling of 1.0. Exemption requires a caller-confirmed edition factor.
* Guided cantilever after M. W. Kellogg Co., Design of Piping Systems (2nd ed.,
  Wiley, 1956): a leg of length L with both ends held against rotation and one
  end displaced by delta has end moment M = 6EI delta/L^2, so the bending stress
  is S = M/Z = 3ED delta/L^2 and the leg needed is L = sqrt(3ED delta/SA) (in US
  units L[ft] = sqrt(3E D delta/(144 SA)) with psi and in). n legs in series
  carry one lateral force F = 12EI delta/sum(L^3); leg i deflects in proportion
  to L_i^3 and the longest leg has the largest stress,
  S_max = 3ED delta L_max/sum(L^3). The required length is quoted for n equal
  legs, L = sqrt(3ED delta/(n SA)). Bend flexibility factors, stress
  intensification and the bending of the run itself are not included.
* Anchor force: the guided-cantilever lateral force F above. With no leg the
  run is fully restrained and F = E A alpha dT (reported for every case).
* Exemption from formal analysis (assumed ASME B31.3 319.4.1(c) eq. (16),
  pending confirmation against the governing edition): D y/(L - U)^2 <=
  K1 = 208 000 SA/Ea. D and resultant displacement y are in mm. Developed
  length L and straight-line anchor distance U are in m. The screen evaluates
  only an assumed symmetric two-leg loop, with equal legs in opposite directions
  and U = anchor_spacing_m. Other layouts may also return to the anchor line.
  They require formal analysis here, as does a straight run where L = U.
  In these cases eq16_assessed is False and eq16_value is None. The
  guided-cantilever displacement stress is still reported for every
  configuration.

No allowable stress, modulus, expansion coefficient, quality or weld factor and
no Y coefficient is built in: the caller gives them from the governing code
table or material specification. Clause numbers for 302.3.5 and 319.4.1 are as
the caller's B31.3 edition gives them; their edition is not checked here.
"""

from __future__ import annotations

import math
from numbers import Real
from typing import Any, Mapping, Sequence

from digitalmodel.process_piping.pipe_flexibility import mawp_from_wall
from digitalmodel.process_piping.pressure import PressureDesign, pressure_thickness
from digitalmodel.subsea.pipeline.thermal_expansion import free_thermal_expansion

MATERIAL_KEYS = (
    "allowable_stress_hot_mpa",
    "allowable_stress_cold_mpa",
    "elastic_modulus_mpa",
    "expansion_coefficient_per_c",
    "quality_factor",
    "weld_strength_factor",
    "y",
)
K1_SI = 208000.0  # Assumed B31.3 319.4.1(c) eq. (16) constant, D and y in mm, L and U in m
F_MIN, F_MAX = 0.15, 1.0
DISPLACEMENT_CAP_MPA = 138.0  # Assumed from the 2022 comparison in docs/domains/fatigue

SCREENING_NOTICE = (
    "Screening result only: no bend flexibility, stress intensification, sustained "
    "or occasional stress is computed. A qualified piping engineer checks it before use."
)
REFERENCES = (
    "ASME B31.3-2024 304.1.1; 304.1.2(a) eq. (3a): wall for internal pressure, as "
    "implemented by digitalmodel process_piping.pressure.pressure_thickness",
    "ASME B31.3 302.3.5(d) eq. (1a), SA = f(1.25Sc + 0.25Sh). Assumed 138 MPa "
    "cap on Sc and Sh for displacement from the Stressman 2022 comparison. "
    "Cycle curves per Paulin Research, ASME B31 Piping Updates for Stress Range Factors.",
    "ASME B31.3 319.4.1(c) eq. (16) assumed for U (anchor distance) and SI limit, "
    "D y/(L - U)^2 <= 208000 SA/Ea (SI) (edition not checked)",
    "M. W. Kellogg Co., Design of Piping Systems, 2nd ed. (Wiley, 1956): guided "
    "cantilever, S = 3ED delta/L^2",
    "OpenStax University Physics Volume 2, section 1.3, eq. 1.2: free growth L alpha dT, "
    "as implemented by digitalmodel free_thermal_expansion",
)


def _real(name: str, value: Any, *, positive: bool = False, non_negative: bool = False) -> float:
    if isinstance(value, bool) or not isinstance(value, Real):
        raise TypeError(f"{name} must be a real number, got {value!r}")
    try:
        x = float(value)
    except OverflowError:
        raise ValueError(f"{name} must be finite") from None
    if not math.isfinite(x):
        raise ValueError(f"{name} must be finite, got {value!r}")
    if positive and x <= 0.0:
        raise ValueError(f"{name} must be above zero, got {value!r}")
    if non_negative and x < 0.0:
        raise ValueError(f"{name} must be zero or more, got {value!r}")
    return x


def stress_range_factor(cycles: int | None, *, edition: int = 2022) -> float:
    """B31.3 cycle estimate, limited to f <= 1 for this screen."""
    if edition not in (2020, 2022):
        raise ValueError("cycle edition must be 2020 or 2022")
    if cycles is None:
        return F_MAX
    if isinstance(cycles, bool) or not isinstance(cycles, Real):
        raise TypeError(f"cycles must be a number, got {cycles!r}")
    n = _real("cycles", cycles, positive=True)
    if edition == 2022:
        return min(20.0 * n ** -0.333, F_MAX)
    return min(max(6.0 * n ** -0.2, F_MIN), F_MAX)


def pipe_flexibility_screen(
    outside_diameter_mm: float,
    wall_thickness_mm: float,
    material: Mapping[str, float],
    design_pressure_barg: float,
    design_temp_c: float,
    install_temp_c: float,
    leg_lengths_m: Sequence[float],
    anchor_spacing_m: float,
    corrosion_allowance_mm: float,
    *,
    mill_tolerance_fraction: float = 0.0,
    cycles: int | None = None,
    cycle_edition: int = 2022,
) -> dict[str, Any]:
    """Wall thickness, MAWP, free growth, guided-cantilever leg and anchor force.

    ``material`` holds ``MATERIAL_KEYS``: hot and cold allowable stress Sh and Sc
    [MPa], reference modulus Ea [MPa], expansion coefficient [1/degC] over the
    install-to-design range, quality factor E, weld strength factor W and the
    Y coefficient. Optionally include ``edition_confirmed_f`` in ``material``
    for the governing edition, material and cycle count (0 < f <= 1 here).
    Otherwise cycles use cycle_edition (2022 or legacy 2020, f=1 without cycles).
    In that case
    ``flexibility_ok`` compares stresses only and cannot grant an exemption.
    Growth is signed. Stress, force and exemption checks use its magnitude.
    """
    d = _real("outside_diameter_mm", outside_diameter_mm, positive=True)
    t_nom = _real("wall_thickness_mm", wall_thickness_mm, positive=True)
    p_barg = _real("design_pressure_barg", design_pressure_barg, positive=True)
    t_design = _real("design_temp_c", design_temp_c)
    t_install = _real("install_temp_c", install_temp_c)
    spacing = _real("anchor_spacing_m", anchor_spacing_m, positive=True)
    ca = _real("corrosion_allowance_mm", corrosion_allowance_mm, non_negative=True)
    mill = _real("mill_tolerance_fraction", mill_tolerance_fraction, non_negative=True)
    if mill >= 1.0:
        raise ValueError("mill_tolerance_fraction must be below 1")
    if 2.0 * t_nom >= d:
        raise ValueError("wall_thickness_mm must be under half the outside diameter")
    if not isinstance(material, Mapping):
        raise TypeError("material must be a mapping of " + ", ".join(MATERIAL_KEYS))
    missing = [k for k in MATERIAL_KEYS if k not in material]
    if missing:
        raise ValueError("material is missing " + ", ".join(missing))
    sh = _real("allowable_stress_hot_mpa", material["allowable_stress_hot_mpa"], positive=True)
    sc = _real("allowable_stress_cold_mpa", material["allowable_stress_cold_mpa"], positive=True)
    ea = _real("elastic_modulus_mpa", material["elastic_modulus_mpa"], positive=True)
    alpha = _real("expansion_coefficient_per_c", material["expansion_coefficient_per_c"],
                  non_negative=True)
    e_q = _real("quality_factor", material["quality_factor"], positive=True)
    w = _real("weld_strength_factor", material["weld_strength_factor"], positive=True)
    y = _real("y", material["y"], non_negative=True)
    if isinstance(leg_lengths_m, (str, bytes)) or not isinstance(leg_lengths_m, Sequence):
        raise TypeError("leg_lengths_m must be a sequence of lengths in m")
    legs = [_real(f"leg_lengths_m[{i}]", v, positive=True) for i, v in enumerate(leg_lengths_m)]
    f = stress_range_factor(cycles, edition=cycle_edition)

    warnings: list[str] = []
    confirmed = "edition_confirmed_f" in material
    if confirmed:
        f = _real("edition_confirmed_f", material["edition_confirmed_f"], positive=True)
        if f > F_MAX:
            raise ValueError("edition_confirmed_f must be at most 1 for this screen")
    else:
        basis = "cycles not given" if cycles is None else f"B31.3-{cycle_edition} cycle curve"
        warnings.append(
            f"Displacement factor f = {f:g} assumed ({basis}). Formal analysis is "
            "required without edition_confirmed_f for the applicable material and cycles."
        )
    if max(sc, sh) > DISPLACEMENT_CAP_MPA:
        warnings.append("Sc and Sh are capped at 138 MPa for displacement only (assumed).")
    if mill == 0.0:
        warnings.append("mill undertolerance taken as zero; give the product specification value")

    # Wall and MAWP (304.1.2 eq. 3a through pressure_thickness).
    p_mpa = p_barg / 10.0
    wall = pressure_thickness(PressureDesign(
        pressure_pa=p_mpa * 1e6, outside_diameter_m=d / 1000.0, allowable_stress_pa=sh * 1e6,
        quality_factor=e_q, weld_strength_factor=w, y=y, corrosion_allowance_m=ca / 1000.0,
        mechanical_allowance_m=0.0, mill_tolerance_fraction=mill))
    t_press = wall.pressure_thickness_m * 1000.0
    t_req = wall.minimum_nominal_thickness_m * 1000.0
    t_avail = t_nom * (1.0 - mill) - ca
    if t_avail <= 0.0:
        mawp_barg = 0.0
        warnings.append("wall after mill undertolerance and corrosion allowance is not positive")
    else:
        try:
            mawp_barg = mawp_from_wall(
                available_wall_m=t_avail / 1000.0, outside_diameter_m=d / 1000.0,
                allowable_stress_pa=sh * 1e6, quality_factor=e_q, weld_strength_factor=w, y=y,
            ) / 1e5
        except ValueError as refusal:
            mawp_barg = None
            warnings.append(f"MAWP is not established at the available wall. {refusal}")

    # Growth, allowable range, guided cantilever.
    d_t = t_design - t_install
    growth_mm = free_thermal_expansion(spacing, alpha, d_t) * 1000.0
    delta_mm = abs(growth_mm)
    s_a = f * (1.25 * min(sc, DISPLACEMENT_CAP_MPA) + 0.25 * min(sh, DISPLACEMENT_CAP_MPA))
    d_i = d - 2.0 * t_nom
    inertia = math.pi / 64.0 * (d ** 4 - d_i ** 4)  # mm^4
    area = math.pi / 4.0 * (d ** 2 - d_i ** 2)  # mm^2
    restrained_kn = ea * area * alpha * abs(d_t) / 1000.0
    n = max(len(legs), 1)
    l_req_m = math.sqrt(3.0 * ea * d * delta_mm / (n * s_a)) / 1000.0
    symmetric_loop = len(legs) == 2 and legs[0] == legs[1]
    if legs:
        legs_mm = [v * 1000.0 for v in legs]
        sum_cubes = sum(v ** 3 for v in legs_mm)
        s_leg = 3.0 * ea * d * delta_mm * max(legs_mm) / sum_cubes
        force_kn = 12.0 * ea * inertia * delta_mm / sum_cubes / 1000.0
        developed = spacing + sum(legs)
        eq16 = d * delta_mm / (developed - spacing) ** 2 if symmetric_loop else None
        if not symmetric_loop:
            warnings.append(
                "eq. (16) is evaluated only for an assumed symmetric two-leg loop "
                "with equal legs returning to the anchor line. The exemption is withheld "
                "and a formal stress analysis is required.")
    else:
        s_leg = math.inf if delta_mm > 0.0 else 0.0
        force_kn = restrained_kn
        eq16 = None  # L = U, so the exemption ratio is undefined.
        warnings.append("no expansion leg: the run is fully restrained between anchors")
    k1 = K1_SI * s_a / ea
    utilisation = s_leg / s_a
    flex_ok = utilisation <= 1.0
    wall_ok = t_nom >= t_req
    eq16_assessed = eq16 is not None
    formal = not confirmed or not flex_ok or not eq16_assessed or eq16 > k1 or not wall_ok

    return {
        "pressure_thickness_mm": t_press,
        "required_nominal_thickness_mm": t_req,
        "wall_utilisation": t_req / t_nom,
        "wall_ok": wall_ok,
        "available_wall_mm": t_avail,
        "mawp_barg": mawp_barg,
        "temperature_change_c": d_t,
        "thermal_growth_mm": growth_mm,
        "stress_range_factor_f": f,
        "allowable_displacement_stress_range_mpa": s_a,
        "required_leg_length_m": l_req_m,
        "leg_count": len(legs),
        "leg_bending_stress_mpa": s_leg,
        "displacement_stress_utilisation": utilisation,
        "flexibility_ok": flex_ok,
        "anchor_force_kn": force_kn,
        "fully_restrained_force_kn": restrained_kn,
        "eq16_value": eq16,
        "eq16_assessed": eq16_assessed,
        "eq16_limit": k1,
        "formal_stress_analysis_required": formal,
        "edition_basis": {
            "asme_b31_3_wall": "2024",
            "asme_b31_3_flexibility": "edition not checked (302.3.5(d), 319.4.1(c))",
            "kellogg": "Design of Piping Systems, 2nd ed., 1956",
        },
        "screening_notice": SCREENING_NOTICE,
        "review": [],
        "warnings": warnings,
        "method_references": list(REFERENCES),
    }
