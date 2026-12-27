# ABOUTME: Stress concentration factors for pipe girth welds, ring stiffeners,
# ABOUTME: conical transitions, weld profiling and surface roughness (fatigue).
"""Stress concentration factors (SCFs) for welded pipes.

Closed-form SCFs used in pipeline and riser fatigue assessments:

* girth-weld wall misalignment: eccentricity from wall-thickness and
  diameter tolerances, fit-up limits, and six SCF formulas
  (Connelly and Zettlemoyer; BS 7910 Annex D form; DNV-RP-C203 (2011)
  eq. (2.10.1) and the thickness-transition form of section 3.3.7);
* the split of a misalignment SCF between the outer and inner wall when the
  nominal stress varies through the wall (bending);
* ring stiffeners and diaphragms, DNV-RP-C203 (2011) section 3.3.8;
* conical transitions, DNV-RP-C203 (2011) section 3.3.9;
* weld profiling by machining or grinding, DNV-RP-C203 (2011) section 7.2;
* surface roughness (scratches), EN 13445-3 clause 18 surface finish factor.

Lengths are in millimetres unless stated; diameters are outside diameters.
``log`` in the DNV formulas is the base-10 logarithm.

Existing related functions are not duplicated: the plate butt-weld
misalignment SCF is :func:`digitalmodel.fatigue.scf_library.scf_butt_weld_misalignment`.
"""

from __future__ import annotations

import math
from typing import Literal

from digitalmodel.common.inputs import require_inputs

__all__ = [
    "wall_thickness_eccentricity",
    "fit_up_ovality_eccentricity",
    "total_misalignment",
    "max_misalignment_for_f1_curve",
    "max_hi_lo_dnv_os_f101",
    "scf_girth_weld_connelly_zettlemoyer",
    "scf_girth_weld_connelly_zettlemoyer_nominal",
    "scf_girth_weld_bs7910",
    "scf_girth_weld_one_side_dnv",
    "thickness_transition_beta",
    "scf_girth_weld_thickness_transition",
    "scf_weld_root_from_cap",
    "inner_to_outer_nominal_stress_ratio",
    "misalignment_wall_scfs",
    "ring_stiffener_area_diaphragm",
    "scf_ring_stiffener",
    "scf_conical_transition",
    "weld_profiling_factors",
    "profiled_hot_spot_stress",
    "surface_finish_factor_en13445",
    "scf_surface_roughness",
]


# ---------------------------------------------------------------------------
# Girth-weld eccentricity
# ---------------------------------------------------------------------------

def wall_thickness_eccentricity(t_max: float, t_min: float) -> float:
    """Eccentricity of the wall axes from wall-thickness tolerance (mm).

    Two pipes whose walls lie between ``t_min`` and ``t_max`` can have their
    mid-wall axes offset by half the thickness range::

        delta_t = (t_max - t_min) / 2

    Example: nominal 20 mm with +/-10 % tolerance gives (22 - 18)/2 = 2 mm.
    """
    require_inputs(t_max=(t_max, "positive"), t_min=(t_min, "positive"))
    if t_min > t_max:
        raise ValueError("t_min must not exceed t_max")
    return (t_max - t_min) / 2.0


#: Multipliers on the diameter tolerance for the eccentricity from
#: out-of-roundness, by fit-up procedure (1 to 3). Procedure 3 applies to
#: seamless pipe only. Procedure 4 means the hi-lo at the root is specified.
_FIT_UP_MULTIPLIER = {1: 2.0, 2: 1.0, 3: 0.5}


def fit_up_ovality_eccentricity(
    procedure: int,
    diameter_tolerance: float | None = None,
    hi_lo: float | None = None,
) -> float:
    """Wall eccentricity from diameter tolerance (out-of-roundness) at fit-up (mm).

    The fit-up procedure decides how much of the diameter tolerance appears as
    an offset of the walls (DNV-RP-C203 (2011), fabrication tolerances for
    girth welds)::

        procedure 1: delta = 2   * diameter_tolerance
        procedure 2: delta = 1   * diameter_tolerance
        procedure 3: delta = 0.5 * diameter_tolerance   (seamless pipe only)
        procedure 4: delta = hi_lo                       (maximum hi-lo specified
                                                           and checked at fit-up)

    ``diameter_tolerance`` is the plus-or-minus tolerance on diameter, half the
    total range ``(D_max - D_min) / 2``, in mm; the 2, 1 and 0.5 multipliers
    apply to that half-range, not to the full range.
    """
    if procedure == 4:
        require_inputs(hi_lo=(hi_lo, "nonnegative"))
        if hi_lo is None:
            raise ValueError("procedure 4 needs hi_lo")
        return float(hi_lo)
    if procedure not in _FIT_UP_MULTIPLIER:
        raise ValueError("procedure must be 1, 2, 3 or 4")
    require_inputs(diameter_tolerance=(diameter_tolerance, "nonnegative"))
    if diameter_tolerance is None:
        raise ValueError(f"procedure {procedure} needs diameter_tolerance")
    return _FIT_UP_MULTIPLIER[procedure] * diameter_tolerance


def total_misalignment(
    delta_thickness: float,
    delta_ovality: float,
    combination: Literal["sum", "srss"] = "sum",
) -> float:
    """Total wall misalignment ``delta_m`` from its two parts (mm).

    ``"sum"`` adds them (both at their worst at the same point);
    ``"srss"`` takes the square root of the sum of squares (independent).
    """
    require_inputs(delta_thickness=(delta_thickness, "nonnegative"),
                   delta_ovality=(delta_ovality, "nonnegative"))
    if combination == "sum":
        return delta_thickness + delta_ovality
    if combination == "srss":
        return math.sqrt(delta_ovality**2 + delta_thickness**2)
    raise ValueError("combination must be 'sum' or 'srss'")


def max_misalignment_for_f1_curve(t_nominal: float) -> float:
    """Largest misalignment for a single-sided girth weld in class F1 (mm).

    DNV-RP-C203 (2011), Appendix A, girth welds made from one side: the F1
    class holds for ``delta_m <= min(0.15 t, 3 mm)``.
    """
    require_inputs(t_nominal=(t_nominal, "positive"))
    return min(3.0, 0.15 * t_nominal)


def max_hi_lo_dnv_os_f101(t_nominal: float) -> float:
    """Maximum hi-lo at the weld root for pipeline girth welds (mm).

    DNV-OS-F101 (2013), Appendix D, Table D-4 (welding procedure
    qualification, hi-lo)::

        t < 13 mm        : 1.3 mm
        13 <= t <= 20 mm : 0.1 t
        t > 20 mm        : 2.0 mm
    """
    require_inputs(t_nominal=(t_nominal, "positive"))
    if t_nominal < 13.0:
        return 1.3
    if t_nominal > 20.0:
        return 2.0
    return 0.1 * t_nominal


# ---------------------------------------------------------------------------
# Girth-weld misalignment SCFs
# ---------------------------------------------------------------------------

def _check_walls(delta: float, t_min: float, t_max: float) -> None:
    require_inputs(delta=(delta, "nonnegative"), t_min=(t_min, "positive"),
                   t_max=(t_max, "positive"))
    if t_min > t_max:
        raise ValueError("t_min must not exceed t_max")


def scf_girth_weld_connelly_zettlemoyer(delta: float, t_min: float, t_max: float) -> float:
    """Girth-weld misalignment SCF of Connelly and Zettlemoyer (1993).

    Connelly, L.M. and Zettlemoyer, N., "Stress concentrations at girth welds
    of tubulars with axial wall misalignment", Tubular Structures V (1993)::

        SCF = 1 + 2.6 (delta/t_min) / (1 + 0.7 (t_max/t_min)^1.4)

    applied to the nominal stress in the thinner wall.
    """
    _check_walls(delta, t_min, t_max)
    return 1.0 + 2.6 * delta / t_min / (1.0 + 0.7 * (t_max / t_min) ** 1.4)


def scf_girth_weld_connelly_zettlemoyer_nominal(
    delta: float, t_min: float, t_max: float, t_nominal: float,
) -> float:
    """Connelly-Zettlemoyer SCF referred to the nominal-wall stress.

    The stress in the thinner wall is ``t_nominal/t_min`` times the nominal
    stress, so ``SCF_nom = (t_nominal/t_min) * SCF_CZ``.
    """
    require_inputs(t_nominal=(t_nominal, "positive"))
    return t_nominal / t_min * scf_girth_weld_connelly_zettlemoyer(delta, t_min, t_max)


def scf_girth_weld_bs7910(
    delta: float, t_min: float, t_max: float, poisson: float = 0.3,
) -> float:
    """Girth-weld misalignment SCF, BS 7910 Annex D form with plate restraint.

    For small eccentricity, after BS 7910 (2013), Annex D, misalignment of
    butt welds with a thickness change::

        SCF = 1 + 6 delta / (t_min (1 - nu^2)) / (1 + (t_max/t_min)^1.5)
    """
    _check_walls(delta, t_min, t_max)
    require_inputs(poisson=(poisson, "fraction"))
    return 1.0 + 6.0 * delta / t_min / (1.0 - poisson**2) / (1.0 + (t_max / t_min) ** 1.5)


def scf_girth_weld_one_side_dnv(delta: float, t: float, outer_diameter: float) -> float:
    """SCF of a tubular butt weld made from one side, DNV-RP-C203 (2011) eq. (2.10.1).

    ::

        SCF = 1 + 3 delta_m / t * exp(-sqrt(t / D))

    Example: delta 2 mm, t 20 mm, D 500 mm gives 1 + 0.3 exp(-0.2) = 1.24562.
    """
    require_inputs(delta=(delta, "nonnegative"), t=(t, "positive"),
                   outer_diameter=(outer_diameter, "positive"))
    return 1.0 + 3.0 * delta / t * math.exp(-math.sqrt(t / outer_diameter))


def thickness_transition_beta(outer_diameter: float, t: float) -> float:
    """Exponent beta of DNV-RP-C203 (2011) eq. (3.3.4).

    ``beta = 1.5 - 1/log10(D/t) + 3/(log10(D/t))^2``.
    """
    require_inputs(outer_diameter=(outer_diameter, "positive"), t=(t, "positive"))
    log_dt = math.log10(outer_diameter / t)
    if log_dt <= 0.0:
        raise ValueError("outer_diameter must exceed t")
    return 1.5 - 1.0 / log_dt + 3.0 / log_dt**2


def scf_girth_weld_thickness_transition(
    delta: float, t_min: float, t_max: float, outer_diameter: float, weld_width: float,
) -> float:
    """SCF at a girth weld with thickness transition, DNV-RP-C203 (2011) eq. (3.3.4).

    ::

        SCF = 1 + 6 delta / t / (1 + (T/t)^beta) * exp(-alpha)
        alpha = 1.82 L / sqrt(D t) / (1 + (T/t)^beta)

    with ``t = t_min``, ``T = t_max``, ``L`` the weld width on the side
    considered and beta from :func:`thickness_transition_beta`. The code's
    eccentricity is ``delta_t + delta_m - delta_0``; pass the eccentricity to
    use as ``delta`` (``delta_0 = 0.1 t`` is the misalignment already in the
    S-N data and may be deducted by the caller). The SCF applies to the
    nominal stress in the thinner pipe.

    The same expression with ``L`` the weld cap width gives the cap-side SCF
    of pipeline girth welds in DNV-OS-F101 (2013), Appendix A, eqs. (A.2) to
    (A.6). Restrictions stated there and not checked here: eq. (A.2) is for
    ``T/t < 2``; the root-side scaling (A.6, :func:`scf_weld_root_from_cap`)
    is qualified for welds made from one side with internal flaws only.
    """
    _check_walls(delta, t_min, t_max)
    require_inputs(weld_width=(weld_width, "nonnegative"))
    beta = thickness_transition_beta(outer_diameter, t_min)
    denom = 1.0 + (t_max / t_min) ** beta
    alpha = 1.82 * weld_width / denom * (outer_diameter * t_min) ** -0.5
    return 1.0 + 6.0 * delta / t_min / denom * math.exp(-alpha)


def scf_weld_root_from_cap(scf_cap: float, root_width: float, cap_width: float) -> float:
    """Root-side SCF scaled from the cap-side SCF by the weld widths.

    DNV-OS-F101 (2013), Appendix A, eq. (A.6):
    ``SCF_root = 1 + (SCF_cap - 1) L_root / L_cap``. The appendix qualifies it
    for single-sided girth welds with internal (root) flaws; the cap SCF it
    scales comes from eq. (A.2), which is limited to ``T/t < 2``. Neither
    restriction is checked here.
    """
    require_inputs(scf_cap=(scf_cap, "positive"), root_width=(root_width, "nonnegative"),
                   cap_width=(cap_width, "positive"))
    return 1.0 + (scf_cap - 1.0) * root_width / cap_width


# ---------------------------------------------------------------------------
# Outer / inner wall split of a misalignment SCF
# ---------------------------------------------------------------------------

def inner_to_outer_nominal_stress_ratio(
    outer_diameter: float, t: float, axial_fraction: float = 0.0,
) -> float:
    """Nominal stress at the inner wall per unit nominal stress at the outer wall.

    The axial part of the stress is uniform; the bending part varies linearly
    with the distance from the pipe axis, so at the inner wall it is
    ``(D - 2t)/D`` of the outer-wall value::

        ratio = f + (1 - f) (D - 2 t) / D

    ``axial_fraction`` ``f`` is the axial share of the total nominal stress at
    the outer wall (0 = pure bending, 1 = pure axial).
    """
    require_inputs(outer_diameter=(outer_diameter, "positive"), t=(t, "positive"),
                   axial_fraction=(axial_fraction, "nonnegative"))
    if axial_fraction > 1.0:
        raise ValueError(f"axial_fraction must be in [0, 1], got {axial_fraction}")
    if 2.0 * t >= outer_diameter:
        raise ValueError("2 t must be less than outer_diameter")
    return axial_fraction + (1.0 - axial_fraction) * (outer_diameter - 2.0 * t) / outer_diameter


def misalignment_wall_scfs(
    scf: float, t_nominal: float, t_min: float, t_max: float, inner_ratio: float,
) -> tuple[float, float]:
    """Outer- and inner-wall SCFs from a misalignment SCF with a stress gradient.

    The local bending from misalignment is driven by the membrane (mid-wall)
    stress, taken as the mean of the outer and inner nominal stresses
    ``(1 + r)/2`` for unit outer stress and inner ratio ``r``. Each surface
    adds or subtracts ``(SCF - 1)`` times that membrane stress and is scaled
    to the wall that carries it::

        outer (thin side):  s1 = [1 + (SCF-1)(1+r)/2] t_nom / t_min
        inner (thick side): s3 = [r + (SCF-1)(1+r)/2] t_nom / t_max
        inner (thin side):  s4 = [r - (SCF-1)(1+r)/2] t_nom / t_min

    Returns ``(s1, max(s3, s4) / r)``: the outer-wall SCF on the outer nominal
    stress and the inner-wall SCF on the inner nominal stress. With ``r = 1``
    and equal walls the outer SCF equals ``scf``.
    """
    require_inputs(scf=(scf, "positive"), t_nominal=(t_nominal, "positive"),
                   t_min=(t_min, "positive"), t_max=(t_max, "positive"),
                   inner_ratio=(inner_ratio, "positive"))
    membrane = (scf - 1.0) * (0.5 + inner_ratio / 2.0)
    outer = (1.0 + membrane) * t_nominal / t_min
    inner = max(
        (inner_ratio + membrane) * t_nominal / t_max,
        (inner_ratio - membrane) * t_nominal / t_min,
    )
    return outer, inner / inner_ratio


# ---------------------------------------------------------------------------
# Ring stiffeners, diaphragms and conical transitions
# ---------------------------------------------------------------------------

def ring_stiffener_area_diaphragm(mean_radius: float, t_diaphragm: float,
                                  poisson: float = 0.3) -> float:
    """Effective ring area of a flat diaphragm (mm^2), ``A_r = r t_d / (1 - nu)``.

    DNV-RP-C203 (2011) section 3.3.8. For a ring stiffener ``A_r`` is the
    stiffener cross-section area.
    """
    require_inputs(mean_radius=(mean_radius, "positive"), t_diaphragm=(t_diaphragm, "positive"),
                   poisson=(poisson, "fraction"))
    return mean_radius * t_diaphragm / (1.0 - poisson)


def scf_ring_stiffener(
    outer_diameter: float,
    t: float,
    ring_area: float,
    side: Literal["outside", "inside"],
) -> float:
    """SCF at the weld toe of a ring stiffener or diaphragm, DNV-RP-C203 (2011) 3.3.8.

    Under axial load the ring restrains the Poisson contraction of the pipe wall,
    which causes local bending::

        alpha = 1 + 1.56 t sqrt(r t) / A_r,   r = (D - t)/2
        SCF   = 1 + 0.54/alpha   (stiffener on the outside)
        SCF   = 1 - 0.54/alpha   (stiffener or diaphragm on the inside)

    ``0.54`` is ``nu sqrt(3/(1 - nu^2))`` for ``nu = 0.3``.
    """
    require_inputs(outer_diameter=(outer_diameter, "positive"), t=(t, "positive"),
                   ring_area=(ring_area, "positive"))
    if side not in ("outside", "inside"):
        raise ValueError("side must be 'outside' or 'inside'")
    r = (outer_diameter - t) / 2.0
    alpha = 1.0 + 1.56 / ring_area * t * math.sqrt(r * t)
    return 1.0 + 0.54 / alpha if side == "outside" else 1.0 - 0.54 / alpha


def check_inside_stiffener_height(outer_diameter: float, t: float, height: float) -> None:
    """Raise ``ValueError`` when an inside ring reaches the pipe axis.

    An inside stiffener must be shorter than the inner radius ``D/2 - t``.
    """
    if height >= outer_diameter / 2.0 - t:
        raise ValueError("inside stiffener height must be less than D/2 - t")


__all__.append("check_inside_stiffener_height")


def scf_conical_transition(
    junction_diameter: float, t_pipe: float, t_cone: float, cone_angle_deg: float,
) -> tuple[float, float]:
    """SCFs at a pipe-to-cone junction, DNV-RP-C203 (2011) section 3.3.9.

    ::

        SCF_j = 1 + 0.6 t sqrt(D_j (t + t_c)) / t_j^2 * tan(alpha)

    with ``t_j = t`` on the pipe side and ``t_j = t_c`` on the cone side.
    Returns ``(pipe_side, cone_side)``; both apply to the nominal stress in the
    pipe at the junction.
    """
    require_inputs(junction_diameter=(junction_diameter, "positive"), t_pipe=(t_pipe, "positive"),
                   t_cone=(t_cone, "positive"), cone_angle_deg=(cone_angle_deg, "nonnegative"))
    if cone_angle_deg >= 90:
        raise ValueError("cone_angle_deg must be below 90 degrees")
    term = 0.6 * t_pipe * math.sqrt(junction_diameter * (t_pipe + t_cone)) * math.tan(
        cone_angle_deg * math.pi / 180.0)
    return 1.0 + term / t_pipe**2, 1.0 + term / t_cone**2


# ---------------------------------------------------------------------------
# Weld profiling and surface roughness
# ---------------------------------------------------------------------------

def weld_profiling_factors(t: float, radius: float, toe_angle_deg: float) -> tuple[float, float]:
    """Stress reduction factors for a profiled weld, DNV-RP-C203 (2011) section 7.2.

    ::

        alpha = 0.47 + 0.17 (tan phi)^0.25 (T/R)^0.5
        beta  = 0.60 + 0.13 (tan phi)^0.25 (T/R)^0.5

    ``T`` plate or pipe thickness, ``R`` radius of the weld profile, ``phi`` toe
    angle. Returns ``(alpha, beta)``.

    The two factors act on different stress components and are not
    multiplied: ``alpha`` reduces the membrane part and ``beta`` the bending
    part of the hot-spot stress, and the reduced parts are added
    (DNV-RP-C203 (2011) eq. (7.2.1)); see :func:`profiled_hot_spot_stress`.
    Example: ``alpha = 0.64``, ``beta = 0.73`` with 50 MPa membrane and
    50 MPa bending gives ``0.64 * 50 + 0.73 * 50 = 68.5 MPa``; the product
    ``0.64 * 0.73 * 100 = 46.72 MPa`` would be unconservative.
    """
    require_inputs(t=(t, "positive"), radius=(radius, "positive"),
                   toe_angle_deg=(toe_angle_deg, "nonnegative"))
    if toe_angle_deg >= 90:
        raise ValueError("toe_angle_deg must be below 90 degrees")
    shape = math.tan(toe_angle_deg * math.pi / 180.0) ** 0.25 * (t / radius) ** 0.5
    return 0.47 + 0.17 * shape, 0.6 + 0.13 * shape


def profiled_hot_spot_stress(membrane: float, bending: float, alpha: float, beta: float) -> float:
    """Hot-spot stress at a profiled weld, DNV-RP-C203 (2011) eq. (7.2.1).

    ``sigma = alpha * sigma_membrane + beta * sigma_bending``, with the factors
    from :func:`weld_profiling_factors` and the membrane and bending parts of
    the hot-spot stress in consistent units (e.g. MPa). Signed components are
    kept, so a bending part opposite in sign to the membrane part reduces the
    result.
    """
    require_inputs(alpha=(alpha, "positive"), beta=(beta, "positive"))
    return alpha * membrane + beta * bending


def surface_finish_factor_en13445(rz_um: float, rm_mpa: float) -> float:
    """Surface finish correction factor F_s of EN 13445-3, clause 18 (unwelded parts).

    ::

        F_s = 1 - 0.056 (ln Rz)^0.64 ln Rm + 0.289 (ln Rz)^0.53

    ``Rz`` peak-to-valley height in micrometres, ``Rm`` tensile strength in MPa.
    This is the value at 2e6 cycles, where the effect is largest.
    """
    require_inputs(rz_um=(rz_um, "positive"), rm_mpa=(rm_mpa, "positive"))
    if rz_um <= 1.0:
        raise ValueError("rz_um must exceed 1 micrometre")
    ln_rz = math.log(rz_um)
    return 1.0 - 0.056 * ln_rz**0.64 * math.log(rm_mpa) + 0.289 * ln_rz**0.53


def scf_surface_roughness(rz_um: float, rm_mpa: float) -> float:
    """SCF for a rough surface or scratch, ``1 / F_s`` (EN 13445-3 clause 18)."""
    return 1.0 / surface_finish_factor_en13445(rz_um, rm_mpa)
