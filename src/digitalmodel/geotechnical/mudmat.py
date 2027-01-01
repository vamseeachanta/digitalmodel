# ABOUTME: Shallow-foundation (mudmat) bearing-capacity screening calculator.
# ABOUTME: Brinch Hansen / DNV-RP-C212 general bearing capacity + sliding check.
"""Mudmat (shallow foundation) bearing-capacity screening.

Pure calculator for the general bearing-capacity equation with shape, depth,
load-inclination and load-eccentricity (effective-area) corrections, plus a
base-sliding check. Used for offshore mudmat installation screening (subsea
structure foundations).

q_ult = c*Nc*sc*dc*ic + p0'*Nq*sq*dq*iq + 0.5*gamma'*B_eff*Ngamma*sgamma*dgamma*igamma

Bearing-capacity factors (Brinch Hansen 1970 / DNV-RP-C212):
    Nq     = exp(pi*tan(phi)) * tan(45 + phi/2)**2
    Nc     = (Nq - 1) / tan(phi)          (phi -> 0: Nc = 2 + pi = 5.14)
    Ngamma = 1.5 * (Nq - 1) * tan(phi)

Drained shape factors (phi > 0), with B'/L' the effective plan ratio:
    sc     = 1 + (B'/L') * Nq/Nc
    sq     = 1 + (B'/L') * tan(phi)
    sgamma = 1 - 0.4 * (B'/L')
sq is Vesic's (1973) form; Brinch Hansen (1970) writes sq = 1 + (B'/L') * sin(phi)
(Lyamin et al. 2007, Table 1; Qureshi et al. 2026, Eqs. 22 and 36; issue #8204).
sgamma is given by both Brinch Hansen (1970) and Vesic (1973) (Lyamin et al.
2007, Table 1). That table also states sgamma >= 0.6; with B'/L' <= 1,
sgamma = 1 - 0.4 B'/L' >= 0.6 always, so the floor never binds.
``_shape_factors`` states the source of each factor.

Depth factors, Brinch Hansen (1970) as given in secondary sources (assumed: the
original Bulletin 28 was not read at a public or held source; #6300):
    k = D/B or atan(D/B) if D/B > 1; dq = 1 + 2*tan(phi)*(1 - sin(phi))**2*k; dgamma = 1

Load-inclination factors, for a horizontal load H at base level:
    undrained: ic = 0.5 + 0.5*sqrt(1 - H/(A'*su)), and p0' is not reduced.
               This is the multiplicative variant. Brinch Hansen (1970) writes
               the phi = 0 case additively, q = c*Nc*(1 + s'c + d'c - i'c) + p0',
               with i'c = 0.5 - 0.5*sqrt(1 - H/(A'*su)); the form used here is
               ic = 1 - i'c, applied as a product with sc and dc.
    drained (Brinch Hansen 1970):   iq     = (1 - 0.5*H/(V + A'*c'*cot(phi)))**5
               igamma = (1 - 0.7*H/(V + A'*c'*cot(phi)))**5
               ic     = iq - (1 - iq)/(Nc*tan(phi))

Unsupported bottom area (issue #6494): ``unsupported_area_fraction`` takes a
share of the effective area A' as unsupported, for scour under a
bottom-founded barge. The supported area A_s = (1 - fraction) * A' carries
the load: it sets the vertical capacity q_ult * A_s, the adhesion or cohesion
term of the sliding resistance and the area in the inclination factors.
The effective dimensions B' and L', and so the shape and depth factors, are
not changed. The inclination factors use A_s, so under a horizontal load the
bearing pressure q_ult can be lower than with the full area: it falls only
when the area term A_s su (undrained) or A_s c' cot(phi') (drained) is in the
inclination denominator. Drained with c' = 0 the denominator is V alone, so
q_ult does not change and only the capacity q_ult * A_s falls (B = 3 m,
L = 4 m, D = 0, gamma' = 8 kN/m3, phi' = 30 deg, V = 800 kN, H = 120 kN:
q_ult 72.695 kPa at share 0 and 0.20, capacity 872.336 to 697.868 kN). At
H = 0 q_ult is not changed. Clay example: B = 3 m, L = 4 m, D = 0, su = 25 kPa, V = 800 kN,
H = 120 kN: q_ult falls from 131.161 kPa (share 0) to 126.173 kPa (share
0.20), as ic falls from 0.5 + 0.5*sqrt(0.6) to 0.5 + 0.5*sqrt(0.5).
ABS Requirements for Data Centers for Marine and Offshore Applications
(October 2026), 2/22, 20 % of the bottom bearing area of a broad mat type
support (``ABS_DATA_CENTER_BARGE_UNSUPPORTED_FRACTION``): assumed. The ABS
announcement confirms the publication, but the clause text was not read at a
public or held source, so the clause number, the 20 % value and its scope are
unconfirmed. ABS does not say how 2/22 combines with the effective-area
method, as far as is known; applying the share to A' rather than to the gross
area B * L is this module's interpretation. The structural analysis of the
barge for the foundation effect (also attributed to 2/22, assumed) is not done
by this screen.

References: DNV-RP-C212 (Offshore soil mechanics and geotechnical engineering);
Brinch Hansen J. (1970) "A revised and extended formula for bearing capacity";
Lyamin A.V., Salgado R., Sloan S.W. and Prezzi M. (2007) "Two- and
three-dimensional bearing capacity of footings in sand", Geotechnique, Table 1
(author copy engineering.purdue.edu/~rodrigo/papers/01.pdf, p. 27).
"""

from __future__ import annotations

import math
from dataclasses import dataclass, field
from typing import Literal

from digitalmodel.common import validate
from digitalmodel.common.limits import within_limit

# Label carried in every result. The drained sq is Vesic's (1973) form, not
# Brinch Hansen's (1970). The drained sgamma = 1 - 0.4 B'/L' is given by both
# Brinch Hansen (1970) and Vesic (1973) (Lyamin et al. 2007, Table 1), so it
# needs no separate credit; see ``_shape_factors`` (issue #8204).
STANDARD = "DNV-RP-C212 / Brinch Hansen (1970); drained sq: Vesic (1973)"

# ABS Requirements for Data Centers for Marine and Offshore Applications
# (October 2026), 2/22: bottom-founded barge with a broad mat type support,
# share of the bottom bearing area taken as unsupported (scour). Assumed: the
# clause text was not read at a public or held source; the value is unconfirmed.
ABS_DATA_CENTER_BARGE_UNSUPPORTED_FRACTION = 0.20


@dataclass
class BearingCapacityResult:
    standard: str
    condition: str
    Nc: float
    Nq: float
    Ngamma: float
    shape_factors: dict[str, float]
    depth_factors: dict[str, float]
    inclination_factors: dict[str, float]
    effective_width_m: float
    effective_length_m: float
    effective_area_m2: float
    supported_area_m2: float
    unsupported_area_fraction: float
    q_ult_kpa: float
    vertical_capacity_kn: float
    sliding_capacity_kn: float
    notes: list[str] = field(default_factory=list)


def _validate_finite_inputs(**inputs: float | None) -> None:
    """Reject non-real and non-finite inputs before calculator arithmetic.

    ``common.validate.finite`` accepts a Python or NumPy real scalar (a 0-d
    numeric array too) and refuses Python and NumPy booleans, NaN, infinities,
    complex numbers, text, ``np.timedelta64`` and ``np.datetime64``. Every
    refusal is raised here as ``ValueError`` naming the argument. ``None``
    marks an optional argument left unset.
    """
    for name, value in inputs.items():
        if value is None and name in (
            "undrained_shear_strength_kpa", "friction_angle_deg", "interface_friction_angle_deg"
        ):
            continue
        try:
            validate.finite(name, value)
        except (TypeError, ValueError) as exc:
            raise ValueError(f"{name} must be a finite number") from exc


def bearing_capacity_factors(phi_deg: float) -> tuple[float, float, float]:
    """Brinch Hansen bearing-capacity factors (Nc, Nq, Ngamma)."""
    _validate_finite_inputs(phi_deg=phi_deg)
    phi_deg = validate.non_negative("phi_deg", phi_deg)
    if phi_deg >= 90.0:
        raise ValueError(f"friction_angle_deg (friction angle) must be below 90 deg, got {phi_deg!r}")
    phi = math.radians(phi_deg)
    if phi_deg == 0.0:
        return 2.0 + math.pi, 1.0, 0.0
    if phi == 0.0:
        raise ValueError("friction_angle_deg is too small to represent in radians")
    t = math.tan(phi)
    # log(tan(pi/4 + phi/2)) = asinh(t). Form Nq - 1 directly so
    # cancellation near zero cannot give a negative Nc (#5990).
    try:
        excess = math.expm1(math.pi * t + 2.0 * math.asinh(t))
    except OverflowError as error:
        raise ValueError(
            f"friction_angle_deg (friction angle) {phi_deg!r} deg overflows Nq"
        ) from error
    nq = 1.0 + excess
    # At subnormal t even the quotient of two rounded subnormals loses precision.
    nc = 2.0 + math.pi if t < math.ulp(1.0) else excess / t
    ngamma = 1.5 * excess * t
    # Ngamma can still overflow even when Nq is finite (89.74 deg).
    if not all(math.isfinite(x) for x in (nc, nq, ngamma)):
        raise ValueError(
            f"friction_angle_deg {phi_deg!r} is too close to 90 deg: "
            "a bearing-capacity factor overflows"
        )
    return nc, nq, ngamma


def _shape_factors(
    phi_deg: float, b_eff: float, l_eff: float, nc: float, nq: float
) -> dict[str, float]:
    """Shape factors sc, sq and sgamma for the effective plan ratio B'/L'.

    Drained, phi > 0 (issue #8204):

    - sc = 1 + (B'/L') Nq/Nc: source assumed (one secondary source, Qureshi
      et al. 2026, Eqs. 19 and 37).
    - sq = 1 + (B'/L') tan(phi): Vesic's (1973) form. Brinch Hansen (1970) gives
      sq = 1 + (B'/L') sin(phi) (Lyamin et al., Table 1; Qureshi et al.
      2026, Eq. 36); this module does not use that form.
    - sgamma = 1 - 0.4 B'/L': given by both Brinch Hansen (1970) and Vesic
      (1973) (Lyamin et al. 2007, Table 1; Qureshi et al. 2026, Eq. 38).

    phi = 0 (undrained, or drained with phi' = 0): sc = 1 + 0.2 B'/L', the
    additive s'c of Brinch Hansen (1970) used as a product (source assumed,
    #5989), and sq = sgamma = 1.
    """
    ratio = b_eff / l_eff
    if phi_deg == 0.0:
        return {"sc": 1.0 + 0.2 * ratio, "sq": 1.0, "sgamma": 1.0}
    phi = math.radians(phi_deg)
    return {
        "sc": 1.0 + ratio * (nq / nc),
        "sq": 1.0 + ratio * math.tan(phi),
        "sgamma": 1.0 - 0.4 * ratio,
    }


def _depth_factors(
    phi_deg: float, depth: float, b_eff: float
) -> dict[str, float]:
    # Brinch Hansen (1970) depth factors: k = D/B for D/B <= 1 and k = arctan(D/B)
    # (radians) for D/B > 1 (issues #6027, #5989). dc = 1 + 0.4 k for every phi,
    # so dc is continuous at phi = 0 (issue #6300).
    ratio = depth / b_eff
    k = ratio if ratio <= 1.0 else math.atan(ratio)
    dc = 1.0 + 0.4 * k
    if phi_deg == 0.0:
        return {"dc": dc, "dq": 1.0, "dgamma": 1.0}
    phi = math.radians(phi_deg)
    # Cancel tan(phi) before rounding dq to one at small positive angles.
    slope = 2.0 * (1.0 - math.sin(phi)) ** 2 * k
    dq = 1.0 + math.tan(phi) * slope
    return {"dc": dc, "dq": dq, "dgamma": 1.0}


def _inclination_factors(
    phi_deg: float,
    horizontal: float,
    vertical: float,
    cohesion: float,
    area_eff: float,
    nc: float,
) -> dict[str, float]:
    """Load-inclination factors: multiplicative undrained variant, Brinch Hansen drained.

    The caller has already checked that ``horizontal`` is within the sliding
    resistance of the base.
    """
    if horizontal == 0.0:
        return {"ic": 1.0, "iq": 1.0, "igamma": 1.0}
    if phi_deg == 0.0:
        mobilised = min(horizontal / (area_eff * cohesion), 1.0)
        return {"ic": 0.5 + 0.5 * math.sqrt(1.0 - mobilised), "iq": 1.0, "igamma": 1.0}
    tan_phi = math.tan(math.radians(phi_deg))
    # For small phi, avoid overflowing c A / tan(phi) and losing 1 - iq.
    # With x = 1 - ratio/2, 1 - x**5 = (ratio/2) (1 + x + ... + x**4).
    shear = area_eff * cohesion
    if tan_phi < 1.0 and shear > 0.0:
        scaled = horizontal / (vertical * tan_phi + shear)
        ratio = scaled * tan_phi
    else:
        ratio = horizontal / (vertical + shear / tan_phi)
        scaled = ratio / tan_phi
    x = max(1.0 - 0.5 * ratio, 0.0)
    iq = x**5
    igamma = max(1.0 - 0.7 * ratio, 0.0) ** 5
    loss = 0.5 * scaled * (1.0 + x + x**2 + x**3 + x**4)
    ic = max(iq - loss / nc, 0.0)
    return {"ic": ic, "iq": iq, "igamma": igamma}


def mudmat_bearing_capacity(
    width_b_m: float,
    length_l_m: float,
    embedment_depth_m: float,
    condition: str,
    submerged_unit_weight_kn_m3: float,
    vertical_load_kn: float,
    moment_knm: float = 0.0,
    undrained_shear_strength_kpa: float | None = None,
    friction_angle_deg: float | None = None,
    effective_cohesion_kpa: float = 0.0,
    interface_friction_angle_deg: float | None = None,
    eccentricity_axis: Literal["B", "L"] = "B",
    horizontal_load_kn: float = 0.0,
    moment_other_axis_knm: float = 0.0,
    unsupported_area_fraction: float = 0.0,
) -> BearingCapacityResult:
    """General bearing capacity + sliding for a rectangular mudmat.

    ``condition`` is ``"undrained"`` (phi = 0, total-stress, c = su) or
    ``"drained"`` (effective-stress, phi and c'). Eccentricity from
    ``moment_knm`` reduces the dimension selected by ``eccentricity_axis``
    via Meyerhof's effective area (dimension_eff = dimension - 2*abs(M)/V).
    The axis denotes the direction of load displacement, not the moment's
    rotation axis: ``"B"`` (default) reduces width, ``"L"`` reduces length.
    Returned effective dimensions retain their original axis identities;
    bearing factors use the shorter/longer effective dimensions.

    ``moment_other_axis_knm`` gives two-way eccentricity: its eccentricity
    e2 = abs(M2)/V reduces the other plan dimension, so B' = B - 2 e_B and
    L' = L - 2 e_L (Meyerhof 1953; the effective area of DNV-RP-C212). The
    default 0 leaves the one-way result unchanged.

    ``horizontal_load_kn`` is the size of the horizontal load at base level. It
    lowers ``vertical_capacity_kn`` through the load-inclination factors, so that
    value is the vertical capacity available while this horizontal load acts. If
    the load acts above the base, include its moment in ``moment_knm``. A
    horizontal load above ``sliding_capacity_kn`` cannot be carried: the base
    slides, and the bearing capacity is returned as zero with a note.

    Accepted inputs: every numeric argument is a finite real scalar (Python or
    NumPy int or float, Decimal, Fraction), checked with
    ``digitalmodel.common.validate``; only ``undrained_shear_strength_kpa``,
    ``friction_angle_deg`` and ``interface_friction_angle_deg`` may be None.
    bool, np.bool_, NaN, infinity, masked values, timedelta, datetime,
    np.timedelta64, np.datetime64, complex values and text raise ValueError,
    as does a ``condition`` that is not the text "undrained" or "drained".

    ``unsupported_area_fraction`` is a real number in [0, 1): the share of the
    effective area taken as unsupported. It defaults to 0. Pass
    ``ABS_DATA_CENTER_BARGE_UNSUPPORTED_FRACTION`` (0.20) for an ABS
    data-centre barge on a broad mat type support, 2/22 (assumed: clause text
    not read). B', L' and the shape and depth factors are not changed; the
    inclination factors use the supported area, so q_ult can fall under a
    horizontal load: it does in clay and in drained soil with c' > 0, but not
    in drained soil with c' = 0, where the inclination factors do not depend
    on the area and only the capacity q_ult * A_s falls. ``effective_area_m2``
    stays A'; ``supported_area_m2`` is (1 - fraction) * A'. Taking the share of
    A' rather than of B * L is an interpretation: ABS does not say how 2/22
    combines with the effective area.
    """
    unsupported_area_fraction = validate.in_range(
        "unsupported_area_fraction", unsupported_area_fraction, 0.0, 1.0,
        high_inclusive=False,
    )
    _validate_finite_inputs(
        width_b_m=width_b_m,
        length_l_m=length_l_m,
        embedment_depth_m=embedment_depth_m,
        submerged_unit_weight_kn_m3=submerged_unit_weight_kn_m3,
        vertical_load_kn=vertical_load_kn,
        moment_knm=moment_knm,
        undrained_shear_strength_kpa=undrained_shear_strength_kpa,
        friction_angle_deg=friction_angle_deg,
        effective_cohesion_kpa=effective_cohesion_kpa,
        interface_friction_angle_deg=interface_friction_angle_deg,
        horizontal_load_kn=horizontal_load_kn,
        moment_other_axis_knm=moment_other_axis_knm,
    )
    # #5364, #5990, #7896: every numeric input goes through common.validate.
    # _validate_finite_inputs raises its type refusals (booleans, arrays,
    # masked, time, complex, text, None) as ValueError naming the argument;
    # validate.positive and non_negative then check each domain and return a
    # binary64 float, so fixed-width NumPy integers cannot wrap later.
    width_b_m = validate.positive("width_b_m", width_b_m)
    length_l_m = validate.positive("length_l_m", length_l_m)
    embedment_depth_m = validate.non_negative("embedment_depth_m", embedment_depth_m)
    submerged_unit_weight_kn_m3 = validate.non_negative(
        "submerged_unit_weight_kn_m3", submerged_unit_weight_kn_m3
    )
    vertical_load_kn = validate.positive("vertical_load_kn", vertical_load_kn)
    moment_knm = validate.finite("moment_knm", moment_knm)
    undrained_shear_strength_kpa = (
        None
        if undrained_shear_strength_kpa is None
        else validate.finite("undrained_shear_strength_kpa", undrained_shear_strength_kpa)
    )
    friction_angle_deg = (
        None
        if friction_angle_deg is None
        else validate.finite("friction_angle_deg", friction_angle_deg)
    )
    effective_cohesion_kpa = validate.finite("effective_cohesion_kpa", effective_cohesion_kpa)
    interface_friction_angle_deg = (
        None
        if interface_friction_angle_deg is None
        else validate.finite("interface_friction_angle_deg", interface_friction_angle_deg)
    )
    horizontal_load_kn = validate.non_negative("horizontal_load_kn", horizontal_load_kn)
    moment_other_axis_knm = validate.finite("moment_other_axis_knm", moment_other_axis_knm)
    # A width equal to the length within rounding (B = 3 * 0.1, L = 0.3) is square.
    if width_b_m > length_l_m and not math.isclose(width_b_m, length_l_m, rel_tol=1e-9):
        raise ValueError("width_b_m must be the shorter plan dimension (B <= L)")
    if not isinstance(eccentricity_axis, str) or eccentricity_axis not in ("B", "L"):
        raise ValueError("eccentricity_axis must be 'B' or 'L'")
    # #5990: a negative strength or interface angle gives a negative capacity.
    if undrained_shear_strength_kpa is not None and undrained_shear_strength_kpa < 0.0:
        raise ValueError("undrained_shear_strength_kpa must be non-negative")
    if effective_cohesion_kpa < 0.0:
        raise ValueError("effective_cohesion_kpa must be non-negative")
    if interface_friction_angle_deg is not None and not (
        0.0 <= interface_friction_angle_deg < 90.0
    ):
        raise ValueError("interface_friction_angle_deg must be in [0, 90) deg")

    notes: list[str] = []
    if not isinstance(condition, str):
        raise ValueError("condition must be 'undrained' or 'drained'")
    condition = condition.strip().lower()
    if condition == "undrained":
        if undrained_shear_strength_kpa is None:
            raise ValueError(
                "undrained condition requires undrained_shear_strength_kpa"
            )
        cohesion = float(undrained_shear_strength_kpa)
        phi_deg = 0.0
    elif condition == "drained":
        if friction_angle_deg is None:
            raise ValueError("drained condition requires friction_angle_deg")
        cohesion = float(effective_cohesion_kpa)
        phi_deg = float(friction_angle_deg)
        if phi_deg == 0.0 and cohesion == 0.0 and horizontal_load_kn > 0.0:
            # The load-inclination factor divides by the soil shear resistance,
            # c' * A' + V * tan(phi), which is zero here (issue #4656).
            raise ValueError(
                "drained condition with friction_angle_deg = 0 and "
                "effective_cohesion_kpa = 0 has no soil shear strength: a "
                "horizontal load cannot be assessed"
            )
    else:
        raise ValueError("condition must be 'undrained' or 'drained'")

    # Effective dimensions (Meyerhof effective area) for moment eccentricity.
    # Two-way eccentricity: the second moment reduces the other dimension.
    eccentricity = abs(moment_knm) / vertical_load_kn if moment_knm else 0.0
    other = abs(moment_other_axis_knm) / vertical_load_kn if moment_other_axis_knm else 0.0
    e_b, e_l = (eccentricity, other) if eccentricity_axis == "B" else (other, eccentricity)
    b_eff = width_b_m - 2.0 * e_b
    l_eff = length_l_m - 2.0 * e_l
    if b_eff <= 0.0 or l_eff <= 0.0:
        axis = "B" if b_eff <= 0.0 else "L"
        raise ValueError(
            f"load eccentricity falls outside the base ({axis} - 2e <= 0): "
            "foundation overturns"
        )
    for dimension, value in (("width", e_b), ("length", e_l)):
        if value > 0.0:
            notes.append(f"effective {dimension} reduced for eccentricity e={value:.3f} m")
    area_eff = b_eff * l_eff
    if not math.isfinite(area_eff) or area_eff == 0.0:
        raise ValueError("effective area must be finite and positive")
    area_supported = area_eff * (1.0 - unsupported_area_fraction)
    if unsupported_area_fraction > 0.0:
        notes.append(
            f"{unsupported_area_fraction:.0%} of the effective area taken as "
            f"unsupported; supported area {area_supported:.3f} m2 "
            "(ABS data centers 2/22, 20 %: assumed, clause text not read)"
        )
    bearing_b, bearing_l = sorted((b_eff, l_eff))

    nc, nq, ngamma = bearing_capacity_factors(phi_deg)
    shape = _shape_factors(phi_deg, bearing_b, bearing_l, nc, nq)
    depth = _depth_factors(phi_deg, embedment_depth_m, bearing_b)

    # Base sliding resistance.
    if condition == "undrained":
        sliding_capacity = cohesion * area_supported
    else:
        # Sliding can occur within the soil or at the interface (FHWA GEC 011).
        delta_deg = (
            min(float(interface_friction_angle_deg), phi_deg)
            if interface_friction_angle_deg is not None
            else phi_deg
        )
        sliding_capacity = (
            vertical_load_kn * math.tan(math.radians(delta_deg))
            + cohesion * area_supported
        )

    if not within_limit(horizontal_load_kn, max(sliding_capacity, 0.0)):
        inclination = {"ic": 0.0, "iq": 0.0, "igamma": 0.0}
        notes.append(
            "horizontal load exceeds the base sliding resistance: the base slides and "
            "no bearing capacity is available"
        )
    else:
        inclination = _inclination_factors(
            phi_deg, horizontal_load_kn, vertical_load_kn, cohesion, area_supported, nc
        )

    # Effective overburden at foundation base.
    p0 = submerged_unit_weight_kn_m3 * embedment_depth_m

    q_c = cohesion * nc * shape["sc"] * depth["dc"] * inclination["ic"]
    q_q = p0 * nq * shape["sq"] * depth["dq"] * inclination["iq"]
    q_g = (
        0.5
        * submerged_unit_weight_kn_m3
        * bearing_b
        * ngamma
        * shape["sgamma"]
        * depth["dgamma"]
        * inclination["igamma"]
    )
    q_ult = q_c + q_q + q_g
    vertical_capacity = q_ult * area_supported
    # Finite inputs can still overflow here (e.g. phi = 89.738 deg: q_ult is
    # finite but q_ult * A' is not). Refuse rather than report unlimited capacity.
    for name, value in (
        ("q_ult_kpa", q_ult),
        ("vertical_capacity_kn", vertical_capacity),
        ("sliding_capacity_kn", sliding_capacity),
    ):
        if not math.isfinite(value):
            raise ValueError(
                f"{name} is not finite ({value!r}): the inputs overflow the "
                "calculation"
            )

    return BearingCapacityResult(
        standard=STANDARD,
        condition=condition,
        Nc=nc,
        Nq=nq,
        Ngamma=ngamma,
        shape_factors=shape,
        depth_factors=depth,
        inclination_factors=inclination,
        effective_width_m=b_eff,
        effective_length_m=l_eff,
        effective_area_m2=area_eff,
        supported_area_m2=area_supported,
        unsupported_area_fraction=unsupported_area_fraction,
        q_ult_kpa=q_ult,
        vertical_capacity_kn=vertical_capacity,
        sliding_capacity_kn=sliding_capacity,
        notes=notes,
    )
