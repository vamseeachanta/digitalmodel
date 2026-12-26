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

Load-inclination factors, for a horizontal load H at base level:
    undrained: ic = 0.5 + 0.5*sqrt(1 - H/(A'*su)), and p0' is not reduced.
               This is the multiplicative variant. Brinch Hansen (1970) writes
               the phi = 0 case additively, q = c*Nc*(1 + s'c + d'c - i'c) + p0',
               with i'c = 0.5 - 0.5*sqrt(1 - H/(A'*su)); the form used here is
               ic = 1 - i'c, applied as a product with sc and dc.
    drained (Brinch Hansen 1970):   iq     = (1 - 0.5*H/(V + A'*c'*cot(phi)))**5
               igamma = (1 - 0.7*H/(V + A'*c'*cot(phi)))**5
               ic     = iq - (1 - iq)/(Nc*tan(phi))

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
    q_ult_kpa: float
    vertical_capacity_kn: float
    sliding_capacity_kn: float
    notes: list[str] = field(default_factory=list)


def _validate_finite_inputs(
    optional: tuple[str, ...] = (), **inputs: float | None
) -> dict[str, float | None]:
    """Refuse every input that is not a finite real scalar.

    None is allowed only for a name listed in ``optional``. Every other value
    must pass ``digitalmodel.common.validate.finite``: a
    Python or NumPy real (int, float, np.int32, np.float32, Decimal, ...).
    bool and np.bool_, NaN and infinity, masked values, timedelta, datetime,
    np.timedelta64, np.datetime64, complex values and text are refused. The
    error stays a ValueError, as callers of this module expect. Returns each
    value as a float (None stays None), so Decimal and Fraction inputs mix
    with float arithmetic.
    """
    checked: dict[str, float | None] = {}
    for name, value in inputs.items():
        if value is None and name in optional:
            checked[name] = None
            continue
        try:
            checked[name] = validate.finite(name, value)
        except (TypeError, ValueError) as exc:
            raise ValueError(f"{name} must be a finite number") from exc
    return checked


def bearing_capacity_factors(phi_deg: float) -> tuple[float, float, float]:
    """Brinch Hansen bearing-capacity factors (Nc, Nq, Ngamma)."""
    phi_deg = _validate_finite_inputs(phi_deg=phi_deg)["phi_deg"]
    if phi_deg < 0.0:
        raise ValueError("friction angle must be non-negative")
    if phi_deg >= 90.0:
        raise ValueError(f"friction angle must be below 90 deg, got {phi_deg!r}")
    phi = math.radians(phi_deg)
    if phi_deg == 0.0:
        return 2.0 + math.pi, 1.0, 0.0
    try:
        # exp(pi tan(phi)) exceeds the float range above about 89.75 deg (#5990).
        nq = math.exp(math.pi * math.tan(phi)) * math.tan(math.pi / 4 + phi / 2) ** 2
    except OverflowError as error:
        raise ValueError(
            f"friction angle {phi_deg!r} deg gives a bearing factor Nq beyond the "
            "float range"
        ) from error
    nc = (nq - 1.0) / math.tan(phi)
    ngamma = 1.5 * (nq - 1.0) * math.tan(phi)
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
    phi_deg: float, depth: float, b_eff: float, nc: float
) -> dict[str, float]:
    # Brinch Hansen (1970) depth factors: k = D/B for D/B <= 1 and k = arctan(D/B)
    # (radians) for D/B > 1 (issues #6027, #5989). Nc*tan(phi) = Nq - 1, so dc
    # stays close to the undrained value as the friction angle goes to zero.
    ratio = depth / b_eff
    k = ratio if ratio <= 1.0 else math.atan(ratio)
    if phi_deg == 0.0:
        return {"dc": 1.0 + 0.4 * k, "dq": 1.0, "dgamma": 1.0}
    phi = math.radians(phi_deg)
    dq = 1.0 + 2.0 * math.tan(phi) * (1.0 - math.sin(phi)) ** 2 * k
    dc = dq - (1.0 - dq) / (nc * math.tan(phi))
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
    ratio = horizontal / (vertical + area_eff * cohesion / tan_phi)
    iq = max(1.0 - 0.5 * ratio, 0.0) ** 5
    igamma = max(1.0 - 0.7 * ratio, 0.0) ** 5
    ic = max(iq - (1.0 - iq) / (nc * tan_phi), 0.0)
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
    """
    # #5364: refuse NaN and values with no physical meaning.
    try:
        validate.non_negative("submerged_unit_weight_kn_m3", submerged_unit_weight_kn_m3)
    except (TypeError, ValueError) as exc:
        raise ValueError(
            "submerged_unit_weight_kn_m3 must be finite and >= 0, "
            f"got {submerged_unit_weight_kn_m3!r}"
        ) from exc
    checked = _validate_finite_inputs(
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
        optional=(
            "undrained_shear_strength_kpa",
            "friction_angle_deg",
            "interface_friction_angle_deg",
        ),
    )
    width_b_m = checked["width_b_m"]
    length_l_m = checked["length_l_m"]
    embedment_depth_m = checked["embedment_depth_m"]
    submerged_unit_weight_kn_m3 = checked["submerged_unit_weight_kn_m3"]
    vertical_load_kn = checked["vertical_load_kn"]
    moment_knm = checked["moment_knm"]
    undrained_shear_strength_kpa = checked["undrained_shear_strength_kpa"]
    friction_angle_deg = checked["friction_angle_deg"]
    effective_cohesion_kpa = checked["effective_cohesion_kpa"]
    interface_friction_angle_deg = checked["interface_friction_angle_deg"]
    horizontal_load_kn = checked["horizontal_load_kn"]
    moment_other_axis_knm = checked["moment_other_axis_knm"]
    if width_b_m <= 0.0 or length_l_m <= 0.0:
        raise ValueError("foundation width and length must be positive")
    if width_b_m > length_l_m:
        raise ValueError("width_b_m must be the shorter plan dimension (B <= L)")
    if embedment_depth_m < 0.0:
        raise ValueError("embedment_depth_m must be non-negative")
    if vertical_load_kn <= 0.0:
        raise ValueError("vertical_load_kn must be positive")
    if horizontal_load_kn < 0.0:
        raise ValueError("horizontal_load_kn must be nonnegative")
    if eccentricity_axis not in ("B", "L"):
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
    bearing_b, bearing_l = sorted((b_eff, l_eff))

    nc, nq, ngamma = bearing_capacity_factors(phi_deg)
    shape = _shape_factors(phi_deg, bearing_b, bearing_l, nc, nq)
    depth = _depth_factors(phi_deg, embedment_depth_m, bearing_b, nc)

    # Base sliding resistance.
    if condition == "undrained":
        sliding_capacity = cohesion * area_eff
    else:
        delta_deg = (
            float(interface_friction_angle_deg)
            if interface_friction_angle_deg is not None
            else phi_deg
        )
        sliding_capacity = (
            vertical_load_kn * math.tan(math.radians(delta_deg)) + cohesion * area_eff
        )

    if not within_limit(horizontal_load_kn, max(sliding_capacity, 0.0)):
        inclination = {"ic": 0.0, "iq": 0.0, "igamma": 0.0}
        notes.append(
            "horizontal load exceeds the base sliding resistance: the base slides and "
            "no bearing capacity is available"
        )
    else:
        inclination = _inclination_factors(
            phi_deg, horizontal_load_kn, vertical_load_kn, cohesion, area_eff, nc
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
    vertical_capacity = q_ult * area_eff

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
        q_ult_kpa=q_ult,
        vertical_capacity_kn=vertical_capacity,
        sliding_capacity_kn=sliding_capacity,
        notes=notes,
    )
