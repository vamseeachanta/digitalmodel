"""Uplift in sand, rock and clay, DNV-RP-F110 (October 2007) App. B.3 and B.4.

Part of issue 7717, shaped for the Deckhand tool ``buried_pipe_cover_screen``.
Source: DNV-RP-F110 "Global buckling of submarine pipelines", October 2007,
Appendix B.3 (cohesionless soils), free from DNV. Equations only; no text is
reproduced. The edition exists in the DNV archive (rules.dnv.com); its exact
provisions have not been checked against a second public source, so the
clause numbers, the Eq. (B.2) printing error, the f models with their bounds
and angle limits, and the Schaminee expression below are assumed and TO
CONFIRM (``SOURCE_STATUS``). The arithmetic of each expression is verified.

Resistance per unit length (SI: m, N/m^3, N/m):

- Eq. (B.1): ``R = g H D + g D^2 (1/2 - pi/8) + f g (H + D/2)^2`` with
  ``f = K tan(phi)`` (Eq. (B.4)), H the cover over the crown, g the submerged
  unit weight of the soil and D the pipe diameter. The printed Eq. (B.2) is
  taken to omit g on the shear term (assumed, TO CONFIRM); that form would not
  be dimensionally consistent, so Eq. (B.1) is used.
- Eq. (B.3): ``Rmax = (1 + f Hc/D) g Hc D`` with ``Hc = H + D/2``, the depth to
  the pipe centre. It equals Eq. (B.1) plus ``g D^2 pi/8``, the soil the pipe
  displaces; both are reported so the spread is visible.
- Mobilisation displacement: 0.005 to 0.010 times H, the text of App. B.3.3
  (p. 44). Table B-2 of App. B.3.5 (p. 46) recommends the narrower 0.005 to
  0.008 H for loose and for medium/dense sand. The full 0.005 to 0.010 H is
  reported.

Uplift factor f, friction angle phi in degrees:

- K0 model (loose sand), Eq. (B.5): ``f = (1 - sin phi) tan phi``;
- KP model (medium and dense sand), Eq. (B.6):
  ``f = tan phi / (sqrt(1 + tan^2 phi) - tan phi sqrt(1 + r))^2`` with the
  roughness r in [-1, 0] (Table B-1 uses -1.00 and -0.97); no default;
- lower bound, Eq. (B.8): 0.1 up to 30 deg, ``0.1 + (phi - 30)/30`` to 45 deg,
  0.6 above;
- upper bound ``fLB + 0.38`` (uniform model of App. B.3.3, Eq. (B.10));
- mean, Eq. (B.9): ``fLB + 0.19`` for 30 <= phi <= 45 only;
- Schaminee et al. (1990) lower bound as quoted in F110, Eq. (B.7):
  ``1.4 (tan phi - 0.5)``; F110 assesses it may be too large above about 40 deg.
  It is negative below arctan(0.5) = 26.565051177 deg, where it is reported
  not established.

The model equations, roughness range, 0.38, 0.19 and the angle limits are
assumed and TO CONFIRM. K0 and KP are evaluated in forms free of
cancellation near 90 deg: ``(1 - sin phi) tan phi = sin phi cos phi /
(1 + sin phi)`` and, with ``q = sqrt(1 + r)``, Eq. (B.6) as
``sin phi cos phi (1 + q sin phi)^2 / (cos^2 phi - r sin^2 phi)^2``.
Accepted domain: phi finite in (0, 90) deg; r None or finite in [-1, 0].

Lower-tail f is unfavourable for uplift (App. B.3.3), so the spread names the
model with the lowest resistance as governing (lower-tail guidance assumed,
TO CONFIRM). No safety factor (F110 Sec. 8.3, gamma_UR, attribution TO
CONFIRM) is applied: the values are characteristic resistances, not a design
check.

Ploughed clay backfill, App. B.4.3 and Table B-8 (``ploughed_clay_uplift``):
``Rlocal = eta Nc sur D`` (Eq. (B.22)), ``Rglobal = g H D + 2 sur (H + D/2)``,
``Rdrained = g H D + f g (H + D/2)^2`` and ``R = min`` of the three, with
eta in [0.55, 0.80] (best estimate 0.65, B.4.3.1) and f in [0.25, 0.40].
Table B-8 drops the ``g D^2 (1/2 - pi/8)`` term of Eq. (B.24) and (B.1).
``Nc = 2 pi [1 + arctan((H + D/2)/D) (1 + r)/3]`` (Eq. (B.23)), r = 0 smooth
to 1 rough, for (H + D/2)/D <= 4.5. Deeper, Nc is held at its value at 4.5
(assumed: F110 gives the deep values only as about 9 smooth and 12 rough).
Table B-8 holds for 1 < H/D < 8; outside it the result is not established.
Jetted clay, assumed Table B-8 model, TO CONFIRM (``jetted_clay_uplift``): Hcons by the
compaction front, Eq. (B.31) and (B.32), and the trench-wall limit, Eq. (B.33).
"""

from __future__ import annotations

import math

from digitalmodel.common import validate as _v

F110 = "DNV-RP-F110 (October 2007)"

#: Width of the uniform f distribution, fUB - fLB (F110 App. B.3.3).
F_RANGE = 0.38
#: Mean above the lower bound, Eq. (B.9).
F_MEAN_OFFSET = 0.19
#: Mobilisation displacement as a fraction of H, F110 App. B.3.3 (p. 44);
#: Table B-2 (App. B.3.5, p. 46) recommends 0.005 to 0.008 for sand.
MOBILISATION_FRACTION = (0.005, 0.010)
MOBILISATION_NOTE = (
    "0.005 to 0.010 H as DNV-RP-F110 (October 2007) App. B.3.3 (p. 44); its "
    "Table B-2 (App. B.3.5, p. 46) recommends 0.005 to 0.008 H for loose and for "
    "medium/dense sand")
#: Provisions taken from F110 that have not been confirmed against a second source.
SOURCE_STATUS = (
    "assumed, TO CONFIRM against the October 2007 edition: the App. B.3 clause "
    "numbers of Eq. (B.1) to (B.10), the Eq. (B.2) printing error, the Eq. (B.3) "
    "alternative, the K0 and KP equations and roughness range, the fLB branches and "
    "angle limits, the uniform width 0.38 and mean offset 0.19, the Schaminee "
    "expression and its warning above 40 deg, and the lower-tail guidance")
#: Angle at which the Schaminee lower bound 1.4 (tan phi - 0.5) is zero, deg.
SCHAMINEE_ZERO_DEG = math.degrees(math.atan(0.5))


def _flb(phi: float) -> float:
    if phi <= 30.0:
        return 0.1
    if phi <= 45.0:
        return 0.1 + (phi - 30.0) / 30.0
    return 0.6


def sand_uplift_factors(friction_angle_deg: float, *, roughness: float | None = None) -> dict:
    """Uplift factor f by each F110 App. B.3 model (see module docstring).

    phi must be a finite real in (0, 90) deg and r None or a finite real in
    [-1, 0] (``digitalmodel.common.validate``). A model whose f is negative is
    reported not established.
    """
    phi = _v.in_range("friction_angle_deg", friction_angle_deg, 0.0, 90.0,
                      low_inclusive=False, high_inclusive=False)
    r = None if roughness is None else _v.in_range("roughness", roughness, -1.0, 0.0)
    s = math.sin(math.radians(phi))
    c = math.sin(math.radians(90.0 - phi))  # cos phi without cancellation near 90 deg
    t = s / c
    flb = _flb(phi)
    schaminee = 1.4 * (t - 0.5)
    out = {
        "k0": {"status": "established", "value": s * c / (1.0 + s),
               "basis": f"{F110} App. B.3.3, Eq. (B.5)"},
        "lower_bound": {"status": "established", "value": flb,
                        "basis": f"{F110} App. B.3.3, Eq. (B.8)"},
        "upper_bound": {"status": "established", "value": flb + F_RANGE,
                        "basis": f"{F110} App. B.3.3, fUB = fLB + 0.38, Eq. (B.10)"},
        "schaminee_lower_bound": {
            "status": "established", "value": schaminee,
            "basis": f"Schaminee et al. (1990), as quoted in {F110} App. B.3.3, Eq. (B.7)"},
    }
    if schaminee < 0.0:
        out["schaminee_lower_bound"] = {
            "status": "not established", "basis": out["schaminee_lower_bound"]["basis"],
            "reason": (f"negative f = {schaminee:.9g}: 1.4 (tan phi - 0.5) is below zero "
                       f"for phi < {SCHAMINEE_ZERO_DEG:.9f} deg, outside the model's range")}
    if r is None:
        out["kp"] = {"status": "not established", "basis": f"{F110} App. B.3.3, Eq. (B.6)",
                     "reason": "no roughness r supplied (Table B-1 uses -1.00 and -0.97)"}
    else:
        q = math.sqrt(1.0 + r)
        kp = s * c * (1.0 + q * s) ** 2 / (c * c - r * s * s) ** 2
        out["kp"] = {"status": "established", "value": kp, "roughness": r,
                     "basis": f"{F110} App. B.3.3, Eq. (B.6)"}
    if 30.0 <= phi <= 45.0:
        out["mean"] = {"status": "established", "value": flb + F_MEAN_OFFSET,
                       "basis": f"{F110} App. B.3.3, Eq. (B.9)"}
    else:
        out["mean"] = {"status": "not established", "basis": f"{F110} App. B.3.3, Eq. (B.9)",
                       "reason": "Eq. (B.9) holds for 30 <= phi <= 45 deg only"}
    if phi > 40.0:
        out["schaminee_lower_bound"]["note"] = (
            "F110 assesses Eq. (B.7) may give too large values above about 40 deg")
    out["source_status"] = SOURCE_STATUS
    return out


def sand_uplift_resistance(
    *,
    pipe_outer_diameter_m: float,
    cover_height_m: float,
    submerged_unit_weight_n_per_m3: float,
    uplift_factor: float,
) -> dict:
    """Uplift resistance by F110 Eq. (B.1) and (B.3) for one f (see module docstring).

    D and g must be finite and positive, H and f finite and non-negative
    (``digitalmodel.common.validate``); a result that overflows is refused.
    """
    d = _v.positive("pipe_outer_diameter_m", pipe_outer_diameter_m)
    h = _v.non_negative("cover_height_m", cover_height_m)
    g = _v.positive("submerged_unit_weight_n_per_m3", submerged_unit_weight_n_per_m3)
    f = _v.non_negative("uplift_factor", uplift_factor)
    return {
        **_vertical_slip(d, h, g, f),
        "mobilisation_displacement_m": [MOBILISATION_FRACTION[0] * h, MOBILISATION_FRACTION[1] * h],
        "mobilisation_note": MOBILISATION_NOTE,
        "basis": f"{F110} App. B.3.2 Eq. (B.1), App. B.3.3 Eq. (B.3)",
    }


#: Rock limits, DNV-RP-F110 (October 2007) App. B.3.5, under Table B-2, p. 46.
ROCK_H_OVER_D = (2.0, 8.0)
ROCK_PARTICLE_MM = (25.0, 75.0)
#: Relative tolerance on the computed H/D, so a cover typed as exactly 2 D or
#: 8 D is not refused for a one-ulp subtraction residual.
ROCK_H_OVER_D_RTOL = 1e-9


def _vertical_slip(d: float, h: float, g: float, f: float) -> dict:
    """F110 App. B.3 resistance terms shared by sand and rock."""
    hc = h + d / 2.0
    weight = g * h * d + g * d * d * (0.5 - math.pi / 8.0)
    shear = f * g * hc * hc
    b3 = (1.0 + f * hc / d) * g * hc * d
    if not all(math.isfinite(v) for v in (weight, shear, weight + shear, b3)):
        raise ValueError("the uplift resistance overflows a float for these inputs")
    return {
        "weight_term_n_per_m": weight,
        "shear_term_n_per_m": shear,
        "eq_b1_n_per_m": weight + shear,
        "eq_b3_n_per_m": b3,
    }


def rock_uplift(
    *,
    pipe_outer_diameter_m: float,
    cover_height_m: float,
    submerged_unit_weight_n_per_m3: float,
    particle_size_mm: float | None = None,
) -> dict:
    """Screen a uniform rock fill with H measured from the crown, in SI units.

    Accepted domain: D and the unit weight finite and positive, H finite and
    non-negative, ``particle_size_mm`` None or finite and positive (checked
    with ``digitalmodel.common.validate``). Bools, NaN, None for a required
    input, text, complex, datetime and timedelta values are refused.

    F110 App. B.3.5 (p. 46) gives rock f in [0.5, 0.8] in Table B-2 and,
    directly under it, 2.0 <= H/OD <= 8.0 and 25 mm <= d_eqv <= 75 mm.
    Robert and Thusyanthan (2015), Table 1, repeats the particle-size range.
    The H/D limits are inclusive within a relative tolerance of 1e-9, so a
    cover of exactly 2 D or 8 D survives the subtraction that forms H. A
    grading outside 25 to 75 mm (compared exactly) gives ``not established``;
    with no grading the 25 to 75 mm range is stated as an assumption.
    No extrapolation, sand mobilisation distance or design factor is applied.
    """
    d = _v.positive("pipe_outer_diameter_m", pipe_outer_diameter_m)
    h = _v.non_negative("cover_height_m", cover_height_m)
    g = _v.positive("submerged_unit_weight_n_per_m3", submerged_unit_weight_n_per_m3)
    size = (None if particle_size_mm is None
            else _v.positive("particle_size_mm", particle_size_mm))
    ratio = _v.finite("H/D", h / d)
    basis = (f"{F110} App. B.3.2 Eq. (B.1), B.3.3 Eq. (B.3), and B.3.5 Table B-2 "
             f"with its limits (p. 46): rock f 0.5 to 0.8, "
             f"{ROCK_H_OVER_D[0]:g} <= H/D <= {ROCK_H_OVER_D[1]:g} and particle "
             f"sizes of {ROCK_PARTICLE_MM[0]:g} to {ROCK_PARTICLE_MM[1]:g} mm. "
             "Particle-size range also in Robert and Thusyanthan (2015), Table 1")
    result = {"model": "rock", "basis": basis, "h_over_d": ratio,
              "particle_size_mm": size,
              "particle_size_range_mm": list(ROCK_PARTICLE_MM)}
    lo, hi = ROCK_H_OVER_D
    if not lo * (1.0 - ROCK_H_OVER_D_RTOL) <= ratio <= hi * (1.0 + ROCK_H_OVER_D_RTOL):
        return {**result, "status": "not established",
                "reason": "rock uplift requires 2 <= H/D <= 8"}
    if size is not None and not ROCK_PARTICLE_MM[0] <= size <= ROCK_PARTICLE_MM[1]:
        return {**result, "status": "not established",
                "reason": f"rock particle size {size!r} mm is outside the 25 to 75 mm "
                          "range of the published rock factors"}
    if size is None:
        result["assumption"] = ("rock particle size assumed within 25 to 75 mm, the range "
                                "of the published rock factors; no grading supplied")

    def bound(f: float) -> dict:
        terms = _vertical_slip(d, h, g, f)
        if not all(math.isfinite(x) and x > 0 for x in terms.values()):
            raise ValueError("rock uplift terms must be finite and positive")
        return {"uplift_factor": f, **terms}

    low, high = bound(0.5), bound(0.8)
    return {
        **result, "status": "assumed", "low": low, "high": high,
        "max_over_min": high["eq_b1_n_per_m"] / low["eq_b1_n_per_m"],
        "safety_factor": "none applied (F110 Sec. 8.3). Download excludes shear.",
        "notice": "Screening result. Verify with a qualified engineer before use.",
    }


def sand_uplift_spread(
    *,
    pipe_outer_diameter_m: float,
    cover_height_m: float,
    submerged_unit_weight_n_per_m3: float,
    friction_angle_deg: float,
    roughness: float | None = None,
) -> dict:
    """Uplift resistance for every f model and the spread between them.

    Domains as ``sand_uplift_factors`` and ``sand_uplift_resistance``.
    """
    factors = sand_uplift_factors(friction_angle_deg, roughness=roughness)
    source_status = factors.pop("source_status")
    models: dict[str, dict] = {}
    for name, fac in factors.items():
        entry = dict(fac)
        if fac["status"] == "established":
            if fac["value"] < 0.0:
                entry.update(status="not established",
                             reason="negative f: the model is outside its range at this angle")
            else:
                entry.update(sand_uplift_resistance(
                    pipe_outer_diameter_m=pipe_outer_diameter_m, cover_height_m=cover_height_m,
                    submerged_unit_weight_n_per_m3=submerged_unit_weight_n_per_m3,
                    uplift_factor=fac["value"]))
        models[name] = entry
    ok = {k: v for k, v in models.items() if v["status"] == "established"}
    gov = min(ok, key=lambda k: ok[k]["eq_b1_n_per_m"])
    hi = max(v["eq_b1_n_per_m"] for v in ok.values())
    lo = ok[gov]["eq_b1_n_per_m"]
    return {
        "friction_angle_deg": _v.finite("friction_angle_deg", friction_angle_deg),
        "models": models,
        "governing": {"model": gov, "uplift_factor": ok[gov]["value"],
                      "eq_b1_n_per_m": lo,
                      "reason": "lower-tail f is unfavourable for uplift (F110 App. B.3.3)"},
        "max_over_min": hi / lo,
        "safety_factor": "none applied; F110 Sec. 8.3 gamma_UR is not part of this screen",
        "source_status": source_status,
    }


#: Table B-8 (ploughing) ranges: eta (low, best estimate B.4.3.1, high) and f.
CLAY_ETA = (0.55, 0.65, 0.80)
CLAY_F = (0.25, 0.40)


def clay_bearing_factor(normalised_depth: float, *, roughness: float) -> float:
    """Nc by F110 Eq. (B.23); depth (H + D/2)/D >= 0, roughness r in [0, 1]."""
    x = min(_v.non_negative("normalised_depth", normalised_depth), 4.5)
    r = _v.in_range("roughness", roughness, 0.0, 1.0)
    return 2.0 * math.pi * (1.0 + math.atan(x) * (1.0 + r) / 3.0)


def ploughed_clay_uplift(
    *,
    pipe_outer_diameter_m: float,
    cover_height_m: float,
    submerged_unit_weight_n_per_m3: float,
    remoulded_shear_strength_n_per_m2: float,
    roughness: float,
) -> dict:
    """Uplift resistance of ploughed clay, F110 Table B-8 (see module docstring).

    D, g and sur must be finite and positive, H finite and non-negative and r in
    [0, 1]. Values outside the Table B-8 parameter ranges are kept but warned.
    """
    d = _v.positive("pipe_outer_diameter_m", pipe_outer_diameter_m)
    h = _v.non_negative("cover_height_m", cover_height_m)
    g = _v.positive("submerged_unit_weight_n_per_m3", submerged_unit_weight_n_per_m3)
    su = _v.positive("remoulded_shear_strength_n_per_m2", remoulded_shear_strength_n_per_m2)
    r = _v.in_range("roughness", roughness, 0.0, 1.0)
    basis = f"{F110} App. B.4.3, Eq. (B.22) to (B.24), Table B-8 (ploughing)"
    ratio = h / d
    if any(math.isclose(ratio, edge, rel_tol=1e-9) for edge in (1.0, 8.0)) or not 1.0 < ratio < 8.0:
        return {"status": "not established", "h_over_d": ratio, "basis": basis,
                "reason": "Table B-8 formulae hold for 1 < H/D < 8"}
    nc = clay_bearing_factor((h + d / 2.0) / d, roughness=r)
    hc = h + d / 2.0
    local = {k: eta * nc * su * d for k, eta in zip(("low", "best_estimate", "high"), CLAY_ETA)}
    glob = g * h * d + 2.0 * su * hc
    drained = {k: g * h * d + f * g * hc * hc for k, f in zip(("low", "high"), CLAY_F)}
    governing = {}
    for end in ("low", "high"):
        cands = {"local": local[end], "global": glob, "drained": drained[end]}
        name = min(cands, key=cands.get)
        governing[end] = {"model": name, "n_per_m": cands[name]}
    warnings = [f"{label} {value:g} is outside the Table B-8 range [{lo:g}, {hi:g}]"
                for label, value, lo, hi in (("sur (N/m^2)", su, 2000.0, 20000.0),
                                             ("gamma' (N/m^3)", g, 5500.0, 8500.0))
                if not (lo <= value <= hi or math.isclose(value, lo, rel_tol=1e-9)
                        or math.isclose(value, hi, rel_tol=1e-9))]
    return {
        "status": "established", "h_over_d": ratio, "roughness": r,
        "bearing_factor_nc": nc, "eta": list(CLAY_ETA), "drained_f": list(CLAY_F),
        "local_n_per_m": local, "global_n_per_m": glob, "drained_n_per_m": drained,
        "governing": governing,
        "max_over_min": governing["high"]["n_per_m"] / governing["low"]["n_per_m"],
        "mobilisation_displacement_m": [0.2 * d, 0.4 * d],
        "warnings": warnings, "basis": basis,
        "safety_factor": "none applied; F110 Sec. 8.3 gamma_UR is not part of this screen",
    }


#: Table B-8 (jetting) ranges: eta (low, high) and su/s'v (low, high).
JETTED_ETA = (0.55, 0.80)
JETTED_SU_RATIO = (0.22, 0.26)


def jetted_clay_uplift(
    *,
    pipe_outer_diameter_m: float,
    cover_height_m: float,
    submerged_unit_weight_n_per_m3: float,
    roughness: float,
    trench_width_m: float,
    fluidised_height_m: float,
    consolidation_coefficient_m2_per_year: float,
    time_years: float,
    wall_friction_angle_deg: float,
    k_gamma: float = 2.0,
    wall_shear_strength_pa: float | None = None,
    wall_adhesion_factor: float | None = None,
    wall_vertical_effective_stress_pa: float | None = None,
) -> dict:
    """Jetted clay uplift, assumed F110 Table B-8 model (TO CONFIRM).

    The jetting equations and ranges need a second public source (#7717).

    Consolidation by the 'compaction front' model of F110 App. B.4.6:
    ``H' = sqrt(k_gamma Cv t)`` capped at the fluidised height Ht (Eq. (B.31)),
    completed at ``tc = Ht^2 / (k_gamma Cv)`` (Eq. (B.32)), with k_gamma = 2
    suggested for consolidation under the weight of the fluidised material.
    The trench-wall friction limit of Eq. (B.33) gives
    ``Hcons = [1 - K0 tan(phi) (Ht - D/2) / B] H' >= 0`` with ``K0 = 1 - sin(phi)``,
    phi the friction angle of the intact clay along the wall and B the trench
    width. Table B-8: ``Rlocal = eta Nc (su/s'v) g Hcons D`` and
    ``Rglobal = g Hcons (D + (su/s'v) Hcons)``, ``R = min``, with eta in
    [0.55, 0.80], su/s'v in [0.22, 0.26] and Nc by Eq. (B.23); the low end pairs
    the low eta and ratio, the high end the high ones. Ht is the height after
    the about 10 % settlement loss F110 B.4.6 notes; the caller applies it.

    Eq. (B.33) holds for ``K0 s'v tan(phi) < alpha su`` (p. 53), su the
    average shear strength of the intact clay along the trench wall. The
    symbol list under the equation defines neither alpha nor s'v, so the
    condition is checked only when the caller gives all three of
    ``wall_shear_strength_pa`` (su), ``wall_adhesion_factor`` (alpha, in
    (0, 1]) and ``wall_vertical_effective_stress_pa`` (s'v; F110 takes the
    pipe centre as the representative depth for the consolidated strength).
    Relative differences up to 1e-12 count as equality to exclude roundoff passes.
    When the condition fails, Hcons by Eq. (B.33) and the resistance are not
    established. Without the three inputs the condition is reported unchecked.

    D, g, B, Ht and Cv must be finite and positive, H and t finite and
    non-negative, r in [0, 1] and phi in (0, 90) degrees. Outside 1 < H/D < 8
    the result is not established.
    """
    d = _v.positive("pipe_outer_diameter_m", pipe_outer_diameter_m)
    h = _v.non_negative("cover_height_m", cover_height_m)
    g = _v.positive("submerged_unit_weight_n_per_m3", submerged_unit_weight_n_per_m3)
    r = _v.in_range("roughness", roughness, 0.0, 1.0)
    b = _v.positive("trench_width_m", trench_width_m)
    ht = _v.positive("fluidised_height_m", fluidised_height_m)
    cv = _v.positive("consolidation_coefficient_m2_per_year", consolidation_coefficient_m2_per_year)
    t = _v.non_negative("time_years", time_years)
    phi_deg = _v.in_range("wall_friction_angle_deg", wall_friction_angle_deg, 0.0, 90.0,
                          low_inclusive=False, high_inclusive=False)
    kg = _v.positive("k_gamma", k_gamma)
    wall = (wall_shear_strength_pa, wall_adhesion_factor, wall_vertical_effective_stress_pa)
    if any(v is not None for v in wall) and any(v is None for v in wall):
        raise ValueError("wall_shear_strength_pa, wall_adhesion_factor and "
                         "wall_vertical_effective_stress_pa are given together or not at all")
    basis = (f"{F110} App. B.4.3 and B.4.6, Eq. (B.23), (B.31) to (B.33), "
             "Table B-8 (jetting), assumed pending a second public source (TO CONFIRM)")
    condition: dict | str = ("Eq. (B.33) applies for K0 s'v tan(phi) < alpha su of the intact "
                             "wall clay; this condition is not checked here")
    if wall[0] is not None:
        su_wall = _v.positive("wall_shear_strength_pa", wall_shear_strength_pa)
        alpha = _v.positive("wall_adhesion_factor", wall_adhesion_factor)
        if alpha > 1.0:
            raise ValueError(f"wall_adhesion_factor must be in (0, 1], got {alpha}")
        sigma = _v.positive("wall_vertical_effective_stress_pa",
                            wall_vertical_effective_stress_pa)
        phi_w = math.radians(phi_deg)
        lhs = (1.0 - math.sin(phi_w)) * sigma * math.tan(phi_w)
        rhs = alpha * su_wall
        condition = {
            "checked": True, "k0_sigma_v_tan_phi_pa": lhs, "alpha_su_pa": rhs,
            "satisfied": lhs < rhs and not math.isclose(lhs, rhs, rel_tol=1e-12),
            "basis": f"{F110} App. B.4.6, Eq. (B.33), p. 53",
            "inputs_note": ("alpha and s'v are caller inputs: the Eq. (B.33) symbol list does "
                            "not define them; su is the average shear strength of the intact "
                            "clay along the trench wall"),
        }
    ratio = h / d
    if any(math.isclose(ratio, edge, rel_tol=1e-9) for edge in (1.0, 8.0)) or not 1.0 < ratio < 8.0:
        return {"status": "not established", "h_over_d": ratio, "basis": basis,
                "reason": "Table B-8 formulae hold for 1 < H/D < 8"}
    if isinstance(condition, dict) and not condition["satisfied"]:
        return {"status": "not established", "h_over_d": ratio, "basis": basis,
                "hcons_condition": condition,
                "reason": ("Eq. (B.33) does not apply: K0 s'v tan(phi) is not distinctly below alpha su, "
                           "so Hcons and the Table B-8 resistance are not established")}
    tc = ht * ht / (kg * cv)
    h_prime = min(math.sqrt(kg * cv * t), ht)
    phi = math.radians(phi_deg)
    k0 = 1.0 - math.sin(phi)
    wall_factor = 1.0 - k0 * math.tan(phi) * (ht - d / 2.0) / b
    hcons = max(wall_factor * h_prime, 0.0)
    nc = clay_bearing_factor((h + d / 2.0) / d, roughness=r)
    local, glob, governing = {}, {}, {}
    for end, eta, su_ratio in zip(("low", "high"), JETTED_ETA, JETTED_SU_RATIO):
        local[end] = eta * nc * su_ratio * g * hcons * d
        glob[end] = g * hcons * (d + su_ratio * hcons)
        name = "local" if local[end] <= glob[end] else "global"
        governing[end] = {"model": name, "n_per_m": min(local[end], glob[end])}
    warnings = []
    if not (4000.0 <= g <= 8000.0 or math.isclose(g, 4000.0, rel_tol=1e-9)
            or math.isclose(g, 8000.0, rel_tol=1e-9)):
        warnings.append(f"gamma' (N/m^3) {g:g} is outside the Table B-8 range [4000, 8000]")
    if ht < h + d / 2.0:
        warnings.append("fluidised height is less than the depth to the pipe centre: "
                        "Table B-8 assumes jetted clay around and above the pipe")
    return {
        "status": "established", "h_over_d": ratio, "roughness": r,
        "consolidation_time_years": tc, "consolidation_complete": t >= tc,
        "consolidated_height_m": h_prime, "wall_factor": wall_factor,
        "consolidation_stress_height_m": hcons, "bearing_factor_nc": nc,
        "eta": list(JETTED_ETA), "su_over_sigma_v": list(JETTED_SU_RATIO),
        "local_n_per_m": local, "global_n_per_m": glob, "governing": governing,
        "mobilisation_displacement_m": [0.03 * d, 0.07 * d],
        "hcons_condition": condition,
        "warnings": warnings, "basis": basis,
        "safety_factor": "none applied; F110 Sec. 8.3 gamma_UR is not part of this screen",
    }
