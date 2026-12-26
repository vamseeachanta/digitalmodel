"""Uplift resistance of a pipe buried in sand: DNV-RP-F110 (October 2007) App. B.3.

Part of issue 7717, shaped for the Deckhand tool ``buried_pipe_cover_screen``.
Source: DNV-RP-F110 "Global buckling of submarine pipelines", October 2007,
Appendix B.3 (cohesionless soils), free from DNV. Equations only; no text is
reproduced.

Resistance per unit length (SI: m, N/m^3, N/m):

- Eq. (B.1): ``R = g H D + g D^2 (1/2 - pi/8) + f g (H + D/2)^2`` with
  ``f = K tan(phi)`` (Eq. (B.4)), H the cover over the crown, g the submerged
  unit weight of the soil and D the pipe diameter. The printed Eq. (B.2) omits
  g on the shear term; that form is not dimensionally consistent, so Eq. (B.1)
  is used.
- Eq. (B.3): ``Rmax = (1 + f Hc/D) g Hc D`` with ``Hc = H + D/2``, the depth to
  the pipe centre. It equals Eq. (B.1) plus ``g D^2 pi/8``, the soil the pipe
  displaces; both are reported so the spread is visible.
- Mobilisation displacement: 0.005 to 0.010 times H (App. B.3.3 text).

Uplift factor f, friction angle phi in degrees:

- K0 model (loose sand), Eq. (B.5): ``f = (1 - sin phi) tan phi``;
- KP model (medium and dense sand), Eq. (B.6):
  ``f = tan phi / (sqrt(1 + tan^2 phi) - tan phi sqrt(1 + r))^2`` with the
  roughness r in [-1, 0] (Table B-1 uses -1.00 and -0.97); no default;
- lower bound, Eq. (B.8): 0.1 up to 30 deg, ``0.1 + (phi - 30)/30`` to 45 deg,
  0.6 above;
- upper bound ``fLB + 0.38`` (uniform model of App. B.3.3, Eq. (B.10));
- mean, Eq. (B.9): ``fLB + 0.19`` for 30 <= phi <= 45 only;
- Schamine et al. (1990) lower bound as quoted in F110, Eq. (B.7):
  ``1.4 (tan phi - 0.5)``; F110 assesses it may be too large above about 40 deg.

Lower-tail f is unfavourable for uplift (App. B.3.3), so the spread names the
model with the lowest resistance as governing. No safety factor (F110 Sec. 8.3,
gamma_UR) is applied: the values are characteristic resistances, not a design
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
Jetted clay (Table B-8 first row) needs Hcons, Eq. (B.33), and is not covered.
"""

from __future__ import annotations

import math

from digitalmodel.common import validate as _v

F110 = "DNV-RP-F110 (October 2007)"

#: Width of the uniform f distribution, fUB - fLB (F110 App. B.3.3).
F_RANGE = 0.38
#: Mean above the lower bound, Eq. (B.9).
F_MEAN_OFFSET = 0.19
#: Mobilisation displacement as a fraction of H (F110 App. B.3.3 text).
MOBILISATION_FRACTION = (0.005, 0.010)


def _number(name: str, value: float) -> float:
    if isinstance(value, bool) or not isinstance(value, (int, float)) or not math.isfinite(value):
        raise ValueError(f"{name} must be a finite number, got {value!r}")
    return float(value)


def _positive(name: str, value: float, allow_zero: bool = False) -> float:
    v = _number(name, value)
    if v < 0 or (v == 0 and not allow_zero):
        raise ValueError(f"{name} must be {'non-negative' if allow_zero else 'positive'}, got {v}")
    return v


def _flb(phi: float) -> float:
    if phi <= 30.0:
        return 0.1
    if phi <= 45.0:
        return 0.1 + (phi - 30.0) / 30.0
    return 0.6


def sand_uplift_factors(friction_angle_deg: float, *, roughness: float | None = None) -> dict:
    """Uplift factor f by each F110 App. B.3 model (see module docstring)."""
    phi = _number("friction_angle_deg", friction_angle_deg)
    if not 0.0 < phi < 90.0:
        raise ValueError(f"friction_angle_deg must lie between 0 and 90, got {phi}")
    t = math.tan(math.radians(phi))
    flb = _flb(phi)
    out = {
        "k0": {"status": "established", "value": (1.0 - math.sin(math.radians(phi))) * t,
               "basis": f"{F110} App. B.3.3, Eq. (B.5)"},
        "lower_bound": {"status": "established", "value": flb,
                        "basis": f"{F110} App. B.3.3, Eq. (B.8)"},
        "upper_bound": {"status": "established", "value": flb + F_RANGE,
                        "basis": f"{F110} App. B.3.3, fUB = fLB + 0.38, Eq. (B.10)"},
        "schaminee_lower_bound": {
            "status": "established", "value": 1.4 * (t - 0.5),
            "basis": f"Schaminee et al. (1990), as quoted in {F110} App. B.3.3, Eq. (B.7)"},
    }
    if roughness is None:
        out["kp"] = {"status": "not established", "basis": f"{F110} App. B.3.3, Eq. (B.6)",
                     "reason": "no roughness r supplied (Table B-1 uses -1.00 and -0.97)"}
    else:
        r = _number("roughness", roughness)
        if not -1.0 <= r <= 0.0:
            raise ValueError(f"roughness must lie between -1 and 0, got {r}")
        kp = t / (math.sqrt(1.0 + t * t) - t * math.sqrt(1.0 + r)) ** 2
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
    return out


def sand_uplift_resistance(
    *,
    pipe_outer_diameter_m: float,
    cover_height_m: float,
    submerged_unit_weight_n_per_m3: float,
    uplift_factor: float,
) -> dict:
    """Uplift resistance by F110 Eq. (B.1) and (B.3) for one f (see module docstring)."""
    d = _positive("pipe_outer_diameter_m", pipe_outer_diameter_m)
    h = _positive("cover_height_m", cover_height_m, allow_zero=True)
    g = _positive("submerged_unit_weight_n_per_m3", submerged_unit_weight_n_per_m3)
    f = _positive("uplift_factor", uplift_factor, allow_zero=True)
    hc = h + d / 2.0
    weight = g * h * d + g * d * d * (0.5 - math.pi / 8.0)
    shear = f * g * hc * hc
    return {
        "weight_term_n_per_m": weight,
        "shear_term_n_per_m": shear,
        "eq_b1_n_per_m": weight + shear,
        "eq_b3_n_per_m": (1.0 + f * hc / d) * g * hc * d,
        "mobilisation_displacement_m": [MOBILISATION_FRACTION[0] * h, MOBILISATION_FRACTION[1] * h],
        "basis": f"{F110} App. B.3.2 Eq. (B.1), App. B.3.3 Eq. (B.3)",
    }


def sand_uplift_spread(
    *,
    pipe_outer_diameter_m: float,
    cover_height_m: float,
    submerged_unit_weight_n_per_m3: float,
    friction_angle_deg: float,
    roughness: float | None = None,
) -> dict:
    """Uplift resistance for every f model and the spread between them."""
    factors = sand_uplift_factors(friction_angle_deg, roughness=roughness)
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
        "friction_angle_deg": float(friction_angle_deg),
        "models": models,
        "governing": {"model": gov, "uplift_factor": ok[gov]["value"],
                      "eq_b1_n_per_m": lo,
                      "reason": "lower-tail f is unfavourable for uplift (F110 App. B.3.3)"},
        "max_over_min": hi / lo,
        "safety_factor": "none applied; F110 Sec. 8.3 gamma_UR is not part of this screen",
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
