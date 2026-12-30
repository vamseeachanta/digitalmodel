"""Hydrodynamic coefficients of a box-idealised subsea structure (#7737).

Port of a legacy workbook method for a mudmat, small frame or spool support
idealised as a box, for a lowering or splash-zone analysis. Pure functions; the
OrcaFlex buoy template in ``code_dnvrph103_hydrodynamics_rectangular`` is not
needed.

Units: mass in tonnes (te), lengths in m, perforation in percent. Added mass is
in te, inertia in te m^2. Axes: x along the length L, y along the width W, z
along the height H. ``zg_m`` is measured from the box mid-height; the workbook
adds H/2 before the parallel-axis term, so the inertia axes pass through the
box bottom-face centre.

Method:

- Drag, x face: D = sqrt(W H), CDS = T1(L/D), area W H; y face with L and W
  swapped. z face: CDS = T2(max(L, W)/min(L, W)), area L W (1 - p/100).
  Cd_deep = CDS and Cd_splash = max(3 CDS, 2.5).
- Added mass in direction i, with a <= b the face dimensions normal to i and c
  the dimension along i: CA = T3(b/a), A0 = rho CA (pi/4) a^2 b,
  lambda = sqrt(a b)/(c + sqrt(a b)),
  A = [1 + sqrt((1 - lambda^2)/(2 (1 + lambda^2)))] A0; in z only, the
  perforation reduction (p <= 5: 1; 5 < p < 34: 0.7 + 0.3 cos(pi (p - 5)/34);
  34 <= p <= 50: exp((10 - p)/28)). Ca = A/(W_air - W_wat).
- Added inertia about i: dI = (W_air - W_wat) (a^2 + b^2)/12;
  a' = (dimension along i)/2, b' = sqrt(product of the other two / pi),
  r = b'/a'; CArot = P_up(r) for r < ``rotation_branch_ratio``, otherwise
  P_lo(1/r) 2 b'^3/(a' (a'^2 + b'^2)).
- Mass inertia: W_air (d_j^2 + d_k^2)/12 plus W_air times the squared distance
  from axis i to (xg, yg, zg + H/2).

Threshold note: the workbook's label cell tests r < 1/6 but its branch formula
tests r < 1.6. The workbook computes with 1.6, so that is the default; the
value is a parameter and is not corrected here.

References: DNV-RP-H103 (April 2011), checked against the free DNV edition on
25 Dec 2026 (it was replaced by DNV-RP-N103, 2017; check the edition on the
project basis). Locators, values only:

- T1: Table B-2, square rod parallel to flow (L/D 1.0 to 5.0, Re = 1.7e5). The
  point L/D = 1000 -> 1.0 is the workbook's own extension; it is not in the table.
- T2: Table B-2, rectangular plate normal to flow (B/H; infinity as 1000).
- T3 and VR = (pi/4) a^2 b: Table A-2, rectangular plates, vertical motion
  (infinity as 1000).
- Cd_splash: 4.6.2.4 gives CD >= 2.5 for typical subsea structures in
  oscillatory flow; 4.6.2.2 gives CD typically two to three times CDS. The
  factor 3 is the upper end of that range.
- lambda correction: 4.6.3.3, stated for heave of a body with vertical sides,
  lambda = sqrt(Ap)/(h + sqrt(Ap)). The workbook also applies it in x and y.
- Perforation reduction: 4.6.4.1, heave added mass, p in percent, not applicable
  above 50 %.

The rotational added-inertia polynomials are a legacy workbook fit; they are not
in Table A-2 and the workbook names no source. For r < 1, P_up(r) tracks Lamb's
k' for a prolate spheroid rotating about an equatorial diameter, taken against
r = b/a (Lamb, Hydrodynamics, 6th ed., 1932, Art. 115, Eq. (8) and table,
p. 155): within 0.0085 of every printed row from a/b = 1.50 to 9.97, within
0.0095 of Eq. (8) for r = 0.10 to 0.99. P_up(1) = 0.0035 against zero
for a sphere.

Axis check. With Lamb's a = a' and b = b', axis i is the spheroid's
symmetry axis. Spin about i drives no normal velocity in ideal flow and
has zero added inertia. Lamb's equatorial rotation is perpendicular to i.
For example, L = 4, W = pi, H = 1 m gives r_x = 0.5 and CArot_x = 0.238228
against Lamb's equatorial 0.240. The axes differ despite the agreement.
The box fit remains assumed. A physical justification for applying the
equatorial coefficient about i is not established.

Oblate comparison. Continuing Eq. (8) to b/a > 1 gives an independent
shape check. On r = 1.00 to 1.59 in steps of 0.01 the largest absolute
P_up difference is 0.026547 at 1.59. At r = 2 the scaled P_lo gives
0.315770 against 0.338578. Removing the scale factor, P_lo(s) differs
from k' s(1 + s^2)/2 by at most 0.007404 on s = 1/r from 0.001 to
0.625 in steps of 0.001. As r grows, CArot/r tends to 2 P_lo(0) =
0.4188 against 4/(3 pi) = 0.424413. The connection of either polynomial
to Lamb is assumed. Their published source is not established.

Lookups interpolate linearly and refuse a ratio outside the table (the
workbook returns #N/A there); they never clip.

Input domain (checked with ``digitalmodel.common.validate``): weights, L, W, H
and ``rotation_branch_ratio`` finite and positive; ``perforation_pct`` in
[0, 50]; xg, yg, zg finite. Python and NumPy real scalars (int32 too) and 0-d
numeric arrays are accepted. A bool, None, text, complex, datetime, timedelta or
masked value raises TypeError; NaN, an infinity or a value outside its domain
raises ValueError. A value within ``math.isclose(rel_tol=1e-9)`` of a table end,
of the perforation limits 5, 34 and 50 or of the default rotation threshold
1.6 counts as on that edge. Other rotation thresholds use a strict comparison.
"""

from __future__ import annotations

import math

from digitalmodel.common import validate

#: Sea-water density fixed in the workbook, te/m^3.
RHO_TE_PER_M3 = 1.025

#: T1, axial flow on a flat-faced prism: L/D -> CDS (workbook values).
T1_PRISM_CDS = ((1.0, 1.15), (1.5, 0.97), (2.0, 0.87), (2.5, 0.90), (3.0, 0.93),
                (4.0, 0.95), (5.0, 0.95), (1000.0, 1.0))
#: T2, flat plate normal to the flow: B/H -> CDS (workbook values).
T2_PLATE_CDS = ((1.0, 1.16), (5.0, 1.20), (10.0, 1.50), (1000.0, 1.90))
#: T3, rectangular plate added mass: b/a -> CA (workbook values).
T3_PLATE_CA = ((1.0, 0.579), (1.25, 0.642), (1.5, 0.690), (1.59, 0.704), (2.0, 0.757),
               (2.5, 0.801), (3.0, 0.830), (3.17, 0.840), (4.0, 0.872), (5.0, 0.897),
               (6.25, 0.917), (8.0, 0.934), (10.0, 0.947), (1000.0, 1.0))

_H103 = "DNV-RP-H103 (April 2011)"

#: Where each table comes from, and the points the workbook adds to it.
TABLE_SOURCES = {
    "T1": {"locator": f"{_H103} Table B-2, square rod parallel to flow",
           "workbook_extension": [[1000.0, 1.0]]},
    "T2": {"locator": f"{_H103} Table B-2, rectangular plate normal to flow direction",
           "workbook_extension": []},
    "T3": {"locator": f"{_H103} Table A-2, rectangular plates, vertical motion",
           "workbook_extension": []},
}

#: Legacy workbook polynomial fits, highest power first.
_P_UP = (-0.8958, 5.1304, -11.616, 12.599, -5.3891, -0.8306, 1.0056)
_P_LO = (-0.2602, 1.3492, -2.5645, 2.6105, -1.4314, 0.086, 0.2094)

_AXES = "xyz"


_positive = validate.positive
_finite = validate.finite


def _on(value: float, edge: float) -> bool:
    return math.isclose(value, edge, rel_tol=1e-9)


def _snap(value: float, *edges: float) -> float:
    """Return the edge ``value`` is within rel_tol=1e-9 of, else ``value``."""
    return next((e for e in edges if _on(value, e)), value)


def _perforation(p: float) -> float:
    p = _snap(validate.finite("perforation_pct", p), 0.0, 5.0, 34.0, 50.0)
    return validate.in_range("perforation_pct", p, 0.0, 50.0)


def _lookup(table: tuple, name: str, ratio: float) -> float:
    """Linear interpolation in ``table``; a ratio outside it is refused."""
    ratio = _snap(ratio, table[0][0], table[-1][0])
    if not table[0][0] <= ratio <= table[-1][0]:
        raise ValueError(
            f"table {name}: ratio {ratio:.4f} is outside {table[0][0]} to {table[-1][0]}; "
            "the workbook returns #N/A here and no value is extrapolated")
    for (x0, y0), (x1, y1) in zip(table, table[1:]):
        if ratio <= x1:
            return y0 + (y1 - y0) * (ratio - x0) / (x1 - x0)
    raise AssertionError("unreachable")


def _poly(coeffs: tuple, x: float) -> float:
    acc = 0.0
    for c in coeffs:
        acc = acc * x + c
    return acc


#: Lamb (1932), Art. 115, table below Eq. (8), p. 155: (a/b, k') for a prolate
#: spheroid rotating about an equatorial diameter. Row 1.50 read from the page
#: image (the scan's text layer gives 1-60).
LAMB_1932_PROLATE_K_ROT = {
    "locator": "Lamb, Hydrodynamics, 6th ed. (Cambridge, 1932), Art. 115, "
               "Eq. (8) and table, p. 155",
    "rows": (
        (1.0, 0.0), (1.50, 0.094), (2.00, 0.240), (2.51, 0.367), (2.99, 0.465),
        (3.99, 0.608), (4.99, 0.701), (6.01, 0.764), (6.97, 0.805),
        (8.01, 0.840), (9.02, 0.865), (9.97, 0.883),
    ),
}


def _near_sphere_k(q: float) -> float:
    """Eq. (8) near the sphere, with signed q = 1 - (b/a)^2."""
    # Expand atanh(sqrt(q))/sqrt(q) before subtracting the shape factors.
    # (beta0 - alpha0)/q has the same real series on both sides of zero.
    # Both aspect ratios up to 1.04 give |q| < 0.1, so the omitted
    # tail after 16 terms is below 1e-18.
    scaled_diff = 0.0
    for n in range(16, 0, -1):
        scaled_diff = scaled_diff * q + 6 / ((2 * n + 1) * (2 * n + 3))
    return q**2 * scaled_diff / ((2 - q) * (2 - (2 - q) * scaled_diff))


def lamb_prolate_rotational_k(aspect_ratio: float) -> float:
    """Lamb's k' for a prolate spheroid, ``aspect_ratio`` = a/b >= 1.

    Lamb (1932), Art. 115, Eq. (8): k' = e^4 (beta0 - alpha0) /
    ((2 - e^2) [2 e^2 - (2 - e^2)(beta0 - alpha0)]), with e^2 = 1 - (b/a)^2
    and alpha0, beta0 of Art. 114 for the prolate form. Dimensionless; 0 for a
    sphere, tending to 1 as a/b grows.
    """
    ratio = validate.finite("aspect_ratio", aspect_ratio)
    if ratio < 1.0:
        raise ValueError(f"aspect_ratio must be >= 1 (a/b); got {ratio}")
    if ratio <= 1.04:
        return _near_sphere_k((ratio - 1) * (ratio + 1) / ratio**2)
    # Written in s = b/a so that 1 - e^2 = s^2 is exact and
    # log((1 + e)/(1 - e)) = 2 log((1 + e)/s) stays finite when e rounds to 1.
    s = 1.0 / ratio
    e = math.sqrt((1.0 - s) * (1.0 + s))
    e2 = e * e
    one_minus_e2 = s * s
    log_term = 2.0 * (math.log1p(e) - math.log(s))
    alpha0 = 2.0 * one_minus_e2 / e**3 * (0.5 * log_term - e)
    beta0 = 1.0 / e2 - one_minus_e2 / (2.0 * e**3) * log_term
    diff = beta0 - alpha0
    return e2**2 * diff / ((2.0 - e2) * (2.0 * e2 - (2.0 - e2) * diff))


def lamb_oblate_rotational_k(aspect_ratio: float) -> float:
    """Equatorial k' for an oblate spheroid, aspect_ratio = b/a >= 1.

    Dimensionless, relative to displaced-fluid equatorial inertia. Derived
    from Lamb, Hydrodynamics, 6th ed. (1932), Arts. 114-115, Eq. (8) on
    p. 155 by continuing e^2 = 1 - (b/a)^2 below zero. With s = a/b,
    t = 1 - s^2, atanh(i x) = i atan(x) gives alpha0 = 2(1 - s u)/t,
    u = acos(s)/sqrt(t). For d = alpha0 - beta0 = 1.5 alpha0 - 1,
    k' = t^2 d / ((1 + s^2) (2 t - (1 + s^2) d)).
    This comparison is separate from the workbook calculation.
    """
    ratio = validate.finite("aspect_ratio", aspect_ratio)
    if ratio < 1.0:
        raise ValueError(f"aspect_ratio must be >= 1 (b/a); got {ratio}")
    if ratio <= 1.04:
        return _near_sphere_k((1 - ratio) * (1 + ratio))
    s = 1.0 / ratio
    s2 = s * s
    t = 1.0 - s2
    u = math.acos(s) / math.sqrt(t)
    # Factor s out of the denominator before cancellation in the disk limit.
    numerator = t**2 * (2 + s2 - 3 * s * u)
    denominator = (1 + s2) * (3 * (1 + s2) * u - s * (7 - s2))
    return (numerator / denominator) * ratio


def rotational_polynomial_upper(r: float) -> float:
    """Workbook P_up for 0 < r <= 1.6, including its left limit at the switch."""
    return _poly(_P_UP, validate.in_range("r", r, 0, 1.6, low_inclusive=False))


def _dims(length_m: float, width_m: float, height_m: float) -> dict:
    return {"x": _positive("length_m", length_m), "y": _positive("width_m", width_m),
            "z": _positive("height_m", height_m)}


def _others(axis: str) -> tuple[str, str]:
    j, k = (a for a in _AXES if a != axis)
    return j, k


def _displaced_mass(weight_air_te: float, weight_water_te: float) -> float:
    w_air = _positive("weight_air_te", weight_air_te)
    w_wat = _positive("weight_water_te", weight_water_te)
    if w_wat >= w_air:
        raise ValueError(f"weight_water_te {w_wat} must be below weight_air_te {w_air}")
    return w_air - w_wat


def box_drag(*, length_m: float, width_m: float, height_m: float,
             perforation_pct: float) -> dict:
    """Drag areas [m^2] and coefficients by face (see module docstring)."""
    d = _dims(length_m, width_m, height_m)
    p = _perforation(perforation_pct)
    big, small = max(d["x"], d["y"]), min(d["x"], d["y"])
    area, cds = {}, {}
    for axis, cross in (("x", "y"), ("y", "x")):
        diameter = math.sqrt(d[cross] * d["z"])
        area[axis] = d[cross] * d["z"]
        cds[axis] = _lookup(T1_PRISM_CDS, "T1", d[axis] / diameter)
    area["z"] = d["x"] * d["y"] * (1.0 - p / 100.0)
    cds["z"] = _lookup(T2_PLATE_CDS, "T2", big / small)
    return {"Ad": area, "CDS": cds, "Cd_deep": dict(cds),
            "Cd_splash": {a: max(3.0 * v, 2.5) for a, v in cds.items()}}


def box_added_mass(*, weight_air_te: float, weight_water_te: float, length_m: float,
                   width_m: float, height_m: float, perforation_pct: float,
                   rotation_branch_ratio: float = 1.6, **_ignored) -> dict:
    """Translational added mass [te] and rotational added inertia [te m^2].

    A negative rotational fit raises ValueError.
    """
    d = _dims(length_m, width_m, height_m)
    p = _perforation(perforation_pct)
    m_disp = _displaced_mass(weight_air_te, weight_water_te)
    threshold = _positive("rotation_branch_ratio", rotation_branch_ratio)
    out = {k: {} for k in ("CA_plate", "lambda", "A", "Ca", "dI", "CArot")}
    for axis in _AXES:
        j, k = _others(axis)
        a, b, c = min(d[j], d[k]), max(d[j], d[k]), d[axis]
        ca = _lookup(T3_PLATE_CA, "T3", b / a)
        a0 = RHO_TE_PER_M3 * ca * math.pi / 4.0 * a * a * b
        lam = math.sqrt(a * b) / (c + math.sqrt(a * b))
        added = (1.0 + math.sqrt((1.0 - lam * lam) / (2.0 * (1.0 + lam * lam)))) * a0
        if axis == "z":
            if 5.0 < p < 34.0:
                added *= 0.7 + 0.3 * math.cos(math.pi * (p - 5.0) / 34.0)
            elif p >= 34.0:
                added *= math.exp((10.0 - p) / 28.0)
        a_half = d[axis] / 2.0
        b_eq = math.sqrt(d[j] * d[k] / math.pi)
        r = b_eq / a_half
        if r < threshold and not (threshold == 1.6 and _on(r, threshold)):
            carot = _poly(_P_UP, r)
        else:
            carot = _poly(_P_LO, 1.0 / r) * 2.0 * b_eq**3 / (a_half * (a_half**2 + b_eq**2))
        if carot < 0.0:
            raise ValueError(f"negative CArot on {axis} axis at r={r:.6g}, "
                             f"rotation_branch_ratio={threshold}")
        out["CA_plate"][axis] = ca
        out["lambda"][axis] = lam
        out["A"][axis] = added
        out["Ca"][axis] = added / m_disp
        out["dI"][axis] = m_disp * (d[j] ** 2 + d[k] ** 2) / 12.0
        out["CArot"][axis] = carot
    return out


def box_mass_inertia(*, weight_air_te: float, length_m: float, width_m: float,
                     height_m: float, xg_m: float, yg_m: float, zg_m: float,
                     **_ignored) -> dict:
    """Mass inertia [te m^2] about the supplied CoG and the bottom-face centre.

    I_centre is the assumed centroidal inertia. The workbook uses the uniform
    box formula about the CoG even when it is offset from the geometric centre.
    I_bottom shifts those axes to the bottom-face centre by the parallel-axis theorem.
    I_cog is a legacy alias for I_bottom and includes the same shift.
    """
    d = _dims(length_m, width_m, height_m)
    w_air = _positive("weight_air_te", weight_air_te)
    cog = {"x": _finite("xg_m", xg_m), "y": _finite("yg_m", yg_m),
           "z": _finite("zg_m", zg_m) + d["z"] / 2.0}
    centre, about = {}, {}
    for axis in _AXES:
        j, k = _others(axis)
        centre[axis] = w_air * (d[j] ** 2 + d[k] ** 2) / 12.0
        about[axis] = centre[axis] + w_air * (cog[j] ** 2 + cog[k] ** 2)
    return {"I_centre": centre, "I_bottom": about, "I_cog": about}


def box_hydro_coefficients(*, weight_air_te: float, weight_water_te: float, length_m: float,
                           width_m: float, height_m: float, perforation_pct: float,
                           xg_m: float, yg_m: float, zg_m: float,
                           rotation_branch_ratio: float = 1.6) -> dict:
    """Every quantity of the box method, shaped for a Deckhand tool.

    Raises ``ValueError`` when a ratio falls outside a table; the message names
    the table and the ratio.
    """
    kw = dict(weight_air_te=weight_air_te, weight_water_te=weight_water_te,
              length_m=length_m, width_m=width_m, height_m=height_m,
              perforation_pct=perforation_pct)
    return {
        "drag": box_drag(length_m=length_m, width_m=width_m, height_m=height_m,
                         perforation_pct=perforation_pct),
        "added_mass": box_added_mass(**kw, rotation_branch_ratio=rotation_branch_ratio),
        "mass_inertia": box_mass_inertia(weight_air_te=weight_air_te, length_m=length_m,
                                         width_m=width_m, height_m=height_m,
                                         xg_m=xg_m, yg_m=yg_m, zg_m=zg_m),
        "units": {"mass": "te", "length": "m", "inertia": "te m^2", "area": "m^2"},
        "assumptions": [
            f"sea-water density {RHO_TE_PER_M3} te/m^3 (workbook value)",
            "I_centre is the assumed centroidal inertia at the supplied CoG. "
            "zg is measured from mid-height. I_bottom uses axes through the bottom-face "
            "centre (zg + H/2). I_cog is a legacy alias for I_bottom.",
            f"rotational branch threshold r < {rotation_branch_ratio} "
            f"({'default' if rotation_branch_ratio == 1.6 else 'caller override'}). "
            "The workbook formula r < 1.6 differs from the label r < 1/6",
            "CArot is an assumed legacy workbook fit. The box axis follows the "
            "symmetry semi-axis, perpendicular to Lamb's equatorial rotation axis "
            "(Hydrodynamics, 6th ed., 1932, Art. 115, Eq. (8)).",
            "the lambda correction of DNV-RP-H103 4.6.3.3 is stated for heave; the "
            "workbook also applies it in x and y",
        ],
        "references": [
            f"{TABLE_SOURCES['T1']['locator']} (T1; L/D = 1000 point is a workbook extension)",
            f"{TABLE_SOURCES['T2']['locator']} (T2)",
            f"{TABLE_SOURCES['T3']['locator']} (T3, VR = pi/4 a^2 b)",
            f"{_H103} 4.6.2.4 (CD >= 2.5) and 4.6.2.2 (CD two to three times CDS)",
            f"{_H103} 4.6.3.3: three-dimensional correction lambda",
            f"{_H103} 4.6.4.1: perforation reduction of the heave added mass",
            "rotational added-inertia polynomials: legacy workbook fit, not in "
            "Table A-2; published source not established",
        ],
    }
