"""Chip package thermal resistance stack and warpage screen (#8060).

A hand check, while the floorplan can still change, of the die-to-ambient
temperature budget and of the bow a layer stack takes on cooling from reflow.
Screening calculation only; it does not replace a package simulation or a
measured JEDEC thermal or warpage test.

Thermal stack (SI inside; mm and mm2 at the interface):

* Each layer is a plane wall, R = t / (k A) (Fundamentals of Heat and Mass
  Transfer, 7th ed., ch. 3, by ``thermal.lumped_network.plane_wall_resistance``),
  in series from the junction. Layers marked ``"junction_to_case"`` (the
  default) sum to theta-JC; layers marked ``"case_to_sink"`` and the sink
  resistance sum to theta-CA; theta-JA = theta-JC + theta-CA and
  Tj = T_ambient + P theta-JA.
* The sink is either a stated resistance ``{"rth_k_w": R}`` or a convection
  coefficient on an area, ``{"h_w_m2k": h, "area_mm2": A}``, R = 1 / (h A).
* The names theta-JA and theta-JC are those of the JEDEC JESD51 series; here
  they are one-dimensional network sums, not JESD51 test-board values. The
  JESD51 clause for each definition is not established in this module.
* Limits: one-dimensional conduction, constant k, all heat through the stack.
* Spreading (``include_spreading=True``): where a layer is wider than the layer
  below it, that footprint is a central uniform-flux source on the wider
  layer, and the layer adds the average spreading resistance of Lee, Song, Au
  and Moran (1995) by ``thermal.cold_plate.spreading_resistance``: circular
  equivalents a = sqrt(A_source / pi), b = sqrt(A_layer / pi), with
  h = 1 / (R_down A_layer) on its far face, where R_down is the plane-wall sum
  of the later layers plus the sink. Equal areas (to rel 1e-9) add nothing; a
  layer narrower than the one below (constriction) is refused. Off-centre
  sources are not established. Off by default, so 1-D results are unchanged.

Warpage (thin-layer beam theory):

* Plane sections and free thermal strain alpha_i dT in each layer give two
  linear equations (zero net force and zero net moment) for the strain at the
  bottom face and the curvature. For two layers this reproduces Timoshenko's
  bi-metal formula (S. Timoshenko, "Analysis of bi-metal thermostats",
  J. Opt. Soc. Am. 11(3), 1925, pp. 233-255, eq. for 1/rho); the test checks
  it to 1e-9.
* For perfect-bond warpage, pass E for a beam or E / (1 - nu) for
  equibiaxial bending. The die-edge strip uses E and omits biaxial coupling.
* The warpage over a span is the sagitta of a circular arc of that curvature,
  R - sqrt(R^2 - (L/2)^2), over the die diagonal and the substrate diagonal.
  By default every layer covers the span. With ``die_layers=n`` the top n
  layers cover only the die. The full stack bends inside the footprint and
  beyond it only the lower layers remain, with their own stack curvature (zero
  for one layer, which then runs straight along the tangent at the die edge).
  Deflection and slope are continuous at the edge. It is a strip along the
  diagonal from the same beam theory; the curvature is assumed uniform up to
  the die edge. For a single die layer on one substrate layer, use
  ``package_die_edge_screen`` to estimate strip shear across a compliant bond.
* Warpage limits by package size (JEDEC JESD22-B112 and related documents)
  are not built in: the values are not established in this module. A caller
  limit ``warpage_limit_um`` is compared when given.
"""

from __future__ import annotations

import math
from typing import Any, Mapping, Sequence

from digitalmodel.common import validate as _v
from digitalmodel.thermal.cold_plate import spreading_resistance
from digitalmodel.thermal.lumped_network import plane_wall_resistance

SCREENING_NOTICE = (
    "Screening calculation only: a one-dimensional resistance network and thin-layer beam "
    "warpage from caller inputs. It is not a JEDEC JESD51 thermal test or a JESD22-B112 "
    "warpage measurement; package sign-off needs simulation or test."
)
SEGMENTS = ("junction_to_case", "case_to_sink")
MM = 1e-3
MM2 = 1e-6
# Die-edge screen: largest |perfect-bond curvature x die half diagonal| (inclusive)
# and the relative allowance for float roundoff at that bound.
SMALL_SLOPE_BOUND = 0.1
SMALL_SLOPE_RTOL = 1e-12


def _real(name: str, value: Any) -> float:
    try:
        return _v.finite(name, value)
    except TypeError as exc:
        raise ValueError(str(exc)) from exc


def _positive(name: str, value: Any) -> float:
    x = _real(name, value)
    if x <= 0:
        raise ValueError(f"{name} must be positive, got {value!r}")
    return x


def _sink_resistance(sink: Any) -> tuple[float, str]:
    if not isinstance(sink, Mapping):
        raise ValueError("heatsink_coefficient_w_per_m2k_or_rth must be a mapping: "
                         "{'rth_k_w': R} or {'h_w_m2k': h, 'area_mm2': A}")
    keys = set(sink)
    if keys == {"rth_k_w"}:
        return _positive("rth_k_w", sink["rth_k_w"]), "stated sink-to-ambient resistance"
    if keys == {"h_w_m2k", "area_mm2"}:
        h = _positive("h_w_m2k", sink["h_w_m2k"])
        area = _positive("area_mm2", sink["area_mm2"]) * MM2
        r = 1.0 / (h * area)
        if not math.isfinite(r):
            raise ValueError("h x area underflows; sink resistance is not finite")
        return r, "convection R = 1 / (h A)"
    raise ValueError("give exactly {'rth_k_w'} or {'h_w_m2k', 'area_mm2'} for the sink, "
                     f"got keys {sorted(keys)}")


def package_thermal_resistance_stack(
    die_power_w: float,
    layer_stack: Sequence[Mapping[str, Any]],
    heatsink_coefficient_w_per_m2k_or_rth: Mapping[str, float],
    ambient_temp_c: float,
    tj_limit_c: float,
    include_spreading: bool = False,
) -> dict[str, Any]:
    """Junction temperature, theta-JC / theta-CA / theta-JA and the per-layer split.

    ``layer_stack`` lists layers from the junction outward, each a mapping with
    ``name``, ``thickness_mm``, ``conductivity_w_mk`` (W/(m K)), ``area_mm2`` and
    optional ``segment`` (``"junction_to_case"``, default, or ``"case_to_sink"``).
    The sink follows the last layer. Temperatures in degC, power in W.
    ``include_spreading`` (a Python bool) adds the spreading resistance of each
    layer wider than the one below it; see the module notes.
    """
    if type(include_spreading) is not bool:
        raise ValueError(f"include_spreading must be True or False, got {include_spreading!r}")
    power = _positive("die_power_w", die_power_w)
    t_amb = _real("ambient_temp_c", ambient_temp_c)
    t_lim = _real("tj_limit_c", tj_limit_c)
    if min(t_amb, t_lim) < -273.15:
        raise ValueError("ambient_temp_c and tj_limit_c cannot be below absolute zero")
    if not isinstance(layer_stack, (list, tuple)) or not layer_stack:
        raise ValueError("layer_stack must be a non-empty list of layers")
    layers: list[dict[str, Any]] = []
    seen_case_side = False
    for i, layer in enumerate(layer_stack):
        if not isinstance(layer, Mapping):
            raise ValueError(f"layer {i} must be a mapping")
        name = str(layer.get("name", f"layer {i}"))
        segment = layer.get("segment", "junction_to_case")
        if segment not in SEGMENTS:
            raise ValueError(f"layer {name!r}: segment must be one of {SEGMENTS}, got {segment!r}")
        if segment == "case_to_sink":
            seen_case_side = True
        elif seen_case_side:
            raise ValueError(f"layer {name!r}: junction_to_case layers must come before "
                             "case_to_sink layers")
        t = _positive(f"{name}.thickness_mm", layer.get("thickness_mm"))
        k = _positive(f"{name}.conductivity_w_mk", layer.get("conductivity_w_mk"))
        a = _positive(f"{name}.area_mm2", layer.get("area_mm2"))
        r = plane_wall_resistance(t * MM, k, a * MM2)
        layers.append({"name": name, "segment": segment, "thickness_mm": t,
                       "conductivity_w_mk": k, "area_mm2": a, "resistance_k_w": r})
    r_sink, sink_basis = _sink_resistance(heatsink_coefficient_w_per_m2k_or_rth)
    if include_spreading:
        _add_spreading(layers, r_sink)
    theta_jc = math.fsum(x["resistance_k_w"] for x in layers if x["segment"] == "junction_to_case")
    theta_cs = math.fsum(x["resistance_k_w"] for x in layers if x["segment"] == "case_to_sink")
    theta_ca = theta_cs + r_sink
    theta_ja = theta_jc + theta_ca
    tj = t_amb + power * theta_ja
    references = [
        "plane wall R = t / (k A): Fundamentals of Heat and Mass Transfer, 7th ed., ch. 3",
        "theta-JA, theta-JC named as in the JEDEC JESD51 series (clause not established)",
    ]
    not_established = ["JESD51 test-board equivalence",
                       "contact resistance at interfaces unless given as a layer"]
    if include_spreading:
        references.append(SPREADING_REFERENCE)
        not_established.append("spreading from an off-centre source")
    else:
        not_established.insert(0, "spreading resistance")
    for x in layers:
        x["fraction_of_theta_ja"] = x["resistance_k_w"] / theta_ja
        x["temperature_rise_k"] = power * x["resistance_k_w"]
    sink = {"name": "sink to ambient", "resistance_k_w": r_sink, "basis": sink_basis,
            "fraction_of_theta_ja": r_sink / theta_ja, "temperature_rise_k": power * r_sink}
    dominant = max([*layers, sink], key=lambda x: x["resistance_k_w"])
    margin = t_lim - tj
    return {
        "tool": "package_thermal_resistance_stack",
        "screening_notice": SCREENING_NOTICE,
        "die_power_w": power,
        "ambient_temp_c": t_amb,
        "theta_jc_k_w": theta_jc,
        "theta_ca_k_w": theta_ca,
        "theta_ja_k_w": theta_ja,
        "junction_temp_c": tj,
        "tj_limit_c": t_lim,
        "margin_k": margin,
        "status": "within limit" if margin >= 0 else "exceeds limit",
        "layers": layers,
        "sink": sink,
        "dominant": {"name": dominant["name"], "resistance_k_w": dominant["resistance_k_w"],
                     "fraction_of_theta_ja": dominant["fraction_of_theta_ja"]},
        "references": references,
        "not_established": not_established,
        "review": {},
    }


SPREADING_REFERENCE = (
    "S. Lee, S. Song, V. Au, K. P. Moran, Constriction/spreading resistance model for "
    "electronics packaging, ASME/JSME Thermal Engineering Conference, 1995 (average "
    "spreading resistance, circular equivalents)"
)


def _add_spreading(layers: list[dict[str, Any]], r_sink: float) -> None:
    """Add the Lee et al. average spreading resistance to each layer wider than the one below."""
    for i, x in enumerate(layers):
        x["conduction_resistance_k_w"] = x["resistance_k_w"]
        x["spreading_resistance_k_w"] = 0.0
        if i == 0:
            continue
        src, plate = layers[i - 1]["area_mm2"], x["area_mm2"]
        if math.isclose(src, plate, rel_tol=1e-9):
            continue
        if plate < src:
            raise ValueError(f"layer {x['name']!r} ({plate} mm2) is narrower than the layer "
                             f"below it ({src} mm2); constriction is not established")
        r_down = math.fsum([*(y["resistance_k_w"] for y in layers[i + 1:]), r_sink])
        h = 1.0 / (r_down * plate * MM2)
        r_sp, _ = spreading_resistance(math.sqrt(src * MM2 / math.pi),
                                       math.sqrt(plate * MM2 / math.pi),
                                       x["thickness_mm"] * MM, x["conductivity_w_mk"], h)
        x["spreading_resistance_k_w"] = r_sp
        x["resistance_k_w"] = x["conduction_resistance_k_w"] + r_sp


def stack_curvature(
    layer_cte_ppm_per_k: Sequence[float],
    layer_moduli_gpa: Sequence[float],
    layer_thicknesses_mm: Sequence[float],
    delta_t_c: float,
) -> dict[str, float]:
    """Curvature (1/m) of a bonded layer stack under a uniform temperature change.

    Layers are listed bottom to top. Positive curvature: strain grows upward,
    so the top layer is on the convex side. Thin-layer beam theory, free ends.

    Accepted domain: lists or tuples of equal length (two or more layers); CTEs
    and ``delta_t_c`` finite real scalars; moduli and thicknesses finite and
    positive. Other types raise TypeError and other values ValueError.
    """
    n = len(layer_cte_ppm_per_k) if isinstance(layer_cte_ppm_per_k, (list, tuple)) else -1
    if n < 2:
        raise ValueError("give at least two layers")
    for label, seq in (("layer_moduli_gpa", layer_moduli_gpa),
                       ("layer_thicknesses_mm", layer_thicknesses_mm)):
        if not isinstance(seq, (list, tuple)) or len(seq) != n:
            raise ValueError(f"{label} must be a list of {n} values")
    dt = _v.finite("delta_t_c", delta_t_c)
    alpha = [_v.finite(f"layer_cte_ppm_per_k[{i}]", a) * 1e-6 for i, a in enumerate(layer_cte_ppm_per_k)]
    e = [_v.positive(f"layer_moduli_gpa[{i}]", x) * 1e9 for i, x in enumerate(layer_moduli_gpa)]
    t = [_v.positive(f"layer_thicknesses_mm[{i}]", x) * MM for i, x in enumerate(layer_thicknesses_mm)]
    # Strain eps(z) = eps0 + kappa z from the bottom face; per unit width:
    #   sum E_i int (eps - alpha_i dT) dz = 0 and sum E_i int (eps - alpha_i dT) z dz = 0.
    a11 = a12 = a22 = b1 = b2 = 0.0
    z0 = 0.0
    for ai, ei, ti in zip(alpha, e, t):
        z1 = z0 + ti
        s1, s2, s3 = z1 - z0, (z1**2 - z0**2) / 2.0, (z1**3 - z0**3) / 3.0
        a11 += ei * s1
        a12 += ei * s2
        a22 += ei * s3
        b1 += ei * ai * dt * s1
        b2 += ei * ai * dt * s2
        z0 = z1
    det = a11 * a22 - a12 * a12
    if not 0.0 < det < math.inf:
        raise ValueError("layer moduli and thicknesses take the solve outside the float range")
    eps0 = (b1 * a22 - b2 * a12) / det
    kappa = (a11 * b2 - a12 * b1) / det
    h = z0
    return {"curvature_1_m": kappa, "bottom_strain": eps0,
            "mid_plane_strain": eps0 + kappa * h / 2.0, "total_thickness_mm": h / MM}


def _sagitta_um(kappa: float, span_m: float) -> float:
    if kappa == 0:
        return 0.0
    radius = 1.0 / abs(kappa)
    half = span_m / 2.0
    if half >= radius:
        raise ValueError("the span exceeds the arc diameter; curvature too large for a sagitta")
    return (radius - math.sqrt(radius * radius - half * half)) * 1e6


def _stepped_warpage_um(kappa_in: float, kappa_out: float, inner_m: float, span_m: float) -> float:
    """Peak-to-valley deflection of a strip, curvature kappa_in inside ``inner_m`` and kappa_out beyond.

    From the centre, sin(phi) grows by kappa dx, and an arc between slopes
    phi0 and phi1 rises dx (sin phi0 + sin phi1) / (cos phi0 + cos phi1).
    """
    w = s0 = 0.0
    levels = [0.0]
    for kappa, dx in ((kappa_in, inner_m / 2.0), (kappa_out, (span_m - inner_m) / 2.0)):
        s1 = s0 + kappa * dx
        if not abs(s1) < 1.0:
            raise ValueError("the span exceeds the arc diameter; curvature too large for a sagitta")
        if s0 * s1 < 0:  # the slope changes sign: a turning point inside this part
            levels.append(w + -s0 / kappa * s0 / (math.sqrt(1.0 - s0 * s0) + 1.0))
        w += dx * (s0 + s1) / (math.sqrt(1.0 - s0 * s0) + math.sqrt(1.0 - s1 * s1))
        levels.append(w)
        s0 = s1
    return (max(levels) - min(levels)) * 1e6


def _dims(name: str, dims: Any) -> tuple[float, float]:
    if not isinstance(dims, (list, tuple)) or len(dims) != 2:
        raise ValueError(f"{name} must be (length, width) in mm")
    return _v.positive(f"{name}[0]", dims[0]), _v.positive(f"{name}[1]", dims[1])


def package_warpage_screen(
    die_dims_mm: Sequence[float],
    substrate_dims_mm: Sequence[float],
    layer_cte_ppm_per_k: Sequence[float],
    layer_moduli_gpa: Sequence[float],
    layer_thicknesses_mm: Sequence[float],
    reflow_delta_t_c: float,
    warpage_limit_um: float | None = None,
    die_layers: int | None = None,
) -> dict[str, Any]:
    """Stack curvature, warpage over the die and substrate diagonals, CTE-mismatch strain.

    ``reflow_delta_t_c`` is the temperature change from the stress-free state
    (negative on cooling from reflow). Layers bottom to top; see the module notes.
    ``die_layers`` is the number of top layers that cover only the die (1 to one
    fewer than the layers); None treats every layer as covering the substrate.

    Accepted domain: dimensions, moduli, thicknesses and the limit finite and
    positive, CTEs and temperature change finite; with ``die_layers`` the die
    must fit in the substrate. Other types raise TypeError, other values ValueError.
    """
    die = _dims("die_dims_mm", die_dims_mm)
    sub = _dims("substrate_dims_mm", substrate_dims_mm)
    k = stack_curvature(layer_cte_ppm_per_k, layer_moduli_gpa, layer_thicknesses_mm,
                        reflow_delta_t_c)
    kappa = k["curvature_1_m"]
    d_die, d_sub = math.hypot(*die), math.hypot(*sub)
    footprint = None
    if die_layers is not None:
        n = len(layer_cte_ppm_per_k)
        count = _v.finite("die_layers", die_layers)
        if count != int(count) or not 1 <= count <= n - 1:
            raise ValueError(f"die_layers must be a whole number from 1 to {n - 1}, got {die_layers!r}")
        if any(d > s for d, s in zip(sorted(die), sorted(sub))):
            raise ValueError("die_dims_mm must fit in substrate_dims_mm when die_layers is given")
        lower = n - int(count)
        outside = 0.0 if lower == 1 else stack_curvature(
            layer_cte_ppm_per_k[:lower], layer_moduli_gpa[:lower], layer_thicknesses_mm[:lower],
            reflow_delta_t_c)["curvature_1_m"]
        # A centered die clips the substrate diagonal at the first edge.
        # Align corresponding sides, rotating only if needed for the die to fit.
        sides = die if all(d <= s for d, s in zip(die, sub)) else die[::-1]
        inner = d_sub * min(d / s for d, s in zip(sides, sub))
        w_sub = _stepped_warpage_um(kappa, outside, inner * MM, d_sub * MM)
        footprint = {"die_layers": int(count), "curvature_outside_die_1_m": outside}
    else:
        w_sub = _sagitta_um(kappa, d_sub * MM)
    warpage = {"die": {"diagonal_mm": d_die, "warpage_um": _sagitta_um(kappa, d_die * MM)},
               "substrate": {"diagonal_mm": d_sub, "warpage_um": w_sub}}
    ctes = [float(x) for x in layer_cte_ppm_per_k]
    mismatch = (max(ctes) - min(ctes)) * 1e-6 * abs(float(reflow_delta_t_c))
    if warpage_limit_um is None:
        limit: dict[str, Any] = {"status": "not established",
                                 "gap": "JEDEC JESD22-B112 limit by package size is not built in; "
                                        "pass warpage_limit_um"}
    else:
        lim = _v.positive("warpage_limit_um", warpage_limit_um)
        governing = warpage["substrate"]["warpage_um"]
        limit = {"status": "within limit" if governing <= lim else "exceeds limit",
                 "limit_um": lim, "governing_warpage_um": governing,
                 "basis": "caller limit against the substrate-diagonal warpage"}
    return {
        "tool": "package_warpage_screen",
        "screening_notice": SCREENING_NOTICE,
        "curvature_1_m": kappa,
        "radius_m": math.inf if kappa == 0 else 1.0 / abs(kappa),
        "convex_side": "flat" if kappa == 0 else ("top layer" if kappa > 0 else "bottom layer"),
        "mid_plane_strain": k["mid_plane_strain"],
        "total_thickness_mm": k["total_thickness_mm"],
        "warpage": warpage,
        "die_footprint": footprint,
        "cte_mismatch_strain": mismatch,
        "limit": limit,
        "references": [
            "S. Timoshenko, Analysis of bi-metal thermostats, J. Opt. Soc. Am. 11(3), 1925, "
            "pp. 233-255 (two-layer curvature; the n-layer solve reduces to it)",
            "warpage as the circular-arc sagitta over the diagonal",
        ],
        "not_established": [
            "JEDEC JESD22-B112 warpage limits by package size",
            "die smaller than substrate (local bending under the footprint)" if footprint is None
            else "shear build-up zone at the die edge",
            "temperature-dependent CTE and modulus, viscoelastic mould compound",
        ],
        "review": {},
    }


def _transfer_factors(z: float) -> tuple[float, float, float]:
    """Centre curvature, edge slope and die rise factors for z = half span / transfer length."""
    if z < 0.01:
        # Maclaurin forms avoid subtracting nearly equal terms for a soft bond.
        q = z * z
        centre = q * (1 / 2 - q * (5 / 24 - q * 61 / 720))
        slope = q * (1 / 3 - q * (2 / 15 - q * 17 / 315))
        rise = q * (5 / 24 - q * (61 / 720 - q * 1385 / 40320))
    else:
        # 1 - sech(z) = 2 tanh²(z/2) / (1 + tanh²(z/2)), bounded even for long bonds.
        t2 = math.tanh(z / 2) ** 2
        centre = 2 * t2 / (1 + t2)
        slope = 1 - math.tanh(z) / z
        rise = 0.5 - centre / z / z
    return centre, slope, rise


def package_die_edge_screen(
    die_dims_mm: Sequence[float],
    substrate_dims_mm: Sequence[float],
    layer_cte_ppm_per_k: Sequence[float],
    layer_moduli_gpa: Sequence[float],
    layer_thicknesses_mm: Sequence[float],
    reflow_delta_t_c: float,
    *,
    interface_shear_stiffness_mpa_per_mm: float,
    edge_shear_limit_mpa: float,
    warpage_limit_um: float,
) -> dict[str, Any]:
    """Estimate diagonal strip shear and bow under a uniform thermal change.

    Give substrate then die, uniaxial Young's moduli, and effective bond
    stiffness per area (shear modulus / bond thickness). A centred die and
    a thin, linear slip interface are assumed. See thermal/README.md §1–2
    for the force balance, assumed small-strain bounds and hand check.
    The shear value and margin apply only to the strip. It omits biaxial
    stress from Poisson coupling and corner concentrations. Either strip
    shear or the larger of the compliant and perfect-bond substrate bows
    can exceed a caller limit. Otherwise the status is "not established"
    because the strip cannot bound peak die shear.

    Accepted domain: dimensions as two-value lists or tuples, finite and
    positive, die within substrate; ``layer_*`` as two-value lists or tuples
    (substrate, die), CTEs finite, moduli and thicknesses finite and positive;
    ``reflow_delta_t_c`` finite; stiffness and both limits finite and positive.
    Each scalar is a Python or NumPy real (booleans, None, text, complex,
    datetime, timedelta, masked and NaN values are refused). Each layer's free
    strain is at most 1%, and |perfect-bond curvature| x die half diagonal is
    at most 0.1, inclusive, with a 1e-12 relative allowance for roundoff.
    Other types raise TypeError and other values ValueError.
    """
    die = _dims("die_dims_mm", die_dims_mm)
    sub = _dims("substrate_dims_mm", substrate_dims_mm)
    if any(d > s for d, s in zip(sorted(die), sorted(sub))):
        raise ValueError("die_dims_mm must fit in substrate_dims_mm")
    for name, pair in (("layer_cte_ppm_per_k", layer_cte_ppm_per_k),
                       ("layer_moduli_gpa", layer_moduli_gpa),
                       ("layer_thicknesses_mm", layer_thicknesses_mm)):
        if not isinstance(pair, (list, tuple)) or len(pair) != 2:
            raise ValueError(f"{name} must contain two values (substrate, die)")
    alpha = [_v.finite(f"layer_cte_ppm_per_k[{i}]", x) for i, x in enumerate(layer_cte_ppm_per_k)]
    dt = _v.finite("reflow_delta_t_c", reflow_delta_t_c)
    stiffness = _v.positive("interface_shear_stiffness_mpa_per_mm", interface_shear_stiffness_mpa_per_mm)
    shear_limit = _v.positive("edge_shear_limit_mpa", edge_shear_limit_mpa)
    bow_limit = _v.positive("warpage_limit_um", warpage_limit_um)
    if any(abs(x * 1e-6 * dt) > 0.01 for x in alpha):
        raise ValueError("layer_cte_ppm_per_k and reflow_delta_t_c exceed assumed 1% free strain")
    mismatch = (alpha[1] - alpha[0]) * 1e-6 * dt

    # SI, per unit width. Equal and opposite axial forces form a couple
    # across the centroid spacing d. Common bending adds d²/D to compliance.
    a = _v.positive("die half diagonal", math.hypot(*die) * MM / 2)
    b = _v.positive("substrate half diagonal", math.hypot(*sub) * MM / 2)
    e1, e2 = [_v.positive(f"layer_moduli_gpa[{i}]", x) * 1e9 for i, x in enumerate(layer_moduli_gpa)]
    h1, h2 = [_v.positive(f"layer_thicknesses_mm[{i}]", x) * MM
              for i, x in enumerate(layer_thicknesses_mm)]
    d = (h1 + h2) / 2
    axial1 = _v.positive("substrate modulus x thickness", e1 * h1)
    axial2 = _v.positive("die modulus x thickness", e2 * h2)
    bending = _v.positive("flexural rigidity", (axial1 * h1 * h1 + axial2 * h2 * h2) / 12)
    compliance = _v.positive("axial compliance", 1 / axial1 + 1 / axial2 + d * d / bending)
    beta = _v.positive("inverse transfer length", math.sqrt(stiffness * 1e9 * compliance))
    z = _v.positive("die half diagonal / transfer length", a * beta)
    centre, slope, rise = _transfer_factors(z)
    force = mismatch / compliance
    curvature = force * d / bending
    try:
        # The bound is inclusive. The allowance covers float roundoff in the
        # solve: 0.135 mm equal layers at 110 GPa reach 0.10000000000000002
        # where hand arithmetic gives exactly 20/m x 0.005 m = 0.1.
        _v.in_range("die edge rotation", abs(curvature * a), 0.0,
                    SMALL_SLOPE_BOUND * (1 + SMALL_SLOPE_RTOL))
    except ValueError as exc:
        raise ValueError("die_dims_mm and curvature exceed assumed small-slope bound "
                         f"of {SMALL_SLOPE_BOUND}") from exc

    shear = abs(force) * beta * math.tanh(z) / 1e6
    die_um = abs(curvature) * a * a * rise * 1e6
    sub_um = die_um + abs(curvature) * a * slope * (b - a) * 1e6
    bonded_um = _stepped_warpage_um(curvature, 0.0, 2 * a, 2 * b)
    centre_k = curvature * centre
    transfer_mm = 1 / (beta * MM)
    values = (shear, die_um, sub_um, bonded_um, abs(centre_k))
    loaded = alpha[0] != alpha[1] and dt != 0
    if not all(math.isfinite(x) for x in values) or (loaded and min(values) <= 0):
        raise ValueError("die-edge response outside the float range")
    governing = max(bonded_um, sub_um)
    shear_margin = shear_limit - shear
    shear_status = "exceeds limit" if shear_margin < 0 else "not established"
    bow_margin = bow_limit - governing
    return {
        "tool": "package_die_edge_screen",
        "status": "exceeds limit" if bow_margin < 0 else shear_status,
        "screening_notice": "Screening result. Verify with a qualified engineer before use.",
        "transfer_length_mm": _v.positive("transfer_length_mm", transfer_mm),
        "cte_mismatch_strain": abs(mismatch),
        "centre_curvature_1_m": centre_k,
        "edge_shear_status": shear_status,
        "edge_shear_mpa": shear,
        "edge_shear_limit_mpa": shear_limit,
        "edge_shear_margin_mpa": shear_margin,
        "die_warpage_um": die_um,
        "substrate_warpage_um": sub_um,
        "perfect_bond_substrate_warpage_um": bonded_um,
        "governing_warpage_um": governing,
        "warpage_limit_um": bow_limit,
        "warpage_margin_um": bow_margin,
        "basis": "Caller limits on diagonal strip shear and the larger substrate bow. "
                 "A nonnegative strip margin cannot establish peak die shear. "
                 "Assumed linear shear spring and small rotations along the diagonal.",
        "references": [
            "thermal/README.md, die-edge screen v1 §1 (assumed shear transfer model)",
            "NIST DLMF, online edition §§4.28, 4.33 (hyperbolic functions and series)",
            "Timoshenko (1925), JOSA 11, 233–255, doi:10.1364/JOSA.11.000233 "
            "(perfect-bond curvature only)",
        ],
        "not_established": [
            "JEDEC JESD22-B112 edition, clause and size limits",
            "peak die shear including biaxial stress from Poisson coupling and corner concentrations",
            "peel, yielding and temperature-dependent bond properties",
        ],
        "review": {},
    }
