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
* The moduli are used as given: pass E for a beam or E / (1 - nu) for a
  biaxially bent plate; the choice is the caller's.
* The warpage over a span is the sagitta of a circular arc of that curvature,
  R - sqrt(R^2 - (L/2)^2), over the die diagonal and the substrate diagonal.
  It assumes every layer covers the span; a die smaller than its substrate
  bends the substrate only under its footprint, and that case is not
  established here.
* Warpage limits by package size (JEDEC JESD22-B112 and related documents)
  are not built in: the values are not established in this module. A caller
  limit ``warpage_limit_um`` is compared when given.
"""

from __future__ import annotations

import math
from numbers import Real
from typing import Any, Mapping, Sequence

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


def _real(name: str, value: Any) -> float:
    if isinstance(value, bool) or not isinstance(value, Real):
        raise ValueError(f"{name} must be a real number, got {value!r}")
    try:
        x = float(value)
    except OverflowError:
        raise ValueError(f"{name} must be finite, got an integer too large for a float") from None
    if not math.isfinite(x):
        raise ValueError(f"{name} must be finite, got {value!r}")
    return x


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
    """
    n = len(layer_cte_ppm_per_k) if isinstance(layer_cte_ppm_per_k, (list, tuple)) else -1
    if n < 2:
        raise ValueError("give at least two layers")
    for label, seq in (("layer_moduli_gpa", layer_moduli_gpa),
                       ("layer_thicknesses_mm", layer_thicknesses_mm)):
        if not isinstance(seq, (list, tuple)) or len(seq) != n:
            raise ValueError(f"{label} must be a list of {n} values")
    dt = _real("delta_t_c", delta_t_c)
    alpha = [_real(f"layer_cte_ppm_per_k[{i}]", a) * 1e-6 for i, a in enumerate(layer_cte_ppm_per_k)]
    e = [_positive(f"layer_moduli_gpa[{i}]", x) * 1e9 for i, x in enumerate(layer_moduli_gpa)]
    t = [_positive(f"layer_thicknesses_mm[{i}]", x) * MM for i, x in enumerate(layer_thicknesses_mm)]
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


def _dims(name: str, dims: Any) -> tuple[float, float]:
    if not isinstance(dims, (list, tuple)) or len(dims) != 2:
        raise ValueError(f"{name} must be (length, width) in mm")
    return _positive(f"{name}[0]", dims[0]), _positive(f"{name}[1]", dims[1])


def package_warpage_screen(
    die_dims_mm: Sequence[float],
    substrate_dims_mm: Sequence[float],
    layer_cte_ppm_per_k: Sequence[float],
    layer_moduli_gpa: Sequence[float],
    layer_thicknesses_mm: Sequence[float],
    reflow_delta_t_c: float,
    warpage_limit_um: float | None = None,
) -> dict[str, Any]:
    """Stack curvature, warpage over the die and substrate diagonals, CTE-mismatch strain.

    ``reflow_delta_t_c`` is the temperature change from the stress-free state
    (negative on cooling from reflow). Layers bottom to top; see the module notes.
    """
    die = _dims("die_dims_mm", die_dims_mm)
    sub = _dims("substrate_dims_mm", substrate_dims_mm)
    k = stack_curvature(layer_cte_ppm_per_k, layer_moduli_gpa, layer_thicknesses_mm,
                        reflow_delta_t_c)
    kappa = k["curvature_1_m"]
    warpage = {}
    for key, (a, b) in (("die", die), ("substrate", sub)):
        diag = math.hypot(a, b)
        warpage[key] = {"diagonal_mm": diag, "warpage_um": _sagitta_um(kappa, diag * MM)}
    ctes = [float(x) for x in layer_cte_ppm_per_k]
    mismatch = (max(ctes) - min(ctes)) * 1e-6 * abs(float(reflow_delta_t_c))
    if warpage_limit_um is None:
        limit: dict[str, Any] = {"status": "not established",
                                 "gap": "JEDEC JESD22-B112 limit by package size is not built in; "
                                        "pass warpage_limit_um"}
    else:
        lim = _positive("warpage_limit_um", warpage_limit_um)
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
        "cte_mismatch_strain": mismatch,
        "limit": limit,
        "references": [
            "S. Timoshenko, Analysis of bi-metal thermostats, J. Opt. Soc. Am. 11(3), 1925, "
            "pp. 233-255 (two-layer curvature; the n-layer solve reduces to it)",
            "warpage as the circular-arc sagitta over the diagonal",
        ],
        "not_established": [
            "JEDEC JESD22-B112 warpage limits by package size",
            "die smaller than substrate (local bending under the footprint)",
            "temperature-dependent CTE and modulus, viscoelastic mould compound",
        ],
        "review": {},
    }
