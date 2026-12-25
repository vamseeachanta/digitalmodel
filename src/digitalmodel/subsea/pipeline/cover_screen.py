"""Buried pipe cover screen: quantities, overburden, liquefied backfill, download.

First slice of issue 7717, shaped for a Deckhand tool. A pipe rests on a bedding
layer at the bottom of a trapezoidal trench. A stack of cover layers is placed
from the top of the bedding upward. The screen reports:

- quantities per km: trench, bedding, each cover layer and the pipe, from the
  trench geometry, plus an optional berm above the seabed (an estimate:
  as-built profiles and over-dig are not represented);
- the submerged weight of soil in the vertical block of pipe width D above the
  springline. It is the zero-shear term of the vertical slip model. For one
  layer it is gamma' H D + gamma' D^2 (1/2 - pi/8), H being the cover over the
  crown;
- the shear term of the vertical slip model, f * 2 * integral of sigma_v' from
  the cover top down to the springline, which is f gamma' (H + D/2)^2 for one
  layer. The equation and the uplift factors f are those two public papers
  report from DNV-RP-F110 (October 2007), Appendix B (TO CONFIRM against the
  standard): Thusyanthan, Mesmar, Wang and Haigh (2010), OPT 2010, Eq. (2) and
  Table 1; Wang, Ahmed, Haigh, Thusyanthan and Mesmar (2010), OTC 20912,
  Equation 2 and Table 1. Both give f = 0.1 to 0.3 for loose sand
  (3.5 <= H/D <= 7.5), 0.4 to 0.6 for medium or dense sand and 0.5 to 0.8 for
  rock (2 <= H/D <= 8). The papers write the wedge term as 0.1 D/H; this screen
  keeps the exact (1/2 - pi/8). Sand density is not an input, so a sand cover
  is screened with both sand classes and the spread is reported. Clay, silt,
  gravel and a mixed cover above the springline are not established: one paper
  only (ploughed clay) or no factor;
- flotation in water, DNV-RP-F109 (October 2010) Sec. 3.2, Eq. (3.1):
  gamma_W / s_g <= 1.00 with gamma_W = 1.1, the factor F109 gives when a low
  probability of negative buoyancy is not documented;
- flotation in liquefied backfill: pipe specific gravity over the specific
  gravity of the saturated layer at the springline, (gamma' + rho_w g)/(rho_w g),
  against a safety factor the caller supplies, and against 1.00: F109 Sec. 3.3
  says the pipe should not be lighter than soil that is or may be liquefied
  when burial is required;
- sinking, F109 Sec. 3.3: a pipe lighter than the saturated springline layer
  needs no further sinking analysis ("pass"); for a heavier pipe the depth of
  sinking is not established (it needs a bearing check of the liquefied layer).
  F109 checks sinking with maximum and flotation with minimum content density;
  ``pipe_specific_gravity`` is one value, so run the screen once for each;
- available download, pipe submerged weight plus the block overburden, against
  a required download the caller supplies, either in N/m or as
  ``{value, unit}`` (N/m or lbf/in), the form of ``pipeline.required_download``
  in ``upheaval_buckling.py``. Both modules read it through
  ``download_demand.required_download_n_per_m``, so one demand gives one number.

A berm is a symmetric trapezoid of crest width c and side slope s (H:V),
centred over the pipe, whose height Hb is the part of the cover stack above
the seabed. Each layer above the seabed is a horizontal slice of it, of area
c (h2 - h1) + s [2 Hb (h2 - h1) - (h2^2 - h1^2)] between heights h1 and h2
above the seabed. The crest must be at least the pipe diameter, so that the
vertical block over the pipe lies inside the berm.

Units are SI. Heights are measured up from the trench bottom.
"""

from __future__ import annotations

import math
from typing import Mapping, Sequence

from digitalmodel.subsea.pipeline.download_demand import (
    required_download_n_per_m as _read_required_download,
)

#: Standard gravity, m/s^2 (CGPM 1901, exact).
G = 9.80665

#: DNV-RP-F109 (October 2010) edition label and Sec. 3.2 water flotation factor.
F109 = "DNV-RP-F109 (October 2010)"
F109_GAMMA_W = 1.1

#: Uplift factor f ranges and H/D ranges by backfill, as reported from
#: DNV-RP-F110 (October 2007) Appendix B by Thusyanthan et al. (2010, OPT 2010,
#: Table 1) and Wang et al. (2010, OTC 20912, Table 1). TO CONFIRM against F110.
F110_UPLIFT_FACTORS = {
    "sand": (("loose sand", 0.1, 0.3, (3.5, 7.5)),
             ("medium or dense sand", 0.4, 0.6, (2.0, 8.0))),
    "rock": (("rock", 0.5, 0.8, (2.0, 8.0)),),
}
F110_UPLIFT_BASIS = (
    "DNV-RP-F110 (October 2007) Appendix B, vertical slip model (TO CONFIRM), as "
    "reported by Thusyanthan et al. (2010) OPT 2010 Eq. (2) and Table 1, and "
    "Wang et al. (2010) OTC 20912 Equation 2 and Table 1"
)

#: Materials recognised for a layer; silt and clay draw a warning.
MATERIALS = ("sand", "gravel", "rock", "silt", "clay")
_FINE = ("silt", "clay")


def _finite_positive(name: str, value: float, allow_zero: bool = False) -> float:
    if isinstance(value, bool) or not isinstance(value, (int, float)):
        raise ValueError(f"{name} must be a number, got {value!r}")
    if not math.isfinite(value) or value < 0 or (value == 0 and not allow_zero):
        bound = "non-negative" if allow_zero else "positive"
        raise ValueError(f"{name} must be finite and {bound}, got {value}")
    return float(value)


def _trench_area(width: float, slope: float, a: float, b: float) -> float:
    """Area of the trapezoidal trench between heights a and b (a <= b)."""
    return width * (b - a) + slope * (b * b - a * a)


def _berm_area(crest: float, slope: float, height: float, a: float, b: float) -> float:
    """Area of the berm between heights a and b above the seabed (a <= b)."""
    return crest * (b - a) + slope * (2.0 * height * (b - a) - (b * b - a * a))


def _circle_area(radius: float, z1: float, z2: float) -> float:
    """Area of a circle of the given radius between z1 and z2 from its centre."""

    def prim(z: float) -> float:
        z = max(-radius, min(radius, z))
        return z * math.sqrt(radius * radius - z * z) + radius * radius * math.asin(z / radius)

    return max(0.0, prim(z2) - prim(z1))


def _uplift_shear(materials: set[str], h_over_d: float, overburden: float,
                  shear_integral: float) -> dict:
    """Vertical slip shear term for each backfill class of F110_UPLIFT_FACTORS."""
    out = {"basis": F110_UPLIFT_BASIS, "cover_ratio_h_over_d": h_over_d,
           "overburden_block_n_per_m": overburden}
    if not materials:
        return {**out, "status": "not established",
                "reason": "the springline lies in the bedding, whose unit weight is not an input"}
    if len(materials) > 1:
        return {**out, "status": "not established",
                "reason": f"cover above the springline mixes {sorted(materials)}: one "
                          "uplift factor cannot represent it"}
    (material,) = materials
    if material not in F110_UPLIFT_FACTORS:
        return {**out, "status": "not established",
                "reason": f"no uplift factor for {material} checked against two public "
                          "sources; the overburden is the zero-shear term only"}
    cases = []
    for label, f_min, f_max, (lo, hi) in F110_UPLIFT_FACTORS[material]:
        cases.append({
            "backfill": label, "uplift_factor_min": f_min, "uplift_factor_max": f_max,
            "h_over_d_range": (lo, hi), "within_h_over_d_range": lo <= h_over_d <= hi,
            "resistance_min_n_per_m": overburden + f_min * shear_integral,
            "resistance_max_n_per_m": overburden + f_max * shear_integral,
        })
    r_min = min(c["resistance_min_n_per_m"] for c in cases)
    r_max = max(c["resistance_max_n_per_m"] for c in cases)
    return {**out, "status": "screened", "material": material,
            "shear_integral_n_per_m": shear_integral, "cases": cases,
            "spread_max_over_min": r_max / r_min,
            "note": "soil resistance only (overburden block plus shear), without pipe "
                    "weight; the download check keeps the zero-shear overburden; "
                    "outside the H/D range the factors are not established"}


def buried_pipe_cover_screen(
    *,
    pipe_outer_diameter_m: float,
    pipe_submerged_weight_n_per_m: float,
    pipe_specific_gravity: float,
    trench_depth_m: float,
    trench_bottom_width_m: float,
    trench_side_slope_h_per_v: float,
    bedding_thickness_m: float,
    layers: Sequence[Mapping],
    required_download_n_per_m: float | None = None,
    required_download: Mapping | None = None,
    flotation_safety_factor: float | None = None,
    seawater_density_kg_per_m3: float = 1025.0,
    berm_crest_width_m: float | None = None,
    berm_side_slope_h_per_v: float | None = None,
) -> dict:
    """Screen a trench and cover stack over a buried pipe (see module docstring).

    ``layers`` is ordered bottom-up from the top of the bedding. Each layer is a
    mapping with ``name``, ``material`` (one of MATERIALS), ``thickness_m`` and
    ``submerged_unit_weight_n_per_m3``. The stack must cover the crown and stay
    inside the trench unless ``berm_crest_width_m`` and
    ``berm_side_slope_h_per_v`` are both given; then the part of the stack
    above the seabed is a berm.

    The required download is given as ``required_download_n_per_m`` or as
    ``required_download`` (``{value, unit}``, as in ``upheaval_buckling.py``),
    not both.
    """
    d = _finite_positive("pipe_outer_diameter_m", pipe_outer_diameter_m)
    w_sub = _finite_positive("pipe_submerged_weight_n_per_m",
                             pipe_submerged_weight_n_per_m, allow_zero=True)
    sg_pipe = _finite_positive("pipe_specific_gravity", pipe_specific_gravity)
    depth = _finite_positive("trench_depth_m", trench_depth_m)
    width = _finite_positive("trench_bottom_width_m", trench_bottom_width_m)
    slope = _finite_positive("trench_side_slope_h_per_v", trench_side_slope_h_per_v,
                             allow_zero=True)
    bedding = _finite_positive("bedding_thickness_m", bedding_thickness_m, allow_zero=True)
    rho_w = _finite_positive("seawater_density_kg_per_m3", seawater_density_kg_per_m3)
    length = 1000.0  # quantities are reported per km
    if required_download is not None and required_download_n_per_m is not None:
        raise ValueError("give required_download or required_download_n_per_m, not both")
    req_from_input = _read_required_download(required_download)
    if not layers:
        raise ValueError("layers must contain at least one cover layer")
    if width < d:
        raise ValueError(f"trench bottom width {width} m is narrower than the pipe {d} m")
    if (berm_crest_width_m is None) != (berm_side_slope_h_per_v is None):
        raise ValueError("give both berm_crest_width_m and berm_side_slope_h_per_v, or neither")
    has_berm = berm_crest_width_m is not None
    if has_berm:
        crest = _finite_positive("berm_crest_width_m", berm_crest_width_m)
        berm_slope = _finite_positive("berm_side_slope_h_per_v", berm_side_slope_h_per_v,
                                      allow_zero=True)
        if crest < d:
            raise ValueError(
                f"berm crest width {crest} m is narrower than the pipe {d} m: the "
                "vertical block over the pipe would leave the berm"
            )

    radius = d / 2.0
    z_centre = bedding + radius
    z_crown = bedding + d
    gamma_w = rho_w * G

    parsed = []
    z = bedding
    names = {"trench", "bedding", "pipe", "open trench"}
    for i, layer in enumerate(layers):
        name = str(layer.get("name", f"layer {i + 1}"))
        if name in names:
            raise ValueError(f"layer name {name!r} is repeated or reserved")
        names.add(name)
        material = layer.get("material")
        if material not in MATERIALS:
            raise ValueError(f"layer {name!r}: material must be one of {MATERIALS}, got {material!r}")
        t = _finite_positive(f"layer {name!r} thickness_m", layer.get("thickness_m"))
        gamma = _finite_positive(f"layer {name!r} submerged_unit_weight_n_per_m3",
                                 layer.get("submerged_unit_weight_n_per_m3"))
        parsed.append((name, material, z, z + t, gamma))
        z += t
    z_top = z
    if z_top < z_crown:
        raise ValueError(
            f"cover stack top {z_top:.3f} m is below the pipe crown {z_crown:.3f} m: pipe not covered"
        )
    if z_top > depth + 1e-12 and not has_berm:
        raise ValueError(
            f"cover stack top {z_top:.3f} m is above the seabed at {depth:.3f} m: "
            "give berm_crest_width_m and berm_side_slope_h_per_v for a berm"
        )
    berm_height = max(0.0, z_top - depth)

    pipe_area = math.pi * radius * radius
    quantities = {
        "trench": _trench_area(width, slope, 0.0, depth) * length,
        "bedding": _trench_area(width, slope, 0.0, bedding) * length,
        "pipe": pipe_area * length,
    }
    overburden = 0.0
    shear_integral = 0.0
    above_springline: set[str] = set()
    springline_layer = None
    warnings: list[str] = []
    for name, material, a, b, gamma in parsed:
        in_pipe = _circle_area(radius, a - z_centre, b - z_centre)
        area = _trench_area(width, slope, min(a, depth), min(b, depth)) - in_pipe
        if b > depth:
            area += _berm_area(crest, berm_slope, berm_height, max(a, depth) - depth, b - depth)
        quantities[name] = area * length
        lo, hi = max(a, z_centre), b
        if hi > lo:
            block = d * (hi - lo) - _circle_area(radius, lo - z_centre, hi - z_centre)
            overburden += gamma * block
        if a <= z_centre < b:
            springline_layer = (name, gamma)
        if material in _FINE and b > z_centre:
            warnings.append(
                f"layer {name!r} is {material}: its uplift and liquefaction behaviour "
                "differ from sand and are not established in this screen"
            )
    # 2 * integral of sigma_v' over depth from the cover top to the springline;
    # sigma_v' is linear within each layer.
    sigma_top = 0.0
    for name, material, a, b, gamma in reversed(parsed):
        lo = max(a, z_centre)
        if b <= lo:
            continue
        above_springline.add(material)
        t = b - lo
        shear_integral += 2.0 * (sigma_top * t + 0.5 * gamma * t * t)
        sigma_top += gamma * (b - a)
    quantities["open trench"] = _trench_area(width, slope, min(z_top, depth), depth) * length
    if berm_height > 0.0:
        berm = {"status": "present", "height_m": berm_height, "crest_width_m": crest,
                "base_width_m": crest + 2.0 * berm_slope * berm_height,
                "area_per_km_m3": _berm_area(crest, berm_slope, berm_height, 0.0,
                                             berm_height) * length}
    else:
        berm = {"status": "none", "height_m": 0.0}

    cover = z_top - z_crown
    if cover < d:
        warnings.insert(0, f"cover over the crown {cover:.3f} m is thinner than the "
                           f"pipe diameter {d:.3f} m")

    water_util = F109_GAMMA_W / sg_pipe
    in_water = {"safety_factor": F109_GAMMA_W, "utilisation": water_util,
                "status": "pass" if water_util <= 1.0 else "fail",
                "basis": f"{F109} Sec. 3.2, Eq. (3.1)"}

    sinking = {"status": "not established", "basis": f"{F109} Sec. 3.3",
               "reason": "sinking in liquefied backfill needs a bearing check of the "
                         "liquefied layer, which this screen does not make"}
    if springline_layer is None:  # bedding reaches above the springline
        liquefied = {"status": "not established",
                     "reason": "the springline lies in the bedding, whose unit weight is not an input"}
        sinking["reason"] = "the springline lies in the bedding, whose unit weight is not an input"
    else:
        sg_soil = (springline_layer[1] + gamma_w) / gamma_w
        ratio = sg_pipe / sg_soil
        liquefied = {"layer": springline_layer[0], "soil_specific_gravity": sg_soil,
                     "ratio": ratio, "f109_minimum_ratio": 1.0,
                     "f109_status": "pass" if ratio >= 1.0 else "fail",
                     "basis": f"{F109} Sec. 3.3"}
        sinking["soil_specific_gravity"] = sg_soil
        if sg_pipe < sg_soil:
            sinking.update(status="pass", reason="pipe lighter than the saturated "
                           "springline layer: no further sinking analysis is required")
        if flotation_safety_factor is None:
            liquefied.update(status="not established",
                             reason="no flotation safety factor supplied")
        else:
            sf = _finite_positive("flotation_safety_factor", flotation_safety_factor)
            liquefied.update(required_ratio=sf, status="pass" if ratio >= sf else "fail")

    if required_download_n_per_m is None and req_from_input is None:
        download = {"available_n_per_m": w_sub + overburden, "status": "not established",
                    "reason": "no required download supplied"}
    else:
        if req_from_input is not None:
            req = req_from_input
        else:
            req = _finite_positive("required_download_n_per_m", required_download_n_per_m,
                                   allow_zero=True)
        available = w_sub + overburden
        download = {"available_n_per_m": available, "required_n_per_m": req,
                    "margin_n_per_m": available - req,
                    "status": "pass" if available >= req else "fail"}
        if req_from_input is not None:
            download["required_input"] = dict(required_download)

    return {
        "cover_over_crown_m": cover,
        "overburden_block_n_per_m": overburden,
        "quantities_per_km_m3": quantities,
        "berm": berm,
        "liquefied_backfill": liquefied,
        "vertical_stability_in_water": in_water,
        "sinking": sinking,
        "uplift_shear_resistance": _uplift_shear(
            above_springline, cover / d, overburden, shear_integral),
        "download": download,
        "warnings": warnings,
        "assumptions": [
            f"seawater density {rho_w} kg/m^3, g = {G} m/s^2",
            "quantities are an estimate from the nominal trapezoidal trench",
            "overburden: vertical block of pipe width above the springline",
            "pipe_specific_gravity is one content case: F109 Sec. 3.3 checks sinking "
            "with maximum and flotation with minimum content density",
            "berm: symmetric trapezoid centred over the pipe; each layer above the "
            "seabed is a horizontal slice of it",
        ],
    }
