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
  crown. The shear term that adds to it, DNV-RP-F110 (October 2007) App. B.3,
  is reported for uniform rock fill or one sand layer with a friction angle
  (``uplift_resistance.py``); the download check keeps the zero-shear term;
- flotation in water, DNV-RP-F109 (October 2010) Sec. 3.2, Eq. (3.1).
  The screen checks gamma_W b / (w_s + b) = gamma_W / s_g <= 1.00. It uses
  gamma_W = 1.1, the factor given when a low probability of negative buoyancy
  is undocumented. Both the supplied and weight-derived pipe specific
  gravities must pass. A difference over 0.1 % of the larger value (assumed
  tolerance) leaves water, backfill flotation and sinking not established.
- flotation in liquefiable backfill, F109 Sec. 3.3. When burial is required,
  the pipe should be at least as heavy per unit volume as the saturated soil.
  The screen assumes full liquefaction and applies Archimedes' principle to
  the area A_i displaced in each layer out of the pipe cross-section A.
  The effective soil SG is 1 + sum(gamma'_i A_i) / (rho_w g A). Compare the
  lower of the two pipe-to-soil SG ratios with 1.00 and with the caller's
  safety factor, which the screen requires to be at least 1.0.
- sinking, F109 Sec. 3.3. The higher pipe-to-soil SG ratio must be below
  1.00 to pass. Otherwise sinking depth is not established
  without a bearing check. Equality to 1e-9 relative (common.limits)
  passes the minimum flotation ratio and does not establish sinking.
  Use separate pipe SG and weight cases for maximum content density
  (sinking) and minimum content density (flotation).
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

Both F109 sections appear on page 9 of the October 2010 edition.
Units are SI. Heights are measured up from the trench bottom.
"""

from __future__ import annotations

import math
from typing import Any, Mapping, Sequence

from digitalmodel.common import validate as _v
from digitalmodel.common.limits import LIMIT_REL_TOL, strictly_below, within_limit
from digitalmodel.subsea.pipeline.download_demand import (
    required_download_n_per_m as _read_required_download,
)
from digitalmodel.subsea.pipeline.uplift_resistance import (
    jetted_clay_uplift,
    ploughed_clay_uplift,
    rock_uplift,
    sand_uplift_spread,
)

#: Standard gravity, m/s^2 (CGPM 1901, exact).
G = 9.80665

#: DNV-RP-F109 (October 2010) edition label and Sec. 3.2 water factor.
F109 = "DNV-RP-F109 (October 2010)"
F109_GAMMA_W = 1.1

#: Relative agreement the screen assumes between ``pipe_specific_gravity`` and
#: the specific gravity (w_s + b) / b from the submerged weight and diameter.
SG_AGREEMENT_REL_TOL = 1e-3

# Only omitted options skip validation. An explicit None is a missing value.
_OMITTED: Any = object()

#: Materials recognised for a layer; silt and clay draw a warning.
MATERIALS = ("sand", "gravel", "rock", "silt", "clay")
_FINE = ("silt", "clay")

#: Keys of ``uplift_jetted_clay``: required, then optional (``jetted_clay_uplift``).
JETTED_CLAY_KEYS = ("roughness", "trench_width_m", "fluidised_height_m",
                    "consolidation_coefficient_m2_per_year", "time_years",
                    "wall_friction_angle_deg")
JETTED_CLAY_OPTIONAL = ("k_gamma", "wall_shear_strength_pa", "wall_adhesion_factor",
                        "wall_vertical_effective_stress_pa")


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
    required_download_n_per_m: float = _OMITTED,
    required_download: Mapping = _OMITTED,
    flotation_safety_factor: float = _OMITTED,
    seawater_density_kg_per_m3: float = 1025.0,
    berm_crest_width_m: float = _OMITTED,
    berm_side_slope_h_per_v: float = _OMITTED,
    uplift_friction_angle_deg: float = _OMITTED,
    uplift_roughness: float = _OMITTED,
    uplift_remoulded_shear_strength_n_per_m2: float = _OMITTED,
    uplift_clay_roughness: float = _OMITTED,
    uplift_jetted_clay: Mapping = _OMITTED,
) -> dict:
    """Screen a trench and cover stack over a buried pipe (see module docstring).

    ``layers`` is a nonempty sequence ordered bottom-up from the bedding.
    Each mapping has an optional unique, nonblank text ``name`` (generated
    if omitted), ``material`` (one of MATERIALS), ``thickness_m`` and
    ``submerged_unit_weight_n_per_m3``. The stack must cover the crown and stay
    inside the trench unless ``berm_crest_width_m`` and
    ``berm_side_slope_h_per_v`` are both given; then the part of the stack
    above the seabed is a berm. Bedding must fit inside the trench.

    The required download is given as ``required_download_n_per_m`` or as
    ``required_download`` (``{value, unit}``, as in ``upheaval_buckling.py``),
    not both. Both inputs assume total download including submerged pipe
    weight. Add that weight to a soil resistance requirement before entry.
    Demand must be positive. A supplied flotation safety factor
    must be at least 1.0 (assumed floor). The reported ``layer`` identifies
    the springline layer for reference. All layers across the pipe contribute
    to the flotation and sinking calculation.

    ``uplift_friction_angle_deg`` (and ``uplift_roughness`` for the KP model)
    adds the DNV-RP-F110 (October 2007) App. B.3 sand uplift resistance, with
    the shear term, for every f model (``uplift_resistance.sand_uplift_spread``).
    It is reported only for one sand layer from below the springline to the
    top of the cover, without a berm. The download check keeps the zero-shear
    overburden. For one clay layer, ``uplift_remoulded_shear_strength_n_per_m2``
    with ``uplift_clay_roughness`` (r in [0, 1]) reports the ploughed-clay
    resistance of F110 Table B-8 (``uplift_resistance.ploughed_clay_uplift``).
    For one jetted clay layer, ``uplift_jetted_clay`` is a mapping with every
    key of ``JETTED_CLAY_KEYS`` and optional fields from ``JETTED_CLAY_OPTIONAL``.
    It reports the assumed F110 Table B-8 jetting model with App. B.4.6
    consolidation (TO CONFIRM against a second public source)
    (``uplift_resistance.jetted_clay_uplift``); D, the cover H and the layer's
    submerged unit weight come from the screen. ``trench_width_m`` is B of
    Eq. (B.33), given by the caller because the trench here is a trapezoid.
    Only one of the three uplift models may be given. With none specified,
    one rock layer spanning the springline to the surface without a berm
    gives the assumed F110 Table B-2 range for 2 <= H/D <= 8 and rock particle
    sizes of 25 to 75 mm. A layer may give ``particle_size_mm`` (finite,
    positive); outside 25 to 75 mm the range is not established, and without
    it the 25 to 75 mm grading is reported as an assumption.

    All numeric inputs must be finite real scalars (``digitalmodel.common.validate``).
    Diameter, pipe specific gravity, seawater density, trench depth and every
    layer's thickness and submerged unit weight must be positive. Trench bottom
    and berm crest widths must each be at least the pipe diameter. Submerged
    pipe weight, trench and berm side slopes and bedding thickness must be
    non-negative. Bedding cannot exceed the trench depth. Required download,
    particle size and remoulded shear strength must be positive. The flotation
    safety factor must be at least 1.0. Jetted clay inputs must be finite even when the model
    does not apply. For a single eligible clay layer the ranges of
    ``jetted_clay_uplift`` also apply.
    ``uplift_friction_angle_deg`` is finite in (0, 90) deg,
    ``uplift_roughness`` in [-1, 0] and ``uplift_clay_roughness`` in [0, 1].
    Each is checked whenever given. Each layer is a mapping. The sand and clay
    models need their one layer to start strictly below the springline; the
    rock range needs one rock layer holding the springline. Omit unused
    arguments and optional fields. Explicit None, booleans, NaN, complex,
    date, time and timedelta values (Python or NumPy), masked entries and
    text are refused for every numeric input. Supply pipe specific gravity
    and submerged weight for the same content case. The backfill result
    gives ``ratio_by_sg`` and ``ratio_by_weight``. The lower is the flotation
    ``ratio`` and the higher is the sinking ``ratio``. When the two pipe specific
    gravities differ by more than ``SG_AGREEMENT_REL_TOL`` times the larger,
    the screen reports the ratios for diagnosis, warns and withholds all
    water, flotation and sinking verdicts. Download uses the submerged weight.
    """
    d = _v.positive("pipe_outer_diameter_m", pipe_outer_diameter_m)
    w_sub = _v.non_negative("pipe_submerged_weight_n_per_m",
                             pipe_submerged_weight_n_per_m)
    sg_pipe = _v.positive("pipe_specific_gravity", pipe_specific_gravity)
    depth = _v.positive("trench_depth_m", trench_depth_m)
    width = _v.positive("trench_bottom_width_m", trench_bottom_width_m)
    slope = _v.non_negative("trench_side_slope_h_per_v", trench_side_slope_h_per_v)
    bedding = _v.non_negative("bedding_thickness_m", bedding_thickness_m)
    if bedding > depth:
        raise ValueError("bedding_thickness_m must not exceed trench_depth_m")
    rho_w = _v.positive("seawater_density_kg_per_m3", seawater_density_kg_per_m3)
    length = 1000.0  # quantities are reported per km
    req = None
    if required_download is not _OMITTED:
        if required_download_n_per_m is not _OMITTED:
            raise ValueError("give required_download or required_download_n_per_m, not both")
        if not isinstance(required_download, Mapping) or "value" not in required_download:
            raise ValueError("required_download must be a mapping with value and unit")
        # Normalize NumPy scalars before the shared unit conversion.
        value = _v.positive("required_download.value", required_download["value"])
        required_download = {**required_download, "value": value}
        req = _v.positive("required_download", _read_required_download(required_download))
    elif required_download_n_per_m is not _OMITTED:
        req = _v.positive("required_download_n_per_m", required_download_n_per_m)
    if not isinstance(layers, Sequence) or isinstance(layers, (str, bytes)) or not layers:
        raise ValueError("layers must be a non-empty sequence of cover layer mappings")
    sf = None
    if flotation_safety_factor is not _OMITTED:
        sf = _v.positive("flotation_safety_factor", flotation_safety_factor)
        if sf < 1.0:
            raise ValueError(
                "flotation_safety_factor must be at least 1.0, the screen's assumed "
                "floor (F109 Sec. 3.3 gives no factor)")
    if width < d:
        raise ValueError(f"trench bottom width {width} m is narrower than the pipe {d} m")
    if (berm_crest_width_m is _OMITTED) != (berm_side_slope_h_per_v is _OMITTED):
        raise ValueError("give both berm_crest_width_m and berm_side_slope_h_per_v, or neither")
    has_berm = berm_crest_width_m is not _OMITTED
    if has_berm:
        crest = _v.positive("berm_crest_width_m", berm_crest_width_m)
        berm_slope = _v.non_negative("berm_side_slope_h_per_v", berm_side_slope_h_per_v)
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

    def _at_springline(height: float) -> bool:
        # One interface convention for every stack: a boundary within rounding
        # of the springline is the start of the layer above it (#7785 read).
        return math.isclose(height, z_centre, rel_tol=LIMIT_REL_TOL, abs_tol=1e-12)

    for i, layer in enumerate(layers):
        if not isinstance(layer, Mapping):
            raise TypeError(f"layer {i + 1} must be a mapping, got {type(layer).__name__}")
        name = layer.get("name", f"layer {i + 1}")
        if not isinstance(name, str) or not name.strip():
            raise ValueError(f"layer {i + 1} name must be nonblank text")
        if name in names:
            raise ValueError(f"layer name {name!r} is repeated or reserved")
        names.add(name)
        material = layer.get("material")
        if not isinstance(material, str) or material not in MATERIALS:
            raise ValueError(f"layer {name!r}: material must be one of {MATERIALS}, got {material!r}")
        t = _v.positive(f"layer {name!r} thickness_m", layer.get("thickness_m"))
        gamma = _v.positive(f"layer {name!r} submerged_unit_weight_n_per_m3",
                                 layer.get("submerged_unit_weight_n_per_m3"))
        size = None
        if "particle_size_mm" in layer:
            size = _v.positive(f"layer {name!r} particle_size_mm", layer["particle_size_mm"])
        parsed.append((name, material, z, z + t, gamma, size))
        z += t
    z_top = z
    if z_top < z_crown:
        raise ValueError(
            f"cover stack top {z_top:.3f} m is below the pipe crown {z_crown:.3f} m: pipe not covered"
        )
    if not has_berm and depth < z_top <= depth + 1e-12:
        # A flush stack can sum to one ulp above the trench. Do not use
        # unprovided berm dimensions for that rounding residual.
        depth = z_top
    above = z_top > depth + 1e-12
    if above and not has_berm:
        raise ValueError(
            f"cover stack top {z_top:.3f} m is above the seabed at {depth:.3f} m: "
            "give berm_crest_width_m and berm_side_slope_h_per_v for a berm"
        )
    berm_height = z_top - depth if above else 0.0

    pipe_area = math.pi * radius * radius
    quantities = {
        "trench": _trench_area(width, slope, 0.0, depth) * length,
        "bedding": _trench_area(width, slope, 0.0, bedding) * length,
        "pipe": pipe_area * length,
    }
    overburden = 0.0
    displaced_weights = []
    springline_layer = None
    warnings: list[str] = []
    for name, material, a, b, gamma, _size in parsed:
        # Keep the exact pipe limits at the bedding and crown. Subtracting
        # the centre elevation can put a tangent just inside the circle.
        lo = -radius if a == bedding else a - z_centre
        hi = radius if b >= z_crown else b - z_centre
        in_pipe = _circle_area(radius, lo, hi) if a < z_crown else 0.0
        # At unit pipe length the circular slice is the displaced volume.
        displaced_weights.append(gamma * in_pipe)
        area = _trench_area(width, slope, min(a, depth), min(b, depth)) - in_pipe
        if above and b > depth:
            area += _berm_area(crest, berm_slope, berm_height, max(a, depth) - depth, b - depth)
        quantities[name] = area * length
        lo, hi = max(a, z_centre), b
        if hi > lo:
            block = d * (hi - lo) - _circle_area(radius, lo - z_centre, hi - z_centre)
            overburden += gamma * block
        if ((a <= z_centre or _at_springline(a))
                and z_centre < b and not _at_springline(b)):
            springline_layer = name
        if material in _FINE and b > z_centre:
            warnings.append(
                f"layer {name!r} is {material}: its uplift and liquefaction behaviour "
                "differ from sand and are not established in this screen"
            )
    quantities["open trench"] = _trench_area(width, slope, min(z_top, depth), depth) * length
    if above:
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

    buoyancy = gamma_w * math.pi * radius * radius
    sg_from_weight = _v.finite("specific gravity from the submerged weight",
                               (w_sub + buoyancy) / buoyancy)
    water_util = F109_GAMMA_W / sg_pipe
    water_util_weight = F109_GAMMA_W * buoyancy / (w_sub + buoyancy)
    in_water = {"safety_factor": F109_GAMMA_W, "utilisation": water_util,
                "utilisation_by_weight": water_util_weight,
                "buoyancy_n_per_m": buoyancy,
                "specific_gravity_from_weight": sg_from_weight,
                "basis": f"{F109} Sec. 3.2, Eq. (3.1)"}
    # Apply comparison rounding to the allowed difference itself.
    allowed_difference = SG_AGREEMENT_REL_TOL * max(sg_pipe, sg_from_weight)
    mismatch_reason = None
    if within_limit(abs(sg_pipe - sg_from_weight), allowed_difference):
        in_water["status"] = ("pass" if within_limit(water_util, 1.0)
                              and within_limit(water_util_weight, 1.0) else "fail")
    else:
        mismatch_reason = (
            f"pipe_specific_gravity {sg_pipe:.15g} differs from (w_s + b) / b = "
            f"{sg_from_weight:.15g} by more than {SG_AGREEMENT_REL_TOL:.1%} of the larger "
            f"value (b = {buoyancy:.6g} N/m for D = {d:.6g} m). Give both for the same content case"
        )
        in_water.update(status="not established", reason=mismatch_reason)
        warnings.append(f"{mismatch_reason}. Water, flotation and sinking verdicts "
                        "withheld. Download uses the submerged weight")

    sinking = {"status": "not established", "basis": f"{F109} Sec. 3.3",
               "reason": "sinking in liquefied backfill needs a bearing check of the "
                         "liquefied layer, which this screen does not make"}
    if springline_layer is None:  # bedding reaches above the springline
        liquefied = {"status": "not established",
                     "reason": "the springline lies in the bedding, whose unit weight is not an input"}
        sinking["reason"] = "the springline lies in the bedding, whose unit weight is not an input"
    else:
        sg_soil = _v.finite("soil_specific_gravity", 1.0 + math.fsum(displaced_weights) / buoyancy)
        by_sg = _v.finite("ratio_by_sg", sg_pipe / sg_soil)
        by_weight = _v.finite("ratio_by_weight", sg_from_weight / sg_soil)
        # Both estimates must support a pass. The lighter one governs
        # flotation and the heavier one governs sinking.
        flotation_ratio = min(by_sg, by_weight)
        sinking_ratio = max(by_sg, by_weight)
        liquefied = {"layer": springline_layer, "soil_specific_gravity": sg_soil,
                     "ratio_by_sg": by_sg, "ratio_by_weight": by_weight,
                     "ratio": flotation_ratio, "f109_minimum_ratio": 1.0,
                     "basis": f"{F109} Sec. 3.3"}
        sinking.update(soil_specific_gravity=sg_soil, ratio=sinking_ratio)
        if sf is not None:
            liquefied["required_ratio"] = sf
        if mismatch_reason is not None:
            liquefied.update(f109_status="not established", status="not established",
                             reason=mismatch_reason)
            sinking["reason"] = mismatch_reason
        else:
            liquefied["f109_status"] = "pass" if within_limit(1.0, flotation_ratio) else "fail"
            if sf is None:
                liquefied.update(status="not established",
                                 reason="no flotation safety factor supplied")
            else:
                liquefied["status"] = "pass" if within_limit(sf, flotation_ratio) else "fail"
            if strictly_below(sinking_ratio, 1.0):
                sinking.update(status="pass", reason="pipe lighter than the displaced "
                               "saturated soil under the full liquefaction assumption")

    available = _v.finite("available download", w_sub + overburden)
    if req is None:
        download = {"available_n_per_m": available, "status": "not established",
                    "reason": "no required download supplied"}
    else:
        download = {"available_n_per_m": available, "required_n_per_m": req,
                    "basis": "assumed total download including submerged pipe weight. "
                             "Do not enter soil resistance alone.",
                    "margin_n_per_m": available - req,
                    "status": "pass" if within_limit(req, available) else "fail"}
        if required_download is not _OMITTED:
            download["required_input"] = dict(required_download)

    def _one_layer(material: str) -> bool:
        # One layer of the material from strictly below the springline to the
        # top of the cover, without a berm; a layer starting at the springline
        # (to rounding) is not "below" it (#7808 after-merge read).
        bottom = parsed[-1][2]
        return not (berm_height > 0.0 or springline_layer is None
                    or springline_layer != parsed[-1][0] or parsed[-1][1] != material
                    or bottom >= z_centre
                    or math.isclose(bottom, z_centre, rel_tol=1e-9, abs_tol=1e-12))

    clay = uplift_remoulded_shear_strength_n_per_m2 is not _OMITTED
    jetted = uplift_jetted_clay is not _OMITTED
    sand = uplift_friction_angle_deg is not _OMITTED
    if jetted and (clay or sand):
        raise ValueError("give uplift_jetted_clay alone: not with uplift_friction_angle_deg "
                         "or uplift_remoulded_shear_strength_n_per_m2")
    if jetted:
        if not isinstance(uplift_jetted_clay, Mapping) or not (
                set(JETTED_CLAY_KEYS) <= set(uplift_jetted_clay)
                <= set(JETTED_CLAY_KEYS + JETTED_CLAY_OPTIONAL)):
            raise ValueError(f"uplift_jetted_clay must give {', '.join(JETTED_CLAY_KEYS)}, "
                             f"optionally {', '.join(JETTED_CLAY_OPTIONAL)}, and nothing else")
        for key, value in uplift_jetted_clay.items():
            _v.finite(key, value)  # the model checks the full domain where it applies
    if clay and sand:
        raise ValueError("give uplift_friction_angle_deg (sand) or "
                         "uplift_remoulded_shear_strength_n_per_m2 (clay), not both")
    if clay:
        _v.positive("uplift_remoulded_shear_strength_n_per_m2",
                    uplift_remoulded_shear_strength_n_per_m2)
        if uplift_clay_roughness is _OMITTED:
            raise ValueError("uplift_clay_roughness must be supplied for ploughed clay")
    if uplift_clay_roughness is not _OMITTED:
        _v.in_range("uplift_clay_roughness", uplift_clay_roughness, 0.0, 1.0)
        if not clay:
            raise ValueError("uplift_clay_roughness requires uplift_remoulded_shear_strength_n_per_m2")
    if sand:
        _v.in_range("uplift_friction_angle_deg", uplift_friction_angle_deg, 0.0, 90.0,
                    low_inclusive=False, high_inclusive=False)
    roughness = None
    if uplift_roughness is not _OMITTED:
        roughness = _v.in_range("uplift_roughness", uplift_roughness, -1.0, 0.0)
        if not sand:
            raise ValueError("uplift_roughness requires uplift_friction_angle_deg")
    one_layer = (berm_height == 0.0 and springline_layer is not None
                 and springline_layer == parsed[-1][0])
    one_clay_layer = _one_layer("clay")
    if jetted and one_clay_layer:
        uplift = jetted_clay_uplift(
            pipe_outer_diameter_m=d, cover_height_m=cover,
            submerged_unit_weight_n_per_m3=parsed[-1][4], **dict(uplift_jetted_clay))
        uplift["model"] = "jetted clay"
        uplift["layer"] = parsed[-1][0]
        if uplift["status"] == "established":
            head = f"layer {parsed[-1][0]!r} is clay:"
            warnings = [f"{head} its liquefaction behaviour differs from sand and is not "
                        "established in this screen. Uplift uses the assumed DNV-RP-F110 "
                        "Table B-8 jetted-clay value (TO CONFIRM)" if w.startswith(head) else w
                        for w in warnings]
    elif jetted:
        uplift = {"status": "not established", "model": "jetted clay",
                  "reason": "the assumed F110 Table B-8 jetting model (TO CONFIRM) needs one "
                            "clay layer from below the springline to the top of the cover, "
                            "without a berm"}
    elif clay and one_clay_layer:
        uplift = ploughed_clay_uplift(
            pipe_outer_diameter_m=d, cover_height_m=cover,
            submerged_unit_weight_n_per_m3=parsed[-1][4],
            remoulded_shear_strength_n_per_m2=uplift_remoulded_shear_strength_n_per_m2,
            roughness=uplift_clay_roughness)
        uplift["layer"] = parsed[-1][0]
        if uplift["status"] == "established":
            head = f"layer {parsed[-1][0]!r} is clay:"
            warnings = [f"{head} its liquefaction behaviour differs from sand and is not "
                        "established in this screen; its uplift is the DNV-RP-F110 "
                        "Table B-8 ploughed-clay value" if w.startswith(head) else w
                        for w in warnings]
    elif clay:
        uplift = {"status": "not established",
                  "reason": "the DNV-RP-F110 Table B-8 ploughed-clay model is applied to one "
                            "clay layer from below the springline to the top of the cover, "
                            "without a berm"}
    elif not sand and parsed[-1][1] == "rock":
        if one_layer:
            uplift = rock_uplift(pipe_outer_diameter_m=d, cover_height_m=cover,
                                 submerged_unit_weight_n_per_m3=parsed[-1][4],
                                 particle_size_mm=parsed[-1][5])
            uplift["layer"] = parsed[-1][0]
        else:
            uplift = {"status": "not established", "model": "rock",
                      "reason": "F110 rock uplift needs one rock layer from the springline "
                                "to the cover surface without a berm"}
    elif not sand:
        uplift = {"status": "not established",
                  "reason": "no uplift_friction_angle_deg supplied; the overburden is the "
                            "zero-shear term only (DNV-RP-F110, October 2007, App. B.3)"}
    elif not _one_layer("sand"):
        uplift = {"status": "not established",
                  "reason": "the DNV-RP-F110 App. B.3 sand model is applied to one sand "
                            "layer from below the springline to the top of the cover, "
                            "without a berm; layered covers are not established"}
    else:
        uplift = sand_uplift_spread(
            pipe_outer_diameter_m=d, cover_height_m=cover,
            submerged_unit_weight_n_per_m3=parsed[-1][4],
            friction_angle_deg=uplift_friction_angle_deg, roughness=roughness)
        uplift["status"] = "established"
        uplift["layer"] = parsed[-1][0]

    return {
        "cover_over_crown_m": cover,
        "overburden_block_n_per_m": overburden,
        "quantities_per_km_m3": quantities,
        "berm": berm,
        "liquefied_backfill": liquefied,
        "vertical_stability_in_water": in_water,
        "sinking": sinking,
        "uplift_shear_resistance": uplift,
        "download": download,
        "warnings": warnings,
        "assumptions": [
            f"seawater density {rho_w} kg/m^3, g = {G} m/s^2",
            "quantities are an estimate from the nominal trapezoidal trench",
            "overburden: vertical block of pipe width above the springline",
            "flotation and sinking assume full liquefaction and weight each layer by "
            "displaced volume. The springline label uses the upper layer at an interface",
            "Water, flotation and sinking checks require both pipe specific gravities. "
            f"The required agreement is within {SG_AGREEMENT_REL_TOL:.1%} of the larger "
            "value (assumed tolerance). The lower ratio governs flotation and the "
            "higher ratio governs sinking",
            "pipe_specific_gravity is one content case. F109 Sec. 3.3 checks sinking "
            "with maximum and flotation with minimum content density",
            "berm: symmetric trapezoid centred over the pipe; each layer above the "
            "seabed is a horizontal slice of it",
        ],
    }
