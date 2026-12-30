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
- flotation in water, DNV-RP-F109 (October 2010) Sec. 3.2, Eq. (3.1):
  gamma_W b / (w_s + b) = gamma_W / s_g <= 1.00 with gamma_W = 1.1, the factor
  F109 gives when a low probability of negative buoyancy is not documented.
  Both sides are evaluated, b being the buoyancy of the outer diameter; when the
  given pipe specific gravity and the one from w_s and D differ by more than
  0.1 % (the screen's assumed agreement), the check is not established;
- flotation in liquefied backfill: pipe specific gravity over the specific
  gravity of the saturated layer at the springline, (gamma' + rho_w g)/(rho_w g),
  against a safety factor the caller supplies, and against 1.00: F109 Sec. 3.3
  says the pipe should not be lighter than soil that is or may be liquefied
  when burial is required. The caller's factor must be at least 1.0; that
  floor is the screen's assumption (Sec. 3.3 gives no factor);
- sinking, F109 Sec. 3.3: a pipe lighter than the saturated springline layer
  needs no further sinking analysis ("pass"); for a heavier or equal pipe the
  depth of sinking is not established (it needs a bearing check of the
  liquefied layer). F109 compares the pipe with "the soil"; taking the layer at
  the springline as that soil is the screen's modelling assumption. A layer
  interface within rounding (1e-9 relative) of the springline puts the
  springline at the start of the upper layer, so equivalent stacks agree.
  Each verdict compares to 1e-9 relative (``common.limits``): a ratio equal
  to its limit passes the minimum ratio and is not "lighter" for sinking.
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

#: DNV-RP-F109 (October 2010) edition label and Sec. 3.2 water flotation factor.
F109 = "DNV-RP-F109 (October 2010)"
F109_GAMMA_W = 1.1

#: Relative agreement the screen assumes between ``pipe_specific_gravity`` and
#: the specific gravity (w_s + b) / b from the submerged weight and diameter.
SG_AGREEMENT_REL_TOL = 1e-3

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
    required_download_n_per_m: float | None = None,
    required_download: Mapping | None = None,
    flotation_safety_factor: float | None = None,
    seawater_density_kg_per_m3: float = 1025.0,
    berm_crest_width_m: float | None = None,
    berm_side_slope_h_per_v: float | None = None,
    uplift_friction_angle_deg: float | None = None,
    uplift_roughness: float | None = None,
    uplift_remoulded_shear_strength_n_per_m2: float | None = None,
    uplift_clay_roughness: float | None = None,
    uplift_jetted_clay: Mapping | None = None,
) -> dict:
    """Screen a trench and cover stack over a buried pipe (see module docstring).

    ``layers`` is ordered bottom-up from the top of the bedding. Each layer is a
    mapping with ``name``, ``material`` (one of MATERIALS), ``thickness_m`` and
    ``submerged_unit_weight_n_per_m3``. The stack must cover the crown and stay
    inside the trench unless ``berm_crest_width_m`` and
    ``berm_side_slope_h_per_v`` are both given; then the part of the stack
    above the seabed is a berm. Bedding must fit inside the trench.

    The required download is given as ``required_download_n_per_m`` or as
    ``required_download`` (``{value, unit}``, as in ``upheaval_buckling.py``),
    not both. Both inputs assume total download including submerged pipe
    weight. Add that weight to a soil resistance requirement before entry.
    Demand must be positive. A supplied flotation safety factor
    must be at least 1.0. That floor is the screen's assumption; its
    DNV-RP-F109 (October 2010) Sec. 3.3 gives no safety factor.

    ``uplift_friction_angle_deg`` (and ``uplift_roughness`` for the KP model)
    adds the DNV-RP-F110 (October 2007) App. B.3 sand uplift resistance, with
    the shear term, for every f model (``uplift_resistance.sand_uplift_spread``).
    It is reported only for one sand layer from below the springline to the
    top of the cover, without a berm. The download check keeps the zero-shear
    overburden. For one clay layer, ``uplift_remoulded_shear_strength_n_per_m2``
    with ``uplift_clay_roughness`` (r in [0, 1]) reports the ploughed-clay
    resistance of F110 Table B-8 (``uplift_resistance.ploughed_clay_uplift``).
    For one jetted clay layer, ``uplift_jetted_clay`` is a mapping with every
    key of ``JETTED_CLAY_KEYS`` (and optionally ``k_gamma``) and reports the
    F110 Table B-8 jetting row with the App. B.4.6 consolidation
    (``uplift_resistance.jetted_clay_uplift``); D, the cover H and the layer's
    submerged unit weight come from the screen. ``trench_width_m`` is B of
    Eq. (B.33), given by the caller because the trench here is a trapezoid.
    Only one of the three uplift models may be given. With none specified,
    one rock layer spanning the springline to the surface without a berm
    gives the assumed F110 Table B-2 range for 2 <= H/D <= 8 and rock particle
    sizes of 25 to 75 mm. A layer may give ``particle_size_mm`` (finite,
    positive); outside 25 to 75 mm the range is not established, and without
    it the 25 to 75 mm grading is reported as an assumption.

    Accepted domain (``digitalmodel.common.validate``): D, pipe specific
    gravity, trench depth and bottom width, seawater density, berm crest width
    and every layer's thickness and unit weight finite and positive; pipe
    submerged weight, trench and berm side slopes and bedding thickness finite
    and non-negative, with the bedding no thicker than the trench is deep; the
    required download finite and positive; the flotation safety factor finite
    and at least 1.0; a layer's ``particle_size_mm`` None or finite and
    positive; ``uplift_friction_angle_deg`` finite in (0, 90) deg,
    ``uplift_roughness`` in [-1, 0] and ``uplift_clay_roughness`` in [0, 1].
    Each is checked whenever given. Each layer is a mapping. The sand and clay
    models need their one layer to start strictly below the springline; the
    rock range needs one rock layer holding the springline. Booleans, NaN,
    None for a required input, complex, date, time and timedelta values
    (Python or NumPy), masked entries and text are refused for every numeric
    input. A pipe specific gravity and submerged weight that disagree by more
    than ``SG_AGREEMENT_REL_TOL`` are accepted, with a warning, but the water
    flotation check is then not established.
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
    if required_download is not None and required_download_n_per_m is not None:
        raise ValueError("give required_download or required_download_n_per_m, not both")
    req_from_input = _read_required_download(required_download)
    if isinstance(layers, (str, bytes, Mapping)) or not layers:
        raise ValueError("layers must be a non-empty sequence of cover layer mappings")
    if uplift_friction_angle_deg is not None:
        _v.in_range("uplift_friction_angle_deg", uplift_friction_angle_deg, 0.0, 90.0,
                    low_inclusive=False, high_inclusive=False)
    if uplift_roughness is not None:
        _v.in_range("uplift_roughness", uplift_roughness, -1.0, 0.0)
    if uplift_clay_roughness is not None:
        _v.in_range("uplift_clay_roughness", uplift_clay_roughness, 0.0, 1.0)
    if (flotation_safety_factor is not None
            and _v.positive("flotation_safety_factor", flotation_safety_factor) < 1.0):
        raise ValueError(
            "flotation_safety_factor must be at least 1.0, the screen's assumed "
            "floor (F109 Sec. 3.3 gives no factor)")
    if width < d:
        raise ValueError(f"trench bottom width {width} m is narrower than the pipe {d} m")
    if (berm_crest_width_m is None) != (berm_side_slope_h_per_v is None):
        raise ValueError("give both berm_crest_width_m and berm_side_slope_h_per_v, or neither")
    has_berm = berm_crest_width_m is not None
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
        name = str(layer.get("name", f"layer {i + 1}"))
        if name in names:
            raise ValueError(f"layer name {name!r} is repeated or reserved")
        names.add(name)
        material = layer.get("material")
        if material not in MATERIALS:
            raise ValueError(f"layer {name!r}: material must be one of {MATERIALS}, got {material!r}")
        t = _v.positive(f"layer {name!r} thickness_m", layer.get("thickness_m"))
        gamma = _v.positive(f"layer {name!r} submerged_unit_weight_n_per_m3",
                                 layer.get("submerged_unit_weight_n_per_m3"))
        size = layer.get("particle_size_mm")
        if size is not None:
            size = _v.positive(f"layer {name!r} particle_size_mm", size)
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
    springline_layer = None
    warnings: list[str] = []
    for name, material, a, b, gamma, _size in parsed:
        in_pipe = _circle_area(radius, a - z_centre, b - z_centre)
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
            springline_layer = (name, gamma)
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
    if math.isclose(sg_pipe, sg_from_weight, rel_tol=SG_AGREEMENT_REL_TOL):
        in_water["status"] = ("pass" if within_limit(water_util, 1.0)
                              and within_limit(water_util_weight, 1.0) else "fail")
    else:
        mismatch = (f"pipe_specific_gravity {sg_pipe:.6g} differs from "
                    f"(w_s + b) / b = {sg_from_weight:.6g} by more than "
                    f"{SG_AGREEMENT_REL_TOL:.1%} (b = {buoyancy:.6g} N/m for D = {d:.6g} m)")
        in_water.update(status="not established",
                        reason=f"{mismatch}: give both for the same content case")
        warnings.append(f"{mismatch}; the specific gravity checks use "
                        "pipe_specific_gravity and the download uses the submerged weight")

    sinking = {"status": "not established", "basis": f"{F109} Sec. 3.3",
               "reason": "sinking in liquefied backfill needs a bearing check of the "
                         "liquefied layer, which this screen does not make"}
    if springline_layer is None:  # bedding reaches above the springline
        liquefied = {"status": "not established",
                     "reason": "the springline lies in the bedding, whose unit weight is not an input"}
        sinking["reason"] = "the springline lies in the bedding, whose unit weight is not an input"
    else:
        sg_soil = _v.finite("soil_specific_gravity", (springline_layer[1] + gamma_w) / gamma_w)
        ratio = _v.finite("flotation ratio", sg_pipe / sg_soil)
        liquefied = {"layer": springline_layer[0], "soil_specific_gravity": sg_soil,
                     "ratio": ratio, "f109_minimum_ratio": 1.0,
                     "f109_status": "pass" if within_limit(1.0, ratio) else "fail",
                     "basis": f"{F109} Sec. 3.3"}
        sinking["soil_specific_gravity"] = sg_soil
        if strictly_below(ratio, 1.0):
            sinking.update(status="pass", reason="pipe lighter than the saturated "
                           "springline layer: no further sinking analysis is required")
        if flotation_safety_factor is None:
            liquefied.update(status="not established",
                             reason="no flotation safety factor supplied")
        else:
            sf = _v.positive("flotation_safety_factor", flotation_safety_factor)
            liquefied.update(required_ratio=sf, status="pass" if within_limit(sf, ratio) else "fail")

    available = _v.finite("available download", w_sub + overburden)
    if required_download_n_per_m is None and req_from_input is None:
        download = {"available_n_per_m": available, "status": "not established",
                    "reason": "no required download supplied"}
    else:
        if req_from_input is not None:
            req = _v.positive("required_download", req_from_input)
        else:
            req = _v.positive("required_download_n_per_m", required_download_n_per_m)
        download = {"available_n_per_m": available, "required_n_per_m": req,
                    "basis": "assumed total download including submerged pipe weight. "
                             "Do not enter soil resistance alone.",
                    "margin_n_per_m": available - req,
                    "status": "pass" if within_limit(req, available) else "fail"}
        if req_from_input is not None:
            download["required_input"] = dict(required_download)

    def _one_layer(material: str) -> bool:
        # One layer of the material from strictly below the springline to the
        # top of the cover, without a berm; a layer starting at the springline
        # (to rounding) is not "below" it (#7808 after-merge read).
        bottom = parsed[-1][2]
        return not (berm_height > 0.0 or springline_layer is None
                    or springline_layer[0] != parsed[-1][0] or parsed[-1][1] != material
                    or bottom >= z_centre
                    or math.isclose(bottom, z_centre, rel_tol=1e-9, abs_tol=1e-12))

    clay = uplift_remoulded_shear_strength_n_per_m2 is not None
    jetted = uplift_jetted_clay is not None
    if jetted and (clay or uplift_friction_angle_deg is not None):
        raise ValueError("give uplift_jetted_clay alone: not with uplift_friction_angle_deg "
                         "or uplift_remoulded_shear_strength_n_per_m2")
    if jetted:
        if not isinstance(uplift_jetted_clay, Mapping) or not (
                set(JETTED_CLAY_KEYS) <= set(uplift_jetted_clay)
                <= set(JETTED_CLAY_KEYS + JETTED_CLAY_OPTIONAL)):
            raise ValueError(f"uplift_jetted_clay must give {', '.join(JETTED_CLAY_KEYS)}, "
                             f"optionally {', '.join(JETTED_CLAY_OPTIONAL)}, and nothing else")
    if clay and uplift_friction_angle_deg is not None:
        raise ValueError("give uplift_friction_angle_deg (sand) or "
                         "uplift_remoulded_shear_strength_n_per_m2 (clay), not both")
    if clay:
        _v.positive("uplift_remoulded_shear_strength_n_per_m2",
                    uplift_remoulded_shear_strength_n_per_m2)
        _v.in_range("uplift_clay_roughness", uplift_clay_roughness, 0.0, 1.0)
    elif uplift_clay_roughness is not None:
        raise ValueError("uplift_clay_roughness requires uplift_remoulded_shear_strength_n_per_m2")
    if uplift_friction_angle_deg is not None:
        _v.in_range("uplift_friction_angle_deg", uplift_friction_angle_deg, 0.0, 90.0,
                    low_inclusive=False, high_inclusive=False)
        if uplift_roughness is not None:
            _v.in_range("uplift_roughness", uplift_roughness, -1.0, 0.0)
    elif uplift_roughness is not None:
        raise ValueError("uplift_roughness requires uplift_friction_angle_deg")
    one_layer = (berm_height == 0.0 and springline_layer is not None
                 and springline_layer[0] == parsed[-1][0])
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
                        "established in this screen; its uplift is the DNV-RP-F110 "
                        "Table B-8 jetted-clay value" if w.startswith(head) else w
                        for w in warnings]
    elif jetted:
        for key, value in uplift_jetted_clay.items():
            if value is not None or key in JETTED_CLAY_KEYS:
                _v.finite(key, value)  # full domain is checked where the model applies
        uplift = {"status": "not established", "model": "jetted clay",
                  "reason": "the DNV-RP-F110 Table B-8 jetting model is applied to one "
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
    elif uplift_friction_angle_deg is None and parsed[-1][1] == "rock":
        if one_layer:
            uplift = rock_uplift(pipe_outer_diameter_m=d, cover_height_m=cover,
                                 submerged_unit_weight_n_per_m3=parsed[-1][4],
                                 particle_size_mm=parsed[-1][5])
            uplift["layer"] = parsed[-1][0]
        else:
            uplift = {"status": "not established", "model": "rock",
                      "reason": "F110 rock uplift needs one rock layer from the springline "
                                "to the cover surface without a berm"}
    elif uplift_friction_angle_deg is None:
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
            friction_angle_deg=uplift_friction_angle_deg, roughness=uplift_roughness)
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
            "liquefied backfill and sinking: the F109 Sec. 3.3 soil is the layer at the "
            "springline (modelling assumption); an interface at the springline "
            "belongs to the layer above it",
            f"pipe_specific_gravity and (w_s + b) / b agree within "
            f"{SG_AGREEMENT_REL_TOL:.1%} (assumed tolerance)",
            "pipe_specific_gravity is one content case: F109 Sec. 3.3 checks sinking "
            "with maximum and flotation with minimum content density",
            "berm: symmetric trapezoid centred over the pipe; each layer above the "
            "seabed is a horizontal slice of it",
        ],
    }
