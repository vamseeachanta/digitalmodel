# ABOUTME: Mudmat V-H-M failure envelope and case matrix over the mudmat bearing calculator (#7319).
# ABOUTME: Envelope points solve V = V_ult(V, H, M); cases report unfactored utilisations.
"""Mudmat V-H-M envelope and solver-neutral case matrix.

Built on :func:`digitalmodel.geotechnical.mudmat.mudmat_bearing_capacity`
(general bearing capacity equation, Brinch Hansen (1970) factors as used by
DNV-RP-C212; Meyerhof effective area for the moment). That calculator gives
the vertical capacity available under a horizontal load H and moment M, and
that capacity depends on V itself (eccentricity e = M/V; drained inclination
factors). A point on the envelope is therefore the largest V with
V <= V_ult(V, H, M) and H <= the sliding resistance at V.

``vh_envelope`` returns the upper branch V_max(H) for one moment, from H = 0
to the largest H at which a V exists. V is found by a grid scan (``grid``
points up to an upper bound) and bisection, so a feasible interval in V
narrower than one grid step is not found.

``expand_cases`` and ``evaluate_case`` give a parametric matrix of base size,
embedment, soil profile and load case with the unfactored bearing and sliding
utilisations and e/B. No load or material factor is applied: the utilisations
are against ultimate capacity, not a design check to any code.

Two-way eccentricity: ``moment_other_axis_knm`` (in ``vh_envelope`` and as
an optional load-case key) is the moment about the other axis. It reduces L
to L - 2 e_L while ``moment_knm`` reduces B to B - 2 e_B (Meyerhof effective
area, as in ``mudmat_bearing_capacity``). A load case without the key has
no moment about the other axis.

Soil from the geotechnical database: :func:`digitalmodel.geotechnical.
mudmat_soil.mudmat_soil` gives a soil dict for these functions with the
provenance of each value.

su increasing with depth: a soil dict with ``su_mudline_kpa`` and
``su_gradient_kpa_per_m`` (undrained) takes the vertical capacity from
:func:`digitalmodel.geotechnical.mudmat_linear_su.undrained_capacity_linear_su`
(API RP 2GEO form, skirted base) on the Meyerhof effective area B' x L'. su
at base level is su_mudline + kappa D; the depth factor uses the average su
between the seabed and base level, su_mudline + kappa D / 2. The sliding
resistance is A' su at base level, the limit of that function's inclination
factor; above it the base slides and no vertical capacity is given (a skirted
base has no overburden term). An optional ``roughness`` (default 0.67, the
function's default) is passed on. Such a soil needs no unit weight.

Skirt side resistance (optional): a base with ``skirt_side_resistance: True``
adds the skirts' resistance Delta H to sliding, in the API RP 2GEO (2011)
form as implemented in groundhog 0.15.0 (clause locator not established).
A_h = D x L, the skirt section normal to H (H acts along B). Undrained:
Delta H = K_ru su_ave A_h, su_ave the average su over the skirt depth, K_ru
from ``skirt_reaction_coefficient`` (default 4 for full contact; 2 if the
active side cannot be relied on; 1 to 6 accepted). Drained: Delta H =
0.5 K_rd gamma' D A_h with K_rd = K_p - 1/K_p, K_p = tan^2(45 + phi/2). The
base then carries H - Delta H (bearing and base sliding). The default, no
key, is unchanged.

Resistance factors (optional): ``resistance_factors`` (in ``vh_envelope``
and as a case key for ``evaluate_case``) is a dict with ``bearing`` and
``sliding`` factors (each >= 1) and a non-empty ``source``. No code value is
built in: the factors of API RP 2GEO, ISO 19901-4 or DNV-RP-C212 are not
established in this module and come from the caller with their source. The
factored envelope divides V by the bearing factor and H by the sliding
factor (the convention of groundhog 0.15.0 ``envelope_undrained_api``); a
case's factored utilisations are the unfactored ones times the factors.

Benchmark: for M = 0 and for a fixed M, the linear-su envelope agrees with
groundhog 0.15.0 ``verticalcapacity_undrained_api`` to 1e-6
(``tests/geotechnical/test_mudmat_groundhog_benchmark_7319.py``), a
second-implementation check, not a validation. Under a moment the sliding
limit here is A' su_base on the effective area; groundhog's sliding uses the
full base area. Which one the API RP 2GEO clause takes is not established.

Torsion (optional, undrained only): a load case with ``torsion_knm`` also
gets torsion_sliding_utilisation from :func:`digitalmodel.geotechnical.
mudmat_torsion.horizontal_torsion_sliding` (Dunne 2016 interface solution) on
the effective base B' x L' with su at base level; above 1 the case fails and
"sliding with torsion" governs when it is the largest utilisation. Skirt side
resistance is not counted in it, and torsion does not reduce the bearing
capacity here (not established). A drained case with the key is refused.

Not covered here (see #7319): published closed-form V-H-M envelopes (for
example the ISO 19901-4 / DNV-RP-C212 forms), torsion in ``vh_envelope``,
code factor values and comparisons with load tests.
"""

from __future__ import annotations

import itertools
import math
from typing import Any, NamedTuple

from digitalmodel.common import validate as _v
from digitalmodel.geotechnical.mudmat import mudmat_bearing_capacity
from digitalmodel.geotechnical.mudmat_linear_su import (
    REFERENCE as METHOD_LINEAR_SU,
    undrained_capacity_linear_su,
)
from digitalmodel.geotechnical.mudmat_torsion import (
    REFERENCE as METHOD_TORSION,
    horizontal_torsion_sliding,
)

CASE_KEYS = ("case_id", "geometry", "soil", "load_case", "method")
METHOD = "DNV-RP-C212 / Brinch Hansen (1970), via mudmat_bearing_capacity"
SKIRT_REFERENCE = ("API RP 2GEO (2011) skirt sliding form as implemented in groundhog 0.15.0 "
                   "slidingcapacity_undrained_api / slidingcapacity_drained_api; clause "
                   "locator not established")
SKIRT_REACTION_COEFFICIENT = 4.0  # K_ru, full contact (groundhog 0.15.0 default; 2 without active side)


class _LinearSuCapacity(NamedTuple):
    vertical_capacity_kn: float
    sliding_capacity_kn: float
    notes: tuple[str, ...]


def _is_linear_su(soil: dict[str, Any]) -> bool:
    return "su_gradient_kpa_per_m" in soil


def _method(soil: dict[str, Any]) -> str:
    return METHOD_LINEAR_SU if _is_linear_su(soil) else METHOD


def _linear_su_capacity(base, soil, vertical: float, horizontal: float, moment: float,
                        moment_other: float) -> _LinearSuCapacity:
    if soil.get("condition") != "undrained":
        raise ValueError("su_gradient_kpa_per_m needs condition 'undrained'")
    depth = base["embedment_depth_m"]
    su_mudline, kappa = soil["su_mudline_kpa"], soil["su_gradient_kpa_per_m"]
    for name, value in (("su_mudline_kpa", su_mudline), ("su_gradient_kpa_per_m", kappa)):
        if isinstance(value, bool) or not isinstance(value, (int, float)) \
                or not math.isfinite(value) or value < 0:
            raise ValueError(f"{name} must be a finite number >= 0")
    if not vertical > 0:
        raise ValueError("vertical_load_kn must be positive")
    b_eff = base["width_b_m"] - 2.0 * abs(moment) / vertical
    l_eff = base["length_l_m"] - 2.0 * abs(moment_other) / vertical
    if b_eff <= 0.0 or l_eff <= 0.0:
        axis = "B" if b_eff <= 0.0 else "L"
        raise ValueError(
            f"load eccentricity falls outside the base ({axis} - 2e <= 0): foundation overturns")
    su_base = su_mudline + kappa * depth
    sliding = b_eff * l_eff * su_base
    notes = ["su increasing with depth: API RP 2GEO linear-su form on the effective area"]
    if horizontal > sliding:
        notes.append("horizontal load exceeds A' su_base: the base slides and no "
                     "vertical capacity is given")
        return _LinearSuCapacity(0.0, sliding, tuple(notes))
    small, large = sorted((b_eff, l_eff))
    result = undrained_capacity_linear_su(
        effective_width_m=small, effective_length_m=large, su_base_kpa=su_base,
        su_gradient_kpa_per_m=kappa,
        su_above_base_kpa=su_mudline + 0.5 * kappa * depth if depth > 0 else None,
        base_depth_m=depth, roughness=soil.get("roughness", 0.67),
        horizontal_load_kn=horizontal)
    return _LinearSuCapacity(result["vertical_capacity_kn"], sliding,
                             tuple(notes + result["notes"]))


def _skirt_side_resistance(base: dict[str, Any], soil: dict[str, Any]) -> float:
    """Delta H of the skirts normal to H (along B), A_h = D x L; 0 if not asked for."""
    if not base.get("skirt_side_resistance"):
        return 0.0
    depth, length = base["embedment_depth_m"], base["length_l_m"]
    area_h = depth * length
    if soil.get("condition") == "undrained":
        k_ru = base.get("skirt_reaction_coefficient", SKIRT_REACTION_COEFFICIENT)
        if isinstance(k_ru, bool) or not isinstance(k_ru, (int, float)) \
                or not 1.0 <= k_ru <= 6.0:
            raise ValueError("skirt_reaction_coefficient must be a number from 1 to 6")
        if _is_linear_su(soil):
            su_ave = soil["su_mudline_kpa"] + 0.5 * soil["su_gradient_kpa_per_m"] * depth
        else:
            su_ave = soil["undrained_shear_strength_kpa"]
        return k_ru * su_ave * area_h
    k_p = math.tan(math.radians(45.0 + 0.5 * soil["friction_angle_deg"])) ** 2
    return 0.5 * (k_p - 1.0 / k_p) * soil["submerged_unit_weight_kn_m3"] * depth * area_h


def _capacity(base: dict[str, Any], soil: dict[str, Any], vertical: float, horizontal: float,
              moment: float, moment_other: float = 0.0):
    skirt = _skirt_side_resistance(base, soil)
    if skirt > 0.0:
        inner = _base_capacity(base, soil, vertical, max(horizontal - skirt, 0.0), moment,
                               moment_other)
        note = (f"skirt side resistance {skirt:.1f} kN added to sliding; the base carries "
                f"H - {skirt:.1f} kN ({SKIRT_REFERENCE})")
        return _LinearSuCapacity(inner.vertical_capacity_kn, inner.sliding_capacity_kn + skirt,
                                 (*inner.notes, note))
    return _base_capacity(base, soil, vertical, horizontal, moment, moment_other)


def _base_capacity(base: dict[str, Any], soil: dict[str, Any], vertical: float,
                   horizontal: float, moment: float, moment_other: float = 0.0):
    if _is_linear_su(soil):
        return _linear_su_capacity(base, soil, vertical, horizontal, moment, moment_other)
    return mudmat_bearing_capacity(
        width_b_m=base["width_b_m"], length_l_m=base["length_l_m"],
        embedment_depth_m=base["embedment_depth_m"], condition=soil["condition"],
        submerged_unit_weight_kn_m3=soil["submerged_unit_weight_kn_m3"],
        vertical_load_kn=vertical, moment_knm=moment, horizontal_load_kn=horizontal,
        moment_other_axis_knm=moment_other,
        undrained_shear_strength_kpa=soil.get("undrained_shear_strength_kpa"),
        friction_angle_deg=soil.get("friction_angle_deg"),
        effective_cohesion_kpa=soil.get("effective_cohesion_kpa", 0.0),
        interface_friction_angle_deg=soil.get("interface_friction_angle_deg"),
    )


def _feasible(base, soil, vertical: float, horizontal: float, moment: float,
              moment_other: float = 0.0) -> bool:
    try:
        result = _capacity(base, soil, vertical, horizontal, moment, moment_other)
    except ValueError:
        return False  # eccentricity outside the base: overturning
    return horizontal <= result.sliding_capacity_kn and vertical <= result.vertical_capacity_kn


def _resistance_factors(factors: Any) -> tuple[float, float, str] | None:
    if factors is None:
        return None
    if not isinstance(factors, dict):
        raise ValueError("resistance_factors must be a dict with bearing, sliding and source")
    values = []
    for name in ("bearing", "sliding"):
        value = factors.get(name)
        if isinstance(value, bool) or not isinstance(value, (int, float)) \
                or not math.isfinite(value) or value < 1.0:
            raise ValueError(f"resistance_factors['{name}'] must be a finite number >= 1")
        values.append(float(value))
    source = factors.get("source")
    if not isinstance(source, str) or not source.strip():
        raise ValueError("resistance_factors['source'] must name where the factors come from")
    return values[0], values[1], source


def _bisect(predicate, good: float, bad: float, iterations: int = 80) -> float:
    for _ in range(iterations):
        middle = 0.5 * (good + bad)
        if predicate(middle):
            good = middle
        else:
            bad = middle
    return good


def _vertical_upper_bound(base, soil) -> float:
    # With H = 0 and M = 0 every factor is at its largest and the area is full;
    # the margin covers the shape factor of a reduced, squarer effective area.
    return 1.5 * _capacity(base, soil, 1.0, 0.0, 0.0).vertical_capacity_kn


def _v_max(base, soil, horizontal: float, moment: float, v_upper: float, grid: int,
           moment_other: float = 0.0) -> float | None:
    step = v_upper / grid
    last = None
    for index in range(1, grid + 1):
        if _feasible(base, soil, index * step, horizontal, moment, moment_other):
            last = index
    if last is None:
        return None
    if last == grid:
        raise ValueError("envelope exceeds the vertical upper bound; widen it")
    return _bisect(lambda v: _feasible(base, soil, v, horizontal, moment, moment_other),
                   last * step, (last + 1) * step)


def vh_envelope(
    base: dict[str, Any], soil: dict[str, Any], *, moment_knm: float = 0.0,
    n_points: int = 11, grid: int = 400, moment_other_axis_knm: float = 0.0,
    resistance_factors: dict[str, Any] | None = None,
) -> list[dict[str, Any]]:
    """Upper branch V_max(H) of the failure envelope at one moment.

    Args:
        base: width_b_m (B <= L), length_l_m, embedment_depth_m.
        soil: condition ("undrained" or "drained"), submerged_unit_weight_kn_m3,
            and undrained_shear_strength_kpa or friction_angle_deg (optional
            effective_cohesion_kpa, interface_friction_angle_deg).
        moment_knm: Moment at base level (kNm), eccentricity on B.
        moment_other_axis_knm: Moment about the other axis (kNm), eccentricity
            on L (two-way eccentricity). Default 0.
        n_points: Points from H = 0 to the largest H carried.
        resistance_factors: Optional {"bearing", "sliding", "source"} given by
            the caller; adds vertical_factored_kn = V / bearing,
            horizontal_factored_kn = H / sliding and resistance_factor_source.

    Returns:
        [{"horizontal_kn": H, "vertical_kn": V_max}, ...] in increasing H.
    """
    factors = _resistance_factors(resistance_factors)
    if isinstance(n_points, bool) or not isinstance(n_points, int) or n_points < 2:
        raise ValueError("n_points must be an integer >= 2")
    if not math.isfinite(moment_knm):
        raise ValueError("moment_knm must be finite")
    if not math.isfinite(moment_other_axis_knm):
        raise ValueError("moment_other_axis_knm must be finite")
    other = moment_other_axis_knm

    def v_max(horizontal: float) -> float | None:
        return _v_max(base, soil, horizontal, moment_knm, v_upper, grid, other)

    v_upper = _vertical_upper_bound(base, soil)
    if v_max(0.0) is None:
        raise ValueError("no vertical load is carried at this moment: the base overturns")
    h_upper = _capacity(base, soil, v_upper, 0.0, 0.0).sliding_capacity_kn
    if v_max(h_upper) is not None:
        h_max = h_upper
    else:
        h_max = _bisect(lambda h: v_max(h) is not None, 0.0, h_upper, iterations=40)
    points = []
    for index in range(n_points):
        horizontal = h_max * index / (n_points - 1)
        vertical = v_max(horizontal)
        point = {"horizontal_kn": horizontal, "vertical_kn": vertical or 0.0}
        if factors is not None:
            point.update(vertical_factored_kn=point["vertical_kn"] / factors[0],
                         horizontal_factored_kn=horizontal / factors[1],
                         resistance_factor_source=factors[2])
        points.append(point)
    return points


def _positive(name: str, values: Any, *, allow_zero: bool = False) -> list[float]:
    values = list(values)
    if not values:
        raise ValueError(f"{name} must not be empty")
    for value in values:
        if isinstance(value, bool) or not isinstance(value, (int, float)) or not math.isfinite(value):
            raise ValueError(f"{name} values must be finite numbers")
        if value < 0 or (value == 0 and not allow_zero):
            raise ValueError(f"{name} values must be {'non-negative' if allow_zero else 'positive'}")
    return [float(v) for v in values]


def expand_cases(
    *, widths_m: Any, lengths_m: Any, embedments_m: Any,
    soil_profiles: list[dict[str, Any]], load_cases: list[dict[str, Any]],
    skirt_side_resistance: bool = False,
) -> list[dict[str, Any]]:
    """Expand base sizes, embedments, soils and loads into solver-neutral specs.

    Combinations with width greater than length are skipped (B <= L).
    ``skirt_side_resistance=True`` sets that key in every case's geometry.
    """
    widths = _positive("widths_m", widths_m)
    lengths = _positive("lengths_m", lengths_m)
    embedments = _positive("embedments_m", embedments_m, allow_zero=True)
    if not soil_profiles or not load_cases:
        raise ValueError("soil_profiles and load_cases must not be empty")
    for load in load_cases:
        _positive("vertical_kn", [load["vertical_kn"]])
        _positive("horizontal_kn", [load["horizontal_kn"]], allow_zero=True)
        if not math.isfinite(load["moment_knm"]):
            raise ValueError("moment_knm must be finite")
        if not math.isfinite(load.get("moment_other_axis_knm", 0.0)):
            raise ValueError("moment_other_axis_knm must be finite")
        if "torsion_knm" in load:
            _v.finite("torsion_knm", load["torsion_knm"])
    cases = []
    for width, length, depth, soil, load in itertools.product(
            widths, lengths, embedments, soil_profiles, load_cases):
        if width > length:
            continue
        cases.append({
            "case_id": f"b{width:g}-l{length:g}-d{depth:g}-{soil['name']}-{load['name']}",
            "geometry": {"width_b_m": width, "length_l_m": length, "embedment_depth_m": depth,
                         **({"skirt_side_resistance": True} if skirt_side_resistance else {})},
            "soil": dict(soil),
            "load_case": dict(load),
            "method": _method(soil),
        })
    return cases


def evaluate_case(case: dict[str, Any]) -> dict[str, Any]:
    """Unfactored bearing and sliding utilisations, e/B and e_L/L of one case.

    A case with ``resistance_factors`` (see the module docstring) also gets
    bearing_utilisation_factored, sliding_utilisation_factored,
    status_factored and resistance_factor_source.
    """
    factors = _resistance_factors(case.get("resistance_factors"))
    result = _evaluate_unfactored(case)
    if factors is None:
        return result
    bearing = result["bearing_utilisation"] * factors[0]
    sliding = result["sliding_utilisation"] * factors[1]
    worst = max(bearing, sliding) if not math.isnan(sliding) else bearing
    return {**result, "bearing_utilisation_factored": bearing,
            "sliding_utilisation_factored": sliding,
            "status_factored": "pass" if worst <= 1.0 else "fail",
            "resistance_factor_source": factors[2]}


def _evaluate_unfactored(case: dict[str, Any]) -> dict[str, Any]:
    base, soil, load = case["geometry"], case["soil"], case["load_case"]
    vertical, horizontal, moment = load["vertical_kn"], load["horizontal_kn"], load["moment_knm"]
    other = load.get("moment_other_axis_knm", 0.0)
    torsion = _torsion(soil, load)
    out = {"case_id": case["case_id"],
           "eccentricity_ratio": abs(moment) / vertical / base["width_b_m"],
           "eccentricity_ratio_l": abs(other) / vertical / base["length_l_m"],
           "method": case["method"]}
    try:
        result = _capacity(base, soil, vertical, horizontal, moment, other)
    except ValueError as exc:
        if "overturn" not in str(exc):
            raise
        axis = "L" if "(L - 2e" in str(exc) else "B"
        return {**out, "bearing_utilisation": math.inf, "sliding_utilisation": math.nan,
                "status": "fail", "governing": f"overturning: {axis} - 2e <= 0"}
    bearing = vertical / result.vertical_capacity_kn if result.vertical_capacity_kn > 0 else math.inf
    sliding = horizontal / result.sliding_capacity_kn if result.sliding_capacity_kn > 0 else math.inf
    governing = "bearing" if bearing >= sliding else "sliding"
    out.update(bearing_utilisation=bearing, sliding_utilisation=sliding,
               status="pass" if max(bearing, sliding) <= 1.0 else "fail", governing=governing,
               notes=list(result.notes))
    if torsion is None:
        return out
    check = horizontal_torsion_sliding(
        width_b_m=base["width_b_m"] - 2.0 * abs(moment) / vertical,
        length_l_m=base["length_l_m"] - 2.0 * abs(other) / vertical,
        su_kpa=_su_base(base, soil), horizontal_load_kn=horizontal, torsion_knm=torsion)
    utilisation = check["utilisation"]
    if utilisation > max(bearing, sliding):
        out["governing"] = "sliding with torsion"
    if utilisation > 1.0 and not math.isclose(utilisation, 1.0, rel_tol=1e-9):
        out["status"] = "fail"
    out["notes"].append("torsion: base interface H-T sliding on B' x L' with su at base level "
                        f"({METHOD_TORSION}); skirt side resistance not counted")
    return {**out, "torsion_sliding_utilisation": utilisation}


def _torsion(soil: dict[str, Any], load: dict[str, Any]) -> float | None:
    if "torsion_knm" not in load:
        return None
    torsion = _v.finite("torsion_knm", load["torsion_knm"])
    if soil.get("condition") != "undrained":
        raise ValueError("torsion_knm needs condition 'undrained': drained torsion is not "
                         "established here")
    return torsion


def _su_base(base: dict[str, Any], soil: dict[str, Any]) -> float:
    if _is_linear_su(soil):
        return soil["su_mudline_kpa"] + soil["su_gradient_kpa_per_m"] * base["embedment_depth_m"]
    return soil["undrained_shear_strength_kpa"]
