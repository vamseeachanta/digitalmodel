# ABOUTME: Mudmat V-H-M failure envelope and case matrix over the mudmat bearing calculator (#7319).
# ABOUTME: Envelope points solve V = V_ult(V, H, M); cases report utilisations, factored on request.
"""Mudmat V-H-M envelope and solver-neutral case matrix.

Built on :func:`digitalmodel.geotechnical.mudmat.mudmat_bearing_capacity`
(general bearing capacity equation, Brinch Hansen (1970) bearing factors,
Vesic (1973) drained sq, Meyerhof effective area for the moment). That calculator gives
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
base carries max(H - Delta H, 0). Only min(H, Delta H) is mobilised.
Groundhog 0.15.0 verticalcapacity_undrained_api advises zero depth correction
for significant passive mobilisation. The threshold is not established.
This screen omits depth credit for any mobilised skirt resistance in both
drainage conditions, retaining base strength and effective overburden.

Resistance factors (optional): ``resistance_factors`` (in ``vh_envelope``
and as a case key for ``evaluate_case``) is a dict with ``bearing`` and
``sliding`` factors (each >= 1) and a non-empty ``source``. No code value is
built in: the factors of API RP 2GEO, ISO 19901-4 or DNV-RP-C212 are not
established in this module and come from the caller with their source. The
factored envelope divides V by the bearing factor and H by the sliding
factor (the convention of groundhog 0.15.0 ``envelope_undrained_api``). A
case is checked on the same convention: with gamma_b and gamma_s the bearing
and sliding factors,

    bearing_utilisation_factored = gamma_b V / V_ult(V, gamma_s H, M)
    sliding_utilisation_factored = gamma_s H / H_slide(V)

so the vertical capacity is taken at the factored-up horizontal load, not at
the case's own H (V_ult falls as H rises). V and M stay unfactored inside
V_ult and H_slide: the eccentricity M/V and the drained friction V tan(delta)
are those of the load itself. Where V_ult and H_slide do not depend on V (M = 0
and undrained soil), status_factored is "pass" exactly when the load lies inside
the factored envelope. Where they rise with V (a moment, or drained soil),
evaluating them at the load's own V rather than at the envelope's V_max is
stricter, so a case never passes a load outside the factored envelope, and it
can fail a load just inside it.

Input domain (checked with :mod:`digitalmodel.common.validate`; ``evaluate_case``,
``vh_envelope`` and ``expand_cases``): width_b_m and length_l_m finite and > 0
with B <= L; embedment_depth_m finite and >= 0; vertical_kn finite and > 0;
horizontal_kn finite and >= 0; moment_knm and moment_other_axis_knm finite;
submerged_unit_weight_kn_m3 finite and >= 0 (not needed for a linear-su soil);
undrained_shear_strength_kpa and su_mudline_kpa finite and >= 0;
su_gradient_kpa_per_m finite and > 0; roughness in [0, 1]; friction_angle_deg
and interface_friction_angle_deg in [0, 90); effective_cohesion_kpa finite and
>= 0 (unused null cohesion is omitted for undrained soil);
skirt_reaction_coefficient in [1, 6]; skirt_side_resistance True or False;
unsupported_area_fraction (optional geometry key, default 0) in [0, 1);
condition "undrained" or "drained"; resistance factors finite and >= 1.
Python and NumPy real numbers are accepted (np.int64, np.float32 included);
booleans, NumPy booleans, None, NaN, infinities, masked entries, complex,
datetime and timedelta values (np.timedelta64 included) and text are refused
with TypeError (not a real number) or ValueError (outside the domain). A key
that is needed and absent raises KeyError.

Benchmark: for M = 0 and for a fixed M, the linear-su envelope agrees with
groundhog 0.15.0 ``verticalcapacity_undrained_api`` to 1e-6
(``tests/geotechnical/test_mudmat_groundhog_benchmark_7319.py``), a
second-implementation check, not a validation. Under a moment the sliding
limit here is A' su_base on the effective area; groundhog's sliding uses the
full base area. Which one the API RP 2GEO clause takes is not established.

Unsupported bottom area (optional): a geometry key ``unsupported_area_fraction``
is passed to :func:`mudmat_bearing_capacity`, which takes that share of the
effective area A' as unsupported; the vertical capacity, the sliding
resistance and the inclination factors use the supported area. The passive
surcharge restored for a mobilised skirt uses the supported area too. A
linear-su soil or a load case with ``torsion_knm`` does not apply the share,
so a non-zero share there raises ValueError instead of being dropped.

Torsion (optional, undrained only): a load case with ``torsion_knm`` also
gets torsion_sliding_utilisation from :func:`digitalmodel.geotechnical.
mudmat_torsion.horizontal_torsion_sliding` (Dunne 2016 interface solution) on
the effective base B' x L' with su at base level; above 1 the case fails and
"sliding with torsion" governs when it is the largest utilisation. Skirt side
resistance is excluded even at T = 0. With H along B and eccentricity on L,
the torsion reference point is unspecified, so that combination is refused.
Torsion does not reduce the bearing
capacity here (not established). A drained case with the key is refused.
``vh_envelope`` takes the same optional ``torsion_knm``: each envelope point
also passes this check, so torsion caps the horizontal reach of the envelope.

Not covered here (see #7319): published closed-form V-H-M envelopes (for
example the ISO 19901-4 / DNV-RP-C212 forms), torsion's reduction of bearing,
code factor values and comparisons with load tests.
"""

from __future__ import annotations

import itertools
import math
import sys
from typing import Any, NamedTuple

from digitalmodel.common import validate as _v
from digitalmodel.common.limits import within_limit
from digitalmodel.common.validate import (
    finite,
    in_range,
    non_negative,
    non_negative_values,
    positive,
)
from digitalmodel.geotechnical.mudmat import mudmat_bearing_capacity
from digitalmodel.geotechnical.mudmat_linear_su import (
    REFERENCE as METHOD_LINEAR_SU,
    undrained_capacity_linear_su,
)
from digitalmodel.geotechnical.mudmat_torsion import (
    REFERENCE as METHOD_TORSION,
    horizontal_torsion_sliding,
)

CONDITIONS = ("undrained", "drained")
_FACTOR_MAX = sys.float_info.max  # resistance factors: [1, largest float], i.e. finite and >= 1
CASE_KEYS = ("case_id", "geometry", "soil", "load_case", "method")
METHOD = "DNV-RP-C212 / Brinch Hansen (1970), Vesic (1973) drained sq, via mudmat_bearing_capacity"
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
                        moment_other: float, *, passive: bool) -> _LinearSuCapacity:
    if soil.get("condition") != "undrained":
        raise ValueError("su_gradient_kpa_per_m needs condition 'undrained'")
    depth = base["embedment_depth_m"]
    su_mudline, kappa = soil["su_mudline_kpa"], soil["su_gradient_kpa_per_m"]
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
    if _slides(horizontal, sliding):
        notes.append("horizontal load exceeds A' su_base: the base slides and no "
                     "vertical capacity is given")
        return _LinearSuCapacity(0.0, sliding, tuple(notes))
    small, large = sorted((b_eff, l_eff))
    result = undrained_capacity_linear_su(
        effective_width_m=small, effective_length_m=large, su_base_kpa=su_base,
        su_gradient_kpa_per_m=kappa,
        su_above_base_kpa=su_mudline + 0.5 * kappa * depth if depth > 0 else None,
        base_depth_m=0.0 if passive else depth, roughness=soil.get("roughness", 0.67),
        horizontal_load_kn=min(horizontal, sliding))
    return _LinearSuCapacity(result["vertical_capacity_kn"], sliding,
                             tuple(notes + result["notes"]))


def _skirt_side_resistance(base: dict[str, Any], soil: dict[str, Any]) -> float:
    """Delta H of the skirts normal to H (along B), A_h = D x L; 0 if not asked for."""
    if not base.get("skirt_side_resistance"):
        return 0.0
    depth, length = base["embedment_depth_m"], base["length_l_m"]
    area_h = depth * length
    if soil.get("condition") == "undrained":
        k_ru = in_range("skirt_reaction_coefficient",
                        base.get("skirt_reaction_coefficient", SKIRT_REACTION_COEFFICIENT),
                        1.0, 6.0)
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
        mobilised = min(horizontal, skirt)
        residual = horizontal - mobilised
        inner = _base_capacity(base, soil, vertical, residual, moment, moment_other,
                               passive=mobilised > 0.0)
        note = (f"skirt side resistance {skirt:.1f} kN available, {mobilised:.1f} kN mobilised, "
                f"base carries {residual:.1f} kN ({SKIRT_REFERENCE})")
        if mobilised:
            note += ". Bearing depth correction omitted for passive resistance."
        return _LinearSuCapacity(inner.vertical_capacity_kn, inner.sliding_capacity_kn + skirt,
                                 (*inner.notes, note))
    return _base_capacity(base, soil, vertical, horizontal, moment, moment_other)


def _base_capacity(base: dict[str, Any], soil: dict[str, Any], vertical: float,
                   horizontal: float, moment: float, moment_other: float = 0.0, *,
                   passive: bool = False):
    if _is_linear_su(soil):
        return _linear_su_capacity(base, soil, vertical, horizontal, moment, moment_other,
                                   passive=passive)
    depth = base["embedment_depth_m"]
    result = mudmat_bearing_capacity(
        width_b_m=base["width_b_m"], length_l_m=base["length_l_m"],
        embedment_depth_m=0.0 if passive else depth, condition=soil["condition"],
        submerged_unit_weight_kn_m3=soil["submerged_unit_weight_kn_m3"],
        vertical_load_kn=vertical, moment_knm=moment, horizontal_load_kn=horizontal,
        moment_other_axis_knm=moment_other,
        undrained_shear_strength_kpa=soil.get("undrained_shear_strength_kpa"),
        friction_angle_deg=soil.get("friction_angle_deg"),
        effective_cohesion_kpa=soil.get("effective_cohesion_kpa", 0.0),
        interface_friction_angle_deg=soil.get("interface_friction_angle_deg"),
        unsupported_area_fraction=base.get("unsupported_area_fraction", 0.0),
    )
    if not passive:
        return result
    # Zero depth sets the Hansen multipliers to unity. Restore the surcharge
    # term at the physical base level with the same shape and inclination.
    surcharge = (soil["submerged_unit_weight_kn_m3"] * depth * result.Nq
                 * result.shape_factors["sq"] * result.inclination_factors["iq"])
    return _LinearSuCapacity(result.vertical_capacity_kn + surcharge * result.supported_area_m2,
                             result.sliding_capacity_kn, tuple(result.notes))


def _feasible(base, soil, vertical: float, horizontal: float, moment: float,
              moment_other: float = 0.0) -> bool:
    try:
        result = _capacity(base, soil, vertical, horizontal, moment, moment_other)
    except ValueError:
        return False  # eccentricity outside the base: overturning
    # Bisect on the sign of V - V_ult so tolerance cannot inflate the reported root.
    return (within_limit(horizontal, result.sliding_capacity_kn)
            and within_limit(vertical - result.vertical_capacity_kn, 0.0))


def _torsion_within_limit(utilisation: float) -> bool:
    # Dunne's limit near pure torsion uses nextafter(1, inf) for a real
    # exceedance smaller than one ulp. Preserve the sign of that excess.
    return within_limit(utilisation - 1.0, 0.0)


def _torsion_utilisation(base, soil, vertical: float, horizontal: float, moment: float,
                         moment_other: float, torsion: float) -> float:
    """Dunne (2016) H-T sliding utilisation on B' x L' with su at base level."""
    if horizontal and moment_other:
        raise ValueError("torsion_knm with H and moment_other_axis_knm needs a torsion reference point")
    su = _su_base(base, soil)
    if su == 0:
        return math.inf if horizontal or torsion else 0.0
    return horizontal_torsion_sliding(
        width_b_m=base["width_b_m"] - 2.0 * abs(moment) / vertical,
        length_l_m=base["length_l_m"] - 2.0 * abs(moment_other) / vertical,
        su_kpa=su, horizontal_load_kn=horizontal,
        torsion_knm=torsion)["utilisation"]


def _checked_base(base: Any) -> dict[str, Any]:
    """Copy of a geometry dict with its numbers checked (domain: module docstring)."""
    if not isinstance(base, dict):
        raise TypeError(f"geometry must be a dict, got {type(base).__name__}")
    out = dict(base)
    out["width_b_m"] = positive("width_b_m", base["width_b_m"])
    out["length_l_m"] = positive("length_l_m", base["length_l_m"])
    out["embedment_depth_m"] = non_negative("embedment_depth_m", base["embedment_depth_m"])
    if out["width_b_m"] > out["length_l_m"]:
        raise ValueError("width_b_m must be the shorter plan dimension (B <= L)")
    if not isinstance(base.get("skirt_side_resistance", False), bool):
        raise TypeError("skirt_side_resistance must be True or False")
    if "skirt_reaction_coefficient" in base:
        out["skirt_reaction_coefficient"] = in_range(
            "skirt_reaction_coefficient", base["skirt_reaction_coefficient"], 1.0, 6.0)
    if "unsupported_area_fraction" in base:
        out["unsupported_area_fraction"] = in_range(
            "unsupported_area_fraction", base["unsupported_area_fraction"], 0.0, 1.0,
            high_inclusive=False)
    return out


def _refuse_unsupported_area(base: dict[str, Any], soil: dict[str, Any],
                             torsion: float | None) -> None:
    """Refuse an unsupported area share on a path that does not apply it.

    The share is applied by :func:`mudmat_bearing_capacity` only. The linear-su
    capacity and the Dunne (2016) torsion check take the whole effective base,
    so a share there would be dropped silently and could report a false pass.
    """
    if base.get("unsupported_area_fraction", 0.0) == 0.0:
        return
    if _is_linear_su(soil):
        raise ValueError("unsupported_area_fraction is not applied with a linear-su soil "
                         "(su_gradient_kpa_per_m); set it to 0 or use a uniform su")
    if torsion is not None:
        raise ValueError("unsupported_area_fraction is not applied in the torsion check; "
                         "set it to 0 or omit torsion_knm")


def _checked_soil(soil: Any) -> dict[str, Any]:
    """Copy of a soil dict with its condition and numbers checked (domain: module docstring)."""
    if not isinstance(soil, dict):
        raise TypeError(f"soil must be a dict, got {type(soil).__name__}")
    condition = soil.get("condition")
    if not isinstance(condition, str) or condition.strip().lower() not in CONDITIONS:
        raise ValueError(f"soil condition must be 'undrained' or 'drained', got {condition!r}")
    out = {**soil, "condition": condition.strip().lower()}
    linear = _is_linear_su(soil)
    if not linear or "submerged_unit_weight_kn_m3" in soil:
        out["submerged_unit_weight_kn_m3"] = non_negative(
            "submerged_unit_weight_kn_m3", soil["submerged_unit_weight_kn_m3"])
    if linear:
        out["su_mudline_kpa"] = non_negative("su_mudline_kpa", soil["su_mudline_kpa"])
        out["su_gradient_kpa_per_m"] = positive("su_gradient_kpa_per_m",
                                                soil["su_gradient_kpa_per_m"])
        if "roughness" in soil:
            out["roughness"] = in_range("roughness", soil["roughness"], 0.0, 1.0)
    elif out["condition"] == "undrained":
        if out.get("effective_cohesion_kpa") is None:
            out.pop("effective_cohesion_kpa", None)  # unused, as when omitted
        out["undrained_shear_strength_kpa"] = non_negative(
            "undrained_shear_strength_kpa", soil["undrained_shear_strength_kpa"])
    else:
        out["friction_angle_deg"] = in_range("friction_angle_deg", soil["friction_angle_deg"],
                                             0.0, 90.0, high_inclusive=False)
        if "effective_cohesion_kpa" in soil:
            out["effective_cohesion_kpa"] = non_negative("effective_cohesion_kpa",
                                                         soil["effective_cohesion_kpa"])
        if "interface_friction_angle_deg" in soil:
            out["interface_friction_angle_deg"] = in_range(
                "interface_friction_angle_deg", soil["interface_friction_angle_deg"],
                0.0, 90.0, high_inclusive=False)
    return out


def _checked_load(load: Any) -> dict[str, Any]:
    """Copy of a load case with its numbers checked (domain: module docstring)."""
    if not isinstance(load, dict):
        raise TypeError(f"load_case must be a dict, got {type(load).__name__}")
    return {**load,
            "vertical_kn": positive("vertical_kn", load["vertical_kn"]),
            "horizontal_kn": non_negative("horizontal_kn", load["horizontal_kn"]),
            "moment_knm": finite("moment_knm", load["moment_knm"]),
            "moment_other_axis_knm": finite("moment_other_axis_knm",
                                            load.get("moment_other_axis_knm", 0.0))}


def _resistance_factors(factors: Any) -> tuple[float, float, str] | None:
    if factors is None:
        return None
    if not isinstance(factors, dict):
        raise ValueError("resistance_factors must be a dict with bearing, sliding and source")
    values = [in_range(f"resistance_factors['{name}']", factors.get(name), 1.0, _FACTOR_MAX)
              for name in ("bearing", "sliding")]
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
           moment_other: float = 0.0, torsion: float = 0.0) -> float | None:
    step = v_upper / grid
    last = None
    for index in range(1, grid + 1):
        if _feasible(base, soil, index * step, horizontal, moment, moment_other):
            last = index
    if last is None:
        return None
    if last == grid:
        raise ValueError("envelope exceeds the vertical upper bound; widen it")
    vertical = _bisect(lambda v: _feasible(base, soil, v, horizontal, moment, moment_other),
                       last * step, (last + 1) * step)
    # B' and L' grow with V, so the torsion check is easiest at the bearing limit:
    # the upper branch keeps that V when torsion passes there, and has none otherwise.
    if torsion == 0.0 or _torsion_within_limit(_torsion_utilisation(
            base, soil, vertical, horizontal, moment, moment_other, torsion)):
        return vertical
    return None


def vh_envelope(
    base: dict[str, Any], soil: dict[str, Any], *, moment_knm: float = 0.0,
    n_points: int = 11, grid: int = 400, moment_other_axis_knm: float = 0.0,
    resistance_factors: dict[str, Any] | None = None, torsion_knm: float = 0.0,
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
        n_points: Points from H = 0 to the largest H carried (Python int >= 2).
        grid: Grid points of the V scan (Python int >= 1).
        resistance_factors: Optional {"bearing", "sliding", "source"} given by
            the caller; adds vertical_factored_kn = V / bearing,
            horizontal_factored_kn = H / sliding and resistance_factor_source.
        torsion_knm: Torsion about the vertical axis (kNm, sign ignored),
            undrained only. Each point must also pass the Dunne (2016) H-T
            sliding check on B' x L' with su at base level, as in
            :func:`evaluate_case`; skirt side resistance is not counted in it
            and torsion does not reduce the bearing capacity (not
            established). Default 0: the envelope is unchanged.

    Returns:
        [{"horizontal_kn": H, "vertical_kn": V_max}, ...] in increasing H.
    """
    factors = _resistance_factors(resistance_factors)
    if isinstance(n_points, bool) or not isinstance(n_points, int) or n_points < 2:
        raise ValueError("n_points must be an integer >= 2")
    if isinstance(grid, bool) or not isinstance(grid, int) or grid < 1:
        raise ValueError("grid must be an integer >= 1")
    base, soil = _checked_base(base), _checked_soil(soil)
    moment_knm = finite("moment_knm", moment_knm)
    other = finite("moment_other_axis_knm", moment_other_axis_knm)
    torsion = abs(finite("torsion_knm", torsion_knm))
    if torsion > 0.0:
        _torsion(soil, {"torsion_knm": torsion})
    _refuse_unsupported_area(base, soil, torsion if torsion > 0.0 else None)

    def v_max(horizontal: float) -> float | None:
        return _v_max(base, soil, horizontal, moment_knm, v_upper, grid, other, torsion)

    v_upper = _vertical_upper_bound(base, soil)
    if v_max(0.0) is None:
        if torsion > 0.0 and _v_max(base, soil, 0.0, moment_knm, v_upper, grid, other) is not None:
            raise ValueError("no vertical load is carried at this moment: torsion_knm exceeds "
                             "the torsion sliding capacity of the effective base")
        raise ValueError("no vertical load is carried at this moment: the base overturns")
    h_upper = _capacity(base, soil, v_upper, 0.0, 0.0).sliding_capacity_kn
    if v_max(h_upper) is not None:
        h_max = h_upper
    else:
        h_max = _bisect(lambda h: v_max(h) is not None, 0.0, h_upper, iterations=40)
    points = []
    for index in range(n_points):
        horizontal = h_max if index == n_points - 1 else h_max * index / (n_points - 1)
        vertical = v_max(horizontal)
        if vertical is None:
            raise ValueError(f"no vertical solution at horizontal load {horizontal:g} kN")
        point = {"horizontal_kn": horizontal, "vertical_kn": vertical}
        if factors is not None:
            point.update(vertical_factored_kn=point["vertical_kn"] / factors[0],
                         horizontal_factored_kn=horizontal / factors[1],
                         resistance_factor_source=factors[2])
        points.append(point)
    return points


def _sizes(name: str, values: Any, *, allow_zero: bool = False) -> list[float]:
    numbers = non_negative_values(name, values)
    if numbers.ndim != 1 or numbers.size == 0:
        raise ValueError(f"{name} must be a non-empty one-dimensional sequence")
    return [positive(name, value) if not allow_zero else float(value) for value in numbers]


def expand_cases(
    *, widths_m: Any, lengths_m: Any, embedments_m: Any,
    soil_profiles: list[dict[str, Any]], load_cases: list[dict[str, Any]],
    skirt_side_resistance: bool = False,
    resistance_factors: dict[str, Any] | None = None,
) -> list[dict[str, Any]]:
    """Expand base sizes, embedments, soils and loads into solver-neutral specs.

    Combinations with width greater than length are skipped (B <= L).
    ``skirt_side_resistance=True`` sets that key in every case's geometry.
    ``resistance_factors`` (see the module docstring), if given, is copied
    into every case, so ``evaluate_case`` reports the factored utilisations;
    without it a caller must add the key to each case.
    Widths and lengths are finite and > 0, embedments finite and >= 0; the
    soils and loads have the domain in the module docstring.
    """
    if not isinstance(skirt_side_resistance, bool):
        raise TypeError("skirt_side_resistance must be True or False")
    if resistance_factors is not None:
        _resistance_factors(resistance_factors)
    widths = _sizes("widths_m", widths_m)
    lengths = _sizes("lengths_m", lengths_m)
    embedments = _sizes("embedments_m", embedments_m, allow_zero=True)
    if not soil_profiles or not load_cases:
        raise ValueError("soil_profiles and load_cases must not be empty")
    soil_profiles = [_checked_soil(soil) for soil in soil_profiles]
    load_cases = [_checked_load(load) for load in load_cases]
    for load in load_cases:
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
            **({"resistance_factors": dict(resistance_factors)}
               if resistance_factors is not None else {}),
        })
    return cases


def evaluate_case(case: dict[str, Any]) -> dict[str, Any]:
    """Unfactored bearing and sliding utilisations, e/B and e_L/L of one case.

    A case with ``resistance_factors`` (see the module docstring) also gets
    bearing_utilisation_factored = gamma_b V / V_ult(V, gamma_s H, M),
    sliding_utilisation_factored = gamma_s H / H_slide(V), status_factored and
    resistance_factor_source. On this convention, the one the factored
    envelope of ``vh_envelope`` uses, a load outside the factored envelope
    never passes. An overturned case fails with bearing_utilisation_factored
    inf. With ``torsion_knm`` the factored check also requires
    torsion_sliding_utilisation_factored <= 1 at gamma_s H and unchanged
    torsion, as in the envelope. A load with no horizontal component
    has sliding utilisation 0, even on a base with no sliding resistance. When
    H is above the sliding resistance the base slides: governing is
    "sliding" and bearing_utilisation is nan (not applicable), with a note.
    ``governing`` describes the unfactored check only. When gamma_s H is above
    the factored sliding resistance, bearing_utilisation_factored is nan and
    FACTORED_SLIDES_NOTE is added to ``notes``; ``governing`` keeps the
    unfactored mode, which can be "bearing". Inputs are checked against the
    domain in the module docstring.
    """
    factors = _resistance_factors(case.get("resistance_factors"))
    base = _checked_base(case["geometry"])
    soil = _checked_soil(case["soil"])
    load = _checked_load(case["load_case"])
    _refuse_unsupported_area(base, soil, _torsion(soil, load))
    result = _evaluate_unfactored({**case, "geometry": base, "soil": soil, "load_case": load})
    if factors is None:
        return result
    if result["governing"].startswith("overturning"):
        bearing, sliding = math.inf, math.nan
        passes = False
    else:
        vertical, horizontal = load["vertical_kn"], load["horizontal_kn"]
        factored = _capacity(base, soil, vertical, factors[1] * horizontal,
                             load["moment_knm"], load["moment_other_axis_knm"])
        sliding = _utilisation(factors[1] * horizontal, factored.sliding_capacity_kn)
        if _slides(factors[1] * horizontal, factored.sliding_capacity_kn):
            bearing = math.nan
            result = {**result, "notes": [*result["notes"], FACTORED_SLIDES_NOTE]}
        else:
            bearing = _utilisation(factors[0] * vertical, factored.vertical_capacity_kn)
        passes = within_limit(_worst(bearing, sliding), 1.0)
        if "torsion_sliding_utilisation" in result:
            utilisation = _torsion_utilisation(
                base, soil, vertical, factors[1] * horizontal, load["moment_knm"],
                load["moment_other_axis_knm"], load["torsion_knm"])
            result["torsion_sliding_utilisation_factored"] = utilisation
            passes = passes and _torsion_within_limit(utilisation)
    return {**result, "bearing_utilisation_factored": bearing,
            "sliding_utilisation_factored": sliding,
            "status_factored": "pass" if passes else "fail",
            "resistance_factor_source": factors[2]}


SLIDES_NOTE = ("bearing utilisation not applicable (nan): the horizontal load exceeds the "
               "sliding resistance, so the base slides and sliding governs")
FACTORED_SLIDES_NOTE = ("factored: gamma_s H exceeds the factored sliding resistance; "
                        "bearing_utilisation_factored not applicable (nan); governing "
                        "describes the unfactored check")


def _utilisation(demand: float, capacity: float) -> float:
    """demand / capacity; 0 for zero demand whatever the capacity, inf for zero capacity.

    Domain: demand finite and >= 0, capacity finite and >= 0 (checked with
    :mod:`digitalmodel.common.validate`).
    """
    demand = non_negative("demand", demand)
    capacity = non_negative("capacity", capacity)
    if demand == 0.0:
        return 0.0
    return demand / capacity if capacity > 0.0 else math.inf


def _slides(horizontal: float, sliding_capacity: float) -> bool:
    """True when H exceeds the sliding resistance beyond rounding tolerance."""
    return not within_limit(horizontal, sliding_capacity)


def _worst(bearing: float, sliding: float) -> float:
    """Largest utilisation; a bearing utilisation of nan (the base slides) is skipped."""
    return sliding if math.isnan(bearing) else max(bearing, sliding)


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
    sliding = _utilisation(horizontal, result.sliding_capacity_kn)
    notes = list(result.notes)
    if _slides(horizontal, result.sliding_capacity_kn):
        bearing, governing = math.nan, "sliding"
        notes.append(SLIDES_NOTE)
    else:
        bearing = _utilisation(vertical, result.vertical_capacity_kn)
        governing = "bearing" if bearing >= sliding else "sliding"
    worst = _worst(bearing, sliding)
    out.update(bearing_utilisation=bearing, sliding_utilisation=sliding,
               status="pass" if within_limit(worst, 1.0) else "fail", governing=governing, notes=notes)
    if torsion is None:
        return out
    utilisation = _torsion_utilisation(base, soil, vertical, horizontal, moment, other, torsion)
    if utilisation > worst:
        out["governing"] = "sliding with torsion"
    if not _torsion_within_limit(utilisation):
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
