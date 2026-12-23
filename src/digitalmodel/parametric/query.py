"""``parametric_query`` workflow router — serve an interpolated answer from a
pre-computed atlas, or flag escalation when out of range / low confidence.

Decision 3 of the spec. Result *shaping* is per-workflow (a Miner sum for
fatigue, a verdict for a code check, a direct value for an RAO), but the
interpolation and the out-of-range rail live in Atlas.predict and are shared.
"""

from __future__ import annotations

import math
import sys
from decimal import Decimal, InvalidOperation
from pathlib import Path
from typing import Any, Callable

import yaml

from digitalmodel.parametric.atlas import Atlas
from digitalmodel.common.limits import within_limit

REPO_ROOT = Path(__file__).resolve().parents[3]
DEFAULT_ATLAS_ROOT = REPO_ROOT / "atlases"

SCREENING_DISCLAIMER = (
    "Screening estimate from a pre-computed atlas — not a certified deliverable. "
    "A full on-demand run remains the document of record."
)
ESCALATE_DISCLAIMER = (
    "Outside the atlas coverage — routed to a full on-demand run (24h SLA). "
    "No value is extrapolated."
)


def router(cfg: dict) -> dict:
    settings = cfg.get("parametric_query") or {}
    basename = settings.get("atlas")
    if not basename:
        raise ValueError("parametric_query.atlas (workflow basename) is required")
    point = settings.get("point") or {}
    policy = settings.get("policy") or {}
    on_out_of_range = policy.get("on_out_of_range", "escalate")
    if on_out_of_range not in {"escalate", "error"}:
        raise ValueError(
            "parametric_query.policy.on_out_of_range must be 'escalate' or 'error' "
            "(clamp/extrapolate are not permitted)"
        )

    handler = _HANDLERS.get(basename)
    if handler is None:
        raise NotImplementedError(f"no parametric_query handler for atlas {basename!r}")

    atlas_root = Path(settings.get("atlas_root", DEFAULT_ATLAS_ROOT))
    atlas = Atlas.load(atlas_root, basename)

    stale_reason = _staleness(atlas)
    if stale_reason is not None:
        result = {**_escalation(atlas, stale_reason), "stale": True}
    else:
        result = handler(atlas, point)
    if not result["in_range"] and on_out_of_range == "error":
        raise ValueError(f"parametric_query out of range: {result.get('reason')}")

    cfg["parametric_query"] = {**settings, "result": result}
    _write_result(cfg, settings, result)
    return cfg


def _staleness(atlas: Atlas) -> str | None:
    """Return a reason string if the atlas is stale (its build basis has moved
    since it was generated), else None. Detectable per the refresh contract
    (#799): a stale atlas must escalate, not serve a superseded answer."""
    from digitalmodel.parametric import refresh

    # licensed-solver libraries (#831): staleness judged vs the declared
    # operator expectation, not a recompute.
    if atlas.provenance.get("kind") == "library":
        try:
            reasons = refresh.library_drift(atlas)  # checks THIS atlas, no re-load
        except Exception:
            return None
        if reasons:
            return f"library stale: {'; '.join(reasons)} — licensed run required"
        return None

    workflow_id = atlas.provenance.get("workflow_id")
    stored = atlas.provenance.get("content_fingerprint")
    if not workflow_id or not stored:
        return None  # atlas predates fingerprinting; nothing to check against

    try:
        stale, _ = refresh.basis_status(workflow_id, atlas.provenance)
    except Exception:
        return None  # cannot recompute (e.g. registry absent) -> do not false-alarm
    if stale:
        return (
            "atlas stale: build basis (spec / template / source / standard) "
            "changed since generation — refresh required"
        )
    return None


def _provenance(atlas: Atlas) -> dict[str, Any]:
    prov = {
        "atlas_id": atlas.atlas_id,
        "code_version": atlas.provenance.get("code_version"),
        "standards": atlas.provenance.get("standards"),
    }
    # Licensed-solver libraries (#831/#1346): surface the solver block so a
    # STUB self-identifies at the query-result surface — a synthetic placeholder
    # (solver.licensed False, version "STUB") must never read like a real cached
    # solver value. (Additive; also closes this gap for the orcaflex/diffraction
    # libraries.)
    if atlas.provenance.get("kind") == "library":
        prov["solver"] = atlas.provenance.get("solver")
    return prov


def _escalation(atlas: Atlas, reason: str) -> dict[str, Any]:
    return {
        "value": None,
        "in_range": False,
        "reason": reason,
        "action": "escalate",
        "disclaimer": ESCALATE_DISCLAIMER,
        "provenance": {"atlas_id": atlas.atlas_id},
    }


def _error_escalation(atlas: Atlas, e: float) -> dict[str, Any] | None:
    """Escalate when the local error gives no usable band (reviews r3-r4, #2122).

    An undefined hold-out interval stores an infinite local error; the band and
    the verdict are then not decidable. The error is |prediction - truth| /
    |truth|, so the truth lies in prediction / (1 +/- e) (``_truth_band``); an
    error of 1 or more leaves that band unbounded, so it escalates as well.
    """
    if not math.isfinite(e) or e < 0:
        return _escalation(atlas, f"local interpolation error undefined ({e!r})")
    if e >= 1:
        return _escalation(
            atlas, f"local interpolation error {e:.4f} >= 1 leaves the band unbounded")
    return None


def _truth_band(x: float, e: float) -> list[float]:
    """Values t with |x - t| <= e |t| for 0 <= e < 1: the error is measured
    relative to the reference (generate.py), not to the prediction (r4)."""
    return sorted([x / (1 + e), x / (1 - e)])


def _verdict_error(atlas: Atlas, e: float) -> float:
    """Error allowed for a pass/fail verdict: the local error, but never less
    than the atlas's publish-gate threshold (#2122 r5).

    The local error comes from hold-out midpoints on one axis with the other
    axes at their median knots (generate._holdout_points), so it does not bound
    the error away from that slice; even the global maximum can be exceeded
    there. The gate threshold is the accuracy the atlas was accepted against, so
    a verdict closer to the limit than that escalates. An atlas without a
    recorded threshold keeps its local error.
    """
    threshold = (getattr(atlas, "validation", None) or {}).get("threshold")
    if isinstance(threshold, (int, float)) and not isinstance(threshold, bool) and threshold >= 0:
        return max(e, float(threshold))
    return e


def _decided(band: list[float], passes: Callable[[float], bool]) -> bool | None:
    """The verdict at both band ends, with the verdict's own comparison; None
    when they differ (r5): an end at the limit is judged as the verdict would
    judge it, so an exact [1, 1] passes and [1, 17/15] escalates."""
    low, high = passes(band[0]), passes(band[1])
    return low if low == high else None


# -- per-workflow handlers ---------------------------------------------------


_FATIGUE_CONTROL_KEYS = {
    "tension_range_bins", "design_life_years", "dff", "tension_range_kN", "n_cycles",
}


def _load_number(value: Any) -> float | None:
    """A finite float, or None for a missing, Boolean, non-numeric or non-finite value."""
    if value is None or isinstance(value, bool):
        return None
    try:
        number = float(value)
    except (TypeError, ValueError, OverflowError):
        # OverflowError: a YAML integer such as 10**400 cannot become a float.
        return None
    return number if math.isfinite(number) else None


def _nonzero_number(raw: Any) -> bool:
    """True when integer or numeric text ``raw`` is exactly nonzero (review R7.4)."""
    if isinstance(raw, int):
        return raw != 0
    if isinstance(raw, str):
        try:
            return Decimal(raw.strip()) != 0
        except InvalidOperation:
            return True
    return False


def _positive_number(value: Any) -> float | None:
    """A finite float above zero, or None (missing, Boolean, non-numeric, non-finite, <= 0)."""
    number = _load_number(value)
    return number if number is not None and number > 0.0 else None


def _load_bins(point: dict[str, Any]) -> tuple[list[dict[str, Any]], str | None]:
    """The queried load bins and None, or no bins and the reason to escalate.

    The load comes in one form only: a bin list, or one scalar range and cycle count.
    A point that gives both is ambiguous, because the list would silently drop the
    scalar load (review round 4, item 1), so it escalates. Each range must be a
    positive finite number: a negative range would cancel a negative area in a
    derived stress.
    """
    raw = point.get("tension_range_bins")
    scalar = [k for k in _BIN_LOAD_KEYS if point.get(k) is not None]
    if raw is None:
        if not scalar:
            return [], "no load data: give tension_range_bins or tension_range_kN and n_cycles"
        raw = [{"tension_range_kN": point.get("tension_range_kN"),
                "n_cycles": point.get("n_cycles")}]
    elif scalar:
        return [], (f"the point gives both tension_range_bins and the scalar "
                    f"{' and '.join(scalar)}; give one load form only")
    if not isinstance(raw, (list, tuple)):
        return [], f"tension_range_bins must be a list of bins (got {type(raw).__name__})"
    if not raw:
        return [], "tension_range_bins is empty: no load data to sum"
    bins = []
    for index, b in enumerate(raw):
        if not isinstance(b, dict):
            return [], f"tension range bin {index} must be a mapping (got {b!r})"
        rng = _positive_number(b.get("tension_range_kN"))
        if rng is None:
            return [], (f"tension range bin {index} needs a positive finite numeric "
                        f"tension_range_kN (got {b.get('tension_range_kN')!r})")
        n_cycles = _load_number(b.get("n_cycles"))
        if n_cycles is None or not n_cycles > 0.0:
            return [], (f"every tension range bin needs n_cycles > 0 "
                        f"(bin {index} got {b.get('n_cycles')!r})")
        bins.append({**b, "tension_range_kN": rng, "n_cycles": n_cycles})
    return bins, None


_BIN_LOAD_KEYS = ("tension_range_kN", "n_cycles")


def _load_conflict(atlas: Atlas, point: dict[str, Any],
                   bins: list[dict[str, Any]]) -> str | None:
    """The reason to escalate when a field could override the validated load, else None.

    A derived axis (mooring stress from tension and area) given directly would win over
    the value derived from the validated range in ``Atlas.predict``, and a bin-level atlas
    field would replace the point's slice. Either can turn a fail into a pass, so the query
    escalates instead of choosing one value.
    """
    derived = {ax.name: list(ax.derived.get("inputs", []))
               for ax in atlas.axes if ax.derived is not None}
    for name, inputs in derived.items():
        if name in point:
            return (f"{name} is derived from {' and '.join(inputs)}; a direct {name} "
                    f"(got {point[name]!r}) conflicts with the validated load")
        # Review round 4, item 1: a slice input of a derived axis (the mooring area) must
        # be positive and finite; -88 kN over -8,000 mm2 would read as +11 MPa.
        for key in inputs:
            if key in point and key not in _BIN_LOAD_KEYS and _positive_number(point[key]) is None:
                return (f"{key} must be a positive finite number to derive {name} "
                        f"(got {point[key]!r})")
    atlas_fields = {ax.name for ax in atlas.axes}
    atlas_fields.update(k for inputs in derived.values() for k in inputs)
    for index, b in enumerate(bins):
        extra = sorted(k for k in b if k in atlas_fields and k not in _BIN_LOAD_KEYS)
        if extra:
            return (f"tension range bin {index} sets {', '.join(extra)}; a bin holds only "
                    "tension_range_kN and n_cycles, and slice inputs belong on the point")
    return None


def _life_and_dff(point: dict[str, Any]) -> tuple[float, float, str | None]:
    """Design life and DFF as positive finite numbers, or the reason to escalate.

    Review round 4, item 2: YAML ``dff: true`` read as 1.0 and turned a failing fatigue
    query into a pass. ``design_life_years: .inf`` gave an infinite bin margin with a
    NaN band and a fail, and an annual margin of 0 and a fail: a verdict with no basis.
    """
    values = []
    for key in ("design_life_years", "dff"):
        value = _positive_number(point.get(key))
        if value is None:
            return math.nan, math.nan, (
                f"{key} must be a positive finite number (got {point.get(key)!r})")
        values.append(value)
    return values[0], values[1], None


def _handle_fatigue_bins(atlas: Atlas, point: dict[str, Any]) -> dict[str, Any]:
    """Per-cell damage atlas, Miner-summed over the queried bins, with fatigue
    life derived analytically. Shared by mooring_fatigue (area/sn_curve slice)
    and synthetic_rope_mooring_fatigue (MBL slice) — the slice axes are simply
    whatever point fields are not bin-level / load-case control keys."""
    shared = {k: v for k, v in point.items() if k not in _FATIGUE_CONTROL_KEYS}
    # #2746 item 4: missing, empty or malformed load data is not zero damage;
    # it must never read as an infinite life and a pass. Both forms (a bin
    # list or one scalar bin) escalate with no screening_status.
    bins, problem = _load_bins(point)
    if problem is None:
        problem = _load_conflict(atlas, point, bins)
    if problem is None:
        design_life, dff, problem = _life_and_dff(point)
    if problem is not None:
        return _escalation(atlas, problem)
    # Each lookup uses the slice and the validated load only (review round 3, item 1).
    queries = [{**shared, **{k: b[k] for k in _BIN_LOAD_KEYS}} for b in bins]

    total_damage = 0.0
    for query in queries:
        prediction = atlas.predict(query)
        if not prediction.in_range:
            return _escalation(atlas, prediction.reason)
        total_damage += prediction.value

    # local error of the worst bin (#828)
    e = max(atlas.local_error(query) for query in queries)
    # Bin history: D is the damage over the design life, so life = L / D and the
    # margin 1 / (DFF x D), in which the design life cancels (review round 4, item 1).
    return _life_result(atlas, total_damage, _quotient(design_life, total_damage),
                        design_life * dff, _quotient(1.0, dff * total_damage),
                        design_life, dff, e, {"total_damage": total_damage})


def _quotient(numerator: float, denominator: float) -> float | None:
    """``numerator / denominator`` when the denominator and the quotient are normal
    finite floats; None when the division would lose precision or fail."""
    if not _normal(denominator):
        return None
    quotient = numerator / denominator
    return quotient if _normal(quotient) else None


def _normal(number: float) -> bool:
    return sys.float_info.min <= number < math.inf


def _life_result(atlas: Atlas, damage: float, life: float | None, required: float,
                 margin: float | None, design_life: float, dff: float, e: float,
                 extra: dict[str, Any]) -> dict[str, Any]:
    """Fatigue-life verdict shared by the bin and annual-damage handlers.

    Each handler computes its own life and margin from its own damage measure,
    checking every denominator before it divides (review round 5, item 2): an
    annual rate multiplied by the design life lost precision at tiny lives. The
    verdict uses the margin. Only damage exactly zero gives an infinite life and
    margin, set here; negative or NaN damage escalates (review round 7, item 1). The
    required life must always be a normal finite float, and for positive damage so
    must the life, the margin and every band end; an overflow is never read as zero
    damage. Otherwise the query escalates without a status.
    """
    if not damage >= 0.0:
        return _escalation(atlas, f"damage {damage!r} must be a number >= 0")
    if not _normal(required):
        return _escalation(
            atlas, f"required life {required!r} is outside the normal float range for "
                   f"design life {design_life!r} yr and DFF {dff!r}")
    if damage == 0.0:
        life = margin = math.inf
    for name, number in (("fatigue life", life), ("DFF margin", margin)):
        if number is None or not (damage == 0.0 or _normal(number)):
            return _escalation(
                atlas, f"{name} {number!r} is outside the normal float range for "
                       f"design life {design_life!r} yr and DFF {dff!r}")
    e = _verdict_error(atlas, e)
    if (bad := _error_escalation(atlas, e)) is not None:
        return bad
    # damage truth in D / (1 +/- e), so life and margin truth in x (1 -/+ e) (r4)
    band = [life * (1 - e), life * (1 + e)]
    margins = [margin * (1 - e), margin * (1 + e)]
    if damage != 0.0 and not all(_normal(x) for x in band + margins):
        return _escalation(
            atlas, f"fatigue life band {band!r} or margin band {margins!r} is outside the "
                   f"normal float range for design life {design_life!r} yr and DFF {dff!r}")
    verdict = _decided(margins, lambda m: within_limit(1.0, m))
    if verdict is None:
        return _escalation(
            atlas, f"fatigue life {life:.4g} yr band [{band[0]:.4g}, {band[1]:.4g}] "
                   f"straddles required life {required:.4g} yr (DFF margin {margin:.4g})")
    return {
        "response": "fatigue_life_years",
        "value": life,
        **extra,
        "dff_margin": margin,
        "screening_status": "pass" if verdict else "fail",
        "confidence": {"band": band, "basis": f"verdict error = {e:.4f}"},
        "in_range": True,
        "stale": False,
        "disclaimer": SCREENING_DISCLAIMER,
        "provenance": _provenance(atlas),
    }


def _handle_synthetic_rope_bins(atlas: Atlas, point: dict[str, Any]) -> dict[str, Any]:
    """T-N fatigue only: the full workflow also checks creep and minimum tension (#2744 item 5).

    The atlas holds bin damage, so creep rupture and compression are not evaluated here. The
    result says so, and its ``screening_status`` is scoped to fatigue.
    """
    result = _handle_fatigue_bins(atlas, point)
    if result.get("in_range"):
        result["screening_scope"] = "fatigue only"
        result["mechanisms_evaluated"] = ["fatigue"]
        result["mechanisms_not_evaluated"] = {
            "creep": "NOT_EVALUATED", "compression": "NOT_EVALUATED"}
        result["disclaimer"] = (
            SCREENING_DISCLAIMER + " Creep rupture and minimum tension are not evaluated; "
            "the full synthetic_rope_mooring_fatigue run checks all three.")
    return result


def _utilisation_result(atlas: Atlas, u: float, band: list[float], e: float) -> dict[str, Any]:
    # if the verdict differs between the band ends it is not decidable from the
    # atlas -> escalate even though it is in range (r5: ends judged like the verdict).
    verdict = _decided(band, lambda value: within_limit(value, 1.0))
    if verdict is None:
        return _escalation(
            atlas,
            f"utilisation {u:.3f} band [{band[0]:.3f}, {band[1]:.3f}] straddles 1.0",
        )
    return {
        "response": "utilisation",
        "value": u,
        "screening_status": "pass" if verdict else "fail",
        "confidence": {"band": band, "basis": f"verdict error = {e:.4f}"},
        "in_range": True,
        "stale": False,
        "disclaimer": SCREENING_DISCLAIMER,
        "provenance": _provenance(atlas),
    }


def _handle_utilisation(atlas: Atlas, point: dict[str, Any]) -> dict[str, Any]:
    """Boundary class where the atlas predicts the utilisation directly
    (code_check, free_span): interpolate, then threshold at 1.0."""
    prediction = atlas.predict(point)
    if not prediction.in_range:
        return _escalation(atlas, prediction.reason)
    u = prediction.value
    e = _verdict_error(atlas, atlas.local_error(point))
    if (bad := _error_escalation(atlas, e)) is not None:
        return bad
    return _utilisation_result(atlas, u, _truth_band(u, e), e)


def _handle_capacity_demand(atlas: Atlas, point: dict[str, Any]) -> dict[str, Any]:
    """Boundary class where the atlas predicts a CAPACITY (pile, anchor) and the
    load case (demand, factor of safety) is applied at query time:
    utilisation = demand * FoS / capacity. The atlas axes stay geometry/soil
    only; the demand is not baked into the grid."""
    prediction = atlas.predict(point)
    if not prediction.in_range:
        return _escalation(atlas, prediction.reason)
    capacity = prediction.value
    if capacity <= 0:
        return _escalation(atlas, "non-positive capacity")
    # Review round 4, item 2: the demand is a magnitude. A negative demand gave a negative
    # utilisation and YAML ``true`` read as 1 kN; both passed a pile that fails.
    if point.get("demand_kN") is None:
        raise ValueError(f"{atlas.atlas_id}: demand_kN is required")
    demand = _load_number(point["demand_kN"])
    if demand is None or demand < 0.0:
        raise ValueError(
            f"{atlas.atlas_id}: demand_kN must be a finite number >= 0 (a load magnitude)")
    # Review R7.4: text such as "1e-325" (or "-1e-325") converts to 0.0 (-0.0); a positive
    # or negative load must not read as a genuine zero. An actual zero is +0.0.
    if demand == 0.0:
        if _nonzero_number(point["demand_kN"]):
            raise ValueError(
                f"{atlas.atlas_id}: demand_kN {point['demand_kN']!r} is nonzero but "
                "converts to zero")
        demand = 0.0
    # #2746 item 5: the atlas predicts an ultimate capacity, so the factor of
    # safety is a required caller input; a silent 1.0 halves a factored
    # utilisation for a required factor of 2.0.
    raw_fos = point.get("factor_of_safety")
    if raw_fos is None:
        raise ValueError(
            f"{atlas.atlas_id}: factor_of_safety is required (the atlas predicts an "
            "ultimate capacity; no default factor is applied)")
    # Reject a Boolean before conversion: YAML ``true`` would become 1.0 and
    # pass a pile that fails at 2.0 (same guard as get_riser_dff).
    if isinstance(raw_fos, bool):
        raise ValueError(f"{atlas.atlas_id}: factor_of_safety must be a positive finite number")
    try:
        fos = float(raw_fos)
    except (TypeError, ValueError, OverflowError):
        raise ValueError(
            f"{atlas.atlas_id}: factor_of_safety must be a positive finite number") from None
    if not math.isfinite(fos) or fos <= 0.0:
        raise ValueError(f"{atlas.atlas_id}: factor_of_safety must be a positive finite number")
    e = _verdict_error(atlas, atlas.local_error(point))
    if (bad := _error_escalation(atlas, e)) is not None:
        return bad
    # Multiply first; divide first only when the product overflows (review R5.2:
    # 1e308 kN x 2 is finite as 4.09e304 after the division). Dividing first always
    # underflowed 1e-320 kN / capacity to 0, a pass (review R6.2). A positive demand
    # whose product or utilisation is not a normal float has lost its precision.
    product = demand * fos
    u = product / capacity if math.isfinite(product) else demand / capacity * fos
    # capacity truth in capacity / (1 +/- e), so utilisation truth in u (1 -/+ e) (r4)
    band = [u * (1 - e), u * (1 + e)]
    lowest = 0.0 if demand == 0.0 else sys.float_info.min
    if not (product == 0.0 or product >= sys.float_info.min) or not all(
            lowest <= x < math.inf for x in [u, *band]):
        return _escalation(
            atlas, f"utilisation {u!r} band {band!r} is not finite for demand "
                   f"{demand!r} kN, factor {fos!r} and capacity {capacity!r} kN")
    result = _utilisation_result(atlas, u, band, e)
    if result["in_range"]:
        result["capacity_kN"] = capacity
        result["factor_of_safety"] = fos
    return result


def _handle_value(atlas: Atlas, point: dict[str, Any]) -> dict[str, Any]:
    """Plain value class: interpolate the response and report it with a band
    (rao heave, fpso max line tension)."""
    prediction = atlas.predict(point)
    if not prediction.in_range:
        return _escalation(atlas, prediction.reason)
    v = prediction.value
    e = atlas.local_error(point)
    if (bad := _error_escalation(atlas, e)) is not None:
        return bad
    return {
        "response": atlas.response,
        "value": v,
        "confidence": {"band": _truth_band(v, e),
                       "basis": f"local interp error = {e:.4f}"},
        "in_range": True,
        "stale": False,
        "disclaimer": SCREENING_DISCLAIMER,
        "provenance": _provenance(atlas),
    }


def _handle_rao(atlas: Atlas, point: dict[str, Any]) -> dict[str, Any]:
    # query is natural in period; the atlas axis is frequency (the workflow's
    # interpolation space), so convert here, then treat as a plain value.
    lookup = dict(point)
    if "frequency_rad_s" not in lookup and "period_s" in lookup:
        lookup["frequency_rad_s"] = 2.0 * math.pi / float(lookup["period_s"])
    return _handle_value(atlas, lookup)


def _handle_annual_damage(atlas: Atlas, point: dict[str, Any]) -> dict[str, Any]:
    """Single-sea-state spectral fatigue: atlas predicts annual damage; life =
    1/annual_damage, margin against design_life*dff (spectral_fatigue)."""
    design_life, dff, problem = _life_and_dff(point)
    if problem is not None:
        return _escalation(atlas, problem)
    prediction = atlas.predict(point)
    if not prediction.in_range:
        return _escalation(atlas, prediction.reason)
    annual = prediction.value
    # Annual rate: life = 1 / annual directly, margin = life / (L x DFF); the
    # required life is checked before it divides (review round 5, item 2).
    required = design_life * dff
    life = _quotient(1.0, annual)
    margin = None if life is None else _quotient(life, required)
    return _life_result(atlas, annual, life, required, margin, design_life, dff,
                        atlas.local_error(point), {"annual_damage": annual})


_HANDLERS: dict[str, Callable[[Atlas, dict[str, Any]], dict[str, Any]]] = {
    "mooring_fatigue": _handle_fatigue_bins,
    "synthetic_rope_mooring_fatigue": _handle_synthetic_rope_bins,
    "code_check": _handle_utilisation,
    "free_span": _handle_utilisation,
    # DNV-RP-F105 free-span screening utilisation (as-surveyed / allowable span):
    # the atlas predicts utilisation directly, threshold at 1.0 (#982 pattern).
    "span_rectification": _handle_utilisation,
    # FOWT watch-circle vs dynamic-cable MBR utilisation (parametrics atlas #975):
    # the atlas predicts utilisation directly, threshold at 1.0.
    "fowt_mooring": _handle_utilisation,
    # AISC lifting-lug / padeye governing utilisation atlas (#979 pattern).
    "lifting_lug": _handle_utilisation,
    # ESP pump-hydraulics governing screening utilisation atlas (#979 pattern).
    "esp_pump_hydraulics": _handle_utilisation,
    # Mudmat bearing-capacity governing screening utilisation atlas (#979 pattern).
    "mudmat_bearing_capacity": _handle_utilisation,
    # API 510/570/653 remaining-life (yr) plain-value atlas (#979 pattern):
    # interpolate the scalar remaining life directly, report it with a band.
    "inspection_planning": _handle_value,
    "rao_tabulation": _handle_rao,
    "pile_capacity": _handle_capacity_demand,
    "anchor_capacity": _handle_capacity_demand,
    "spectral_fatigue": _handle_annual_damage,
    # Combined wave+VIV riser fatigue annual-damage atlas (#979 pattern): the
    # atlas predicts annual damage; the handler derives life + DFF margin.
    "riser_fatigue": _handle_annual_damage,
    "fpso_mooring_full": _handle_value,
    "viv_analysis": _handle_value,
    # weather-window planned-operability % atlas (#979 pattern): a plain value,
    # workability x persistence against a fixed reference hindcast.
    "weather_window": _handle_value,
    # licensed-solver sparse library (#801): exact-match the case key, then
    # interpolate freq x heading within it; an uncovered case escalates.
    "diffraction_library": _handle_value,
    "orcaflex_library": _handle_value,
    # drilling-riser von-Mises dynamic-amplification library (#1346): exact-match
    # the operating-mode key, interpolate offset x current x Hs x Tp within.
    "drilling_riser_envelope": _handle_value,
    # drilling-riser operability exact node-cache (#1283): the atlas predicts the
    # governing utilisation directly; threshold at 1.0 with the straddle rule so a
    # marginal boundary point escalates to the exact analytical run.
    "drilling_riser_operability": _handle_utilisation,
}


def _write_result(cfg: dict, settings: dict[str, Any], result: dict[str, Any]) -> None:
    output_dir = Path(settings.get("output_dir", "results"))
    if not output_dir.is_absolute():
        config_dir = cfg.get("_config_dir_path") or (
            Path(cfg["_config_file_path"]).parent
            if cfg.get("_config_file_path")
            else Path.cwd()
        )
        output_dir = Path(config_dir) / output_dir
    output_dir.mkdir(parents=True, exist_ok=True)
    stem = (
        Path(cfg["_config_file_path"]).stem
        if cfg.get("_config_file_path")
        else "parametric_query"
    )
    (output_dir / f"{stem}_result.yml").write_text(
        yaml.safe_dump(result, sort_keys=False)
    )
