"""``parametric_query`` workflow router — serve an interpolated answer from a
pre-computed atlas, or flag escalation when out of range / low confidence.

Decision 3 of the spec. Result *shaping* is per-workflow (a Miner sum for
fatigue, a verdict for a code check, a direct value for an RAO), but the
interpolation and the out-of-range rail live in Atlas.predict and are shared.
"""

from __future__ import annotations

import math
from collections.abc import Mapping
from pathlib import Path
from typing import Any, Callable

import yaml

from digitalmodel.parametric.atlas import Atlas
from digitalmodel.common import validate
from digitalmodel.common.limits import within_limit
from digitalmodel.common.workflow_inputs import refuse_unknown_keys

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
EVIDENCE_DISCLAIMER = (
    "Inside the atlas coverage, but the atlas holds no held-out validation "
    "evidence, so its interpolation error is unknown. No verdict is given; a "
    "full on-demand run is needed for one."
)


WITHHELD_DISCLAIMER = (
    "Inside the atlas coverage, but the interpolated answer here gives no "
    "decidable verdict. No verdict is given; a full on-demand run is needed for one."
)


_SETTINGS_KEYS = ("atlas", "point", "policy", "atlas_root", "output_dir")
_POLICY_KEYS = ("on_out_of_range", "confidence")


def router(cfg: dict) -> dict:
    settings = cfg.get("parametric_query") or {}
    if not isinstance(settings, Mapping):
        raise ValueError("parametric_query must be a mapping")
    # A misspelled key would otherwise be ignored silently (#5415).
    refuse_unknown_keys("parametric_query", settings, _SETTINGS_KEYS)
    basename = settings.get("atlas")
    if not basename:
        raise ValueError("parametric_query.atlas (workflow basename) is required")
    point = settings.get("point") or {}
    policy = settings.get("policy") or {}
    for name, block in (("point", point), ("policy", policy)):
        if not isinstance(block, Mapping):
            raise ValueError(f"parametric_query.{name} must be a mapping")
    refuse_unknown_keys("parametric_query.policy", policy, _POLICY_KEYS)
    # Every answer carries a confidence band or withholds its verdict, so
    # "required" is the only setting the router can honour.
    confidence = policy.get("confidence", "required")
    if not isinstance(confidence, str) or confidence != "required":
        raise ValueError(
            f"parametric_query.policy.confidence must be 'required', got {confidence!r}"
        )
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


def _operability_fingerprint() -> str:
    from digitalmodel.drilling_riser import operability_atlas

    return operability_atlas.content_fingerprint()


# Computed atlases built outside the workflow registry, with their own basis hash.
_OWN_FINGERPRINT: dict[str, Callable[[], str]] = {
    "drilling_riser_operability": _operability_fingerprint,
}


def _staleness(atlas: Atlas) -> str | None:
    """Return a reason string if the atlas is stale or its staleness cannot be
    checked, else None. Per the refresh contract (#799) a stale atlas must
    escalate, not serve a superseded answer; a check that cannot run escalates
    too (#2746 item 13).

    Accepted ``content_fingerprint``: a non-empty ``str``. Anything else (absent,
    empty, a bool, a number, NaN, bytes) is a reason, as is a computed atlas with
    no ``workflow_id`` and no own fingerprint function, or any exception raised
    while recomputing the basis or the library drift."""
    from digitalmodel.parametric import refresh

    # licensed-solver libraries (#831): staleness judged vs the declared
    # operator expectation, not a recompute.
    if atlas.provenance.get("kind") == "library":
        try:
            reasons = refresh.library_drift(atlas)  # checks THIS atlas, no re-load
        except Exception as exc:
            return f"library staleness not checked ({type(exc).__name__}: {exc}) — refresh required"
        if reasons:
            return f"library stale: {'; '.join(reasons)} — licensed run required"
        return None

    stored = atlas.provenance.get("content_fingerprint")
    if not isinstance(stored, str) or not stored:
        return "atlas has no content fingerprint, so its build basis cannot be checked — refresh required"
    workflow_id = atlas.provenance.get("workflow_id")
    own = _OWN_FINGERPRINT.get(atlas.basename)
    if not workflow_id and own is None:
        return "atlas has no workflow id, so its build basis cannot be checked — refresh required"

    try:
        if workflow_id:
            stale, _ = refresh.basis_status(workflow_id, atlas.provenance)
        else:
            stale = own() != stored
    except Exception as exc:
        return f"atlas staleness not checked ({type(exc).__name__}: {exc}) — refresh required"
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


def _undefined_without_evidence(atlas: Atlas,
                                local_error: Callable[[], float]) -> dict[str, Any] | None:
    """Escalation for an unvalidated atlas whose local error is undefined, else None.

    A generator record whose hold-outs have no defined error, or an undefined
    interval, gives an infinite local error (#2122 r3); that escalates as
    ``_error_escalation`` does for a validated atlas. A record that is not a
    mapping, or that states ``status: unavailable``, holds no generator
    evidence to read: it is classified first and its local errors are never
    consulted (#5744 after-merge read), so it is withheld inside coverage.
    """
    v = atlas.validation
    if not isinstance(v, Mapping) or v.get("status") == "unavailable":
        return None
    e = local_error()
    return _error_escalation(atlas, e) if math.isinf(e) else None


def _unvalidated(atlas: Atlas, local_error: Callable[[], float]) -> dict[str, Any] | None:
    """Withheld verdict for an in-coverage point without validation evidence (#2118).

    Without held-out validation evidence the interpolation error is unknown,
    not zero, so neither a band nor a pass/fail verdict can be decided from
    the atlas. The point is still inside the atlas coverage: ``in_range``
    stays True, so the router's out-of-range policy (escalate or error) does
    not apply, and ``validation_available`` is False with the missing
    evidence named in ``reason``. ``local_error`` is called only when the
    record may hold generator evidence (``_undefined_without_evidence``).
    """
    reason = atlas.validation_unavailable_reason
    if reason is None:
        return None
    if (bad := _undefined_without_evidence(atlas, local_error)) is not None:
        return bad
    return {
        "value": None,
        "in_range": True,
        "validation_available": False,
        "reason": (
            f"held-out validation unavailable ({reason}); interpolation error is "
            "unknown, so the verdict is not decidable from the atlas"
        ),
        "action": "escalate",
        "stale": False,
        "disclaimer": EVIDENCE_DISCLAIMER,
        "provenance": _provenance(atlas),
    }


def _withheld(atlas: Atlas, reason: str) -> dict[str, Any]:
    """Withheld verdict for an in-coverage point whose atlas answer decides nothing.

    The point is inside the atlas coverage and the atlas holds validation
    evidence, so ``in_range`` and ``validation_available`` stay True and the
    router's out-of-range policy does not apply.
    """
    return {
        "value": None,
        "in_range": True,
        "validation_available": True,
        "reason": reason,
        "action": "escalate",
        "stale": False,
        "disclaimer": WITHHELD_DISCLAIMER,
        "provenance": _provenance(atlas),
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


def _fatigue_controls(point):
    return (validate.positive("design_life_years", point.get("design_life_years")),
            validate.positive("dff", point.get("dff")))


def _handle_fatigue_bins(atlas: Atlas, point: dict[str, Any]) -> dict[str, Any]:
    """Per-cell damage atlas, Miner-summed over the queried bins, with fatigue
    life derived analytically. Shared by mooring_fatigue (area/sn_curve slice)
    and synthetic_rope_mooring_fatigue (MBL slice) — the slice axes are simply
    whatever point fields are not bin-level / load-case control keys."""
    design_life, dff = _fatigue_controls(point)
    if "stress_MPa" in point:
        raise ValueError("stress_MPa must be derived from tension and area")
    if atlas.basename == "mooring_fatigue":
        validate.positive("area_mm2", point.get("area_mm2"))
    shared = {k: v for k, v in point.items() if k not in _FATIGUE_CONTROL_KEYS}
    bins = point.get("tension_range_bins")
    if bins is None:
        bins = [{"tension_range_kN": point["tension_range_kN"],
                 "n_cycles": point["n_cycles"]}]
    if not bins:
        # r5: an empty sum is zero damage and infinite life, a PASS from no
        # lookup at all; the direct workflow rejects empty bins too.
        raise ValueError("parametric_query: tension_range_bins is empty; "
                         "at least one bin is required")

    for b in bins:
        if not isinstance(b, Mapping) or set(b) != {"tension_range_kN", "n_cycles"}:
            raise ValueError("each fatigue bin requires only tension_range_kN and n_cycles")
    total_damage = 0.0
    for b in bins:
        prediction = atlas.predict({**shared, **b})
        if not prediction.in_range:
            return _escalation(atlas, prediction.reason)
        total_damage += prediction.value
    unvalidated = _unvalidated(
        atlas, lambda: max(atlas.local_error({**shared, **b}) for b in bins))
    if unvalidated is not None:
        return unvalidated

    life = math.inf if total_damage <= 0 else design_life / total_damage
    # local error of the worst bin (#828)
    e = max(atlas.local_error({**shared, **b}) for b in bins)
    return _life_result(atlas, life, design_life * dff, e,
                        {"total_damage": total_damage})


def _life_result(atlas: Atlas, life: float, required: float, e: float,
                 extra: dict[str, Any]) -> dict[str, Any]:
    """Fatigue-life verdict shared by the bin and annual-damage handlers."""
    e = _verdict_error(atlas, e)
    if (bad := _error_escalation(atlas, e)) is not None:
        return bad
    # damage truth in D / (1 +/- e), so life truth in life * (1 -/+ e) (r4)
    band = [math.inf, math.inf] if math.isinf(life) else [life * (1 - e), life * (1 + e)]
    verdict = _decided(band, lambda years: within_limit(1.0, years / required))
    if verdict is None:
        return _escalation(
            atlas, f"fatigue life {life:.4g} yr band [{band[0]:.4g}, {band[1]:.4g}] "
                   f"straddles required life {required:.4g} yr")
    return {
        "response": "fatigue_life_years",
        "value": life,
        **extra,
        "dff_margin": math.inf if math.isinf(life) else life / required,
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
    unvalidated = _unvalidated(atlas, lambda: atlas.local_error(point))
    if unvalidated is not None:
        return unvalidated
    u = prediction.value
    e = _verdict_error(atlas, atlas.local_error(point))
    if (bad := _error_escalation(atlas, e)) is not None:
        return bad
    return _utilisation_result(atlas, u, _truth_band(u, e), e)


def _load_case(point: dict[str, Any]) -> tuple[float, float]:
    """Required load case of a capacity query (#2746 item 5).

    ``demand_kN`` is a finite real >= 0; ``factor_of_safety`` is a finite real
    >= 1 with no default, since the atlases hold ultimate capacity. Booleans,
    NaN, None, text, complex, masked and date/time values raise.
    """
    for key in ("demand_kN", "factor_of_safety"):
        if key not in point:
            raise ValueError(f"parametric_query: {key} is required for a capacity query")
    demand = validate.non_negative("demand_kN", point["demand_kN"])
    fos = validate.positive("factor_of_safety", point["factor_of_safety"])
    if fos < 1.0:
        raise ValueError(f"factor_of_safety must be at least 1, got {fos!r}")
    return demand, fos


def _handle_capacity_demand(atlas: Atlas, point: dict[str, Any]) -> dict[str, Any]:
    """Boundary class where the atlas predicts a CAPACITY (pile, anchor) and the
    load case (demand, factor of safety) is applied at query time:
    utilisation = demand * FoS / capacity. The atlas axes stay geometry/soil
    only; the demand is not baked into the grid. Every result echoes the load
    case it used."""
    if atlas.basename == "anchor_capacity":
        allowed = [ax.name for ax in atlas.axes] + ["demand_kN", "factor_of_safety"]
        refuse_unknown_keys("parametric_query.point", point, allowed)
    demand, fos = _load_case(point)
    result = _capacity_verdict(atlas, point, demand, fos)
    return {**result, "demand_kN": demand, "factor_of_safety": fos}


def _capacity_verdict(atlas: Atlas, point: dict[str, Any], demand: float,
                      fos: float) -> dict[str, Any]:
    # Atlas.predict coerces continuous axes with float(), including True and
    # numeric text. Do not let either stand in for a measured input.
    try:
        for ax in atlas.continuous_axes:
            if ax.name in point:
                validate.finite(ax.name, point[ax.name])
    except (TypeError, ValueError) as exc:
        return _escalation(atlas, str(exc))
    prediction = atlas.predict(point)
    if not prediction.in_range:
        return _escalation(atlas, prediction.reason)
    # Evidence first: without validation no verdict is decidable, whatever the
    # capacity. Then a non-positive capacity at an in-grid point is still
    # inside the coverage; only the utilisation is undefined (#5744 review r3).
    unvalidated = _unvalidated(atlas, lambda: atlas.local_error(point))
    if unvalidated is not None:
        return unvalidated
    capacity = prediction.value
    if not math.isfinite(capacity):
        return _withheld(atlas, "interpolated capacity is not finite")
    if capacity <= 0:
        return _withheld(
            atlas,
            f"interpolated capacity {capacity:g} kN is not positive inside the atlas "
            "coverage; utilisation is undefined",
        )
    e = _verdict_error(atlas, atlas.local_error(point))
    if (bad := _error_escalation(atlas, e)) is not None:
        return bad
    load = demand * fos
    u = load / capacity
    # capacity truth in capacity / (1 +/- e), so utilisation truth in u (1 -/+ e) (r4)
    band = [u * (1 - e), u * (1 + e)]
    if not all(map(math.isfinite, band)):
        return _withheld(atlas, "factored load or utilisation band is not finite")
    result = _utilisation_result(atlas, u, band, e)
    if result["in_range"]:
        result["capacity_kN"] = capacity
    if result.get("screening_status") == "fail":
        return _confirm_fail(atlas, point, load, result)
    return result


def _confirm_fail(atlas: Atlas, point: dict[str, Any], load: float,
                  result: dict[str, Any]) -> dict[str, Any]:
    """Recheck a provisional capacity fail with the atlas's own direct kernel
    (#6138 r3).

    Samples overstate pile capacity by up to 5.56 %, inside the 10 % verdict
    error. Interpolation across the alpha cap understates capacity by
    10.40 % (0.5 m, 50 m, 30 kPa, 120 kPa), so u (1 - 0.1) > 1 does not prove
    a fail. A fail is reported only when the direct kernel, run with the
    atlas's recorded response kwargs and only the axis keys of the point,
    also fails; otherwise the point escalates. The direct kernel is the
    generator's, so it is the same calculation the atlas was built from.
    """
    from digitalmodel.parametric.generate import RESPONSE_FUNCS

    fn = RESPONSE_FUNCS.get(atlas.basename)
    if fn is None:
        return _withheld(
            atlas, f"utilisation {result['value']:.3f} fails on the atlas, but no direct "
                   f"kernel is registered for {atlas.basename!r} to confirm it")
    kwargs = atlas.provenance.get("response_kwargs", {})
    # Only the axis keys, as Atlas.predict reads them: an extra key such as Nc
    # or alpha would make the recheck a different calculation from the atlas's.
    try:
        axis_point = {ax.name: point[ax.name] for ax in atlas.axes}
        direct = validate.positive("direct capacity", fn(axis_point, **kwargs))
        u_direct = validate.finite("direct utilisation", load / direct)
    except (ValueError, TypeError, KeyError, ArithmeticError) as exc:
        return _withheld(
            atlas, f"utilisation {result['value']:.3f} fails on the atlas; the direct "
                   f"recheck raised {type(exc).__name__}: {exc}")
    if within_limit(u_direct, 1.0):
        return _withheld(
            atlas, f"utilisation {result['value']:.3f} fails on the atlas, but the direct "
                   f"recheck gives {u_direct:.6f} (capacity {direct:.3f} kN): the atlas "
                   "understates capacity here, so the verdict needs the direct run")
    # At the alpha cap the direct value can fall outside the interpolation
    # band even when both calculations fail. Include the known value.
    confidence = result["confidence"]
    low, high = confidence["band"]
    if not low <= u_direct <= high:
        confidence["band"] = [min(low, u_direct), max(high, u_direct)]
        confidence["basis"] += ", extended to include the direct utilisation"
    result["direct_check"] = {"capacity_kN": direct, "utilisation": u_direct,
                              "response_kwargs": dict(kwargs)}
    return result


def _handle_value(atlas: Atlas, point: dict[str, Any]) -> dict[str, Any]:
    """Plain value class: interpolate the response and report it with a band
    (rao heave, fpso max line tension)."""
    prediction = atlas.predict(point)
    if not prediction.in_range:
        return _escalation(atlas, prediction.reason)
    v = prediction.value
    reason = atlas.validation_unavailable_reason
    if reason is not None:
        # #2122 r3, as in _unvalidated; non-mappings and an explicit
        # unavailable status are classified before any local error is read.
        if (bad := _undefined_without_evidence(
                atlas, lambda: atlas.local_error(point))) is not None:
            return bad
        # #2118: no held-out evidence means the error is unknown, not zero.
        confidence = {"band": None, "basis": f"validation unavailable: {reason}"}
    else:
        e = atlas.local_error(point)
        if (bad := _error_escalation(atlas, e)) is not None:
            return bad
        confidence = {"band": _truth_band(v, e),
                      "basis": f"local interp error = {e:.4f}"}
    return {
        "response": atlas.response,
        "value": v,
        "confidence": confidence,
        "validation_available": reason is None,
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
        lookup["frequency_rad_s"] = 2.0 * math.pi / validate.positive("period_s", lookup["period_s"])
    return _handle_value(atlas, lookup)


def _handle_annual_damage(atlas: Atlas, point: dict[str, Any]) -> dict[str, Any]:
    """Single-sea-state spectral fatigue: atlas predicts annual damage; life =
    1/annual_damage, margin against design_life*dff (spectral_fatigue)."""
    design_life, dff = _fatigue_controls(point)
    prediction = atlas.predict(point)
    if not prediction.in_range:
        return _escalation(atlas, prediction.reason)
    annual = prediction.value
    unvalidated = _unvalidated(atlas, lambda: atlas.local_error(point))
    if unvalidated is not None:
        return unvalidated
    required = design_life * dff
    life = math.inf if annual <= 0 else 1.0 / annual
    return _life_result(atlas, life, required, atlas.local_error(point),
                        {"annual_damage": annual})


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
