"""``parametric_query`` workflow router — serve an interpolated answer from a
pre-computed atlas, or flag escalation when out of range / low confidence.

Decision 3 of the spec. Result *shaping* is per-workflow (a Miner sum for
fatigue, a verdict for a code check, a direct value for an RAO), but the
interpolation and the out-of-range rail live in Atlas.predict and are shared.
"""

from __future__ import annotations

import math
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
EVIDENCE_DISCLAIMER = (
    "Inside the atlas coverage, but the atlas holds no held-out validation "
    "evidence, so its interpolation error is unknown. No verdict is given; a "
    "full on-demand run is needed for one."
)


WITHHELD_DISCLAIMER = (
    "Inside the atlas coverage, but the interpolated answer here gives no "
    "decidable verdict. No verdict is given; a full on-demand run is needed for one."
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
        current = refresh.content_fingerprint(workflow_id)
    except Exception:
        return None  # cannot recompute (e.g. registry absent) -> do not false-alarm
    if current != stored:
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


def _unvalidated(atlas: Atlas) -> dict[str, Any] | None:
    """Withheld verdict for an in-coverage point without validation evidence (#2118).

    Without held-out validation evidence the interpolation error is unknown,
    not zero, so neither a band nor a pass/fail verdict can be decided from
    the atlas. The point is still inside the atlas coverage: ``in_range``
    stays True, so the router's out-of-range policy (escalate or error) does
    not apply, and ``validation_available`` is False with the missing
    evidence named in ``reason``.
    """
    reason = atlas.validation_unavailable_reason
    if reason is None:
        return None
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


# -- per-workflow handlers ---------------------------------------------------


_FATIGUE_CONTROL_KEYS = {
    "tension_range_bins", "design_life_years", "dff", "tension_range_kN", "n_cycles",
}


def _handle_fatigue_bins(atlas: Atlas, point: dict[str, Any]) -> dict[str, Any]:
    """Per-cell damage atlas, Miner-summed over the queried bins, with fatigue
    life derived analytically. Shared by mooring_fatigue (area/sn_curve slice)
    and synthetic_rope_mooring_fatigue (MBL slice) — the slice axes are simply
    whatever point fields are not bin-level / load-case control keys."""
    shared = {k: v for k, v in point.items() if k not in _FATIGUE_CONTROL_KEYS}
    bins = point.get("tension_range_bins")
    if bins is None:
        bins = [{"tension_range_kN": point["tension_range_kN"],
                 "n_cycles": point["n_cycles"]}]

    total_damage = 0.0
    for b in bins:
        prediction = atlas.predict({**shared, **b})
        if not prediction.in_range:
            return _escalation(atlas, prediction.reason)
        total_damage += prediction.value
    unvalidated = _unvalidated(atlas)
    if unvalidated is not None:
        return unvalidated

    design_life = float(point["design_life_years"])
    dff = float(point["dff"])
    life = math.inf if total_damage <= 0 else design_life / total_damage
    required_life = design_life * dff
    dff_margin = math.inf if math.isinf(life) else life / required_life

    # local error of the worst bin (#828) — tighter than the global figure
    e = max((atlas.local_error({**shared, **b}) for b in bins),
            default=atlas.max_rel_error)
    if math.isinf(life):
        band = [math.inf, math.inf]
    else:
        band = [design_life / (total_damage * (1 + e)),
                design_life / (total_damage * (1 - e))]

    return {
        "response": "fatigue_life_years",
        "value": life,
        "total_damage": total_damage,
        "dff_margin": dff_margin,
        "screening_status": "pass" if within_limit(1.0, dff_margin) else "fail",
        "confidence": {"band": band, "basis": f"local interp error = {e:.4f}"},
        "in_range": True,
        "stale": False,
        "disclaimer": SCREENING_DISCLAIMER,
        "provenance": _provenance(atlas),
    }


def _utilisation_result(atlas: Atlas, u: float, band: list[float], e: float) -> dict[str, Any]:
    # straddle rule: if the confidence band crosses the limit, the verdict is
    # not decidable from the atlas -> escalate even though it is in range.
    if band[0] < 1.0 < band[1]:
        return _escalation(
            atlas,
            f"utilisation {u:.3f} band [{band[0]:.3f}, {band[1]:.3f}] straddles 1.0",
        )
    return {
        "response": "utilisation",
        "value": u,
        "screening_status": "pass" if within_limit(u, 1.0) else "fail",
        "confidence": {"band": band, "basis": f"local interp error = {e:.4f}"},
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
    unvalidated = _unvalidated(atlas)
    if unvalidated is not None:
        return unvalidated
    u = prediction.value
    e = atlas.local_error(point)
    return _utilisation_result(atlas, u, [u * (1 - e), u * (1 + e)], e)


def _handle_capacity_demand(atlas: Atlas, point: dict[str, Any]) -> dict[str, Any]:
    """Boundary class where the atlas predicts a CAPACITY (pile, anchor) and the
    load case (demand, factor of safety) is applied at query time:
    utilisation = demand * FoS / capacity. The atlas axes stay geometry/soil
    only; the demand is not baked into the grid."""
    prediction = atlas.predict(point)
    if not prediction.in_range:
        return _escalation(atlas, prediction.reason)
    # Evidence first: without validation no verdict is decidable, whatever the
    # capacity. Then a non-positive capacity at an in-grid point is still
    # inside the coverage; only the utilisation is undefined (#5744 review r3).
    unvalidated = _unvalidated(atlas)
    if unvalidated is not None:
        return unvalidated
    capacity = prediction.value
    if capacity <= 0:
        return _withheld(
            atlas,
            f"interpolated capacity {capacity:g} kN is not positive inside the atlas "
            "coverage; utilisation is undefined",
        )
    demand = float(point["demand_kN"])
    fos = float(point.get("factor_of_safety", 1.0))
    e = atlas.local_error(point)
    u = demand * fos / capacity
    # capacity carries +/- e error, so utilisation carries -/+ e (inverse)
    band = [demand * fos / (capacity * (1 + e)), demand * fos / (capacity * (1 - e))]
    result = _utilisation_result(atlas, u, band, e)
    if result["in_range"]:
        result["capacity_kN"] = capacity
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
        # #2118: no held-out evidence means the error is unknown, not zero.
        confidence = {"band": None, "basis": f"validation unavailable: {reason}"}
    else:
        e = atlas.local_error(point)
        confidence = {"band": [v * (1 - e), v * (1 + e)],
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
        lookup["frequency_rad_s"] = 2.0 * math.pi / float(lookup["period_s"])
    return _handle_value(atlas, lookup)


def _handle_annual_damage(atlas: Atlas, point: dict[str, Any]) -> dict[str, Any]:
    """Single-sea-state spectral fatigue: atlas predicts annual damage; life =
    1/annual_damage, margin against design_life*dff (spectral_fatigue)."""
    prediction = atlas.predict(point)
    if not prediction.in_range:
        return _escalation(atlas, prediction.reason)
    annual = prediction.value
    unvalidated = _unvalidated(atlas)
    if unvalidated is not None:
        return unvalidated
    design_life = float(point["design_life_years"])
    dff = float(point["dff"])
    life = math.inf if annual <= 0 else 1.0 / annual
    dff_margin = math.inf if math.isinf(life) else life / (design_life * dff)
    e = atlas.local_error(point)
    band = ([math.inf, math.inf] if math.isinf(life)
            else [1.0 / (annual * (1 + e)), 1.0 / (annual * (1 - e))])
    return {
        "response": "fatigue_life_years",
        "value": life,
        "annual_damage": annual,
        "dff_margin": dff_margin,
        "screening_status": "pass" if within_limit(1.0, dff_margin) else "fail",
        "confidence": {"band": band, "basis": f"local interp error = {e:.4f}"},
        "in_range": True,
        "stale": False,
        "disclaimer": SCREENING_DISCLAIMER,
        "provenance": _provenance(atlas),
    }


_HANDLERS: dict[str, Callable[[Atlas, dict[str, Any]], dict[str, Any]]] = {
    "mooring_fatigue": _handle_fatigue_bins,
    "synthetic_rope_mooring_fatigue": _handle_fatigue_bins,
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
