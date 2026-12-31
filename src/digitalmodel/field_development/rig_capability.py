# ABOUTME: Rig Capability Assessment workflow (stages 1-4) — onshore rig screen + scoring.
# ABOUTME: Issue #821 — rule-based, public-data, no network/solver. See examples/workflows/rig-capability-assessment/.
"""Onshore drilling-rig capability assessment for field development.

Pure-python, deterministic, explainable. Given a well/field program and a set of
candidate rigs (from a bundled public rig-CLASS defaults table or per-rig
overrides), it:

  1. derives the required rig capability from the well-design envelope,
  2. ingests candidate rigs (defaults keyed by ``source`` + optional overrides),
  3. applies hard-gate screening (pass/fail with explicit reasons),
  4. scores & ranks survivors on a weighted capability fit.

No network access, no licensed solver, no downhole physics. Rig-class defaults are
**marketing-grade, not contractual** (see ``RIG_CLASS_DEFAULTS`` source notes);
binding capability needs the per-rig IADC daily drilling report / spec sheet.

The one publicly-stated numeric "super-spec" threshold (Helmerich & Payne FY2025
10-K) is used as the default hard-gate set: AC drive, >=1,500 HP drawworks,
>=750,000 lb hookload, 7,500 psi mud system, multi-well-pad (walking) capability.
"""

from __future__ import annotations
import math

import json
from dataclasses import dataclass, field
from pathlib import Path
from typing import Any

from digitalmodel.common.limits import within_limit
from digitalmodel.common.validate import non_negative, positive

# --- super-spec defaults (H&P FY2025 10-K numeric definition) ---------------
SUPERSPEC_MIN_HOOKLOAD_LBF = 750_000.0
SUPERSPEC_MIN_DRAWWORKS_HP = 1_500.0
SUPERSPEC_MIN_MUD_PSI = 7_500.0

# Hookload design factor applied to the heaviest planned string when an explicit
# min hookload is not supplied (covers overpull / margin-of-overpull on stuck pipe).
DEFAULT_HOOKLOAD_DESIGN_FACTOR = 1.25

# Capability-margin headroom that scores 1.0 (e.g. 50% above the gate is "full marks").
MARGIN_SATURATION = 0.50
# Walk speed (ft/hr) that scores 1.0 on the pad-mobility dimension.
WALK_SPEED_SATURATION_FT_HR = 100.0

DEFAULT_SCORING_WEIGHTS = {
    "capability_margin": 0.25,
    "pad_mobility": 0.20,
    "automation_digital": 0.20,
    "power_emissions": 0.15,
    "ht_readiness": 0.20,
}


# Synthetic class configurations. Source links give context for equipment choices.
# ht_track_record is a coarse 0-1 geothermal high-temperature readiness prior
# (no contractor publishes this) — override per engagement with real evidence.
RIG_CLASS_DEFAULTS: dict[str, dict[str, Any]] = {
    "hp_flexrig": {
        "model": "H&P FlexRig (Flex3/Flex5 class)",
        "contractor": "Helmerich & Payne",
        "hookload_lbf": 750_000.0,
        "drawworks_hp": 1_500.0,
        "mud_psi": 7_500.0,
        "mud_pump_total_hp": 3_200.0,
        "top_drive": True,
        "drive_type": "AC",
        "pad": "walking",
        "walk_speed_ft_hr": 100.0,
        "automation": True,
        "data_interop": True,
        "bi_fuel_or_highline": True,
        "ht_track_record": 0.5,
        "source": "hpinc.com/drilling-automation/flexrig-solutions; FY2025 10-K (CIK 0000046765). Marketing-grade.",
    },
    "precision_st1500": {
        "model": "Precision Super Triple ST-1500",
        "contractor": "Precision Drilling",
        "hookload_lbf": 825_000.0,
        "drawworks_hp": 1_500.0,
        "mud_psi": 7_500.0,
        "mud_pump_total_hp": 3_200.0,
        "top_drive": True,
        "drive_type": "AC",
        "pad": "walking",
        "walk_speed_ft_hr": 100.0,
        "automation": True,
        "data_interop": True,
        "bi_fuel_or_highline": True,
        "ht_track_record": 0.3,
        "source": "https://iadc.org/wp-content/uploads/2020/08/2020_Super_Triple_1500HP.pdf "
                  "(optional 7,500 psi system assumed installed).",
    },
    "pten_apex": {
        "model": "Patterson-UTI APEX XC",
        "contractor": "Patterson-UTI",
        "hookload_lbf": 1_000_000.0,
        "drawworks_hp": 1_500.0,
        "mud_psi": 7_500.0,
        "mud_pump_total_hp": 3_200.0,
        "top_drive": True,
        "drive_type": "AC",  # APEX XC class; AC/top-drive rating not separately disclosed by PTEN.
        "pad": "walking",
        "walk_speed_ft_hr": 100.0,
        "automation": True,
        "data_interop": True,
        "bi_fuel_or_highline": True,
        "ht_track_record": 0.2,
        "source": "patenergy.com/services/apex-fleet; 10-K (CIK 0000889900). AC/TD rating not disclosed; assumed AC for XC.",
    },
    "nabors_pace_x800": {
        "model": "Nabors PACE-X800",
        "contractor": "Nabors",
        "hookload_lbf": 750_000.0,
        "drawworks_hp": 1_500.0,
        "mud_psi": 7_500.0,
        "mud_pump_total_hp": 3_000.0,
        "top_drive": True,
        "drive_type": "AC",
        "pad": "skidding",  # Assumed for the synthetic pad-gate comparison.
        "walk_speed_ft_hr": 0.0,
        "automation": True,
        "data_interop": True,
        "bi_fuel_or_highline": True,
        "ht_track_record": 0.2,
        "source": "https://www.nabors.com/wp-content/uploads/2025/02/PACE-X-Rig-Brochure.pdf "
                  "(PACE-X walking capability. Skidding assumed for this case).",
    },
}


# --- data model -------------------------------------------------------------
@dataclass
class RequiredCapability:
    """Hard-gate thresholds a rig must meet to qualify."""

    min_hookload_lbf: float
    min_drawworks_hp: float
    min_mud_psi: float
    top_drive: bool = True
    drive_type: str = "AC"  # "AC" requires AC; "any" disables the gate
    pad_capability: str = "walking"  # "walking" | "skidding" | "any"
    automation: bool = True
    data_interop: bool = True  # require real-time data sharing (e.g. WITSML)


@dataclass
class RigAssessment:
    """Per-rig screen + score result."""

    rig_id: str
    model: str
    contractor: str
    qualified: bool
    fail_reasons: list[str] = field(default_factory=list)
    fit_score: float = 0.0
    dimension_scores: dict[str, float] = field(default_factory=dict)
    source: str = ""
    rank: int | None = None  # 1 = best fit among qualified rigs; None if disqualified


def _as_bool(value: Any) -> bool:
    if isinstance(value, bool):
        return value
    if isinstance(value, str):
        flag = value.strip().lower()
        if flag in {"1", "true", "yes", "required", "y"}:
            return True
        if flag in {"0", "false", "no", "optional", "n"}:
            return False
    if isinstance(value, (int, float)) and value in (0, 1):
        return bool(value)
    raise ValueError(f"invalid equipment flag {value!r}")


def derive_required_capability(cfg: dict[str, Any]) -> RequiredCapability:
    """Stage 1 — required capability from explicit overrides, else well design."""
    explicit = cfg.get("required_capability") or {}
    well = cfg.get("program", {}).get("well_design", {})

    for key in ("min_hookload_lbf", "min_drawworks_hp", "min_mud_psi"):
        if key in explicit:
            positive(key, explicit[key])

    # #7104 F2: a negative or NaN well-design value made a gate every rig passed.
    heaviest = non_negative("heaviest_string_lbf", well.get("heaviest_string_lbf", 0.0) or 0.0)
    if well.get("mud_max_circulating_psi") is not None:
        positive("mud_max_circulating_psi", well["mud_max_circulating_psi"])
    derived_hookload = heaviest * DEFAULT_HOOKLOAD_DESIGN_FACTOR
    min_hookload = float(
        explicit.get("min_hookload_lbf")
        or max(derived_hookload, SUPERSPEC_MIN_HOOKLOAD_LBF)
    )

    min_mud = float(
        explicit.get("min_mud_psi")
        or well.get("mud_max_circulating_psi")
        or SUPERSPEC_MIN_MUD_PSI
    )
    min_hp = float(explicit.get("min_drawworks_hp") or SUPERSPEC_MIN_DRAWWORKS_HP)

    return RequiredCapability(
        min_hookload_lbf=min_hookload,
        min_drawworks_hp=min_hp,
        min_mud_psi=min_mud,
        top_drive=_as_bool(explicit.get("top_drive", True)),
        drive_type=str(explicit.get("drive_type", "AC")),
        pad_capability=str(explicit.get("pad_capability", "walking")),
        automation=_as_bool(explicit.get("automation", True)),
        data_interop=_as_bool(explicit.get("data_interop", True)),
    )


def resolve_rig(spec: dict[str, Any]) -> dict[str, Any]:
    """Stage 2 — merge a candidate's bundled class defaults with per-rig overrides.

    A ``source`` that is not a key of ``RIG_CLASS_DEFAULTS`` raises ValueError; a
    candidate without ``source`` is built from its overrides alone.
    """
    # #5364: a NaN or negative track record gave a rig.
    overrides = spec.get("overrides") or {}
    for record in (spec.get("ht_track_record"), overrides.get("ht_track_record")):
        if record is not None and not (math.isfinite(float(record)) and float(record) >= 0):
            raise ValueError(f"ht_track_record must be finite and >= 0, got {record!r}")
    base: dict[str, Any] = {}
    if "source" in spec:
        source_key = spec["source"]
        # #7104 F4: an unknown key gave a rig with no values that failed every gate at 0.
        if not isinstance(source_key, str) or source_key not in RIG_CLASS_DEFAULTS:
            raise ValueError(
                f"unknown rig class source {source_key!r}; known: "
                + ", ".join(sorted(RIG_CLASS_DEFAULTS))
            )
        base = dict(RIG_CLASS_DEFAULTS[source_key])
    overrides = spec.get("overrides") or {}
    merged = {**base, **overrides}
    merged["rig_id"] = spec.get("id", merged.get("model", "rig"))
    merged.setdefault("contractor", spec.get("contractor", "unknown"))
    merged.setdefault("model", merged["rig_id"])
    return merged


def screen_rig(rig: dict[str, Any], req: RequiredCapability) -> list[str]:
    """Stage 3 — hard-gate screen; returns the list of unmet gates (empty = pass)."""
    fails: list[str] = []
    if not within_limit(req.min_hookload_lbf, float(rig.get("hookload_lbf", 0))):
        fails.append(
            f"hookload {rig.get('hookload_lbf', 0):,.0f} < required {req.min_hookload_lbf:,.0f} lbf"
        )
    if not within_limit(req.min_drawworks_hp, float(rig.get("drawworks_hp", 0))):
        fails.append(
            f"drawworks {rig.get('drawworks_hp', 0):,.0f} < required {req.min_drawworks_hp:,.0f} HP"
        )
    if not within_limit(req.min_mud_psi, float(rig.get("mud_psi", 0))):
        fails.append(
            f"mud system {rig.get('mud_psi', 0):,.0f} < required {req.min_mud_psi:,.0f} psi"
        )
    if req.top_drive and not _as_bool(rig.get("top_drive", False)):
        fails.append("no top drive")
    if req.drive_type.upper() == "AC" and str(rig.get("drive_type", "")).upper() != "AC":
        fails.append(f"drive type {rig.get('drive_type', '?')} != AC")
    if req.pad_capability != "any" and rig.get("pad") != req.pad_capability:
        fails.append(f"pad capability {rig.get('pad', '?')} != {req.pad_capability}")
    if req.automation and not _as_bool(rig.get("automation", False)):
        fails.append("no drilling automation")
    if req.data_interop and not _as_bool(rig.get("data_interop", False)):
        fails.append("no real-time data interoperability")
    return fails


def _margin_score(value: float, gate: float) -> float:
    if gate <= 0:
        return 1.0
    headroom = (value - gate) / gate
    return max(0.0, min(1.0, headroom / MARGIN_SATURATION))


def _validated_weights(weights: dict[str, float]) -> dict[str, float]:
    return {k: non_negative(f"scoring_weights.{k}", v) for k, v in weights.items()}


def score_rig(
    rig: dict[str, Any], req: RequiredCapability, weights: dict[str, float]
) -> tuple[float, dict[str, float]]:
    """Stage 4 — weighted fit score for a qualifying rig with finite nonnegative weights."""
    weights = _validated_weights(weights)
    capability_margin = (
        _margin_score(float(rig.get("hookload_lbf", 0)), req.min_hookload_lbf)
        + _margin_score(float(rig.get("drawworks_hp", 0)), req.min_drawworks_hp)
        + _margin_score(float(rig.get("mud_psi", 0)), req.min_mud_psi)
    ) / 3.0

    # #7104 F1: a NaN walk speed scored 1.0 and a negative one scored below zero.
    walk_speed = non_negative("walk_speed_ft_hr", rig.get("walk_speed_ft_hr", 0))
    pad_mobility = min(1.0, walk_speed / WALK_SPEED_SATURATION_FT_HR)

    automation_digital = 0.5 * _as_bool(rig.get("automation", False)) + 0.5 * _as_bool(
        rig.get("data_interop", False)
    )

    power_emissions = 0.6 * (str(rig.get("drive_type", "")).upper() == "AC") + 0.4 * _as_bool(
        rig.get("bi_fuel_or_highline", False)
    )

    ht_readiness = max(0.0, min(1.0, float(rig.get("ht_track_record", 0.0))))

    dims = {
        "capability_margin": capability_margin,
        "pad_mobility": pad_mobility,
        "automation_digital": automation_digital,
        "power_emissions": power_emissions,
        "ht_readiness": ht_readiness,
    }
    total_w = sum(weights.values()) or 1.0
    # #7104 F5: the fit was taken from scores already rounded to 4 decimals.
    fit = sum(weights.get(k, 0.0) * v for k, v in dims.items()) / total_w
    return round(fit, 4), {k: round(v, 4) for k, v in dims.items()}


def assess(cfg_params: dict[str, Any]) -> dict[str, Any]:
    """Run stages 1-4 and return a JSON-able summary.

    Each ``ranked_rigs`` entry holds ``qualified``, ``rank`` (1 = best fit among
    the qualified rigs, ``None`` if disqualified), ``fit_score`` in [0, 1] (the
    weighted mean of the unrounded dimension scores, rounded to 4 decimals),
    ``dimension_scores`` (the five scores in [0, 1], each rounded to 4 decimals;
    empty if disqualified), ``fail_reasons`` and ``source``.
    """
    req = derive_required_capability(cfg_params)
    weights = {**DEFAULT_SCORING_WEIGHTS, **(cfg_params.get("scoring_weights") or {})}
    # #7104 F3: a NaN, infinite or negative weight gave a NaN or unbounded fit score.
    weights = _validated_weights(weights)

    candidates = cfg_params.get("candidate_rigs") or []
    results: list[RigAssessment] = []
    for spec in candidates:
        rig = resolve_rig(spec)
        fails = screen_rig(rig, req)
        qualified = not fails
        fit, dims = (0.0, {})
        if qualified:
            fit, dims = score_rig(rig, req, weights)
        results.append(
            RigAssessment(
                rig_id=rig["rig_id"],
                model=rig.get("model", rig["rig_id"]),
                contractor=rig.get("contractor", "unknown"),
                qualified=qualified,
                fail_reasons=fails,
                fit_score=fit,
                dimension_scores=dims,
                source=rig.get("source", ""),
            )
        )

    # rank qualified by fit (desc), then disqualified
    ranked = sorted(
        results, key=lambda r: (r.qualified, r.fit_score), reverse=True
    )
    # #7104 F7: the rank was put into dimension_scores as "_rank", next to the 0-1 scores.
    for rank, r in enumerate((x for x in ranked if x.qualified), start=1):
        r.rank = rank

    return {
        "calculation": "rig_capability_assessment",
        "required_capability": {
            "min_hookload_lbf": req.min_hookload_lbf,
            "min_drawworks_hp": req.min_drawworks_hp,
            "min_mud_psi": req.min_mud_psi,
            "top_drive": req.top_drive,
            "drive_type": req.drive_type,
            "pad_capability": req.pad_capability,
            "automation": req.automation,
            "data_interop": req.data_interop,
        },
        "scoring_weights": weights,
        "n_candidates": len(results),
        "n_qualified": sum(1 for r in results if r.qualified),
        "ranked_rigs": [
            {
                "rig_id": r.rig_id,
                "model": r.model,
                "contractor": r.contractor,
                "qualified": r.qualified,
                "rank": r.rank,
                "fit_score": r.fit_score,
                "fail_reasons": r.fail_reasons,
                "dimension_scores": r.dimension_scores,
                "source": r.source,
            }
            for r in ranked
        ],
        "caveat": (
            "Rig-class defaults are marketing-grade, not contractual. Stages 1-4 only "
            "(screen + score); KPI baselining and paid rig-level feeds are out of scope."
        ),
    }


def router(cfg: dict[str, Any]) -> dict[str, Any]:
    """Engine entry point for basename == 'rig_capability_assessment'."""
    params = cfg.get("rig_capability_assessment", {})
    summary = assess(params)

    output_cfg = params.get("outputs", {})
    directory = Path(output_cfg.get("directory", "results"))
    if not directory.is_absolute():
        directory = Path(cfg.get("_config_dir_path", Path.cwd())) / directory
    directory.mkdir(parents=True, exist_ok=True)
    summary_path = directory / output_cfg.get("summary_json", "rig_capability_summary.json")
    summary_path.write_text(json.dumps(summary, indent=2), encoding="utf-8")

    summary["summary_json"] = str(summary_path)
    cfg["rig_capability_assessment"] = {**params, **summary}
    return cfg
