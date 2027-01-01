# ABOUTME: Uniform FFS query router + indexed lookup table — routes pipe vs
# ABOUTME: plate queries to the right validated engine; O(1) point lookup.
"""Indexed FFS lookup + uniform query layer.

Two things:

1. A **uniform query router** ``evaluate_query(domain, **params)`` that sends a
   point query to the correct validated engine and returns one normalised
   record — so a caller never has to know which module
   computes a corroded pipe vs a corroded plate.
2. An **indexed lookup** (``build_lookup`` / ``write_lookup`` / ``query_index``)
   with the same shape as the buckling ``results.json``: ``meta`` + ``lookup``
   (full records) + ``index`` (O(1) signature -> verdict/metric), plus a
   ``cases.csv`` manifest.

Domains:
- ``pipe_corroded_strength`` — B31G / Modified B31G / RSTRENG / DNV-RP-F101
  remaining strength for a single defect (depth, length).
- ``plate_metal_loss`` — buckling FFS at a reduced plate thickness.

No physics here — every value comes from a golden-tested module. The
acceptance datum for pipe queries is a Barlow MAOP at the B31.8 class-1 design
factor (0.72), so methods are compared on the same basis.
"""

from __future__ import annotations

import json
import math
import numbers
from pathlib import Path
from typing import Any, Optional

import numpy as np
import pandas as pd

from .applicability import Applicability
from .corroded_pipe import (
    SMYS_PSI,
    b31g_original,
    modified_b31g,
    rstreng_effective_area,
)
from .dnv_rp_f101 import (
    PART_B_DEFAULT_OPERATIONAL_FACTOR,
    PART_B_MODELLING_FACTOR,
    SMTS_PSI,
    dnv_f101_single_defect,
)
from ..structural.structural_analysis.models import MARINE_GRADES, PlateGeometry
from ..structural.structural_analysis.plate_metal_loss_ffs import (
    assess_plate_uniform_loss,
)
from digitalmodel.common import validate as _v
from digitalmodel.common.limits import within_limit

# Barlow MAOP design factor (ASME B31.8 location class 1, hoop-controlled).
_DESIGN_FACTOR = 0.72

# Fields (in order) that uniquely identify a scenario in each domain: the
# complete assessment basis, including demand and criteria (#3279 A49).
_KEY_FIELDS = {
    "pipe_corroded_strength": [
        "method", "grade", "D_in", "t_in", "d_in", "L_in",
        "maop_psi", "safety_factor",
    ],
    "plate_metal_loss": [
        "grade", "length_mm", "width_mm", "thickness_mm",
        "sigma_x_mpa", "metal_loss_mm", "fca_mm", "gamma_m",
    ],
}

# Version of the index-key format. ``build_lookup`` stamps it into ``meta``
# and ``query_index`` refuses a lookup built with any other format, so a stale
# artifact fails loudly instead of returning a silent miss for every query.
# 2: full assessment basis (criteria included) at full float precision (#3279 A49).
KEY_FORMAT = "ffs_lookup.key/2"

# Evaluator defaults applied when a query omits a criterion (same values as
# ``evaluate_pipe_corroded`` / ``evaluate_plate_metal_loss``).
_PIPE_SAFETY_FACTOR = 1.39
_PLATE_FCA_MM = 0.0
_PLATE_GAMMA_M = 1.15


def _key_value(field_name: str, v: Any) -> str:
    """Exact, type-normalised key token: numbers at full float precision."""
    if isinstance(v, (bool, np.bool_)):
        raise ValueError(f"{field_name} must not be a boolean")
    if isinstance(v, numbers.Real):  # int, float and numpy integer/floating
        f = float(v)
        if not math.isfinite(f):
            raise ValueError(f"{field_name} must be finite, got {v!r}")
        return repr(f)
    if field_name in ("method", "grade") and isinstance(v, str):
        return v
    raise ValueError(f"{field_name} has invalid type {type(v).__name__}")


def signature(domain: str, inputs: dict) -> str:
    """Deterministic O(1) lookup key for a scenario (full assessment basis)."""
    fields = _KEY_FIELDS[domain]
    missing = [f for f in fields if f not in inputs]
    if missing:
        raise ValueError(f"{domain} key requires {missing}")
    return domain + "|" + "|".join(_key_value(f, inputs[f]) for f in fields)


def _record(domain, inputs, metric, metric_name, acceptable, governing,
            extra=None, code_reference="", applicability=None):
    # #3279 A50: the validity record travels with the number; outside the
    # method's qualified range a numeric pass is reported as UNKNOWN.
    app = None if applicability is None else applicability.to_dict()
    if acceptable and app is not None and (app["ok"] is not True or app["flags"]):
        acceptable = None
    inputs = dict(inputs)
    rec = {
        "domain": domain,
        "inputs": inputs,
        "metric": float(metric),
        "metric_name": metric_name,
        "acceptable": (None if acceptable is None else bool(acceptable)),
        "verdict": (
            "UNKNOWN" if acceptable is None
            else ("ACCEPTABLE" if acceptable else "UNACCEPTABLE")
        ),
        "governing": governing,
        "code_reference": code_reference,
        "applicability": app,
        "key": signature(domain, inputs),
    }
    if extra:
        rec.update(extra)
    return rec


# ---------------------------------------------------------------------------
# Domain handlers
# ---------------------------------------------------------------------------
def _pipe_dimensions(D_in, t_in):
    D_in = _v.positive("D_in", D_in)
    t_in = _v.positive("t_in", t_in)
    if D_in <= 2 * t_in:
        raise ValueError("D_in must exceed twice t_in for a positive bore")
    return D_in, t_in


def _pipe_method(method):
    if not isinstance(method, str):
        raise ValueError("method must be a pipe method name")
    return method.lower().replace("-", "_").replace(" ", "_")


def _smys(grade):
    if not isinstance(grade, str) or grade not in SMYS_PSI:
        raise ValueError(f"unknown pipe grade {grade!r}")
    return SMYS_PSI[grade]


def barlow_maop_psi(D_in: float, t_in: float, smys_psi: float) -> float:
    """Design MAOP = design_factor * 2*SMYS*t/D (Barlow)."""
    D_in, t_in = _pipe_dimensions(D_in, t_in)
    smys_psi = _v.positive("smys_psi", smys_psi)
    return _DESIGN_FACTOR * 2.0 * smys_psi * t_in / D_in


def evaluate_pipe_corroded(
    *, method: str, grade: str, D_in: float, t_in: float, d_in: float,
    L_in: float, maop_psi: Optional[float] = None, safety_factor: float = 1.39,
) -> dict:
    """Corroded-pipe remaining strength via the selected method."""
    smys = _smys(grade)
    # Fixed-width NumPy integers can wrap in L² and D*t before division.
    D_in, t_in = _pipe_dimensions(D_in, t_in)
    L_in = _v.non_negative("L_in", L_in)
    if maop_psi is None:
        maop_psi = barlow_maop_psi(D_in, t_in, smys)
    m = _pipe_method(method)
    factor_extra = {}
    if m in ("b31g", "b31g_original"):
        r = b31g_original(D_in, t_in, d_in, L_in, smys,
                          maop_psi=maop_psi, safety_factor=safety_factor)
        metric, mname, accept = r.safe_pressure_psi, "safe_pressure_psi", r.acceptable
    elif m in ("modified_b31g", "mod_b31g", "modified"):
        r = modified_b31g(D_in, t_in, d_in, L_in, smys,
                         maop_psi=maop_psi, safety_factor=safety_factor)
        metric, mname, accept = r.safe_pressure_psi, "safe_pressure_psi", r.acceptable
    elif m == "rstreng":
        r = rstreng_effective_area(D_in, t_in, [0.0, L_in], [d_in, d_in], smys,
                                   maop_psi=maop_psi, safety_factor=safety_factor)
        metric, mname, accept = r.safe_pressure_psi, "safe_pressure_psi", r.acceptable
    elif m in ("dnv_f101", "dnv_rp_f101", "dnv"):
        if safety_factor != _PIPE_SAFETY_FACTOR:
            raise ValueError("DNV Part B uses fixed usage factors, no safety_factor override")
        # Part B F1 x F2 = 0.9 x 0.72, DNV-RP-F101 (Oct 2010) Sec. 8.2 (#5154);
        # F2 equals the Barlow design factor used for the MAOP datum.
        r = dnv_f101_single_defect(
            D_in, t_in, d_in, L_in, SMTS_PSI[grade], maop_psi=maop_psi,
            modelling_factor=PART_B_MODELLING_FACTOR,
            operational_usage_factor=PART_B_DEFAULT_OPERATIONAL_FACTOR,
        )
        metric, mname, accept = r.allowable_pressure_psi, "allowable_pressure_psi", r.acceptable
        factor_extra = {"total_usage_factor": round(r.details["total_usage_factor"], 4)}
    else:
        raise ValueError(
            f"unknown pipe method '{method}'. "
            "Use b31g / modified_b31g / rstreng / dnv_f101."
        )
    return _record(
        "pipe_corroded_strength",
        {"method": m, "grade": grade, "D_in": D_in, "t_in": t_in,
         "d_in": d_in, "L_in": L_in, "maop_psi": float(maop_psi),
         "safety_factor": safety_factor},
        round(float(metric), 4), mname, accept, governing=m,
        extra={"maop_psi": round(float(maop_psi), 2), **factor_extra},
        code_reference=r.code_reference,
        applicability=r.applicability,
    )


def evaluate_plate_metal_loss(
    *, grade: str, length_mm: float, width_mm: float, thickness_mm: float,
    sigma_x_mpa: float, metal_loss_mm: float, fca_mm: float = 0.0,
    gamma_m: float = 1.15,
) -> dict:
    """Plate buckling FFS at a reduced thickness."""
    if not isinstance(grade, str) or grade not in MARINE_GRADES:
        raise ValueError(f"unknown plate grade {grade!r}")
    # Subtract the losses in floating point to prevent unsigned wraparound.
    thickness_mm = _v.positive("thickness_mm", thickness_mm)
    metal_loss_mm = _v.non_negative("metal_loss_mm", metal_loss_mm)
    fca_mm = _v.non_negative("fca_mm", fca_mm)
    # Sequential subtraction can leave a spurious ligament at full loss.
    if within_limit(thickness_mm, metal_loss_mm + fca_mm):
        raise ValueError("remaining thickness must be positive after metal loss and FCA")
    material = MARINE_GRADES[grade]
    geometry = PlateGeometry(length_mm, width_mm, thickness_mm)
    r = assess_plate_uniform_loss(
        geometry, material, metal_loss_mm, fca_mm, sigma_x_mpa, gamma_m=gamma_m,
    )
    return _record(
        "plate_metal_loss",
        {"grade": grade, "length_mm": length_mm, "width_mm": width_mm,
         "thickness_mm": thickness_mm, "sigma_x_mpa": sigma_x_mpa,
         "metal_loss_mm": metal_loss_mm, "fca_mm": fca_mm, "gamma_m": gamma_m},
        r.utilization, "utilization", bool(r.passes), governing="plate_buckling",
        extra={"capacity_retained_frac": r.capacity_retained_frac,
               "remaining_thickness_mm": r.remaining_thickness_mm},
        code_reference=r.code_reference,
    )


_DOMAINS = {
    "pipe_corroded_strength": evaluate_pipe_corroded,
    "plate_metal_loss": evaluate_plate_metal_loss,
}


def evaluate_query(domain: str, **params) -> dict:
    """Route a point query to the right engine and return a normalised record."""
    if domain not in _DOMAINS:
        raise ValueError(
            f"unknown domain '{domain}'. Use one of {sorted(_DOMAINS)}."
        )
    return _DOMAINS[domain](**params)


def record_from_assessment(result) -> dict:
    """Normalise an FFSAssessmentResult (coordinator) into a lookup record."""
    return {
        "domain": "pipe_metal_loss_grid",
        "inputs": {"component_id": result.component_id,
                   "assessment_type": result.assessment_type},
        "metric": round(float(result.rsf), 4),
        "metric_name": "rsf",
        "acceptable": bool(result.passes),
        "verdict": result.verdict,
        "governing": result.assessment_type,
        "code_reference": result.code_reference,
        "key": f"component|{result.component_id}",
        "sufficiency_status": result.sufficiency_status,
        "remaining_life_yr": result.remaining_life_yr,
        "applicability": (result.applicability.to_dict()
                          if isinstance(result.applicability, Applicability) else None),
    }


# ---------------------------------------------------------------------------
# Lookup table
# ---------------------------------------------------------------------------
def build_lookup(records: list, *, meta_extra: Optional[dict] = None) -> dict:
    """Assemble records into a meta/lookup/index structure.

    Records sharing a key must agree; a conflicting duplicate raises
    ValueError instead of silently replacing the earlier entry (#3279 A49).
    Each index entry carries the applicability status (#3279 A50).
    """
    index: dict = {}
    for r in records:
        app = r.get("applicability")
        entry = {"metric": r["metric"], "acceptable": r["acceptable"],
                 "verdict": r["verdict"],
                 "applicability_ok": None if app is None else app["ok"],
                 "applicability_flags": [] if app is None else list(app["flags"])}
        if r["key"] in index and index[r["key"]] != entry:
            raise ValueError(
                f"conflicting duplicate lookup key {r['key']!r}: "
                f"{index[r['key']]} vs {entry}"
            )
        index[r["key"]] = entry
    domains = sorted({r["domain"] for r in records})
    meta = {
        "module": "digitalmodel.asset_integrity.ffs_lookup",
        "standards": ["ASME B31G", "DNV-RP-F101", "DNV-RP-C201"],
        "n_records": len(records),
        "domains": domains,
        "design_factor": _DESIGN_FACTOR,
        "units": {"pipe": "in/psi", "plate": "mm/MPa"},
    }
    if meta_extra:
        meta.update(meta_extra)
    meta["key_format"] = KEY_FORMAT  # not overridable: it describes the index
    return {"meta": meta, "lookup": records, "index": index}


def query_index(lookup: dict, domain: str, **params) -> Optional[dict]:
    """O(1) cached lookup: build the signature and return the index entry.

    Omitted criteria take the evaluator defaults (pipe: Barlow MAOP and
    safety factor 1.39; plate: fca 0 mm, gamma_m 1.15), so the query matches
    the basis an evaluation with the same arguments would have used.

    Raises ValueError when ``lookup`` was not built with the current
    ``KEY_FORMAT`` (e.g. a stale committed artifact); otherwise a scenario
    absent from the index returns None.
    """
    found = (lookup.get("meta") or {}).get("key_format")
    if found != KEY_FORMAT:
        raise ValueError(
            f"FFS lookup key format {found!r} does not match {KEY_FORMAT!r}; "
            "rebuild the lookup (examples/demos/asset_integrity/ffs_lookup_build.py)"
        )
    if domain not in _KEY_FIELDS:
        raise ValueError(f"unknown domain {domain!r}")
    unexpected = params.keys() - set(_KEY_FIELDS[domain])
    if unexpected:
        raise ValueError(f"unexpected {domain} inputs: {sorted(unexpected)}")
    if domain == "pipe_corroded_strength":
        if "method" in params:
            params["method"] = _pipe_method(params["method"])
        if params.get("maop_psi") is None:
            params["maop_psi"] = barlow_maop_psi(
                params.get("D_in"), params.get("t_in"), _smys(params.get("grade")))
        params.setdefault("safety_factor", _PIPE_SAFETY_FACTOR)
    elif domain == "plate_metal_loss":
        params.setdefault("fca_mm", _PLATE_FCA_MM)
        params.setdefault("gamma_m", _PLATE_GAMMA_M)
    key = signature(domain, params)
    return lookup["index"].get(key)


def write_lookup(lookup: dict, out_dir) -> dict:
    """Write ffs_results.json + ffs_cases.csv. Returns the output paths."""
    out = Path(out_dir)
    out.mkdir(parents=True, exist_ok=True)
    json_path = out / "ffs_results.json"
    csv_path = out / "ffs_cases.csv"
    json_path.write_text(json.dumps(lookup), encoding="utf-8")

    rows = []
    for r in lookup["lookup"]:
        app = r.get("applicability")
        row = {"domain": r["domain"], **r.get("inputs", {}),
               r["metric_name"]: r["metric"], "verdict": r["verdict"],
               "acceptable": r["acceptable"], "governing": r["governing"],
               "applicability_ok": None if app is None else app["ok"],
               "applicability_flags": "" if app is None else ";".join(app["flags"])}
        rows.append(row)
    pd.DataFrame(rows).to_csv(csv_path, index=False)
    return {"json": str(json_path), "csv": str(csv_path)}
