"""Grade our geotechnical functions on GeoTechBench-format items (#5911, internal).

GeoTechBench (github.com/Sompote/geotechbenchr) grades geotechnical design
answers: a number passes when |given - ref| <= |ref| * tolerance_pct / 100, and
an item counts only if every quantity passes. The harness licence excludes
the items. Follow https://github.com/Sompote/geotechbenchr/blob/main/DATA_NOTICE.md
and keep the data and results local. Run ``evaluate(load_items(path))`` on
the public tier's ``items.jsonl``. ``CASES`` holds scripted calls to our functions for the
FHWA NHI-06-089 worked examples (US government, public domain), with inputs
taken from those examples. Every other item is reported with its cause.
"""
from __future__ import annotations

import json
import numbers
import re
from fractions import Fraction
from pathlib import Path

from digitalmodel.common import validate
from digitalmodel.geotechnical.mudmat import mudmat_bearing_capacity
from digitalmodel.geotechnical.piles import skin_friction_clay

METHODS = ("pile_axial", "pile_group", "retaining_wall", "seepage",
           "shallow_bearing", "shallow_settlement", "slope_stability")
# Benchmark method -> our function(s); None means we have no tool for it.
COVERAGE = {
    "pile_axial": "piles.skin_friction_clay / skin_friction_sand / axial_capacity",
    # Block parts only: the benchmark's efficiency items use Converse-Labarre or
    # Meyerhof settlement, not the GEC 12 efficiency rule in pile_group_capacity.
    "pile_group": "pile_group.block_failure_kn (block failure parts only)",
    "retaining_wall": None,
    "seepage": "slope_stability.run_seepage (external solver)",
    "shallow_bearing": "mudmat.mudmat_bearing_capacity",
    "shallow_settlement": None,
    "slope_stability": "slope_stability.analyze_profile (external solver)",
}

PSF_KPA = 0.047880259
FT_M = 0.3048
PCF_KNM3 = 0.157087464
TON_KN = 8.896443  # short ton-force


def _strip_footing(gamma_pcf: float) -> dict:
    # FHWA NHI-06-089 Ex. 8-1: strip B = 6 ft, Df = 5 ft, phi = 20 deg, c = 500 psf.
    b = 6 * FT_M
    r = mudmat_bearing_capacity(
        width_b_m=b, length_l_m=1000 * b, embedment_depth_m=5 * FT_M,
        condition="drained", submerged_unit_weight_kn_m3=gamma_pcf * PCF_KNM3,
        vertical_load_kn=1.0, friction_angle_deg=20.0,
        effective_cohesion_kpa=500 * PSF_KPA)
    return {"q_ult_psf": r.q_ult_kpa / PSF_KPA}


def _clay_shaft_kn(top_ft, thickness_ft, su_psf, sigma_top_psf, gamma_pcf, slices=200, *, alpha=None):
    perimeter_m = 4 * FT_M
    dz = thickness_ft / slices
    total = 0.0
    for i in range(slices):
        sigma = sigma_top_psf + gamma_pcf * (i + 0.5) * dz
        # alpha=None is the API RP 2GEO alpha; Ex. 9-3 sets alpha = 1.
        f = skin_friction_clay(su_psf * PSF_KPA, sigma * PSF_KPA, alpha=alpha).unit_friction_kpa
        total += f * perimeter_m * dz * FT_M
    return total


def _required_d2_ft(target_kn: float = 80 * TON_KN, *, alpha: float | None = None) -> float:
    """Minimum extra shaft length in feet for the specified resistance in kN.

    ``alpha=None`` uses the API RP 2GEO alpha; the Ex. 9-3 cases pass alpha = 1
    (adhesion = cohesion), as the FHWA example does.
    """
    # FHWA NHI-06-089 Ex. 9-3: 40 tons x SF 2 by shaft friction only, 1 ft square pile.
    target = _number(target_kn)
    if target is None or target <= 0:
        raise ValueError("target_kn must be a positive finite number")
    upper = _clay_shaft_kn(0, 10, 500, 0, 120, alpha=alpha)
    if target <= upper:
        return 0.0
    lo, hi = 0.0, 500.0
    if upper + _clay_shaft_kn(10, hi, 1100, 1200, 130, alpha=alpha) < target:
        raise ValueError(f"target {target:.1f} kN not reached within {hi:.0f} ft")
    for _ in range(60):
        mid = 0.5 * (lo + hi)
        if upper + _clay_shaft_kn(10, mid, 1100, 1200, 130, alpha=alpha) < target:
            lo = mid
        else:
            hi = mid
    return hi


# Benchmark family of each scripted ID; an item from another family is not ours.
FAMILIES = {"GT-001": "gt_cited.fhwa_ex_8_1", "GT-002": "gt_cited.fhwa_ex_8_1",
            "GT-016": "gt_cited.fhwa_ex_9_3", "GT-017": "gt_cited.fhwa_ex_9_3"}
FAMILY_METHODS = {"gt_cited.fhwa_ex_8_1": "shallow_bearing", "gt_cited.fhwa_ex_9_3": "pile_axial"}
CASES = {
    "GT-001": lambda: _strip_footing(125.0),
    "GT-002": lambda: _strip_footing(125.0 - 62.4),
    "GT-016": lambda: {"d_2_ft": _required_d2_ft(alpha=1.0)},
    "GT-017": lambda: {"total_length_ft": 10.0 + _required_d2_ft(alpha=1.0)},
}
# Cause of a known miss, from the scripted run; reviewed by hand.
CAUSES = {
    "GT-001": ("different method: Brinch Hansen factors and depth factors;"
               " given Nc, Nq, Ngamma cannot be passed"),
    "GT-002": ("different method as GT-001, and missing input:"
               " one unit weight for overburden and base"),
}


def load_items(path: str | Path) -> list[dict]:
    """Read JSON Lines, preserving invalid rows for evaluate to report by line number."""
    lines = Path(path).read_text(encoding="utf-8-sig").splitlines()
    items = []
    for line_no, line in enumerate(lines, 1):
        if not line.strip():
            continue
        try:
            item = json.loads(line)
        except ValueError:
            # Keep the row in the report without retaining the source text.
            item = {"_invalid_json_line": line_no}
        items.append(item)
    return items


def _number(value):
    """Return a finite real scalar or None for invalid input, preserving integers."""
    if not isinstance(value, numbers.Real):
        return None
    try:
        number = validate.finite("value", value)
        return int(value) if isinstance(value, numbers.Integral) else number
    except (OverflowError, TypeError, ValueError):
        return None


def _norm(text) -> str:
    return re.sub(r"\s+", " ", str(text).strip().lower().replace("_", " "))


def grade(item: dict, answers: dict | None) -> tuple[bool, list[dict]]:
    """Benchmark rule; a missing, Boolean, non-numeric or non-finite answer fails.

    An item with no answers fails (the benchmark would pass it vacuously).
    """
    if not isinstance(item, dict) or not isinstance(item.get("answers"), list):
        return False, []
    if answers is not None and not isinstance(answers, dict):
        return False, []
    detail = []
    for a in item["answers"]:
        if not isinstance(a, dict) or not isinstance(a.get("name"), str) or not a["name"].strip():
            return False, []
        given = (answers or {}).get(a["name"])
        ref = a.get("value")
        if isinstance(ref, str):
            ok = isinstance(given, str) and bool(ref.strip()) and _norm(given) == _norm(ref)
        else:
            r, tol = _number(ref), _number(a.get("tolerance_pct"))
            if r is None or tol is None or tol < 0:
                return False, []
            g = _number(given)
            # Compare decimal values exactly, including both tolerance limits.
            # Fixed-width products can overflow and incorrectly pass an answer.
            ok = False
            if g is not None:
                actual, expected, pct = (Fraction(str(x)) for x in (g, r, tol))
                ok = abs(actual - expected) * 100 <= abs(expected) * pct
        detail.append({"name": a["name"], "ref": ref, "given": given, "pass": ok})
    return bool(detail) and all(d["pass"] for d in detail), detail


def evaluate(items: list[dict]) -> dict:
    """Grade a list of benchmark records, recording malformed rows as misses.

    For each known method, coverage is the percentage of identified items
    with scripts. Accuracy is the percentage of scripted items that pass.
    A rate is None when its denominator is zero. Unknown methods and rows
    without a valid method or problem ID do not contribute to these rates.
    """
    if not isinstance(items, list):
        raise ValueError("items must be a list of benchmark records")
    by_method = {}
    misses = []
    for item in items:
        if not isinstance(item, dict):
            item = {}
        method, pid = item.get("method"), item.get("problem_id")
        keys = ("method", "problem_id")
        absent = [key for key in keys if key not in item]
        if absent or not all(isinstance(x, str) and x.strip() for x in (method, pid)):
            if "_invalid_json_line" in item:
                reason = f"invalid JSON on line {item['_invalid_json_line']}"
            else:
                reason = f"missing {', '.join(absent)}" if absent else "invalid method or problem_id"
            misses.append({"problem_id": pid, "method": method, "cause": f"malformed item: {reason}"})
            continue
        stats = by_method.setdefault(method, {"items": 0, "scripted": 0, "passed": 0})
        stats["items"] += 1
        family = item.get("family", FAMILIES.get(pid))
        if (pid not in CASES or not isinstance(family, str)
                or family != FAMILIES[pid] or FAMILY_METHODS[family] != method):
            if method not in COVERAGE:
                cause = f"unknown method: {method}"
            else:
                cause = "not scripted" if COVERAGE[method] else "missing tool"
            misses.append({"problem_id": pid, "method": method, "cause": cause})
            continue
        stats["scripted"] += 1
        try:
            result = CASES[pid]()
        except (ValueError, ZeroDivisionError) as error:
            ok, detail, cause = False, [], f"error: {error}"
        else:
            ok, detail = grade(item, result)
            lost = [d["name"] for d in detail if d["given"] is None]
            if not detail:
                rows = item.get("answers")
                empty = isinstance(rows, list) and not rows
                cause = "malformed item: no answers" if empty else "malformed item: invalid answers"
            elif lost:
                cause = f"missing quantity: {', '.join(lost)}"
            else:
                cause = CAUSES.get(pid, "unexplained miss")
        if ok:
            stats["passed"] += 1
        else:
            misses.append({"problem_id": pid, "method": method,
                           "cause": cause, "detail": detail})
    rates = {}
    for method in METHODS:
        counts = by_method.get(method, {})
        total = counts.get("items", 0)
        scripted = counts.get("scripted", 0)
        rates[method] = {
            "coverage_pct": 100 * scripted / total if total else None,
            "accuracy_pct": 100 * counts["passed"] / scripted if scripted else None,
        }
    return {"by_method": by_method, "rates_by_method": rates, "misses": misses}
