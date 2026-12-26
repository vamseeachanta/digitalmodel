"""Grade our geotechnical functions on GeoTechBench-format items (#5911, internal).

GeoTechBench (github.com/Sompote/geotechbenchr) grades geotechnical design
answers: a number passes when |given - ref| <= |ref| * tolerance_pct / 100, and
an item counts only if every quantity passes. Its items may be used for
evaluation but not redistributed, so none are stored here: pass the path of a
local ``items.jsonl``. ``CASES`` holds scripted calls to our functions for the
FHWA NHI-06-089 worked examples (US government, public domain), with inputs
taken from those examples. Every other item is reported with its cause.
"""
from __future__ import annotations

import json
import math
import numbers
import re
from pathlib import Path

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
    "seepage": None,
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


def _clay_shaft_kn(top_ft, thickness_ft, su_psf, sigma_top_psf, gamma_pcf, slices=200):
    perimeter_m = 4 * FT_M
    dz = thickness_ft / slices
    total = 0.0
    for i in range(slices):
        sigma = sigma_top_psf + gamma_pcf * (i + 0.5) * dz
        f = skin_friction_clay(su_psf * PSF_KPA, sigma * PSF_KPA).unit_friction_kpa
        total += f * perimeter_m * dz * FT_M
    return total


def _required_d2_ft() -> float:
    # FHWA NHI-06-089 Ex. 9-3: 40 tons x SF 2 by shaft friction only, 1 ft square pile.
    target = 80 * TON_KN
    upper = _clay_shaft_kn(0, 10, 500, 0, 120)
    lo, hi = 0.0, 500.0
    for _ in range(60):
        mid = 0.5 * (lo + hi)
        if upper + _clay_shaft_kn(10, mid, 1100, 1200, 130) < target:
            lo = mid
        else:
            hi = mid
    return 0.5 * (lo + hi)


CASES = {
    "GT-001": lambda: _strip_footing(125.0),
    "GT-002": lambda: _strip_footing(125.0 - 62.4),
    "GT-016": lambda: {"d_2_ft": _required_d2_ft()},
    "GT-017": lambda: {"total_length_ft": 10.0 + _required_d2_ft()},
}
# Cause of a known miss, from the scripted run; reviewed by hand.
CAUSES = {
    "GT-001": "wrong formula: Hansen factors and depth factors; given Nc, Nq, Ngamma cannot be passed",
    "GT-002": "wrong formula as GT-001, and missing input: one unit weight for overburden and base",
    "GT-016": "wrong default: API alpha fixed; adhesion = cohesion (alpha = 1) cannot be set",
    "GT-017": "wrong default: API alpha fixed; adhesion = cohesion (alpha = 1) cannot be set",
}


def load_items(path: str | Path) -> list[dict]:
    lines = Path(path).read_text(encoding="utf-8").splitlines()
    return [json.loads(line) for line in lines if line.strip()]


def _number(value):
    if isinstance(value, bool) or not isinstance(value, numbers.Real):
        return None
    value = float(value)
    return value if math.isfinite(value) else None


def _norm(text) -> str:
    return re.sub(r"\s+", " ", str(text).strip().lower().replace("_", " "))


def grade(item: dict, answers: dict | None) -> tuple[bool, list[dict]]:
    """Benchmark rule; a missing, Boolean, non-numeric or non-finite answer fails."""
    detail = []
    for a in item["answers"]:
        given = (answers or {}).get(a["name"])
        ref = a["value"]
        if isinstance(ref, str):
            ok = given is not None and _norm(given) == _norm(ref)
        else:
            g = _number(given)
            ok = g is not None and abs(g - ref) <= abs(ref) * a["tolerance_pct"] / 100.0
        detail.append({"name": a["name"], "ref": ref, "given": given, "pass": ok})
    return all(d["pass"] for d in detail), detail


def evaluate(items: list[dict]) -> dict:
    """Accuracy per method over scripted items, and every miss with its cause."""
    by_method = {}
    misses = []
    for item in items:
        stats = by_method.setdefault(item["method"], {"items": 0, "scripted": 0, "passed": 0})
        stats["items"] += 1
        pid = item["problem_id"]
        if pid not in CASES:
            tool = COVERAGE.get(item["method"])
            cause = "not scripted" if tool else "missing tool"
            misses.append({"problem_id": pid, "method": item["method"], "cause": cause})
            continue
        stats["scripted"] += 1
        try:
            ok, detail = grade(item, CASES[pid]())
        except (ValueError, ZeroDivisionError) as error:
            ok, detail = False, []
            cause = f"error: {error}"
        else:
            cause = CAUSES.get(pid, "unexplained miss")
        if ok:
            stats["passed"] += 1
        else:
            misses.append({"problem_id": pid, "method": item["method"],
                           "cause": cause, "detail": detail})
    return {"by_method": by_method, "misses": misses}
