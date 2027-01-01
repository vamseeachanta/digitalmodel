"""Design-for-manufacture feature check (screening), issue #8063 item 2.

``cad_feature_feasibility_check(features, process)`` compares each feature with
the published Protolabs design guidelines for that process and returns each
breach with its rule, limit, severity and source. Lengths are in mm, angles in
degrees. A value on a limit counts as meeting it (``math.isclose``, rel_tol 1e-9).

Severity: ``error`` where the source says "must", ``warning`` where it says
"should", "advised" or names a practical limit. Not established here: the
draft-by-depth table, hole-to-bend distance, corner radii, and rules of other
fabricators; a feature type outside the rules below is refused.
"""

from __future__ import annotations

import math
from typing import Any, Mapping, Sequence

from digitalmodel.common.validate import in_range, positive

__all__ = ["SCREENING_NOTICE", "PROCESSES", "SOURCES", "cad_feature_feasibility_check"]

SCREENING_NOTICE = "Screening result. Verify with a qualified engineer before use."
SOURCES = {
    "sheet_metal": "Protolabs, Sheet Metal Fabrication Design Guidelines, "
    "https://www.protolabs.com/services/sheet-metal-fabrication/design-guidelines/",
    "draft": "Protolabs, Draft Angle Guidelines for Injection Molding, "
    "https://www.protolabs.com/resources/design-tips/improving-part-moldability-with-draft/",
    "wall": "Protolabs, Injection Molding Wall Thickness Guidelines, https://www.protolabs.com/"
    "resources/design-tips/improving-part-design-with-uniform-wall-thickness/",
    "machining": "Protolabs, 6 Ways to Optimize Part Design for CNC Machining, https://www."
    "protolabs.com/resources/design-tips/6-ways-to-optimize-part-design-for-cnc-machining/",
}
# Plastic wall thickness chart, inches (Protolabs); compared in mm.
WALL_RANGE_IN = {
    "abs": (0.045, 0.140), "acetal": (0.030, 0.120), "acrylic": (0.025, 0.500),
    "liquid crystal polymer": (0.030, 0.120), "long-fiber reinforced": (0.075, 1.000),
    "nylon": (0.030, 0.115), "polycarbonate": (0.040, 0.150), "polyester": (0.025, 0.125),
    "polyethylene": (0.030, 0.200), "polyphenylene sulfide": (0.020, 0.180),
    "polypropylene": (0.025, 0.150), "polystyrene": (0.035, 0.150),
    "polyurethane": (0.080, 0.750),
}
DRAFT_MIN_DEG = {"none": 0.5, "light": 3.0, "heavy": 5.0, "shutoff": 3.0}
FEATURE_TYPES = {
    "sheet_metal": ("hole", "flange", "notch", "tab"),
    "injection_moulding": ("wall", "draft", "rib", "boss"),
    "machining": ("hole", "wall", "pocket"),
}
PROCESSES = tuple(FEATURE_TYPES)


def _length(feat: Mapping[str, Any], key: str, i: int) -> float:
    if key not in feat:
        raise ValueError(f"feature {i} ({feat.get('type')}) needs {key!r}")
    return positive(f"feature {i} {key}", feat[key])


def _text(feat: Mapping[str, Any], key: str, i: int, default: str) -> str:
    value = feat.get(key, default)
    if not isinstance(value, str):
        raise TypeError(f"feature {i} {key} must be text, got {value!r}")
    return value.strip().lower()


def _check(out: list, i: int, rule: str, value: float, limit: float, kind: str,
           severity: str, source: str) -> None:
    on_limit = math.isclose(value, limit, rel_tol=1e-9)
    breach = value < limit if kind == "min" else value > limit
    if breach and not on_limit:
        out.append({"feature": i, "rule": rule, "value": value, "limit": limit,
                    "severity": severity, "source": SOURCES[source]})


def _sheet_metal(i: int, f: Mapping[str, Any], typ: str, out: list) -> None:
    t = _length(f, "thickness", i)
    if typ == "hole":
        _check(out, i, "hole_diameter_min", _length(f, "diameter", i), t, "min",
               "warning", "sheet_metal")
        if "edge_distance" in f:
            thin = t < 0.914 or math.isclose(t, 0.914, rel_tol=1e-9)
            _check(out, i, "hole_edge_distance_min", _length(f, "edge_distance", i),
                   1.574 if thin else 3.175, "min", "warning", "sheet_metal")
    elif typ == "flange":
        _check(out, i, "flange_length_min", _length(f, "length", i), 4.0 * t, "min",
               "error", "sheet_metal")
    else:  # notch or tab
        width = _length(f, "width", i)
        floor = max(t, 1.016) if typ == "notch" else max(2.0 * t, 3.200)
        _check(out, i, f"{typ}_width_min", width, floor, "min", "error", "sheet_metal")
        _check(out, i, f"{typ}_length_max", _length(f, "length", i), 5.0 * width, "max",
               "error", "sheet_metal")


def _moulding(i: int, f: Mapping[str, Any], typ: str, out: list, skipped: list) -> None:
    if typ == "wall":
        t = _length(f, "thickness", i)
        material = _text(f, "material", i, "")
        if material not in WALL_RANGE_IN:
            skipped.append(f"feature {i}: no wall range held for {f.get('material')!r}")
            return
        lo, hi = (25.4 * x for x in WALL_RANGE_IN[material])
        _check(out, i, "wall_thickness_min", t, lo, "min", "warning", "wall")
        _check(out, i, "wall_thickness_max", t, hi, "max", "warning", "wall")
    elif typ == "draft":
        angle = in_range(f"feature {i} angle_deg", f.get("angle_deg"), 0.0, 90.0)
        texture = _text(f, "texture", i, "none")
        if texture not in DRAFT_MIN_DEG:
            raise ValueError(f"feature {i} texture must be one of {tuple(DRAFT_MIN_DEG)}")
        _check(out, i, "draft_angle_min", angle, DRAFT_MIN_DEG[texture], "min",
               "error" if texture in ("light", "heavy") else "warning", "draft")
    else:  # rib or boss
        ratio = _length(f, "thickness", i) / _length(f, "wall_thickness", i)
        _check(out, i, f"{typ}_ratio_max", ratio, 0.6, "max", "warning", "wall")


def _machining(i: int, f: Mapping[str, Any], typ: str, out: list) -> None:
    if typ == "hole":
        ratio = _length(f, "depth", i) / _length(f, "diameter", i)
        _check(out, i, "hole_depth_ratio_max", ratio, 6.0, "max", "warning", "machining")
    elif typ == "wall":
        _check(out, i, "feature_thickness_min", _length(f, "thickness", i), 0.5, "min",
               "warning", "machining")
    else:  # pocket
        _check(out, i, "feature_depth_max", _length(f, "depth", i), 51.0, "max",
               "warning", "machining")


def cad_feature_feasibility_check(
    features: Sequence[Mapping[str, Any]], process: str
) -> dict[str, Any]:
    """Check features against the Protolabs guideline limits for one process.

    Feature types and fields (mm, degrees). ``sheet_metal``: hole (diameter,
    thickness, optional edge_distance), flange (length, thickness), notch and
    tab (width, length, thickness). ``injection_moulding``: wall (thickness,
    material), draft (angle_deg in [0, 90], texture none|light|heavy|shutoff),
    rib and boss (thickness, wall_thickness). ``machining``: hole (diameter,
    depth), wall (thickness), pocket (depth). Lengths must be finite and
    positive real scalars; booleans, NaN, None, complex, dates and text are refused.
    """
    if not isinstance(process, str) or process.strip().lower() not in PROCESSES:
        raise ValueError(f"process must be one of {PROCESSES}, got {process!r}")
    process = process.strip().lower()
    if isinstance(features, (str, bytes)) or not isinstance(features, Sequence):
        raise TypeError("features must be a sequence of mappings")
    out: list[dict[str, Any]] = []
    skipped: list[str] = []
    for i, feat in enumerate(features):
        if not isinstance(feat, Mapping):
            raise TypeError(f"feature {i} must be a mapping")
        typ = _text(feat, "type", i, "")
        if typ not in FEATURE_TYPES[process]:
            raise ValueError(f"feature {i} type must be one of {FEATURE_TYPES[process]}")
        if process == "sheet_metal":
            _sheet_metal(i, feat, typ, out)
        elif process == "injection_moulding":
            _moulding(i, feat, typ, out, skipped)
        else:
            _machining(i, feat, typ, out)
    return {
        "process": process,
        "feasible": not any(v["severity"] == "error" for v in out),
        "violations": out,
        "not_checked": skipped,
        "screening_notice": SCREENING_NOTICE,
        "review": {},
    }
