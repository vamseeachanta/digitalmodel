"""Design-for-manufacture feature check (screening), issue #8063 item 2.

``cad_feature_feasibility_check(features, process)`` compares each feature with
the Protolabs guidelines and the cited public text-to-cad rules. The latter
screen hole clearance from a bend and cutter fit at an internal pocket corner.
Shop applicability is assumed. Tool access, material behaviour, draft by depth
and process qualification are not established.

Errors come only from the sheet flange length, notch and tab width and
length, and the two clearance checks. Every other rule is a warning, which
does not stop a feasible verdict. This includes the moulding draft minima in
``DRAFT_MIN_DEG``, so a draft below its texture minimum stays advisory.
Equality meets a minimum. The clearance checks compare the supplied mm
directly, without a CAD modelling tolerance.
"""

from __future__ import annotations

import math
from typing import Any, Mapping, Sequence

from digitalmodel.common.validate import in_range, non_negative, positive

__all__ = ["SCREENING_NOTICE", "PROCESSES", "SOURCES", "cad_feature_feasibility_check"]

SCREENING_NOTICE = "Screening result. Verify with a qualified engineer before use."
_CAD_RULES = (
    "https://github.com/earthtojake/text-to-cad/blob/"
    "505e299a1bfe506a31c20a655f677c1bed951533/packages/cad/src/cad/_internal/dfm/"
)
SOURCES = {
    "hole_to_bend_min": "text-to-cad, sheet 2026-11-10, sheet.hole_to_bend "
    f"(formed part, tangent), {_CAD_RULES}sheet.py#L283-L286",
    "pocket_corner_radius_min": "text-to-cad, cnc 2026-11-19, cnc.internal_corner_radius "
    f"and cnc.internal_corner_sharp (vertical), {_CAD_RULES}cnc.py#L230-L235 "
    f"and {_CAD_RULES}cnc.py#L198-L206",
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
FEATURE_FIELDS = {
    "sheet_metal": {
        "hole": ("diameter", "thickness", "edge_distance", "bend_tangent_distance"),
        "flange": ("length", "thickness"),
        "notch": ("width", "length", "thickness"),
        "tab": ("width", "length", "thickness"),
    },
    "injection_moulding": {
        "wall": ("thickness", "material"),
        "draft": ("angle_deg", "texture"),
        "rib": ("thickness", "wall_thickness"),
        "boss": ("thickness", "wall_thickness"),
    },
    "machining": {
        "hole": ("diameter", "depth"),
        "wall": ("thickness",),
        "pocket": ("depth", "corner_radius", "tool_diameter"),
    },
}
PROCESSES = tuple(FEATURE_FIELDS)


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


def _clearance(out: list, i: int, rule: str, value: float, limit: float) -> None:
    # A touching hole or a sharp corner has zero clearance and fails the screen.
    # Reject a derived minimum that overflowed or underflowed to zero.
    positive(f"feature {i} {rule} limit", limit)
    if value < limit:
        out.append({"feature": i, "rule": rule, "value": value, "limit": limit,
                    "margin_mm": value - limit, "severity": "error", "source": SOURCES[rule]})


def _sheet_metal(i: int, f: Mapping[str, Any], typ: str, out: list) -> None:
    t = _length(f, "thickness", i)
    if typ == "hole":
        _check(out, i, "hole_diameter_min", _length(f, "diameter", i), t, "min",
               "warning", "sheet_metal")
        if "edge_distance" in f:
            thin = t < 0.914 or math.isclose(t, 0.914, rel_tol=1e-9)
            _check(out, i, "hole_edge_distance_min", _length(f, "edge_distance", i),
                   1.574 if thin else 3.175, "min", "warning", "sheet_metal")
        if "bend_tangent_distance" in f:
            gap = non_negative(f"feature {i} bend_tangent_distance", f["bend_tangent_distance"])
            _clearance(out, i, "hole_to_bend_min", gap, 2.0 * t)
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
               "warning", "draft")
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
        if "corner_radius" in f or "tool_diameter" in f:
            diameter = _length(f, "tool_diameter", i)
            if "corner_radius" not in f:
                raise ValueError(f"feature {i} (pocket) needs 'corner_radius'")
            radius = non_negative(f"feature {i} corner_radius", f["corner_radius"])
            tool_radius = diameter / 2.0
            if 2.0 * tool_radius != diameter:
                raise ValueError(f"feature {i} tool_diameter too small to halve exactly")
            _clearance(out, i, "pocket_corner_radius_min", radius, tool_radius)


def cad_feature_feasibility_check(
    features: Sequence[Mapping[str, Any]], process: str
) -> dict[str, Any]:
    """Screen the supplied dimensions for one process.

    A nonempty screen is feasible only if every feature was checked and
    no error was found. Warnings remain advisory. Only supplied optional
    dimensions are assessed. For Protolabs limits the relative tolerance
    is 1e-9. For the two clearance rules a negative margin in mm fails.

    Feature types and fields (mm, degrees). ``sheet_metal``: hole (diameter,
    thickness, optional edge_distance and bend_tangent_distance), flange
    (length, thickness), notch and tab (width, length, thickness).
    ``injection_moulding``: wall (thickness, material), draft (angle_deg
    in [0, 90], texture none|light|heavy|shutoff),
    rib and boss (thickness, wall_thickness). ``machining``: hole (diameter,
    depth), wall (thickness), pocket (depth, optional corner_radius and
    tool_diameter together).

    For a formed sheet, bend_tangent_distance runs from the nearest hole
    edge to the start of the bend radius. For a milled pocket, supply the
    smallest internal vertical corner_radius and the diameter of the
    smallest available end mill that reaches it. Only bend_tangent_distance
    and corner_radius may be zero. All other lengths must be positive.
    Dimensions must be finite real scalars.
    """
    if not isinstance(process, str) or process.strip().lower() not in PROCESSES:
        raise ValueError(f"process must be one of {PROCESSES}, got {process!r}")
    process = process.strip().lower()
    if isinstance(features, (str, bytes)) or not isinstance(features, Sequence):
        raise TypeError("features must be a sequence of mappings")
    if not features:
        raise ValueError("features must contain at least one feature")
    fields = FEATURE_FIELDS[process]
    out: list[dict[str, Any]] = []
    skipped: list[str] = []
    for i, feat in enumerate(features):
        if not isinstance(feat, Mapping):
            raise TypeError(f"feature {i} must be a mapping")
        typ = _text(feat, "type", i, "")
        if typ not in fields:
            raise ValueError(f"feature {i} type must be one of {tuple(fields)}")
        for key in feat:
            if key != "type" and key not in fields[typ]:
                raise ValueError(f"feature {i} ({typ}) has unknown field {key!r}")
        if process == "sheet_metal":
            _sheet_metal(i, feat, typ, out)
        elif process == "injection_moulding":
            _moulding(i, feat, typ, out, skipped)
        else:
            _machining(i, feat, typ, out)
    return {
        "process": process,
        "feasible": not skipped and not any(v["severity"] == "error" for v in out),
        "violations": out,
        "not_checked": skipped,
        "screening_notice": SCREENING_NOTICE,
        "review": {},
    }
