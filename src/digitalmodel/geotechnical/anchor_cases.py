"""Anchor method register and a solver-neutral case matrix (#7320).

``data/anchors/`` registers the anchor holding-capacity methods with their
source and locator. Drag embedment anchors use the existing
``drag_anchor_capacity`` (NAVFAC SP-2209-OCN, Section 7.5.2, Equation 7-2,
Table 7.5-1); its coefficients stay in ``anchors.DRAG_ANCHOR_POWER_LAW`` and the
register must list the same anchor models. Vertically loaded plate anchors use
``plate_anchors.plate_anchor_static_resistance`` (DNV-RP-E302 Sec. 3.2), or
``plate_anchors.plate_anchor_static_resistance_layered`` in two-layer clay
(Sec. 3.2.4, su,mean of Eqs. (3.7)-(3.8));
dynamically installed (torpedo) anchors are ``not established``.

The matrix expands anchor model x weight x soil into case specs, each carrying
its capacity (or the reason it has none), the handbook conditions and the
source locator.

``mooring_anchor_endpoint`` turns a case into a modular-generator mooring
``anchor`` endpoint (a fixed end in OrcaFlex; the capacity is not a model
input), and ``anchor_tension_check`` compares the anchor tension from a run
with the case's capacity.
"""

from __future__ import annotations

import json
import math
from itertools import product
from pathlib import Path
from typing import Any, Mapping, Sequence

import yaml
from jsonschema import Draft202012Validator
from jsonschema.exceptions import ValidationError

from digitalmodel.common import validate

from .anchors import (
    DRAG_ANCHOR_POWER_LAW,
    DRAG_ANCHOR_SOIL_GROUP,
    MAX_PLOTTED_DRAG_ANCHOR_WEIGHT_KN,
    MIN_DRAG_ANCHOR_WEIGHT_KN,
    drag_anchor_capacity,
)

DATA_DIR = Path(__file__).resolve().parents[3] / "data" / "anchors"
NOT_ESTABLISHED = "not established"


class AnchorCaseError(ValueError):
    """Invalid anchor dataset or case-matrix input."""


def load_anchor_methods(directory: str | Path = DATA_DIR) -> dict[str, dict[str, Any]]:
    """Validate the anchor method register and return its methods by id."""
    directory = Path(directory)
    try:
        schema = json.loads((directory / "schema.json").read_text(encoding="utf-8"))
        data = json.loads((directory / "data.json").read_text(encoding="utf-8"))
        sources = yaml.safe_load((directory / "sources.yml").read_text(encoding="utf-8"))
        Draft202012Validator(schema).validate(data)
    except ValidationError as exc:
        where = ".".join(str(p) for p in exc.absolute_path) or "document"
        raise AnchorCaseError(f"{where}: {exc.validator} validation failed") from None
    except (OSError, ValueError, yaml.YAMLError):
        raise AnchorCaseError("cannot read the anchor dataset files") from None
    known = set((sources or {}).get("sources", {}))
    methods: dict[str, dict[str, Any]] = {}
    for method in data["methods"]:
        mid = method["id"]
        if mid in methods:
            raise AnchorCaseError(f"duplicate method id {mid}")
        if method["source_id"] is not None and method["source_id"] not in known:
            raise AnchorCaseError(f"{mid}: source {method['source_id']} not in sources.yml")
        methods[mid] = {k: v for k, v in method.items() if k != "id"}
    drag = methods.get("drag_embedment")
    if drag is None or set(drag["anchor_models"]) != set(DRAG_ANCHOR_POWER_LAW):
        raise AnchorCaseError("drag_embedment anchor models differ from DRAG_ANCHOR_POWER_LAW")
    return methods


def _weight_label(weight_kn: float) -> str:
    return f"w{weight_kn:.1f}kn"


def anchor_case_matrix(
    anchor_types: Sequence[str],
    weights_kn: Sequence[float],
    soil_types: Sequence[str],
    methods: Mapping[str, Mapping[str, Any]] | None = None,
) -> list[dict[str, Any]]:
    """Expand drag anchor model x weight in air (kN) x soil into case specs.

    Order: anchor model, then weight, then soil. A pair the handbook gives no
    curve for is kept with ``holding_capacity_kn: not established``.

    Accepted inputs (anything else raises ``AnchorCaseError``):

    - ``anchor_types``: a non-empty list or tuple of strings, each a key of
      ``DRAG_ANCHOR_POWER_LAW``; a bare string is refused.
    - ``weights_kn``: a non-empty flat sequence or 1-d array of real numbers
      (Python or NumPy int or float), each finite and at least
      ``MIN_DRAG_ANCHOR_WEIGHT_KN`` (200 lb); checked by
      ``validate.finite_values``, so NaN, infinities, None, booleans, text,
      complex, time values, masked entries and ints too large for a float
      are refused.
    - ``soil_types``: a non-empty list or tuple of strings, each a key of
      ``DRAG_ANCHOR_SOIL_GROUP``.
    - ``methods``: None (load the register) or a mapping with a
      ``drag_embedment`` mapping.

    Every ``case_id`` must be unique. The id holds the weight to 0.1 kN, so
    a repeated entry, or two weights with the same one-decimal label (44.51
    and 44.54 kN are both ``w44.5kn``), is refused rather than giving two
    cases one id, which ``write_case_specs`` would write to one file.
    """
    if methods is None:
        methods = load_anchor_methods()
    if not isinstance(methods, Mapping) or not isinstance(methods.get("drag_embedment"), Mapping):
        raise AnchorCaseError("methods must be a mapping with a drag_embedment method")
    method = methods["drag_embedment"]
    for name, names, valid in (("anchor_types", anchor_types, DRAG_ANCHOR_POWER_LAW),
                               ("soil_types", soil_types, DRAG_ANCHOR_SOIL_GROUP)):
        if not isinstance(names, (list, tuple)) or not all(isinstance(n, str) for n in names):
            raise AnchorCaseError(f"{name} must be a list of names, got {names!r}")
        if not names:
            raise AnchorCaseError("anchor_types, weights_kn and soil_types must not be empty")
        for n in names:
            if n not in valid:
                what = "drag anchor model" if name == "anchor_types" else "soil type"
                raise AnchorCaseError(f"unknown {what} {n!r}; valid: {sorted(valid)}")
    if weights_kn is None or isinstance(weights_kn, (str, bytes)):
        raise AnchorCaseError("weights_kn must be a list of weights in kN")
    try:
        weights = validate.finite_values("weights_kn", weights_kn)
    except ValueError as exc:
        raise AnchorCaseError(f"weights_kn must be finite numbers in kN ({exc})") from None
    if weights.ndim != 1:
        raise AnchorCaseError("weights_kn must be a flat list of weights in kN")
    if weights.size == 0:
        raise AnchorCaseError("anchor_types, weights_kn and soil_types must not be empty")
    if (weights < MIN_DRAG_ANCHOR_WEIGHT_KN).any():
        raise AnchorCaseError(
            "each weight must be finite and at least 200 lb (0.89 kN), "
            "the lower limit of Equation 7-2"
        )
    weights_kn = [float(w) for w in weights]
    cases = []
    for anchor, weight, soil in product(anchor_types, weights_kn, soil_types):
        anchor, soil = str(anchor), str(soil)
        group = DRAG_ANCHOR_SOIL_GROUP[soil]
        if DRAG_ANCHOR_POWER_LAW[anchor][group] is None:
            result = {"holding_capacity_kn": NOT_ESTABLISHED, "status": "no published value",
                      "notes": [f"Table 7.5-1 gives no curve for {anchor} in the {group} group"]}
        else:
            r = drag_anchor_capacity(float(weight), soil, anchor)
            status = "extrapolated" if weight > MAX_PLOTTED_DRAG_ANCHOR_WEIGHT_KN else "computed"
            result = {"holding_capacity_kn": r.holding_capacity_kn,
                      "capacity_to_weight": r.efficiency, "status": status,
                      "notes": list(r.notes)}
        cases.append({
            "case_id": f"drag-{anchor}-{_weight_label(float(weight))}-{soil}",
            "geometry": {"anchor_class": method["anchor_class"], "anchor_model": anchor,
                         "weight_in_air_kn": float(weight)},
            "materials": {},
            "environment": {},
            "soil": {"soil_type": soil, "handbook_group": group},
            "load_case": {
                "line_angle_at_seabed": "parallel to the seafloor (handbook condition)",
                "installation": "anchor set and dragged to full capacity (handbook condition)",
            },
            "method": {"source_id": method["source_id"], "locator": method["locator"],
                       "implementation": method["implementation"],
                       "factor_of_safety": "none applied"},
            "result": result,
            "gaps": [method["gap"]] if method["gap"] else [],
        })
    seen: set[str] = set()
    for case in cases:
        if case["case_id"] in seen:
            raise AnchorCaseError(
                f"duplicate case_id {case['case_id']}: a repeated entry, or weights "
                "that are equal to 0.1 kN; give each case a distinct model, weight or soil")
        seen.add(case["case_id"])
    return cases


def write_case_specs(cases: Sequence[Mapping[str, Any]], directory: str | Path) -> list[Path]:
    """Write one ``<case_id>.yml`` per case and return the paths in order.

    Accepted input: a list or tuple of mappings, each with a non-empty string
    ``case_id`` that is a plain file name (no path separator, not ``.`` or
    ``..``), all ids distinct (compared case-insensitively, as some file
    systems do). Check all targets for existing names before writing the
    batch. Create each file exclusively to protect concurrent writes.
    """
    if not isinstance(cases, (list, tuple)):
        raise AnchorCaseError("cases must be a list of case specs")
    names: list[str] = []
    seen: set[str] = set()
    for case in cases:
        case_id = case.get("case_id") if isinstance(case, Mapping) else None
        if (not isinstance(case_id, str) or case_id in ("", ".", "..")
                or Path(case_id).name != case_id or "\\" in case_id):
            raise AnchorCaseError(f"each case needs a case_id that is a file name, got {case_id!r}")
        if case_id.casefold() in seen:
            raise AnchorCaseError(f"duplicate case_id {case_id}: one spec would overwrite another")
        seen.add(case_id.casefold())
        names.append(case_id)
    documents = [yaml.safe_dump(dict(case), sort_keys=False) for case in cases]
    directory = Path(directory)
    directory.mkdir(parents=True, exist_ok=True)
    paths = [directory / f"{name}.yml" for name in names]
    existing = {entry.name.casefold() for entry in directory.iterdir()}
    for path in paths:
        if path.name.casefold() in existing:
            raise AnchorCaseError(f"{path} already exists")
    for content, path in zip(documents, paths):
        with path.open("x", encoding="utf-8") as stream:
            stream.write(content)
    return paths


def _drag_case(case: Mapping[str, Any]) -> Mapping[str, Any]:
    geometry = case.get("geometry") if isinstance(case, Mapping) else None
    if (not isinstance(geometry, Mapping)
            or geometry.get("anchor_model") not in DRAG_ANCHOR_POWER_LAW
            or not isinstance(case.get("result"), Mapping)
            or not isinstance(case.get("method"), Mapping)):
        raise AnchorCaseError("case is not a drag anchor case from anchor_case_matrix")
    return case


def _finite_number(name: str, value: Any, low: float, high: float) -> float:
    if (isinstance(value, bool) or not isinstance(value, (int, float))
            or not math.isfinite(value) or not low <= value <= high):
        raise AnchorCaseError(f"{name} must be a finite number in [{low}, {high}]")
    return float(value)


def mooring_anchor_endpoint(case: Mapping[str, Any], *,
                            position_m: Sequence[float]) -> dict[str, Any]:
    """Modular-generator mooring ``anchor`` endpoint for a drag anchor case.

    OrcaFlex holds a mooring anchor as a fixed end (``Fixed``), so only the
    global position [x, y, z] in metres enters the model; the holding capacity
    stays in the case and is checked by ``anchor_tension_check`` on the anchor
    tension from the run. The endpoint is validated by the generator schema
    (``MooringEndpoint``); its level against the water surface and seabed is
    checked by ``ProjectInputSpec``, which knows both.
    """
    from digitalmodel.solvers.orcaflex.modular_generator.schema.mooring import MooringEndpoint

    _drag_case(case)
    if (isinstance(position_m, (str, bytes)) or not isinstance(position_m, Sequence)
            or len(position_m) != 3):
        raise AnchorCaseError("position_m must be [x, y, z] in metres")
    position = [_finite_number("position_m", v, -math.inf, math.inf) for v in position_m]
    return MooringEndpoint(type="anchor", position=position).model_dump()


def anchor_tension_check(case: Mapping[str, Any], *, anchor_tension_kn: float,
                         uplift_angle_deg: float = 0.0) -> dict[str, Any]:
    """Anchor tension from a run against the case's handbook holding capacity.

    Utilisation is tension / capacity with no factor of safety. The capacity
    of Equation 7-2 holds for a line parallel to the seafloor; a non-zero
    ``uplift_angle_deg`` at the anchor, or a capacity the handbook does not
    give, leaves the utilisation ``not established``.
    """
    _drag_case(case)
    tension = _finite_number("anchor_tension_kn", anchor_tension_kn, 0.0, math.inf)
    uplift = _finite_number("uplift_angle_deg", uplift_angle_deg, 0.0, 90.0)
    result, method = case["result"], case["method"]
    capacity = result["holding_capacity_kn"]
    check = {
        "case_id": case.get("case_id"),
        "anchor_tension_kn": tension,
        "holding_capacity_kn": capacity,
        "utilisation": NOT_ESTABLISHED,
        "status": result["status"],
        "condition": case["load_case"]["line_angle_at_seabed"],
        "source_id": method["source_id"],
        "locator": method["locator"],
        "factor_of_safety": method["factor_of_safety"],
        "notes": list(result.get("notes", [])),
    }
    if capacity == NOT_ESTABLISHED:
        return check
    geometry = case["geometry"]
    expected = drag_anchor_capacity(geometry["weight_in_air_kn"], case["soil"]["soil_type"],
                                    geometry["anchor_model"]).holding_capacity_kn
    capacity = _finite_number("holding_capacity_kn", capacity, 0, math.inf)
    if not math.isclose(capacity, expected, rel_tol=1e-12):
        raise AnchorCaseError("holding_capacity_kn does not match anchor geometry and soil")
    if uplift > 0:
        check["status"] = "outside handbook condition"
        check["notes"].append(
            f"uplift angle {uplift:g} deg at the anchor: Equation 7-2 holds for a line "
            "parallel to the seafloor; capacity under uplift is not established")
        return check
    check["utilisation"] = tension / capacity
    return check
