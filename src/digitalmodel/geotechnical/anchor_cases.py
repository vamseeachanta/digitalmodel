"""Anchor method register and a solver-neutral case matrix (#7320).

``data/anchors/`` registers the anchor holding-capacity methods with their
source and locator. Drag embedment anchors use the existing
``drag_anchor_capacity`` (NAVFAC SP-2209-OCN, Section 7.5.2, Equation 7-2,
Table 7.5-1); its coefficients stay in ``anchors.DRAG_ANCHOR_POWER_LAW`` and the
register must list the same anchor models. Vertically loaded plate anchors and
dynamically installed (torpedo) anchors are ``not established``.

The matrix expands anchor model x weight x soil into case specs, each carrying
its capacity (or the reason it has none), the handbook conditions and the
source locator.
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
    """
    methods = methods or load_anchor_methods()
    method = methods["drag_embedment"]
    if not anchor_types or not weights_kn or not soil_types:
        raise AnchorCaseError("anchor_types, weights_kn and soil_types must not be empty")
    for anchor in anchor_types:
        if anchor not in DRAG_ANCHOR_POWER_LAW:
            raise AnchorCaseError(f"unknown drag anchor model {anchor!r}")
    for soil in soil_types:
        if soil not in DRAG_ANCHOR_SOIL_GROUP:
            raise AnchorCaseError(f"unknown soil type {soil!r}; valid: {sorted(DRAG_ANCHOR_SOIL_GROUP)}")
    for weight in weights_kn:
        if (isinstance(weight, bool) or not isinstance(weight, (int, float))
                or not math.isfinite(weight) or weight < MIN_DRAG_ANCHOR_WEIGHT_KN):
            raise AnchorCaseError(
                "each weight must be finite and at least 200 lb (0.89 kN), "
                "the lower limit of Equation 7-2"
            )
    cases = []
    for anchor, weight, soil in product(anchor_types, weights_kn, soil_types):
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
    return cases


def write_case_specs(cases: Sequence[Mapping[str, Any]], directory: str | Path) -> list[Path]:
    """Write one ``<case_id>.yml`` per case and return the paths in order."""
    directory = Path(directory)
    directory.mkdir(parents=True, exist_ok=True)
    paths = []
    for case in cases:
        path = directory / f"{case['case_id']}.yml"
        path.write_text(yaml.safe_dump(dict(case), sort_keys=False), encoding="utf-8")
        paths.append(path)
    return paths
