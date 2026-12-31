"""Mesh quality gate: YAML thresholds in, YAML PASS/FAIL verdict out (#6965).

Child of the approved #153 plan ("mesh quality gate (YAML verdict)").

Thresholds file: exactly the keys ``min_jacobian``, ``max_aspect_ratio`` and
``max_skewness``, each a mapping ``{value: <finite number>, source: <text>}``.
A missing or unknown key, a missing source or a non-finite value is refused.

Metrics are those of :class:`MeshQualityAnalyzer` (mean-ratio Jacobian,
longest edge over minimum altitude, 1 - smallest/largest face area). The
analyzer takes the absolute volume, so the gate checks orientation itself:
an element whose signed volume ``(p1-p0) . ((p2-p0) x (p3-p0)) / 6`` is not
positive is counted as inverted. Empty meshes, inverted elements and
non-finite metrics give FAIL with a reason, never PASS.

Accepted input domain of :func:`evaluate_mesh` (checked with
:mod:`digitalmodel.common.validate`; anything else raises ValueError):

- ``nodes``: an N x 3 array of finite real coordinates
  (``validate.finite_values``). Every node is checked, whether an element
  uses it or not, because a solver reads the whole node table.
- ``elements``: an M x 4 array of integer node indices, each in [0, N)
  (``validate.non_negative_values``, an integer dtype and an upper bound).
  A negative index is refused, not read from the end of the node table.
- ``thresholds``: exactly the three keys, each ``{value, source}`` with a
  finite real value (``validate.finite``) and non-empty text as source.

Booleans, NumPy booleans, masked entries, NaN, None, time values, complex
values and text are refused in every input. An empty node or element table
gives FAIL "empty mesh", not an error.
"""

from __future__ import annotations

from pathlib import Path

import numpy as np
import yaml

from digitalmodel.common import validate

from .quality_analyzer import MeshQualityAnalyzer

# key -> (per-element metric helper, sense): "min" fails below, "max" above.
_METRICS = {
    "min_jacobian": ("_tetrahedron_jacobian", "min"),
    "max_aspect_ratio": ("_tetrahedron_aspect_ratio", "max"),
    "max_skewness": ("_tetrahedron_skewness", "max"),
}


def _checked_thresholds(data) -> dict[str, dict]:
    """Return the thresholds mapping with each value a finite float."""
    if not isinstance(data, dict):
        raise ValueError("thresholds must be a mapping")
    missing = sorted(set(_METRICS) - set(data))
    unknown = sorted(set(data) - set(_METRICS), key=str)
    if missing or unknown:
        raise ValueError(f"thresholds keys: missing {missing}, unknown {unknown}")
    out = {}
    for key in _METRICS:
        entry = data[key]
        if not isinstance(entry, dict) or set(entry) != {"value", "source"}:
            raise ValueError(f"{key} must have exactly 'value' and 'source'")
        source = entry["source"]
        try:
            value = validate.finite(f"{key}.value", entry["value"])
        except TypeError as exc:
            raise ValueError(f"{key}.value must be a finite number") from exc
        if not isinstance(source, str) or not source.strip():
            raise ValueError(f"{key}.source must be non-empty text")
        out[key] = {"value": value, "source": source.strip()}
    return out


def load_thresholds(path: str | Path) -> dict[str, dict]:
    """Read and validate a thresholds YAML file."""
    data = yaml.safe_load(Path(path).read_text(encoding="utf-8"))
    if not isinstance(data, dict):
        raise ValueError("thresholds file must be a mapping")
    return _checked_thresholds(data)


def _signed_volume(pts: np.ndarray) -> float:
    e1, e2, e3 = pts[1] - pts[0], pts[2] - pts[0], pts[3] - pts[0]
    return float(np.dot(e1, np.cross(e2, e3))) / 6.0


def evaluate_mesh(nodes, elements, thresholds: dict[str, dict]) -> dict:
    """Evaluate a linear tetrahedral mesh (0-based M x 4 connectivity).

    See the module docstring for the accepted input domain.
    """
    thresholds = _checked_thresholds(thresholds)
    nodes = validate.finite_values("nodes", nodes)
    index_values = validate.non_negative_values("elements", elements)
    if index_values.ndim == 0:
        raise ValueError("elements must be an M x 4 array of linear tetrahedra")
    reasons: list[str] = []
    metrics = {
        key: {"threshold": thresholds[key]["value"], "source": thresholds[key]["source"],
              "worst": None, "n_failing": 0}
        for key in _METRICS
    }
    n_elements = int(len(index_values))
    if n_elements == 0 or nodes.size == 0:
        reasons.append("empty mesh: no nodes or no elements")
    else:
        if index_values.ndim != 2 or index_values.shape[1] != 4:
            raise ValueError("elements must be an M x 4 array of linear tetrahedra")
        if nodes.ndim != 2 or nodes.shape[1] != 3:
            raise ValueError("nodes must be an N x 3 array of coordinates")
        elements = np.asarray(elements)
        if elements.dtype.kind not in "iu":
            raise ValueError(f"elements must be integer node indices, got {elements.dtype}")
        if elements.max() >= len(nodes):
            raise ValueError(
                f"elements: node index {elements.max()} is out of range for {len(nodes)} nodes"
            )
        analyzer = MeshQualityAnalyzer()
        n_inverted = n_nonfinite = 0
        for key, (helper, sense) in _METRICS.items():
            limit = thresholds[key]["value"]
            values = np.array([getattr(analyzer, helper)(nodes[e]) for e in elements])
            finite = np.isfinite(values)
            n_nonfinite = max(n_nonfinite, int((~finite).sum()))
            ok = values >= limit if sense == "min" else values <= limit
            metrics[key]["n_failing"] = int((~(ok & finite)).sum())
            if finite.any():
                worst = values[finite].min() if sense == "min" else values[finite].max()
                metrics[key]["worst"] = float(worst)
            if metrics[key]["n_failing"]:
                reasons.append(f"{key}: {metrics[key]['n_failing']} element(s) outside {limit}")
        coords_ok = np.isfinite(nodes[elements]).all(axis=(1, 2))
        n_nonfinite = max(n_nonfinite, int((~coords_ok).sum()))
        n_inverted = sum(
            1 for e, ok in zip(elements, coords_ok) if ok and _signed_volume(nodes[e]) <= 0.0
        )
        if n_nonfinite:
            reasons.append(f"non-finite metrics or coordinates in {n_nonfinite} element(s)")
        if n_inverted:
            reasons.append(f"inverted: {n_inverted} element(s) with non-positive signed volume")
    return {
        "verdict": "FAIL" if reasons else "PASS",
        "n_elements": n_elements,
        "reasons": reasons,
        "metrics": metrics,
    }


def write_verdict(verdict: dict, path: str | Path) -> Path:
    """Write the verdict as YAML; output is deterministic for the same input."""
    path = Path(path)
    path.write_text(yaml.safe_dump(verdict, sort_keys=False, allow_unicode=True), encoding="utf-8")
    return path


def run_gate(nodes, elements, thresholds_path: str | Path, verdict_path: str | Path) -> dict:
    """Load thresholds, evaluate the mesh and write the verdict file."""
    verdict = evaluate_mesh(nodes, elements, load_thresholds(thresholds_path))
    write_verdict(verdict, verdict_path)
    return verdict
