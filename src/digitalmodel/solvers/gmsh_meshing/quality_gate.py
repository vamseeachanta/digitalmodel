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
"""

from __future__ import annotations

import math
from numbers import Real
from pathlib import Path

import numpy as np
import yaml

from .quality_analyzer import MeshQualityAnalyzer

# key -> (per-element metric helper, sense): "min" fails below, "max" above.
_METRICS = {
    "min_jacobian": ("_tetrahedron_jacobian", "min"),
    "max_aspect_ratio": ("_tetrahedron_aspect_ratio", "max"),
    "max_skewness": ("_tetrahedron_skewness", "max"),
}


def load_thresholds(path: str | Path) -> dict[str, dict]:
    """Read and validate a thresholds YAML file."""
    data = yaml.safe_load(Path(path).read_text(encoding="utf-8"))
    if not isinstance(data, dict):
        raise ValueError("thresholds file must be a mapping")
    missing = sorted(set(_METRICS) - set(data))
    unknown = sorted(set(data) - set(_METRICS))
    if missing or unknown:
        raise ValueError(f"thresholds keys: missing {missing}, unknown {unknown}")
    out = {}
    for key in _METRICS:
        entry = data[key]
        if not isinstance(entry, dict) or set(entry) != {"value", "source"}:
            raise ValueError(f"{key} must have exactly 'value' and 'source'")
        value, source = entry["value"], entry["source"]
        if isinstance(value, bool) or not isinstance(value, Real) or not math.isfinite(value):
            raise ValueError(f"{key}.value must be a finite number")
        if not isinstance(source, str) or not source.strip():
            raise ValueError(f"{key}.source must be non-empty text")
        out[key] = {"value": float(value), "source": source.strip()}
    return out


def _signed_volume(pts: np.ndarray) -> float:
    e1, e2, e3 = pts[1] - pts[0], pts[2] - pts[0], pts[3] - pts[0]
    return float(np.dot(e1, np.cross(e2, e3))) / 6.0


def evaluate_mesh(nodes, elements, thresholds: dict[str, dict]) -> dict:
    """Evaluate a linear tetrahedral mesh (0-based M x 4 connectivity)."""
    nodes = np.asarray(nodes, dtype=float)
    elements = np.asarray(elements)
    reasons: list[str] = []
    metrics = {
        key: {"threshold": thresholds[key]["value"], "source": thresholds[key]["source"],
              "worst": None, "n_failing": 0}
        for key in _METRICS
    }
    n_elements = int(len(elements))
    if n_elements == 0 or nodes.size == 0:
        reasons.append("empty mesh: no nodes or no elements")
    elif elements.ndim != 2 or elements.shape[1] != 4:
        raise ValueError("elements must be an M x 4 array of linear tetrahedra")
    else:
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
