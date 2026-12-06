"""Offline scoring of recorded cylinder arrays against the case 2.1 reference.

The reference is the OrcaWave (.owd) solve of the WAMIT validation geometry, not
an independent WAMIT result. The criteria are the native cylinder test's
screening tolerances, not a compliance basis. No solver is imported or run.
"""
from __future__ import annotations

import hashlib
from pathlib import Path

import numpy as np
import yaml

CRITERIA_VERSION = "capytaine-cylinder-2.1-screening-v1"
REFERENCE_KEY = "OrcaWave (.owd)"
DOF_ORDER = ("Surge", "Sway", "Heave", "Roll", "Pitch", "Yaw")
CASE_KEYS = ("radius_m", "draft_m", "rho_kg_m3", "water_depth_m", "origin_m")
# (name, matrix, diagonal index, metric, threshold); operators are strict.
CRITERIA = (("A11 correlation", "added_mass", 0, "correlation", 0.95),
            ("A33 correlation", "added_mass", 2, "correlation", 0.95),
            ("A33 at 0.5 rad/s", "added_mass", 2, "relative_error", 0.20),
            ("B33 correlation", "damping", 2, "correlation", 0.90))
CURVES = (("A11", "added_mass", 0), ("A33", "added_mass", 2), ("B33", "damping", 2))
MAGNITUDE_OMEGA = 0.5
# te -> kg and kN.s/m -> N.s/m: the native test's repository convention.
ORCAFLEX_TO_SI = 1000.0


def _frequencies(values, label):
    omegas = np.asarray(values, dtype=float)
    if (omegas.ndim != 1 or omegas.size == 0 or not np.all(np.isfinite(omegas))
            or np.any(omegas <= 0) or np.any(np.diff(omegas) <= 0)):
        raise ValueError(f"{label} frequencies must be finite, positive and strictly increasing")
    return omegas


def load_cylinder_reference(path, solver_key=REFERENCE_KEY):
    """Read the named reference source; never fall back to another source."""
    path = Path(path)
    raw = path.read_bytes()
    data = yaml.safe_load(raw)
    if solver_key not in data["solvers"]:
        raise KeyError(f"reference source {solver_key!r} not found in {path.name}")
    source = data["solvers"][solver_key]
    if source.get("unit_system") != "orcaflex":
        raise ValueError(f"{solver_key}: unit_system {source.get('unit_system')!r} is not orcaflex")
    omegas = _frequencies(data["grid"]["frequencies_rad_s"], "reference")
    reference = {"omegas": omegas}
    for name in ("added_mass", "damping"):
        reference[name] = np.array(source[name]) * ORCAFLEX_TO_SI
        if reference[name].shape != (omegas.size, 6, 6):
            raise ValueError(f"{name} shape {reference[name].shape} does not match the grid")
    reference.update(
        surge_rao=np.array(source["raos"]["surge"]["magnitude"]),
        heave_rao=np.array(source["raos"]["heave"]["magnitude"]),
        units="SI", dof_order=DOF_ORDER, case={},  # no geometry, density, depth convention or origin
        source={"file": path.name, "sha256": hashlib.sha256(raw).hexdigest(), "solver_key": solver_key,
                "units": "orcaflex te and kN.s/m, multiplied by 1000 to SI"})
    return reference


def _qualification(computed, reference):
    reasons = []
    for side, data in (("computed", computed), ("reference", reference)):
        missing = [key for key in CASE_KEYS if key not in data.get("case", {})]
        reasons += [text for bad, text in (
            (data.get("units") != "SI", f"{side} units are not declared SI"),
            (tuple(data.get("dof_order", ())) != DOF_ORDER, f"{side} DOF order is not Surge to Yaw"),
            (missing, f"{side} case does not record: {', '.join(missing)}")) if bad]
    for key in CASE_KEYS:
        a, b = computed.get("case", {}).get(key), reference.get("case", {}).get(key)
        if a is not None and b is not None and not np.allclose(a, b, rtol=0, atol=0):
            reasons.append(f"case {key} differs: {a!r} vs {b!r}")
    return reasons


def _evaluate(name, matrix, index, metric, threshold, computed, reference):
    w_c = _frequencies(computed["omegas"], "computed")
    w_r = reference["omegas"]
    c = np.asarray(computed[matrix], dtype=float)[:, index, index]
    r = np.asarray(reference[matrix], dtype=float)[:, index, index]
    value, reason, used = None, None, []
    if metric == "relative_error":
        i_c = np.flatnonzero(np.isclose(w_c, MAGNITUDE_OMEGA, rtol=0, atol=1e-9))
        i_r = np.flatnonzero(np.isclose(w_r, MAGNITUDE_OMEGA, rtol=0, atol=1e-9))
        a, b = (c[i_c[0]], r[i_r[0]]) if i_c.size and i_r.size else (None, None)
        reason = ("0.5 rad/s is not on both grids" if a is None else "non-finite sample"
                  if not np.isfinite([a, b]).all() else "zero reference magnitude" if b == 0 else None)
        if reason is None:
            value, used = abs(a - b) / abs(b), [w_c[i_c[0]]]
    elif w_c[0] < w_r[0] or w_c[-1] > w_r[-1]:
        reason = "computed frequencies outside the reference range; no extrapolation"
    elif w_c.size < 3:
        reason = "fewer than three frequencies"
    else:
        r_at = np.interp(w_c, w_r, r)
        reason = ("non-finite sample" if not np.isfinite([c, r_at]).all() else
                  "constant curve; correlation undefined" if min(np.ptp(c), np.ptp(r_at)) == 0 else None)
        if reason is None:
            value, used = np.corrcoef(c, r_at)[0, 1], list(w_c)
    passed = value is not None and (value > threshold if metric == "correlation" else value < threshold)
    return {"name": name, "metric": metric, "operator": ">" if metric == "correlation" else "<",
            "threshold": threshold, "value": None if value is None else float(value),
            "frequencies": [float(w) for w in used], "reason": reason,
            "status": "NOT_EVALUATED" if value is None else "PASS" if passed else "FAIL"}


def compare_cylinder_coefficients(computed, reference):
    """Score recorded arrays; PASS only with complete metadata and four passing metrics."""
    reasons = _qualification(computed, reference)
    metrics = [_evaluate(*criterion, computed, reference) for criterion in CRITERIA]
    statuses = {metric["status"] for metric in metrics}
    overall = ("NOT_EVALUATED" if reasons else "FAIL" if "FAIL" in statuses
               else "NOT_EVALUATED" if "NOT_EVALUATED" in statuses else "PASS")
    curves = {label: {side: {"omega": [float(w) for w in data["omegas"]],
                             "value": [float(v) for v in np.asarray(data[m])[:, i, i]]}
                      for side, data in (("computed", computed), ("reference", reference))}
              for label, m, i in CURVES}
    return {"criteria_version": CRITERIA_VERSION, "input_kind": computed.get("kind", "unspecified"),
            "reference_source": reference.get("source"), "computed_source": computed.get("source"),
            "qualification": {"complete": not reasons, "reasons": reasons},
            "metrics": metrics, "overall": overall, "curves": curves}
