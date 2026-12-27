"""Fit the surrogate on the raw study tables and measure it on held-out cases."""

from __future__ import annotations

import json
from collections.abc import Mapping
from concurrent.futures import ProcessPoolExecutor
from pathlib import Path

import numpy as np

from digitalmodel.installation.pipelay.ils.criteria import GRADE_SMYS_PA, OVERBEND_STRAIN_LIMITS
from digitalmodel.installation.pipelay.ils.end_strain import NoEndSolutionError
from digitalmodel.installation.pipelay.ils.study import (
    PARAMETERS,
    case_from_sample,
    read_rows,
)
from digitalmodel.installation.pipelay.ils.surrogate import (
    FEATURES,
    FIT_MARGIN,
    MAX_END_FLEXIBILITY,
    TARGETS,
    correction,
    end_reasons,
    features,
    fit_target,
)

MAXIMUM_STRAIN = {"hog": 0.006, "sag": 0.004}
DEGREES = (1, 2, 3, 4)
RIDGE = 1e-5
FOLDS = 5
UPPER_QUANTILE = 0.99


def _features_of(row: Mapping[str, float]) -> list[np.ndarray] | None:
    """Inputs and end-equation strain per target; None where the surrogate refuses."""
    case = case_from_sample(row)
    if end_reasons(case):
        return None
    try:
        return [np.append(*features(case, target)) for target in TARGETS]
    except NoEndSolutionError:
        return None


def _table(path: Path, workers: int) -> dict[str, tuple[np.ndarray, np.ndarray, np.ndarray]]:
    """Per target: features, end-equation strain and solved strain."""
    rows = [r for r in read_rows(path) if r["status"] == "ok"]
    if workers > 1:
        with ProcessPoolExecutor(workers) as pool:
            found = list(pool.map(_features_of, rows, chunksize=16))
    else:
        found = [_features_of(r) for r in rows]
    rows = [r for r, f in zip(rows, found) if f is not None]
    found = [f for f in found if f is not None]
    if not rows:
        raise ValueError(f"{path.name} has no usable rows")
    out = {}
    for j, target in enumerate(TARGETS):
        a = np.array([f[j] for f in found])
        strain = np.array([r[f"ils_{target}_strain"] for r in rows])
        if not np.all(np.isfinite(strain)) or np.any(strain <= 0):
            raise ValueError(f"Solved {target} strains must be finite and positive")
        out[target] = (a[:, :-1], a[:, -1], strain)
    cases = [case_from_sample(row) for row in rows]
    out["axial"] = np.array([c.tension_n / c.section.axial_stiffness_n for c in cases])
    out["smys"] = np.array([r["smys_pa"] for r in rows])
    return out


def _errors(predicted: np.ndarray, strain: np.ndarray) -> dict[str, float]:
    if not strain.size:
        raise ValueError("No usable strains within the fitted range")
    e = predicted / strain - 1
    return {"cases": int(e.size), "rms": float(np.sqrt(np.mean(e**2))),
            "mean": float(e.mean()), "p95_abs": float(np.percentile(np.abs(e), 95)),
            "max_over": float(e.max()), "max_under": float(e.min())}


def _cross_validate(x, base, strain, target, degree, seed=0) -> np.ndarray:
    """Out-of-fold predictions."""
    if len(strain) < 3:
        raise ValueError("Cross-validation needs at least three usable training rows")
    fold = np.random.default_rng(seed).permutation(len(strain)) % FOLDS
    out = np.empty(len(strain))
    for k in range(min(FOLDS, len(strain))):
        a = fold != k
        part = fit_target(x[a], base[a], strain[a], target, degree=degree, ridge=RIDGE,
                          maximum_strain=MAXIMUM_STRAIN[target])
        out[~a] = base[~a] * correction(part, x[~a])
    return out


def boosting_errors(train, held, target) -> dict[str, float]:
    """Gradient boosting on the same inputs, as a check on the polynomial."""
    from sklearn.ensemble import HistGradientBoostingRegressor

    maximum = MAXIMUM_STRAIN[target]
    x, base, strain = train
    use = strain <= FIT_MARGIN * maximum
    model = HistGradientBoostingRegressor(max_iter=600, learning_rate=0.05, random_state=0)
    model.fit(x[use], np.log(strain[use] / base[use]))
    hx, hbase, hstrain = held
    inside = hstrain <= maximum
    return _errors((hbase * np.exp(model.predict(hx)))[inside], hstrain[inside])


def train(directory: Path, *, workers: int = 1, compare_boosting: bool = True) -> dict:
    """Fit on ``train.csv``; report on ``held_out.csv``, which no choice depends on.

    Degree and the upper factor come from cross-validation inside the training
    set. The upper factor covers 99 % of the out-of-fold strains.
    """
    manifest = json.loads((directory / "manifest.json").read_text(encoding="utf-8"))
    fit, held = (_table(directory / f"{n}.csv", workers) for n in ("train", "held_out"))
    grades = list(OVERBEND_STRAIN_LIMITS)
    limit = np.interp(held["smys"], [GRADE_SMYS_PA[g] for g in grades],
                      [OVERBEND_STRAIN_LIMITS[g][0] for g in grades])
    model: dict = {"schema": "ils-slay-surrogate-1", "targets": {}, "study": manifest,
                   "validity": {p.name: [p.lower, p.upper] for p in PARAMETERS},
                   "maximum_end_flexibility_over_half_length": MAX_END_FLEXIBILITY}
    for target in TARGETS:
        x, base, strain = fit[target]
        maximum = MAXIMUM_STRAIN[target]
        inside = strain <= maximum
        scores = {}
        for degree in DEGREES:
            predicted = _cross_validate(x, base, strain, target, degree)
            scores[degree] = _errors(predicted[inside], strain[inside]), predicted
        # Simplest degree within 5 % of the best cross-validated error.
        best = min(s[0]["rms"] for s in scores.values())
        degree = min(d for d in DEGREES if scores[d][0]["rms"] <= 1.05 * best)
        part = fit_target(x, base, strain, target, degree=degree, ridge=RIDGE,
                          maximum_strain=maximum)
        ratio = strain[inside] / scores[degree][1][inside]
        part["upper_factor"] = float(max(1.0, np.quantile(ratio, UPPER_QUANTILE)))
        hx, hbase, hstrain = held[target]
        predicted = hbase * correction(part, hx)
        usable, true_inside = predicted <= maximum, hstrain <= maximum
        if not usable.any():
            raise ValueError("No usable predictions within the fitted range")
        upper = predicted * part["upper_factor"]
        part["degree"] = degree
        part["cross_validation"] = {str(d): s[0] for d, s in scores.items()}
        part["held_out"] = {
            **_errors(predicted[true_inside], hstrain[true_inside]),
            "upper_covers": float(np.mean(upper[usable] >= hstrain[usable])),
            "worst_above_upper": float((hstrain[usable] / upper[usable]).max()),
            "end_equation_only": _errors(hbase[true_inside], hstrain[true_inside])}
        if target == "hog":
            fails = hstrain + held["axial"] > limit
            accepted = usable & (upper + held["axial"] <= limit)
            part["held_out"].update(
                static_limit_failures=int(fails.sum()),
                failures_accepted=int((fails & accepted).sum()),
                passes_rejected=int((~fails & ~accepted).sum()),
                passes=int((~fails).sum()))
        if compare_boosting:
            part["held_out"]["boosting"] = boosting_errors(fit[target], held[target], target)
        weight = np.array(part["coefficients"])
        part["influence"] = {name: float(np.sqrt(sum(
            c * c for c, t in zip(weight, part["terms"]) if i in t)))
            for i, name in enumerate(FEATURES[target])}
        model["targets"][target] = part
    return model


def write_model(model: Mapping, path: Path) -> None:
    path.parent.mkdir(parents=True, exist_ok=True)
    rounded = json.loads(json.dumps(model), parse_float=lambda v: float(f"{float(v):.10g}"))
    path.write_text(json.dumps(rounded, indent=1) + "\n", encoding="utf-8", newline="\n")
