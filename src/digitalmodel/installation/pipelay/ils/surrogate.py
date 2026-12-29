"""Explainable surrogate: end-equation strain times a fitted polynomial correction.

``ln(strain / end-equation strain)``, with the end equations of
:mod:`end_strain`, is a polynomial of degree 1 to 4 in scaled inputs,
chosen per target when it is fitted (shipped fits: degree 3 for the
overbend, degree 4 for the sagbend). Coefficients are plain numbers in ``data/surrogate.json``; prediction
needs NumPy only. The surrogate refuses any input outside the box it was
fitted on and any result above the strain it was fitted up to.
"""

from __future__ import annotations

import json
import math
from collections.abc import Mapping, Sequence
from dataclasses import dataclass
from functools import lru_cache
from itertools import combinations_with_replacement
from pathlib import Path

import numpy as np

from digitalmodel.installation.pipelay.ils.end_strain import (
    NoEndSolutionError,
    overbend_end_strains,
    sagbend_end_strain,
)
from digitalmodel.installation.pipelay.ils.model import SlayCase
from digitalmodel.installation.pipelay.ils.study import (
    PARAMETERS,
    cut_reasons,
    sample_from_case,
)

MODEL_PATH = Path(__file__).parent / "data" / "surrogate.json"
TARGETS = ("hog", "sag")
FEATURES: dict[str, tuple[str, ...]] = {
    "hog": ("end_strain_over_yield", "structure_over_bending_length",
            "end_flexibility_over_bending_length", "bending_length_over_arc",
            "structure_weight_over_tension", "unit_weight_curvature", "steel_yield_strain",
            "lift_off_over_top_strain"),
    "sag": ("end_strain_over_yield", "structure_over_bending_length",
            "end_flexibility_over_bending_length", "bending_length_over_suspended",
            "structure_weight_over_tension", "lift_off_angle", "steel_yield_strain"),
}


class OutsideValidityError(ValueError):
    """The surrogate was not fitted for this case; run the direct model instead."""

    def __init__(self, reasons: Sequence[str]) -> None:
        self.reasons = tuple(reasons)
        super().__init__("outside the surrogate validity range: " + "; ".join(self.reasons))


def features(case: SlayCase, target: str) -> tuple[np.ndarray, float]:
    """Dimensionless inputs and the end-equation strain for ``hog`` or ``sag``."""
    pipe, ils, line = case.section, case.structure, case.line()
    if target == "hog":
        top, lift_off = overbend_end_strains(case)
        base = max(top, lift_off)
    else:
        base = sagbend_end_strain(case)
    ei = pipe.bending_stiffness_nm2
    yield_strain = pipe.smys_pa / pipe.youngs_modulus_pa
    force = case.tension_n if target == "hog" else line.horizontal_tension_n
    lam = math.sqrt(ei / force)
    common = [math.log(base / yield_strain), math.log(ils.length_m / lam),
              math.log(ei / ils.end_rotational_stiffness_nm_per_rad / lam)]
    weight = math.log(max(ils.submerged_weight_n, 1e-12) / force)
    if target == "hog":
        arc = line.lift_off_angle_rad * case.stinger_radius_m
        extra = [math.log(lam / arc), weight, math.log(
            case.submerged_weight_n_per_m * case.stinger_radius_m / force)]
    else:
        extra = [math.log(lam / line.suspended_length_m), weight,
                 math.log(line.lift_off_angle_rad)]
    last = [math.log(lift_off / top)] if target == "hog" else []
    return np.array([*common, *extra, yield_strain * 1e3, *last]), base


def exponents(count: int, degree: int) -> list[tuple[int, ...]]:
    """Feature index tuples of every monomial up to ``degree``; () is the constant."""
    return [c for d in range(degree + 1) for c in combinations_with_replacement(range(count), d)]


def basis(z: np.ndarray, terms: Sequence[Sequence[int]]) -> np.ndarray:
    """Monomials of scaled features, one column per term."""
    z = np.atleast_2d(z)
    out = np.ones((z.shape[0], len(terms)))
    for j, term in enumerate(terms):
        for i in term:
            out[:, j] *= z[:, i]
    return out


def correction(part: Mapping, x: np.ndarray) -> np.ndarray:
    """Fitted multiplier on the end-equation strain for rows of features."""
    z = (np.atleast_2d(x) - np.array(part["mean"])) / np.array(part["scale"])
    result = np.exp(basis(z, part["terms"]) @ np.array(part["coefficients"]))
    if not np.all(np.isfinite(result)):
        raise ValueError("Surrogate correction must be finite")
    return result


def validity_reasons(case: SlayCase) -> list[str]:
    """Why a case lies outside the sampled box; empty when it lies inside."""
    if case.structure is None:
        return ["no in-line structure"]
    reasons = []
    if case.stinger_exit_angle_deg is not None:
        reasons.append("a stinger of limited length was not sampled")
    if case.roller_spacing_m is not None:
        reasons.append("discrete rollers were not sampled")
    if case.weight_in_air_n_per_m is not None:
        reasons.append("separate weight in air was not sampled")
    if case.seabed_stiffness_n_per_m2 != SlayCase.seabed_stiffness_n_per_m2:
        reasons.append("only the default seabed stiffness was sampled")
    if (case.section.hardening_exponent != PIPE_DEFAULTS[0]
            or case.section.youngs_modulus_pa != PIPE_DEFAULTS[1]):
        reasons.append("only the default steel curve was sampled")
    sample = sample_from_case(case)
    for p in PARAMETERS:
        value, slack = sample[p.name], 1e-9 * p.upper
        if not p.lower - slack <= value <= p.upper + slack:
            reasons.append(f"{p.name} = {value:.4g} is outside [{p.lower:g}, {p.upper:g}]")
    return reasons + cut_reasons(case) + end_reasons(case)


def end_reasons(case: SlayCase) -> list[str]:
    """Ends so flexible that the pipe, not the structure, rests on the stinger."""
    ils = case.structure
    flexibility = case.section.bending_stiffness_nm2 / ils.end_rotational_stiffness_nm_per_rad
    ratio = 2 * flexibility / ils.length_m
    if ratio <= MAX_END_FLEXIBILITY:
        return []
    return [f"end flexibility EI/k is {ratio:.2f} times half the structure length, "
            f"above {MAX_END_FLEXIBILITY:g}"]


MAX_END_FLEXIBILITY = 1.5
PIPE_DEFAULTS = (25.0, 207e9)  # hardening exponent and Young's modulus of the study


@dataclass(frozen=True)
class Prediction:
    strain: float
    upper_strain: float  # times the held-out upper error factor
    end_equation_strain: float


class Surrogate:
    """Fitted coefficients for both strains."""

    def __init__(self, data: Mapping) -> None:
        self.data = data

    @classmethod
    @lru_cache(maxsize=1)
    def load(cls) -> "Surrogate":
        return cls(json.loads(MODEL_PATH.read_text(encoding="utf-8")))

    def raw(self, case: SlayCase, target: str) -> tuple[float, float]:
        """Prediction and end-equation strain without any range check."""
        x, base = features(case, target)
        return float(correction(self.data["targets"][target], x)[0]) * base, base

    def predict(self, case: SlayCase) -> dict[str, Prediction]:
        """Hogging and sagging strain at the structure ends, or a refusal."""
        reasons = validity_reasons(case)
        if reasons:
            raise OutsideValidityError(reasons)
        out = {}
        for target in TARGETS:
            part = self.data["targets"][target]
            try:
                strain, base = self.raw(case, target)
            except NoEndSolutionError as exc:
                raise OutsideValidityError([str(exc)]) from exc
            if not math.isfinite(strain) or not math.isfinite(strain * part["upper_factor"]):
                raise OutsideValidityError([f"Predicted {target} strain must be finite"])
            if strain > part["maximum_strain"]:
                reasons.append(f"predicted {target} strain {strain:.3%} is above the fitted "
                               f"maximum {part['maximum_strain']:.2%}")
            out[target] = Prediction(strain, strain * part["upper_factor"], base)
        if reasons:
            raise OutsideValidityError(reasons)
        return out


def fit_target(x: np.ndarray, base: np.ndarray, strain: np.ndarray, target: str, *,
               degree: int, ridge: float, maximum_strain: float) -> dict:
    """Least squares with a small ridge penalty on the scaled polynomial.

    Cases up to ``FIT_MARGIN`` times ``maximum_strain`` enter the fit, so the
    upper edge of the usable range is supported from both sides.
    """
    use = strain <= FIT_MARGIN * maximum_strain
    if np.count_nonzero(use) < 2:
        raise ValueError("Fit needs at least two usable rows")
    x, y = x[use], np.log(strain[use] / base[use])
    mean, scale = x.mean(0), x.std(0)
    if np.any(np.ptp(x, axis=0) == 0) or not np.all(np.isfinite(scale)):
        raise ValueError("Fit has a constant or nonfinite feature")
    terms = exponents(x.shape[1], degree)
    a = basis((x - mean) / scale, terms)
    penalty = ridge * len(y) * np.eye(len(terms))
    penalty[0, 0] = 0
    coefficients = np.linalg.solve(a.T @ a + penalty, a.T @ y)
    if not np.all(np.isfinite(coefficients)):
        raise ValueError("Fit coefficients must be finite")
    return {"features": list(FEATURES[target]), "mean": mean.tolist(), "scale": scale.tolist(),
            "terms": [list(t) for t in terms], "coefficients": coefficients.tolist(),
            "maximum_strain": maximum_strain, "upper_factor": 1.0,
            "fitted_cases": int(use.sum())}


FIT_MARGIN = 1.5
