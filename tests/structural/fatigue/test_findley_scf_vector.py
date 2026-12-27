"""Run the committed Findley vector in ``scf.yaml`` against ``CriticalPlaneAnalysis`` (#5433 D7).

Constant sigma_xx = 50 MPa and tau_xy = 20 MPa: the shear amplitude is zero on every
plane, so the Findley parameter is k times the largest normal stress, the major
principal 25 + sqrt(25^2 + 20^2) = 57.016 MPa. At k = 0.5 that gives 28.508 MPa and an
equivalent stress of 2 x 28.508 = 57.016 MPa. The 1 degree plane grid gives 57.013.
"""

from __future__ import annotations

from pathlib import Path

import numpy as np
import pytest
import yaml

from digitalmodel.structural.fatigue.damage_accumulation import CriticalPlaneAnalysis

FIXTURE = (Path(__file__).resolve().parents[2]
           / "fixtures/test_vectors/fatigue/scf.yaml")


def _findley_vector() -> dict:
    data = yaml.safe_load(FIXTURE.read_text(encoding="utf-8"))
    found = [v for v in data["worked_examples"]
             if v["description"].startswith("Findley critical plane")]
    assert len(found) == 1
    return found[0]


def test_findley_vector_matches_engine():
    vec = _findley_vector()
    inp, out = vec["inputs"], vec["outputs"]
    history = np.zeros((10, 6))
    history[:, 0] = inp["sigma_xx"]
    history[:, 3] = inp["tau_xy"]
    eq = CriticalPlaneAnalysis(criterion="findley").calculate_equivalent_stress(
        history, {"k": inp["k"]})
    tol = vec["tolerance"]
    assert eq == pytest.approx(out["equivalent_stress"], abs=tol)
    assert eq / 2.0 == pytest.approx(out["findley_param"], abs=tol)


def test_findley_vector_matches_closed_form():
    vec = _findley_vector()
    inp, out = vec["inputs"], vec["outputs"]
    s1 = inp["sigma_xx"] / 2.0 + np.hypot(inp["sigma_xx"] / 2.0, inp["tau_xy"])
    assert out["findley_param"] == pytest.approx(inp["k"] * s1, abs=1e-3)
    assert out["equivalent_stress"] == pytest.approx(2.0 * inp["k"] * s1, abs=1e-3)
