"""Run the structural engine against closed-form textbook vectors (#161).

The vectors in ``tests/fixtures/test_vectors/structural/closed_form_textbook.yaml`` are
the Timoshenko & Gere (1961) Euler-column and plate-buckling formulas and the Roark (7th
ed.) thin-cylinder membrane formulas, evaluated at chosen inputs. They were not taken
from digitalmodel, so each assertion compares the engine with an outside formula
(comparator class: closed-form).
"""

from __future__ import annotations

import math
from pathlib import Path

import pytest
import yaml

from digitalmodel.structural.structural_analysis.buckling import (
    ColumnBucklingAnalyzer,
    PlateBucklingAnalyzer,
)
from digitalmodel.structural.structural_analysis.models import (
    MaterialProperties,
    PlateGeometry,
)
from digitalmodel.structural.structural_analysis.stress_calculator import StressCalculator

FIXTURE = (Path(__file__).resolve().parents[2]
           / "fixtures/test_vectors/structural/closed_form_textbook.yaml")
VECTORS = yaml.safe_load(FIXTURE.read_text(encoding="utf-8"))["worked_examples"]


def _by_prefix(prefix: str) -> list[dict]:
    selected = [v for v in VECTORS if v["id"].startswith(prefix)]
    assert selected, f"no vectors with prefix {prefix}"
    return selected


def _material(e_mpa: float, nu: float = 0.3) -> MaterialProperties:
    # Yield, ultimate and density do not enter the elastic results checked here.
    return MaterialProperties(yield_strength=355.0, ultimate_strength=510.0,
                              youngs_modulus=e_mpa, poissons_ratio=nu, density=7850.0)


def _close(actual: float, vector: dict, key: str) -> None:
    expected = vector["outputs"][key]
    assert vector["tolerance_kind"] == "relative"
    assert math.isclose(actual, expected, rel_tol=vector["tolerance"], abs_tol=0.0), (
        f"{vector['id']} {key}: engine {actual!r}, formula {expected!r}")


def test_fixture_holds_ten_traceable_records():
    assert len(VECTORS) == 10
    assert len({v["id"] for v in VECTORS}) == 10
    for v in VECTORS:
        assert v["use_as_test"] is True
        assert v["source"] and v["source_version"] and v["source_section"]
        assert set(v["input_units"]) == set(v["inputs"])
        assert set(v["output_units"]) == set(v["outputs"])


@pytest.mark.parametrize("vector", _by_prefix("tg1961_euler_"), ids=lambda v: v["id"])
def test_euler_buckling_load_matches_formula(vector):
    i = vector["inputs"]
    analyzer = ColumnBucklingAnalyzer(_material(i["E"]))
    _close(analyzer.euler_buckling_load(I=i["I"], L_eff=i["K"] * i["L"]), vector, "P_cr")


@pytest.mark.parametrize("vector", _by_prefix("tg1961_plate_"), ids=lambda v: v["id"])
def test_plate_elastic_buckling_stress_matches_formula(vector):
    i = vector["inputs"]
    analyzer = PlateBucklingAnalyzer(_material(i["E"], i["nu"]))
    plate = PlateGeometry(length=i["a"], width=i["b"], thickness=i["t"])
    _close(analyzer.elastic_buckling_stress(plate), vector, "sigma_cr")


def test_plate_vectors_recompute_k_from_half_waves():
    """The stored k is the minimum over half-wave counts, independent of the engine."""
    for v in _by_prefix("tg1961_plate_"):
        ratio = v["inputs"]["a"] / v["inputs"]["b"]
        k = min((m / ratio + ratio / m) ** 2 for m in range(1, 20))
        assert math.isclose(k, v["outputs"]["k"], rel_tol=1e-12)


@pytest.mark.parametrize("vector", _by_prefix("roark7_cylinder_membrane_"),
                         ids=lambda v: v["id"])
def test_thin_cylinder_membrane_stresses_match_formula(vector):
    i = vector["inputs"]
    calc = StressCalculator(_material(210000.0))
    _close(calc.hoop_stress(pressure=i["q"], radius=i["R"], thickness=i["t"]),
           vector, "sigma_hoop")
    _close(calc.longitudinal_stress(pressure=i["q"], radius=i["R"], thickness=i["t"]),
           vector, "sigma_long")
    # Equilibrium of a closed cylinder: hoop stress is twice the longitudinal stress.
    assert math.isclose(vector["outputs"]["sigma_hoop"], 2 * vector["outputs"]["sigma_long"])
