"""Run the VIV and pipeline engine against closed-form literature vectors (#161).

The vectors in ``tests/fixtures/test_vectors/viv_pipeline_subsea/closed_form_literature.yaml``
are the Blevins (1979) beam and taut-string frequency formulas, the Blevins (1990)
Strouhal, Reynolds and reduced-velocity relations and the Morison et al. (1950) drag and
inertia terms, evaluated at chosen inputs. They were not taken from digitalmodel, so each
assertion compares the engine with an outside formula (comparator class: closed-form).
"""

from __future__ import annotations

import math
from pathlib import Path

import pytest
import yaml

from digitalmodel.subsea.on_bottom_stability.simplified import hydrodynamic_loads
from digitalmodel.subsea.viv_analysis import (
    BoundaryCondition,
    FluidProperties,
    FrequencyCalculator,
    MaterialProperties,
    TubularMember,
)
from digitalmodel.subsea.viv_analysis.screening import VIVScreening
from digitalmodel.subsea.viv_analysis.vortex_shedding import VortexSheddingAnalyzer

FIXTURE = (Path(__file__).resolve().parents[2]
           / "fixtures/test_vectors/viv_pipeline_subsea/closed_form_literature.yaml")
VECTORS = yaml.safe_load(FIXTURE.read_text(encoding="utf-8"))["worked_examples"]

BOUNDARY = {
    "blevins1979_beam_pp_": BoundaryCondition.PINNED_PINNED,
    "blevins1979_beam_cc_": BoundaryCondition.FIXED_FIXED,
    "blevins1979_beam_cf_": BoundaryCondition.CANTILEVER,
}


def _by_prefix(prefix: str) -> list[dict]:
    selected = [v for v in VECTORS if v["id"].startswith(prefix)]
    assert selected, f"no vectors with prefix {prefix}"
    return selected


def _close(actual: float, vector: dict, key: str) -> None:
    expected = vector["outputs"][key]
    assert vector["tolerance_kind"] == "relative"
    assert math.isclose(actual, expected, rel_tol=vector["tolerance"], abs_tol=0.0), (
        f"{vector['id']} {key}: engine {actual!r}, formula {expected!r}")


def _member(i: dict, boundary, tension=None) -> TubularMember:
    return TubularMember(
        name="closed-form", length=i["L"], outer_diameter=i["D"], wall_thickness=i["t"],
        material=MaterialProperties(youngs_modulus=i["E"], density=i["rho_s"]),
        boundary_condition=boundary, top_tension=tension)


def _calculator(i: dict) -> tuple[FrequencyCalculator, bool]:
    if "rho_w" in i:
        fluid = FluidProperties(density=i["rho_w"], added_mass_coefficient=i["Ca"])
        return FrequencyCalculator(fluid), True
    return FrequencyCalculator(), False


def test_fixture_holds_ten_traceable_records():
    assert len(VECTORS) == 10
    assert len({v["id"] for v in VECTORS}) == 10
    for v in VECTORS:
        assert v["use_as_test"] is True
        assert v["source"] and v["source_version"] and v["source_section"]
        assert set(v["input_units"]) == set(v["inputs"])
        assert set(v["output_units"]) == set(v["outputs"])


def _root(sign: float, lo: float, hi: float) -> float:
    """Bisect cos(x) cosh(x) - sign = 0, independently of the fixture and the engine."""
    f = lambda x: math.cos(x) * math.cosh(x) - sign  # noqa: E731
    for _ in range(200):
        mid = 0.5 * (lo + hi)
        lo, hi = (lo, mid) if f(lo) * f(mid) <= 0 else (mid, hi)
    return 0.5 * (lo + hi)


def test_stored_roots_solve_the_frequency_equations():
    pp = _by_prefix("blevins1979_beam_pp_")
    for v in pp:
        assert math.isclose(v["outputs"]["lambda"], v["inputs"]["mode"] * math.pi, rel_tol=1e-15)
    (cc,) = _by_prefix("blevins1979_beam_cc_")
    (cf,) = _by_prefix("blevins1979_beam_cf_")
    assert math.isclose(cc["outputs"]["lambda"], _root(1.0, 4.0, 5.0), rel_tol=1e-12)
    assert math.isclose(cf["outputs"]["lambda"], _root(-1.0, 1.5, 2.5), rel_tol=1e-12)


def test_engine_eigenvalue_table_rounds_the_exact_roots():
    """The engine holds lambda*L to three decimals; the 6e-4 tolerance rests on this."""
    table = FrequencyCalculator.EIGENVALUES
    assert round(_root(1.0, 4.0, 5.0), 3) == table[BoundaryCondition.FIXED_FIXED][0]
    assert round(_root(-1.0, 1.5, 2.5), 3) == table[BoundaryCondition.CANTILEVER][0]


@pytest.mark.parametrize(
    "vector", [v for v in VECTORS if v["id"].startswith(tuple(BOUNDARY))], ids=lambda v: v["id"])
def test_beam_natural_frequency_matches_formula(vector):
    i = vector["inputs"]
    boundary = next(bc for prefix, bc in BOUNDARY.items() if vector["id"].startswith(prefix))
    member = _member(i, boundary)
    # Section properties are exact formulas in both places.
    assert math.isclose(member.mass_per_length, vector["outputs"]["m_s"], rel_tol=1e-12)
    assert math.isclose(member.second_moment_of_area, vector["outputs"]["I"], rel_tol=1e-12)
    calc, added = _calculator(i)
    result = calc.calculate_natural_frequency(member, mode=i["mode"], include_added_mass=added)
    _close(result.frequency, vector, "f_n")


@pytest.mark.parametrize("vector", _by_prefix("blevins1979_string_"), ids=lambda v: v["id"])
def test_taut_string_frequency_matches_formula(vector):
    i = vector["inputs"]
    member = _member(i, BoundaryCondition.TENSION_CONTROLLED, tension=i["T"])
    calc, added = _calculator(i)
    result = calc.calculate_natural_frequency(member, mode=i["mode"], include_added_mass=added)
    _close(result.frequency, vector, "f_n")
    _close(result.effective_mass_ratio * member.mass_per_length - member.mass_per_length,
           vector, "m_a")


def test_strouhal_shedding_frequency_matches_formula():
    (v,) = _by_prefix("blevins1990_strouhal_")
    i = v["inputs"]
    _close(VortexSheddingAnalyzer().shedding_frequency(i["D"], i["U"], i["St"]), v, "f_s")


def test_reynolds_number_matches_formula():
    (v,) = _by_prefix("blevins1990_reynolds_")
    i = v["inputs"]
    analyzer = VortexSheddingAnalyzer(FluidProperties(kinematic_viscosity=i["nu"]))
    _close(analyzer.reynolds_number(i["D"], i["U"]), v, "Re")


def test_reduced_velocity_matches_formula():
    (v,) = _by_prefix("blevins1990_reduced_velocity_")
    i = v["inputs"]
    _close(VIVScreening().reduced_velocity(i["U"], i["f_n"], i["D"]), v, "V_r")


def test_morison_drag_and_inertia_match_formula():
    (drag,) = _by_prefix("morison1950_drag_")
    (inertia,) = _by_prefix("morison1950_inertia_")
    d = drag["inputs"]
    loads = hydrodynamic_loads(d["D"], d["U"], 0.0, d["rho_w"], d["C_D"], 0.0, 0.0)
    _close(loads.drag_n_per_m, drag, "F_D")
    assert loads.drag_n_per_m < 0  # drag follows the reversed flow
    a = inertia["inputs"]
    loads = hydrodynamic_loads(a["D"], 0.0, a["a"], a["rho_w"], 0.0, a["C_M"], 0.0)
    _close(loads.inertia_n_per_m, inertia, "F_I")
