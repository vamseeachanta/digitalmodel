"""Run the grounded-catenary mooring engine against closed-form literature vectors (#161).

The vectors in ``tests/fixtures/test_vectors/mooring_risers/closed_form_literature.yaml``
are the Faltinsen (1990, chapter 8) relations for a uniform, inextensible line with a
grounded portion: suspended length, horizontal span, top tension, top angle, geometric
horizontal stiffness and the lift-off limit, evaluated at chosen inputs. They were not
taken from digitalmodel, so each assertion compares the engine with an outside formula
(comparator class: closed-form).
"""

from __future__ import annotations

import math
from pathlib import Path

import pytest
import yaml

from digitalmodel.subsea.mooring_analysis.catenary import CatenaryAnalyzer
from digitalmodel.subsea.mooring_analysis.models import LineType, MooringLineProperties

FIXTURE = (Path(__file__).resolve().parents[2]
           / "fixtures/test_vectors/mooring_risers/closed_form_literature.yaml")
VECTORS = yaml.safe_load(FIXTURE.read_text(encoding="utf-8"))["worked_examples"]


def _by_prefix(prefix: str) -> list[dict]:
    selected = [v for v in VECTORS if v["id"].startswith(prefix)]
    assert selected, f"no vectors with prefix {prefix}"
    return selected


def _close(actual: float, vector: dict, key: str) -> None:
    expected = vector["outputs"][key]
    assert vector["tolerance_kind"] == "relative"
    assert math.isclose(actual, expected, rel_tol=vector["tolerance"], abs_tol=0.0), (
        f"{vector['id']} {key}: engine {actual!r}, formula {expected!r}")


def _line(i: dict) -> MooringLineProperties:
    # Length 0 marks "unspecified" in the engine; EA and MBL do not enter these relations.
    return MooringLineProperties(
        line_type=LineType.CHAIN, length=i.get("L", 0.0), diameter=100.0, mbl=10000.0,
        weight_water=i["m_w"], ea=1.0e6)


def _analyzer(i: dict) -> CatenaryAnalyzer:
    analyzer = CatenaryAnalyzer(water_depth=i["h"])
    assert analyzer.g == i["g"], "the vectors assume the engine's gravity"
    return analyzer


GEOMETRY = _by_prefix("faltinsen1990_grounded_geometry_")
STIFFNESS = _by_prefix("faltinsen1990_grounded_stiffness_")
TOP_TENSION = _by_prefix("faltinsen1990_top_tension_")
LIFTOFF = _by_prefix("faltinsen1990_liftoff_")


def test_fixture_holds_ten_traceable_records():
    assert len(VECTORS) == 10
    assert len({v["id"] for v in VECTORS}) == 10
    assert len(GEOMETRY) + len(STIFFNESS) + len(TOP_TENSION) + len(LIFTOFF) == 10
    for v in VECTORS:
        assert v["use_as_test"] is True
        assert v["source"] and v["source_version"] and v["source_section"]
        assert set(v["input_units"]) == set(v["inputs"])
        assert set(v["output_units"]) == set(v["outputs"])


@pytest.mark.parametrize("vector", GEOMETRY, ids=lambda v: v["id"])
def test_stored_geometry_satisfies_catenary_identities(vector):
    """Check the stored values against each other, independently of the engine."""
    i, o = vector["inputs"], vector["outputs"]
    w, a, s, x = o["w"], o["a"], o["s"], o["x"]
    # The vertex form z = a(cosh(x/a) - 1), s = a sinh(x/a) holds at the fairlead.
    assert math.isclose(a * (math.cosh(x / a) - 1.0), i["h"], rel_tol=1e-12)
    assert math.isclose(a * math.sinh(x / a), s, rel_tol=1e-12)
    # Top tension from its components equals H + w h.
    assert math.isclose(math.hypot(i["H"], w * s), o["T_top"], rel_tol=1e-12)
    assert math.isclose(math.tan(math.radians(o["phi"])), w * s / i["H"], rel_tol=1e-12)


@pytest.mark.parametrize("vector", GEOMETRY, ids=lambda v: v["id"])
def test_grounded_geometry_matches_formula(vector):
    i = vector["inputs"]
    result = _analyzer(i).solve_catenary(_line(i), i["H"])
    _close(result.catenary_parameter, vector, "a")
    _close(result.arc_length, vector, "s")
    _close(result.horizontal_distance, vector, "x")
    _close(result.fairlead_tension, vector, "T_top")
    _close(result.fairlead_angle, vector, "phi")
    assert result.touchdown_tension == i["H"]


@pytest.mark.parametrize("vector", STIFFNESS, ids=lambda v: v["id"])
def test_geometric_horizontal_stiffness_matches_formula(vector):
    i = vector["inputs"]
    analyzer = _analyzer(i)
    line = _line(i)
    result = analyzer.solve_catenary(line, i["H"])
    assert result.grounded_length > 0, "the relation needs a grounded portion"
    stiffness = analyzer.calculate_stiffness(line, result)
    _close(result.catenary_parameter, vector, "a")
    _close(stiffness.geometric_stiffness, vector, "k_geom")


@pytest.mark.parametrize("vector", TOP_TENSION, ids=lambda v: v["id"])
def test_horizontal_tension_from_top_tension_matches_formula(vector):
    i = vector["inputs"]
    result = _analyzer(i).solve_for_horizontal_tension(_line(i), i["T_top"])
    _close(result.horizontal_tension, vector, "H")
    _close(result.arc_length, vector, "s")


@pytest.mark.parametrize("vector", LIFTOFF, ids=lambda v: v["id"])
def test_liftoff_limit_matches_formula(vector):
    i, o = vector["inputs"], vector["outputs"]
    # At lift-off the whole line is suspended: l_s(a) = L, independently of the engine.
    assert math.isclose(math.sqrt(i["h"] * (i["h"] + 2 * o["a"])), i["L"], rel_tol=1e-12)
    check = _analyzer(i).check_touchdown(_line(i), horizontal_distance=0.0)
    _close(check["liftoff_horizontal_tension"], vector, "H")
    _close(check["max_horizontal_reach"], vector, "x_max")
    beyond = _analyzer(i).check_touchdown(_line(i), horizontal_distance=o["x_max"] * 1.001)
    assert beyond["has_touchdown"] is False
