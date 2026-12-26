# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""Vertex hand cases: Catenary Curve (2019), equations (1), (4), (9), (10), (14).

Synthetic inputs a=3 m, d=2 m, w=10 N/m give s=4 m, H=30 N,
V=40 N, T=50 N, x=3 ln(3) m, angle=atan(3/4) from vertical.
These are a 3:4:5 triangle and cosh(ln(3))=5/3, independent of the package.
"""

import ast
import json
import math
from dataclasses import replace
from datetime import datetime, timedelta
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.subsea.catenary_riser import (
    FluidProperties,
    MaterialProperties,
    RiserConfiguration,
    SimpleCatenaryAnalyzer,
)
from digitalmodel.subsea.catenary_riser.legacy.catenary_equation import CatenaryCalculator
from digitalmodel.subsea.catenary_riser.qualification import route_conventions


@pytest.fixture
def unit_riser():
    # Synthetic mass balance: annular area=3*pi/4, rho=40/(3*pi), g=1 => w=10.
    return RiserConfiguration(
        "synthetic", 2, .5, 20,
        MaterialProperties("synthetic", 1, 0, 40 / (3 * math.pi)),
        FluidProperties("empty", 0), FluidProperties("vacuum", 0),
        water_depth=2, horizontal_offset=3 * math.log(3), gravity=1,
    )


@pytest.mark.parametrize("control", [{"horizontal_tension": 30}, {"top_tension": 50}, {}])
def test_modern_vertex_and_distributions(unit_riser, control):
    analyzer = SimpleCatenaryAnalyzer()
    result = analyzer.analyze_riser(unit_riser, **control)
    assert result.arc_length == pytest.approx(4)
    assert result.horizontal_offset == pytest.approx(3 * math.log(3))
    assert result.top_tension == pytest.approx(50)
    assert result.touchdown_tension == pytest.approx(30)
    assert result.top_angle == pytest.approx(math.degrees(math.atan(.75)))
    assert result.max_curvature == pytest.approx(1 / 3)
    s, tension = analyzer.calculate_tension_along_riser(result, n_points=3)
    assert list(s) == pytest.approx([0, 2, 4])
    assert list(tension) == pytest.approx([30, math.sqrt(1300), 50])
    _, angles = analyzer.calculate_angle_along_riser(result, n_points=3)
    assert angles[0] == 0
    assert angles[-1] + result.top_angle == pytest.approx(90)


@pytest.mark.parametrize("route", ["calculator", "methods"])
@pytest.mark.parametrize("control", ["force", "angle"])
def test_legacy_vertex_overlap(route, control):
    data = {"F": 50 if control == "force" else None, "w": 10, "d": 2,
            "q": math.degrees(math.atan(.75)) if control == "angle" else None, "X": None}
    if route == "calculator":
        out = CatenaryCalculator().calculate(data)
    else:
        from digitalmodel.subsea.catenary_riser.legacy.catenaryMethods import catenaryEquation
        out = catenaryEquation(data)
    assert out["S"] == pytest.approx(4)
    assert out["X"] == pytest.approx(3 * math.log(3))
    if control == "force":
        assert out["THorizontal"] == pytest.approx(30)
        assert out["b"] == pytest.approx(1 / 3)
    else:
        assert out["BendRadius"] == pytest.approx(3)


def test_route_inventory_has_output_evidence():
    routes = route_conventions()
    assert len(routes) == 9
    analytical = [r for r in routes if r["route"].startswith("simple_")
                  or r["route"] in {"legacy_force", "legacy_angle", "installation_sections"}]
    assert all(r["units"] == "m, N, N/m, degrees" for r in analytical)
    assert all(r["evidence"] and r["origin"] and r["force_sign"] for r in routes)
    assert all("phase" in r for r in routes)
    assert all(set(r) == set(routes[0]) for r in routes)
    assert {r["status"] for r in routes} == {"TESTED", "QUARANTINED", "NOT_EVALUATED"}


def test_arbitrary_end_boundary_condition_is_refused(unit_riser):
    with pytest.raises(NotImplementedError, match="horizontal_tangent_vertex"):
        SimpleCatenaryAnalyzer().analyze_riser(
            unit_riser, horizontal_tension=30, boundary_condition="two_supported_ends",
        )


def test_nearly_horizontal_span_does_not_lose_the_height(unit_riser):
    """Synthetic conditioning case a=1e16 m, d=2 m, w=10 N/m.

    From cosh(u)=1+u²/2+O(u⁴), x=sqrt(2ad)(1+O(d/a))=2e8 m.
    The series correction is below floating precision for this input. Forming
    acosh(1+d/a) directly instead gives a span error of several percent.
    This is a numerical stress case, not an installation configuration.
    """
    riser = replace(unit_riser, length=1e9, horizontal_offset=None)
    output = SimpleCatenaryAnalyzer().analyze_riser(riser, horizontal_tension=1e17)
    assert output.horizontal_offset == pytest.approx(2e8, rel=1e-12)
    assert output.arc_length == pytest.approx(2e8, rel=1e-12)
    legacy = CatenaryCalculator().calculate({"F": 1e17 + 20, "w": 10, "d": 2})
    assert legacy["X"] == pytest.approx(2e8, rel=1e-12)


def test_every_section_six_claim_has_a_disposition():
    root = Path(__file__).resolve().parents[3]
    docs = root / "src/digitalmodel/subsea/catenary_riser/docs"
    section = (docs / "agent-pack.md").read_text(encoding="utf-8").split("## 6.")[1].split("## 7.")[0]
    claims = [line.split("|")[1].strip() for line in section.splitlines()
              if line.startswith("| `") or line.startswith("| Legacy ")
              or line.startswith("| Conflicting ") or line.startswith("| Distinct ")
              or line.startswith("| README ")]
    records = json.loads((docs / "qualification.json").read_text(encoding="utf-8"))["claims"]
    assert claims
    assert [r["claim"] for r in records] == claims
    assert all(r["status"] in {"TESTED", "NOT_EVALUATED"} for r in records)
    assert all(r["reason"] for r in records)
    assert all(r.get("tests") for r in records if r["status"] == "TESTED")
    assert len(records) == 86  # Historical observations, not a numerical acceptance limit.
    for record in records:
        for node in record.get("tests", []):
            file, *names = node.split("::")
            source = ast.parse((root / "tests/subsea/catenary_riser" / file).read_text(encoding="utf-8"))
            for name in names:
                source = next(n for n in source.body
                              if isinstance(n, (ast.FunctionDef, ast.ClassDef)) and n.name == name)


@pytest.mark.parametrize("claim_prefix,node", [
    ("Legacy lazy-wave vertical force",
     "test_static_reconciliation.py::test_legacy_lazy_wave_vertical_force_matches_equilibrium"),
    ("`models.py:243`", "test_input_conditioning.py::test_coated_module_gravity_hand_balance"),
    ("`models.py:433`", "test_input_conditioning.py::test_fluid_aliases_preserve_preset_identity"),
    ("`report.py:147`", "test_report_evidence.py::test_report_defaults_preserve_missing_evidence"),
    ("`report.py:190`", "test_report_evidence.py::test_report_defaults_preserve_missing_evidence"),
    ("`report.py:213`", "test_report_evidence.py::test_report_defaults_preserve_missing_evidence"),
    ("`report.py:155`", "test_report_evidence.py::test_report_defaults_preserve_missing_evidence"),
])
def test_qualification_cites_direct_behavioral_evidence(claim_prefix, node):
    """Protect audited bindings; AST name resolution alone is not coverage."""
    root = Path(__file__).resolve().parents[3]
    path = root / "src/digitalmodel/subsea/catenary_riser/docs/qualification.json"
    records = json.loads(path.read_text(encoding="utf-8"))["claims"]
    record, = [r for r in records if r["claim"].startswith(claim_prefix)]
    assert record["status"] == "TESTED"
    assert node in record["tests"]


def test_broader_route_qualification_is_not_inferred_from_vertex_overlap():
    root = Path(__file__).resolve().parents[3]
    path = root / "src/digitalmodel/subsea/catenary_riser/docs/qualification.json"
    records = json.loads(path.read_text(encoding="utf-8"))["claims"]
    record, = [r for r in records if r["claim"].startswith("Distinct catenary routes")]
    assert record["status"] == "NOT_EVALUATED"
    assert "tests" not in record


def test_readme_example_preserves_lazy_wave_quarantine():
    root = Path(__file__).resolve().parents[3]
    readme = (root / "src/digitalmodel/subsea/catenary_riser/README.md").read_text(encoding="utf-8")
    assert "LazyWaveAnalyzer.analyze remains quarantined and raises NotImplementedError" in readme
    example = readme.split("```python\n", 1)[1].split("```", 1)[0]
    calls = [n for n in ast.walk(ast.parse(example)) if isinstance(n, ast.Call)]
    assert not any(isinstance(n.func, ast.Attribute) and n.func.attr == "analyze" for n in calls)


def test_native_export_conventions_do_not_inherit_analytical_claims():
    """No native units, datum, phase or force convention has been qualified."""
    record, = [r for r in route_conventions() if r["route"] == "legacy_exports"]
    assert record["status"] == "NOT_EVALUATED"
    for field in ("units", "axes", "origin", "angle", "force_sign", "phase"):
        assert record[field].startswith("NOT_EVALUATED"), field


@pytest.mark.parametrize("route", ["calculator", "methods"])
@pytest.mark.parametrize("q", [None, 10])
def test_legacy_force_metadata_does_not_promise_an_angle(route, q):
    data = {"F": 50, "w": 10, "d": 2}
    if q is not None:
        data["q"] = q
    if route == "calculator":
        result = CatenaryCalculator().calculate(data)
    else:
        from digitalmodel.subsea.catenary_riser.legacy.catenaryMethods import catenaryEquation
        result = catenaryEquation(data)
    assert result["THorizontal"] == pytest.approx(30)
    # Hand balance: H=50-10*2=30, a=3, S=sqrt(2*(2+2*3))=4, X=3*ln(3).
    assert result["S"] == pytest.approx(4)
    assert result["X"] == pytest.approx(3 * math.log(3))
    if q is None:
        assert "q" not in result
    else:
        assert result["q"] == 10
    record, = [r for r in route_conventions() if r["route"] == "legacy_force"]
    assert record["angle"] == "not returned; q is retained input only when F, w and d are supplied"
    assert record["phase"] == "NOT_APPLICABLE; static calculation"


@pytest.mark.parametrize("control", [{"horizontal_tension": 30}, {"top_tension": 50}, {}])
@pytest.mark.parametrize("hangoff_depth", [0, 5])
def test_legacy_simple_plot_matches_modern_vertex_frame(unit_riser, monkeypatch, control, hangoff_depth):
    """Three hand points establish reflection, vertical datum and metre scale.

    For a=3, cosh(ln(3)/2)=2/sqrt(3). The midspan elevation above
    touchdown is 2*sqrt(3)-3 m, independently of either package route.
    """
    from digitalmodel.subsea.catenary_riser.legacy import catenaryMethods as module
    plots = []
    monkeypatch.setattr(module, "genericPlot", plots.append)
    result = SimpleCatenaryAnalyzer().analyze_riser(unit_riser, **control)
    legacy = CatenaryCalculator().calculate({"d": 2, "q": result.top_angle})
    data = {"catenaryResult": legacy,
            "commonDefinition": {"HangoffBelowMeanSeaLevel": hangoff_depth},
            "Analysis": {"result_folder": "", "file_name": "unused"}}
    module.simple_catenary_plot(data, spacing=2)
    assert len(plots) == 1
    assert plots[0]["ylabel"] == "Elevation relative to mean sea level [m]"
    points = data["catenaryResult"]["PlotData"]
    assert points["X"] == pytest.approx([0, 1.5 * math.log(3), 3 * math.log(3)])
    assert points["Y"] == pytest.approx([
        -hangoff_depth, 2 * math.sqrt(3) - 5 - hangoff_depth, -2 - hangoff_depth,
    ])
    # Reflect horizontal direction and translate the MSL ordinate to the vertex.
    vertex_x = [result.horizontal_offset - x for x in points["X"]]
    vertex_z = [y + hangoff_depth + result.water_depth for y in points["Y"]]
    assert vertex_x == pytest.approx([3 * math.log(3), 1.5 * math.log(3), 0])
    assert vertex_z == pytest.approx([2, 2 * math.sqrt(3) - 3, 0])
    record, = [r for r in route_conventions() if r["route"] == "legacy_simple_plot"]
    assert record["units"] == "m"
    assert record["origin"] == "X=0 at hang-off; Y=0 at mean sea level"
    assert record["phase"] == "NOT_APPLICABLE; static calculation"


@pytest.mark.parametrize("label,expected", [
    (None, "Distance from seabed [m]"),
    ("Elevation relative to mean sea level [m]", "Elevation relative to mean sea level [m]"),
])
def test_generic_plot_uses_requested_datum_and_preserves_default(label, expected):
    import matplotlib.pyplot as plt
    from digitalmodel.subsea.catenary_riser.legacy.catenaryMethods import genericPlot

    data = {"X": [0, 1], "Y": [-5, -7], "label": None, "SaveAndShow": False}
    if label is not None:
        data["ylabel"] = label
    figure, axes = plt.subplots()
    try:
        genericPlot(data)
        assert axes.get_ylabel() == expected
    finally:
        plt.close(figure)


def test_simple_plot_metadata_records_angle_input_precondition():
    record, = [r for r in route_conventions() if r["route"] == "legacy_simple_plot"]
    assert "requires legacy_angle result with BendRadius" in record["evidence"]
    assert "legacy_force output raises KeyError" in record["evidence"]


@pytest.mark.parametrize("route", ["calculator", "methods"])
def test_simple_plot_refuses_force_output_before_plotting(route, monkeypatch, tmp_path):
    from digitalmodel.subsea.catenary_riser.legacy import catenaryMethods as module

    data = {"F": 50, "w": 10, "d": 2}
    if route == "calculator":
        result = CatenaryCalculator().calculate(data)
    else:
        result = module.catenaryEquation(data)
    plots = []
    monkeypatch.setattr(module, "genericPlot", plots.append)
    monkeypatch.chdir(tmp_path)
    with pytest.raises(KeyError, match="BendRadius"):
        module.simple_catenary_plot({
            "catenaryResult": result,
            "commonDefinition": {"HangoffBelowMeanSeaLevel": 5},
            "Analysis": {"result_folder": "", "file_name": "unused"},
        }, spacing=2)
    assert plots == []
    assert list(tmp_path.iterdir()) == []


# Hand case (module docstring): a=3 m, d=2 m, so sin(q)=a/(a+d)=3/5 from
# vertical, S=4 m and X=3 ln(3) m. With w=10 N/m, F=H+w*d=30+20=50 N.
_Q_HAND = math.degrees(math.asin(0.6))


def _legacy_equation(data):
    from digitalmodel.subsea.catenary_riser.legacy.catenaryMethods import catenaryEquation

    with pytest.warns(DeprecationWarning):
        return catenaryEquation(data)


def test_legacy_force_without_weight_uses_the_angle_route():
    # #2756: the wrapper used to select its force branch on F alone and
    # raised KeyError('w'). It now matches the adapter: F and w select force.
    result = _legacy_equation({"F": 50, "d": 2, "q": _Q_HAND, "X": None})
    assert result["BendRadius"] == pytest.approx(3, rel=1e-12)
    assert result["S"] == pytest.approx(4, rel=1e-12)
    assert result["X"] == pytest.approx(3 * math.log(3), rel=1e-12)
    assert result["F"] == 50  # retained input, not a calculated force
    assert "THorizontal" not in result


def test_legacy_force_with_weight_still_uses_the_force_route():
    result = _legacy_equation({"F": 50, "w": 10, "d": 2, "q": None, "X": None})
    assert result["THorizontal"] == pytest.approx(30, rel=1e-12)
    assert result["S"] == pytest.approx(4, rel=1e-12)
    assert result["W"] == pytest.approx(40, rel=1e-12)


def test_legacy_force_without_weight_or_angle_fails_loudly():
    with pytest.raises(ValueError, match="provide force, weight and depth"):
        _legacy_equation({"F": 50, "d": 2, "q": None, "X": None})


def test_legacy_sweep_completes_with_an_axial_line_force():
    from digitalmodel.subsea.catenary_riser.legacy.catenaryMethods import (
        gethorizontalDistanceHangofftoTDPrange,
    )
    # The legacy caller passes axialLineForce with no weight; the sweep must
    # complete on the angle route. Target X=3 ln(3) m at d=2 m needs
    # q=36.87 degrees, inside the 45 degree default grid.
    cfg = {"simpleCatenaryDefinition": {"verticalDistance": 2, "axialLineForce": 50,
        "horizontalDistanceHangofftoTDP": {"range": [3 * math.log(3)]}},
        "catenaryResult": {"X": 1, "q": 40},
        "commonDefinition": {"TDPToAnchor": {"SCR": 200}, "LengthBeforeHangoff": 0}}
    with pytest.warns(DeprecationWarning):
        rows = gethorizontalDistanceHangofftoTDPrange(cfg)
    assert rows[0]["q"] == pytest.approx(_Q_HAND, abs=0.01)
    assert rows[0]["S"] == pytest.approx(4, abs=0.01)
    assert rows[0]["BendRadius"] == pytest.approx(3, abs=0.01)


_BAD = [True, np.True_, math.nan, math.inf, -1.0, 0, "2", complex(2, 0),
        datetime(2026, 1, 1), timedelta(1), np.ma.masked]


@pytest.mark.parametrize("bad", _BAD, ids=repr)
@pytest.mark.parametrize("key", ["F", "w", "d"])
def test_legacy_force_route_refuses_non_physical_inputs(key, bad):
    data = {"F": 50.0, "w": 10.0, "d": 2.0}
    data[key] = bad
    # The message names the refused input, so the test cannot pass on F <= w*d.
    with pytest.raises((TypeError, ValueError), match=rf"\b{key} must be"):
        CatenaryCalculator().calculate(data)


@pytest.mark.parametrize("bad", _BAD + [90.0], ids=repr)
@pytest.mark.parametrize("key", ["q", "d"])
def test_legacy_angle_route_refuses_non_physical_inputs(key, bad):
    data = {"q": _Q_HAND, "d": 2.0}
    data[key] = bad
    if key == "d" and bad == 90.0:
        pytest.skip("90 m is a valid depth")
    with pytest.raises((TypeError, ValueError), match=rf"^{key} must be"):
        CatenaryCalculator().calculate(data)


def test_legacy_routes_accept_numpy_integer_inputs():
    force = CatenaryCalculator().calculate(
        {"F": np.int32(50), "w": np.int32(10), "d": np.int32(2)})
    assert force["S"] == pytest.approx(4, rel=1e-12)
    angle = CatenaryCalculator().calculate({"q": np.float32(_Q_HAND), "d": np.int32(2)})
    assert angle["BendRadius"] == pytest.approx(3, rel=1e-6)


@pytest.mark.parametrize("key,base", [
    ("F", {"d": 2, "q": 30}), ("F", {"w": 10, "d": 2}),
    ("w", {"F": 50, "d": 2}), ("d", {"F": 50, "w": 10}),
    ("q", {"d": 2}), ("q", {"F": 50, "w": 10, "d": 2}),
])
@pytest.mark.parametrize("bad", [
    True, False, np.bool_(True), math.nan, math.inf, -1.0, 0, "50", 1 + 0j,
    np.ma.masked, timedelta(seconds=1), datetime(2026, 1, 1),
])
def test_legacy_equation_refuses_every_bad_supplied_input(key, base, bad):
    from digitalmodel.subsea.catenary_riser.legacy.catenaryMethods import catenaryEquation

    with pytest.raises((TypeError, ValueError), match=f"data\\.{key}"):
        catenaryEquation({**base, key: bad})


@pytest.mark.parametrize("base", [{"d": 2}, {"F": 50, "w": 10, "d": 2}])
def test_legacy_equation_refuses_a_right_angle_on_either_route(base):
    from digitalmodel.subsea.catenary_riser.legacy.catenaryMethods import catenaryEquation

    with pytest.raises(ValueError, match=r"data\.q"):
        catenaryEquation({**base, "q": 90.0})


def test_legacy_equation_accepts_numpy_integers():
    from digitalmodel.subsea.catenary_riser.legacy.catenaryMethods import catenaryEquation

    with pytest.warns(DeprecationWarning):
        result = catenaryEquation({"F": np.int32(50), "w": np.int64(10), "d": np.int32(2)})
    # Hand balance: H=50-10*2=30, a=3, S=4, X=3 ln(3), W=w*S=40.
    assert result["S"] == pytest.approx(4)
    assert result["X"] == pytest.approx(3 * math.log(3))
    assert result["W"] == pytest.approx(40)
