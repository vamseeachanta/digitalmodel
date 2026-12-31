"""Wall thickness analyzer regressions for digitalmodel issue 4277."""

import pytest

from digitalmodel.structural.analysis import wall_thickness as wt
from digitalmodel.structural.analysis.wall_thickness_compare_workflow import (
    build_compare_note,
    run_wall_thickness_compare,
)
from digitalmodel.subsea.riser.riser_case_screening import (
    RiserLoadCase,
    build_calc_note,
    run_riser_screening,
    screen_riser_cases,
)


@pytest.fixture(params=["wall_thickness_compare", "riser_screening"])
def assessment_route(request, tmp_path):
    route = request.param
    section = {
        "geometry": {"outer_diameter": 0.4, "wall_thickness": 0.02},
        "material": {"smys": 448e6, "smts": 531e6},
        "output_dir": str(tmp_path),
    }
    loads = {"internal_pressure": 25e6, "external_pressure": 5e6}
    if route == "wall_thickness_compare":
        section.update(codes=["DNV-ST-F101"], loads=loads)
        run = run_wall_thickness_compare
    else:
        section.update(code="DNV-ST-F101", load_cases=[{"name": "operating", **loads}])
        run = run_riser_screening
    return route, section, run


@pytest.mark.parametrize("field", ["fabrication_type", "fabrication_tolerance"])
def test_item19_route_uses_section_input(assessment_route, field):
    route, section, run = assessment_route
    if field == "fabrication_type":
        section["material"][field] = "uoe"
    else:
        section["geometry"][field] = 0.0
    fabrication_type = wt.FabricationType(section["material"].get("fabrication_type", "seamless"))
    expected = wt.WallThicknessAnalyzer(
        wt.PipeGeometry(**section["geometry"]),
        wt.PipeMaterial(
            "unspecified", 448e6, 531e6,
            fabrication_type=fabrication_type,
        ),
        wt.DesignLoads(internal_pressure=25e6, external_pressure=5e6),
        wt.DesignFactors(),
        code=wt.DesignCode.DNV_ST_F101,
    ).perform_analysis()
    result = run({route: section})[route]["result"]
    rows = result["codes"] if route == "wall_thickness_compare" else result["cases"]
    assert rows[0]["checks"] == pytest.approx(expected.checks)


@pytest.mark.parametrize("section_key", ["geometry", "material"])
def test_item19_route_rejects_unknown_key(assessment_route, section_key):
    route, section, run = assessment_route
    section[section_key]["misspelled_field"] = 0
    with pytest.raises((TypeError, ValueError), match="misspelled_field"):
        run({route: section})


def test_item56_route_rejects_empty_request(assessment_route):
    route, section, run = assessment_route
    section["codes" if route == "wall_thickness_compare" else "load_cases"] = []
    with pytest.raises(ValueError, match="(?i)code|case"):
        run({route: section})
    assert "result" not in section


@pytest.mark.parametrize("report", ["comparison", "riser"])
def test_item56_note_rejects_empty_results(report):
    geometry = wt.PipeGeometry(0.4, 0.02)
    material = wt.PipeMaterial("X65", 448e6, 531e6)
    with pytest.raises(ValueError, match="(?i)code|case|result"):
        if report == "comparison":
            build_compare_note(geometry, material, wt.DesignLoads(), [], "Empty comparison")
        else:
            build_calc_note(geometry, material, wt.DesignCode.DNV_ST_F101, [], "Empty screening")


def audit_analyzer(code=wt.DesignCode.DNV_ST_F101, edition=None):
    """Use the 273.05 mm X65 pipe and pressure case from the audit."""
    return wt.WallThicknessAnalyzer(
        wt.PipeGeometry(0.27305, 0.0214, corrosion_allowance=0.001),
        wt.PipeMaterial("X65", 448e6, 531e6),
        wt.DesignLoads(internal_pressure=25e6, external_pressure=5e6),
        wt.DesignFactors(wt.SafetyClass.HIGH),
        code=code,
        edition=edition,
    )


@pytest.mark.parametrize(
    "code, edition, reference",
    [
        # #1588: the legacy 2007 key runs as, and names, the checked 2013 edition.
        (wt.DesignCode.DNV_ST_F101, 2007, "DNV-OS-F101 (2013)"),
        (wt.DesignCode.API_RP_1111, 1999, "API RP 1111 (1999)"),
    ],
)
def test_item11_selected_reference(code, edition, reference):
    assert audit_analyzer(code, edition).perform_analysis().code_reference == reference


def test_item12_unsupported_fixed_edition():
    code = wt.DesignCode.DNV_ST_F201
    for year in (2020, 2021):
        assert audit_analyzer(code, year).perform_analysis().code_reference == (
            "DNV-ST-F201 (January 2020, amended October 2021)"
        )
    with pytest.raises(ValueError, match="1800"):
        audit_analyzer(code, 1800).perform_analysis()


def test_item12_constructor_error_propagates(monkeypatch):
    from digitalmodel.structural.analysis.wall_thickness_codes import (
        ApiRp1111Strategy,
        CODE_REGISTRY,
    )

    class BrokenStrategy(ApiRp1111Strategy):
        def __init__(self, edition=None):
            if edition is not None:
                raise TypeError("constructor failure")
            super().__init__()

    monkeypatch.setitem(CODE_REGISTRY, wt.DesignCode.API_RP_1111, BrokenStrategy)
    with pytest.raises(TypeError, match="constructor failure"):
        audit_analyzer(wt.DesignCode.API_RP_1111, 1999).perform_analysis()


def test_item13_direct_propagation_matches_selected_strategy():
    analyzer = audit_analyzer(wt.DesignCode.API_RP_1111, 1999)
    direct, details = analyzer.check_api_propagation()
    result = analyzer.perform_analysis()
    assert direct == result.checks["propagation"]
    assert details == result.details["propagation"]


@pytest.mark.parametrize("field", ["internal_pressure", "external_pressure", "bending_moment", "effective_tension"])
@pytest.mark.parametrize("value", [float("nan"), float("inf"), -float("inf")])
def test_item17_rejects_nonfinite_load(field, value):
    with pytest.raises(ValueError, match=field):
        wt.DesignLoads(**{field: value})


@pytest.mark.parametrize("value", [float("nan"), -float("inf")])
def test_item17_rejects_nonfinite_check(monkeypatch, value):
    from digitalmodel.structural.analysis.wall_thickness_codes import DnvStF101Strategy

    def invalid_checks(self, geometry, material, loads, factors):
        return {"pressure_containment": (0.0, {}), "combined_loading": (value, {})}

    monkeypatch.setattr(DnvStF101Strategy, "run_checks", invalid_checks)
    with pytest.raises(ValueError, match="combined_loading"):
        audit_analyzer().perform_analysis()


@pytest.mark.parametrize("code", [wt.DesignCode.DNV_ST_F101, wt.DesignCode.API_RP_1111])
@pytest.mark.parametrize("allowance", [0.0214, 0.022])
def test_item18_requires_positive_remaining_wall(code, allowance):
    geometry = wt.PipeGeometry(0.27305, 0.0214, corrosion_allowance=allowance)
    material = wt.PipeMaterial("X65", 448e6, 531e6)
    loads = wt.DesignLoads(internal_pressure=25e6, external_pressure=5e6)
    factors = wt.DesignFactors()
    with pytest.raises(ValueError, match="(?i)corrosion|remaining wall"):
        wt.WallThicknessAnalyzer(geometry, material, loads, factors, code).perform_analysis()


def test_item17_positive_infinite_check_fails(monkeypatch):
    from digitalmodel.structural.analysis.wall_thickness_codes import DnvStF101Strategy

    def unbounded_checks(self, geometry, material, loads, factors):
        return {"pressure_containment": (0.0, {}), "combined_loading": (float("inf"), {})}

    monkeypatch.setattr(DnvStF101Strategy, "run_checks", unbounded_checks)
    result = audit_analyzer().perform_analysis()
    assert result.is_safe is False
    assert result.governing_check == "combined_loading"


def test_item17_revalidates_loads_before_analysis():
    analyzer = audit_analyzer(wt.DesignCode.API_RP_1111)
    analyzer.loads.bending_moment = float("nan")
    with pytest.raises(ValueError, match="bending_moment"):
        analyzer.perform_analysis()


def test_item17_screening_rejects_nan_check():
    pipe = audit_analyzer()
    pipe.material.youngs_modulus = float("nan")
    case = RiserLoadCase("normal", "operating", internal_pressure=25e6, external_pressure=5e6)
    with pytest.raises(ValueError, match="collapse"):
        screen_riser_cases(pipe.geometry, pipe.material, [case])


def test_item18_screening_requires_remaining_wall():
    pipe = audit_analyzer()
    geometry = wt.PipeGeometry(0.27305, 0.0214, corrosion_allowance=0.0214)
    case = RiserLoadCase("normal", "operating", internal_pressure=25e6, external_pressure=5e6)
    with pytest.raises(ValueError, match="(?i)corrosion|remaining wall"):
        screen_riser_cases(geometry, pipe.material, [case])


@pytest.mark.parametrize("check", ["check_api_burst", "check_api_collapse", "check_api_propagation"])
def test_item18_direct_rechecks_updated_geometry(check):
    analyzer = audit_analyzer(wt.DesignCode.API_RP_1111, 1999)
    analyzer.geometry.corrosion_allowance = analyzer.geometry.wall_thickness
    with pytest.raises(ValueError, match="(?i)corrosion|remaining wall"):
        getattr(analyzer, check)()


# Fail-open audit 2026-12-22: DesignLoads(internal_pressure=-80e6) gave is_safe=True
# with zero utilisation under five codes; True was read as 1 Pa and was safe.
@pytest.mark.parametrize("loads", [
    {"internal_pressure": -80e6},
    {"external_pressure": -80e6},
    {"internal_pressure": 25e6, "external_pressure": -1.0},
])
def test_negative_pressure_is_refused(loads):
    with pytest.raises(ValueError, match="must not be negative"):
        wt.DesignLoads(**loads)


@pytest.mark.parametrize("name", [
    "internal_pressure", "external_pressure", "bending_moment", "effective_tension",
])
@pytest.mark.parametrize("value", [True, False])
def test_bool_load_is_refused(name, value):
    with pytest.raises(TypeError, match=name):
        wt.DesignLoads(**{name: value})


def test_signed_moment_and_tension_still_accepted():
    loads = wt.DesignLoads(internal_pressure=10e6, external_pressure=5e6,
                           bending_moment=-2e5, effective_tension=-1e6)
    assert loads.bending_moment == -2e5 and loads.effective_tension == -1e6


def test_f201_clause_mapping_marked_assumed():
    """The catalogue confirms the edition only; clause locators stay assumed."""
    from pathlib import Path

    import yaml

    manifest = Path(wt.__file__).parent / "wall_thickness_codes" / "manifest.yaml"
    entries = [e for e in yaml.safe_load(manifest.read_text(encoding="utf-8"))["functions"]
               if e["name"].startswith("DnvStF201Strategy.")]
    assert len(entries) == 2
    assert all(e.get("clause_basis", "").startswith("assumed:") for e in entries)
