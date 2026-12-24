"""A01 generic spec against its independent export, offline (#518).

The semantic report uses its own default tolerances. This comparison makes
no claim about native loading or response.
"""

from copy import deepcopy
from hashlib import sha256
from pathlib import Path

import pytest

from digitalmodel.solvers.orcaflex.format_converter.single_to_spec import (
    SingleToSpecConverter,
)
from digitalmodel.solvers.orcaflex.format_converter.spec_to_single import (
    SpecToSingleConverter,
)
from digitalmodel.solvers.orcaflex.modular_generator import ModularModelGenerator
from scripts.semantic_validate import load_modular, load_monolithic, validate

CASE = (Path(__file__).resolve().parents[4]
        / "docs/domains/orcaflex/library/model_library/a01_catenary_riser")
SPEC = CASE / "spec.yml"
EXPORT = CASE / "monolithic/A01 Catenary riser.yml"
PRESERVED = {"VariableData", "VesselTypes", "LineTypes", "Vessels", "Lines"}
VIEWS = {
    "DefaultShadedFillMode", "DefaultShadedProjectionMode", "DefaultViewAzimuth",
    "DefaultViewCentre", "DefaultViewElevation", "DefaultViewMode", "DefaultViewSize",
}


@pytest.fixture(scope="module")
def models(tmp_path_factory):
    def fingerprints():
        return {p: sha256(p.read_bytes()).digest() for p in (SPEC, EXPORT)}

    before = fingerprints()
    out = tmp_path_factory.mktemp("generic-a01")
    source = load_monolithic(EXPORT)
    spec = load_monolithic(SPEC)
    assert spec["metadata"]["structure"] == "generic"
    assert spec["generic"]["line_types"][0]["outer_diameter"] == 0.3556
    assert source["LineTypes"][0]["OD"] == 0.3556
    target = out / "generated.yml"
    report = SpecToSingleConverter().convert(SPEC, target)
    assert report.success, report.warnings
    ModularModelGenerator(SPEC).generate(out / "modular")
    yield source, load_monolithic(target), load_modular(out / "modular")
    assert fingerprints() == before


def _details(results):
    lines = []
    for section in results:
        for name in section.missing_objects:
            lines.append(f"{section.name}/{name} missing")
        for name in section.extra_objects:
            lines.append(f"{section.name}/{name} extra")
        for node in (section, *section.objects, *section.nested_categories.values()):
            path = section.name if node is section else f"{section.name}/{node.name}"
            for diff in (*node.diffs, *node.missing_in_mod, *node.extra_in_mod):
                lines.append(f"{path}/{diff.key} {diff.significance} "
                             f"{diff.mono_val!r} -> {diff.mod_val!r}")
    return "\n".join(lines)


@pytest.mark.parametrize("route", [1, 2], ids=["single", "modular"])
def test_generic_a01_only_documented_omissions(models, route):
    source, generated = models[0], models[route]
    sections = {s.name: s for s in validate(source, generated)}
    details = _details(sections.values())
    assert set(source) == set(sections) == PRESERVED | {"General", "Groups", "Environment"}
    assert set(generated) == set(source) - {"Groups"}, details
    assert {s.name for s in sections.values() if not s.has_diffs} == PRESERVED, details
    for name in PRESERVED:
        s = sections[name]
        assert s.total_mono == s.total_mod > 0 and s.matches > 0, details
    assert not any(s.has_significant_diffs for s in sections.values()), details
    for name, keys, kind in (
        ("General", VIEWS, "cosmetic"),
        ("Groups", {"Structure", "State"}, "cosmetic"),
        ("Environment", {"VerticalWindVariationFactor"}, "intentional_omission"),
    ):
        s = sections[name]
        assert not s.diffs and not s.extra_in_mod, details
        assert {d.key: d.significance for d in s.missing_in_mod} == dict.fromkeys(keys, kind), details
    assert generated["General"]["RestartStateRecordingTest"] == ""
    env = generated["Environment"]
    assert env["WindType"] == "Constant"
    assert env["SeabedOriginDepth"] == 100
    assert env["RefCurrentSpeed"] == 0.7
    assert env["WaveTrains"][0]["WaveHeight"] == 6
    assert env["WaveTrains"][0]["WavePeriod"] == 7


def test_generic_a01_reverse_boundary(models, tmp_path):
    report = SingleToSpecConverter().convert(EXPORT, tmp_path / "extracted.yml")
    assert report.success and report.is_best_effort
    assert report.confidence == 0.88
    assert set(report.unmapped_sections) == {
        "VesselTypes", "LineTypes", "Vessels", "Lines", "Groups",
    }


def test_generic_a01_detects_changed_inputs(models):
    source, generated, _ = models
    changed = deepcopy(generated)
    changed["LineTypes"][0]["OD"] = 0.36
    changed["Vessels"] = []
    drag = changed["VariableData"]["Dragcoefficient"][0]
    drag["IndependentValue, DependentValue"][0][1] = 1.3
    changed["General"]["RestartStateRecordingTest"] = None
    results = {s.name: s for s in validate(source, changed) if s.has_significant_diffs}
    assert set(results) == {"LineTypes", "Vessels", "VariableData", "General"}
    assert results["Vessels"].missing_objects == ["FPSO"]
    assert [d.key for d in results["General"].diffs] == ["RestartStateRecordingTest"]
    line = results["LineTypes"].objects[0]
    assert [(d.key, d.significance) for d in line.diffs] == [("OD", "significant")]
    category = results["VariableData"].nested_categories["Dragcoefficient"]
    assert [(d.key, d.significance) for d in category.diffs] == [
        ("Generic Drag.IndependentValue, DependentValue", "significant"),
    ]


def test_generic_a01_position_widening_is_allowed(models):
    source, generated, _ = models
    before = deepcopy(source["Vessels"])
    after = deepcopy(generated["Vessels"])
    assert before[0]["InitialPosition"] == after[0]["InitialPosition"] == [-35, 0, 0]
    before[0]["InitialPosition"] = [-35, 0, 0]
    after[0]["InitialPosition"] = [-35.0, 0.0, 0.0]
    result, = validate({"Vessels": before}, {"Vessels": after})
    assert not result.has_diffs, _details([result])
