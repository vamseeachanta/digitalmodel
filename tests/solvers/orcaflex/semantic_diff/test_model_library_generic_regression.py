# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Generic-track library regression through scripts/semantic_validate.py (#518).

The pass-through spec of the a01 catenary riser is forward-generated and all
eight original sections are compared with the script's own ``validate`` at its
default tolerances. This establishes YAML-level parity only, not native
loadability or physical equivalence. Values below are recorded example inputs
and test perturbations, not engineering constants.
"""

import sys
from copy import deepcopy
from hashlib import sha256
from pathlib import Path

import pytest
import yaml

from digitalmodel.solvers.orcaflex.format_converter.spec_to_single import (
    SpecToSingleConverter,
)

REPO_ROOT = Path(__file__).resolve().parents[4]
sys.path.insert(0, str(REPO_ROOT / "scripts"))

from semantic_validate import load_monolithic, validate  # type: ignore  # noqa: E402

CASE = "a01_catenary_riser"
CASE_DIR = REPO_ROOT / "docs/domains/orcaflex/library/model_library" / CASE
SECTIONS = {
    "General",
    "VariableData",
    "Environment",
    "VesselTypes",
    "LineTypes",
    "Vessels",
    "Lines",
    "Groups",
}
EXACT = ("VariableData", "VesselTypes", "LineTypes", "Vessels", "Lines")
VIEW_KEYS = {
    "DefaultShadedFillMode",
    "DefaultShadedProjectionMode",
    "DefaultViewAzimuth",
    "DefaultViewCentre",
    "DefaultViewElevation",
    "DefaultViewMode",
    "DefaultViewSize",
}


def _required_file(path: Path) -> Path:
    assert path.is_file(), f"{CASE}: required library file missing: {path.name}"
    return path


@pytest.fixture
def library_inputs():
    """Require the inputs and check their bytes after every consumer."""
    paths = (
        _required_file(CASE_DIR / "monolithic" / "A01 Catenary riser.yml"),
        _required_file(CASE_DIR / "spec.yml"),
    )
    before = {path: sha256(path.read_bytes()).hexdigest() for path in paths}
    yield paths
    for path, digest in before.items():
        assert sha256(path.read_bytes()).hexdigest() == digest, (
            f"{CASE}: library input changed: {path.name}"
        )


@pytest.fixture
def original(library_inputs):
    return load_monolithic(library_inputs[0])


@pytest.fixture
def generated(library_inputs, tmp_path):
    target = tmp_path / "generated.yml"
    report = SpecToSingleConverter().convert(library_inputs[1], target)
    assert report.success, f"{CASE}: generation failed: {report}"
    return load_monolithic(target)


def _results(original, generated):
    return {r.name: r for r in validate(original, generated)}


@pytest.fixture
def results(original, generated):
    return _results(original, generated)


def _listing(result) -> str:
    """Every difference as section/object/key: significance; before; after."""
    lines = []

    def add(owner, diffs):
        for d in diffs:
            lines.append(
                f"{owner}/{d.key}: {d.significance}; {d.mono_val!r}; {d.mod_val!r}"
            )

    add(result.name, result.diffs + result.missing_in_mod + result.extra_in_mod)
    for obj in result.objects:
        add(
            f"{result.name}/{obj.name}",
            obj.diffs + obj.missing_in_mod + obj.extra_in_mod,
        )
    for name, category in result.nested_categories.items():
        add(
            f"{result.name}/{name}",
            category.diffs + category.missing_in_mod + category.extra_in_mod,
        )
    lines += [f"{result.name}/{n}: missing object" for n in result.missing_objects]
    lines += [f"{result.name}/{n}: extra object" for n in result.extra_objects]
    return "\n".join(lines) or f"{result.name}: no differences"


def test_inputs_are_the_generic_pass_through_case(library_inputs, original):
    spec = yaml.safe_load(library_inputs[1].read_text(encoding="utf-8"))
    assert set(original) == SECTIONS
    assert spec["metadata"]["structure"] == "generic"
    generic = spec["generic"]
    for field in (
        "vessel_types",
        "line_types",
        "vessels",
        "lines",
        "variable_data_sources",
        "general_properties",
    ):
        assert generic.get(field), f"{CASE}: spec lacks {field}"
    assert "groups" not in generic
    assert original["LineTypes"][0]["OD"] == 0.3556
    assert "0.3556" in library_inputs[1].read_text(encoding="utf-8")


def test_section_sets(original, generated, results):
    assert set(results) == SECTIONS
    assert set(generated) == SECTIONS - {"Groups"}


@pytest.mark.parametrize("section", EXACT)
def test_five_sections_match_exactly(results, section):
    result = results[section]
    assert not result.has_diffs, _listing(result)
    assert not result.missing_objects and not result.extra_objects, _listing(result)
    assert result.total_mono == result.total_mod > 0
    assert result.matches > 0


def test_general_differs_only_in_cosmetic_view_keys(results):
    general = results["General"]
    assert not general.diffs and not general.extra_in_mod, _listing(general)
    assert {d.key for d in general.missing_in_mod} == VIEW_KEYS, _listing(general)
    assert {d.significance for d in general.missing_in_mod} == {"cosmetic"}, _listing(
        general
    )
    assert not general.has_significant_diffs


def test_groups_absent_and_cosmetic(generated, results):
    groups = results["Groups"]
    assert "Groups" not in generated
    assert {d.key for d in groups.missing_in_mod} == {"Structure", "State"}, _listing(
        groups
    )
    assert {d.significance for d in groups.missing_in_mod} == {"cosmetic"}, _listing(
        groups
    )
    assert not groups.has_significant_diffs


def test_environment_misses_only_vertical_wind_factor(original, generated, results):
    environment = results["Environment"]
    assert [d.key for d in environment.missing_in_mod] == [
        "VerticalWindVariationFactor"
    ], _listing(environment)
    assert not environment.diffs and not environment.extra_in_mod, _listing(environment)
    assert (
        environment.has_significant_diffs
    )  # an absent key is classed missing; stays open
    env = generated["Environment"]
    assert env["SeabedOriginDepth"] == 100
    assert (env["WaveTrains"][0]["WaveHeight"], env["WaveTrains"][0]["WavePeriod"]) == (
        6,
        7,
    )
    assert env["RefCurrentSpeed"] == 0.7


def test_only_environment_is_significant(results):
    assert {n for n, r in results.items() if r.has_significant_diffs} == {"Environment"}
    assert {n for n, r in results.items() if r.has_diffs} == {
        "General",
        "Groups",
        "Environment",
    }


def _mutated(source, edit):
    copy = deepcopy(source)
    edit(copy)
    return copy


def test_line_type_od_change_is_significant(original, generated):
    before = deepcopy(generated)
    changed = _mutated(generated, lambda g: g["LineTypes"][0].update(OD=0.36))
    result = _results(original, changed)["LineTypes"]
    diffs = [d for obj in result.objects for d in obj.diffs]
    assert [(d.key, d.significance) for d in diffs] == [("OD", "significant")], (
        _listing(result)
    )
    assert generated == before


def test_missing_vessel_is_reported(original, generated):
    changed = _mutated(
        generated,
        lambda g: g.__setitem__(
            "Vessels", [v for v in g["Vessels"] if v["Name"] != "FPSO"]
        ),
    )
    result = _results(original, changed)["Vessels"]
    assert result.missing_objects == ["FPSO"]
    assert result.has_significant_diffs


def test_drag_value_change_is_significant(original, generated):
    def edit(g):
        g["VariableData"]["Dragcoefficient"][0]["IndependentValue, DependentValue"][0][
            1
        ] = 1.3

    result = _results(original, _mutated(generated, edit))["VariableData"]
    category = result.nested_categories["Dragcoefficient"]
    assert [(d.key, d.significance) for d in category.diffs] == [
        ("Generic Drag.IndependentValue, DependentValue", "significant")
    ], _listing(result)


def test_numeric_widening_is_an_allowed_normalization(original, generated):
    ints = _mutated(
        original, lambda o: o["Vessels"][0].update(InitialPosition=[-35, 0, 0])
    )
    floats = _mutated(
        generated, lambda g: g["Vessels"][0].update(InitialPosition=[-35.0, 0.0, 0.0])
    )
    result = _results(ints, floats)["Vessels"]
    assert not result.has_diffs, _listing(result)
