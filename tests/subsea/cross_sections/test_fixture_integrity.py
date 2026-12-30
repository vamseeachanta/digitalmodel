"""Synthetic annulus and packed tube input checks."""

from collections import deque
from pathlib import Path

import numpy as np
import pytest
from ruamel.yaml import YAML

from digitalmodel.subsea.cross_sections import (
    CrossSectionDefinition, DesignMetadata, PackedComponent, UnitValue,
    dump_cross_section_fixture, load_cross_section_fixture, validate_cross_section,
)
from digitalmodel.subsea.cross_sections.calculations import calculate_annular_layer

SOURCE = dict(source_id="synthetic", source_type="project_assumption")


def pipe():
    return CrossSectionDefinition(
        id="pipe", name="pipe", family="rigid_pipeline_flowline", duty="static",
        description="wrapping 50 μm", provenance=[SOURCE],
        radial_layers=[dict(name="steel", role="wall", material="steel", provenance=SOURCE,
                            inner_diameter=dict(value=0.18, unit="m"),
                            outer_diameter=dict(value=0.20, unit="m"),
                            density=dict(value=7850, unit="kg/m^3"))],
    )


@pytest.mark.parametrize("suffix", [".json", ".yaml"])
def test_utf8_roundtrip_with_legacy_default(tmp_path, monkeypatch, suffix):
    path = tmp_path / ("pipe" + suffix)
    original = Path.open

    def legacy_open(self, mode="r", buffering=-1, encoding=None, **kwargs):
        if encoding in (None, "locale"):
            encoding = "cp1252"
        return original(self, mode, buffering, encoding, **kwargs)

    monkeypatch.setattr(Path, "open", legacy_open)
    dump_cross_section_fixture(pipe(), path)
    assert load_cross_section_fixture(path).description == "wrapping 50 μm"


def test_interrupted_yaml_keeps_original(tmp_path, monkeypatch):
    path = tmp_path / "pipe.yaml"
    dump_cross_section_fixture(pipe(), path)
    before = path.read_bytes()

    def interrupt(self, data, stream):
        stream.write("partial")
        raise OSError("write interrupted")

    monkeypatch.setattr(YAML, "dump", interrupt)
    with pytest.raises(OSError):
        dump_cross_section_fixture(pipe(), path)
    assert path.read_bytes() == before
    assert list(tmp_path.iterdir()) == [path]


@pytest.mark.parametrize("suffix", [".json", ".yaml"])
def test_edited_density_cannot_replace_valid_fixture(tmp_path, suffix):
    path = tmp_path / ("pipe" + suffix)
    section = pipe()
    dump_cross_section_fixture(section, path)
    before = path.read_bytes()
    section.radial_layers[0].density.value = float("nan")
    assert not validate_cross_section(section).is_valid
    with pytest.raises(ValueError):
        dump_cross_section_fixture(section, path)
    assert path.read_bytes() == before



@pytest.mark.parametrize("suffix", [".json", ".yaml"])
@pytest.mark.parametrize("bad", [float("nan"), None, True, -1.0])
def test_edited_nested_model_in_mapping_cannot_replace_fixture(tmp_path, suffix, bad):
    path = tmp_path / ("pipe" + suffix)
    section = pipe()
    dump_cross_section_fixture(section, path)
    before = path.read_bytes()
    section.radial_layers[0].density.value = bad
    edited = dict(section)  # top-level mapping that still holds nested models
    assert not validate_cross_section(edited).is_valid
    with pytest.raises(ValueError):
        dump_cross_section_fixture(edited, path)
    assert path.read_bytes() == before
    assert load_cross_section_fixture(path).radial_layers[0].density.value == 7850


@pytest.mark.parametrize("suffix", [".json", ".yaml"])
@pytest.mark.parametrize("collect", [
    lambda layers: {layer.name: layer for layer in layers}.values(),
    deque, iter,
], ids=["dict_values", "deque", "iterator"])
def test_edited_model_in_other_collection_cannot_replace_fixture(tmp_path, suffix, collect):
    path = tmp_path / ("pipe" + suffix)
    section = pipe()
    dump_cross_section_fixture(section, path)
    before = path.read_bytes()
    section.radial_layers[0].density.value = float("nan")
    edited = dict(section, radial_layers=collect(section.radial_layers))
    assert not validate_cross_section(edited).is_valid
    with pytest.raises(ValueError):
        dump_cross_section_fixture(dict(section, radial_layers=collect(section.radial_layers)),
                                   path)
    assert path.read_bytes() == before
    assert load_cross_section_fixture(path).radial_layers[0].density.value == 7850


def test_valid_layers_in_deque_round_trip(tmp_path):
    path = tmp_path / "pipe.yaml"
    section = pipe()
    dump_cross_section_fixture(dict(section, radial_layers=deque(section.radial_layers)), path)
    assert load_cross_section_fixture(path).radial_layers[0].density.value == 7850


@pytest.mark.parametrize("collect", [
    deque, lambda layers: {layer.name: layer for layer in layers}.values(),
], ids=["deque", "dict_values"])
def test_model_held_layers_revalidate_density(collect, tmp_path):
    section = pipe()
    density = section.radial_layers[0].density
    density.value = float("nan")
    section.radial_layers = collect(section.radial_layers)

    report = validate_cross_section(section)
    assert not report.is_valid
    assert report.errors[0].path == "radial_layers.0.density.value"

    density.value = np.int32(7850)
    assert validate_cross_section(section).is_valid
    path = tmp_path / "pipe.json"
    dump_cross_section_fixture(section, path)
    assert load_cross_section_fixture(path) == pipe()


@pytest.mark.parametrize("definition", [None, ["pipe"], "pipe: x"])
def test_non_mapping_definition_is_refused(tmp_path, definition):
    path = tmp_path / "pipe.json"
    assert not validate_cross_section(definition).is_valid
    with pytest.raises(TypeError):
        dump_cross_section_fixture(definition, path)
    assert not path.exists()

def test_linear_mass_is_not_density():
    layer = pipe().radial_layers[0]
    assert calculate_annular_layer(layer).mass_per_length_kg_m == pytest.approx(46.856854)
    layer.density = UnitValue(value=46.856854, unit="kg/m")
    with pytest.raises(ValueError, match="density"):
        calculate_annular_layer(layer)


def tube(wall, count=1):
    return PackedComponent(name="tube", component_type="steel_tube", service_role="hydraulic",
                           material="steel", count=count, provenance=SOURCE,
                           diameter=dict(value=12, unit="mm"), wall_thickness=wall,
                           pressure_rating=dict(value=200, unit="bar"))


def test_boolean_density():
    with pytest.raises(ValueError):
        UnitValue(value=np.bool_(True), unit="kg/m^3")


@pytest.mark.parametrize("count", [True, np.bool_(True)])
def test_boolean_count(count):
    with pytest.raises(ValueError):
        tube(dict(value=2, unit="mm"), count)


@pytest.mark.parametrize("bad", [
    np.timedelta64(1, "ns"), np.datetime64(1, "ns"), np.complex128(1 + 2j),
])
def test_numpy_non_real_cannot_become_density_or_count(bad):
    with pytest.raises(ValueError, match="count"):
        tube(dict(value=2, unit="mm"), count=bad)
    section = pipe()
    section.radial_layers[0].density.value = bad
    assert not validate_cross_section(section).is_valid


@pytest.mark.parametrize("wall", [dict(value=7, unit="mm"), dict(value=0.006, unit="m"),
                                  dict(value=0.25, unit="inch")])
def test_hydraulic_bore(wall):
    with pytest.raises(ValueError, match="bore"):
        tube(wall)
    assert tube(dict(value=0.005, unit="m")).count == 1


def test_absolute_zero():
    with pytest.raises(ValueError, match="design_temperature"):
        DesignMetadata(design_temperature=dict(value=-999, unit="degC"))
    assert DesignMetadata(design_temperature=dict(value=-273.15, unit="degC"))


@pytest.mark.parametrize("suffix", [".json", ".yaml"])
def test_validation_and_save_refuse_iterator_without_consuming_it(tmp_path, suffix):
    from digitalmodel.subsea.cross_sections.reporting import fixture_paths

    fixtures = {p.name: p for p in fixture_paths()}
    cable = load_cross_section_fixture(fixtures["220kv_hvac_export_cable.yml"])
    hybrid = load_cross_section_fixture(fixtures["power_optical_hybrid_umbilical.yml"])
    optic = hybrid.packed_components[-1]
    cable.provenance.append(optic.provenance)
    cable.packed_components = [optic]
    path = tmp_path / ("cable" + suffix)
    dump_cross_section_fixture(cable, path)
    before = path.read_bytes()

    cable = load_cross_section_fixture(path)
    cable.packed_components = iter(cable.packed_components)
    report = validate_cross_section(cable)
    assert not report.is_valid
    assert report.errors[0].path == "packed_components"
    with pytest.raises(ValueError, match="packed_components"):
        dump_cross_section_fixture(cable, path)
    assert path.read_bytes() == before
    cable.packed_components = list(cable.packed_components)
    assert cable.packed_components == [optic]
    assert validate_cross_section(cable).is_valid
    dump_cross_section_fixture(cable, path)
    assert load_cross_section_fixture(path).packed_components == [optic]
