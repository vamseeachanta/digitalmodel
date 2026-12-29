"""Case preservation and conversion with synthetic data and no licensed solver."""

from pathlib import Path

import numpy as np
import pytest

from digitalmodel.solvers.orcaflex import orcaflex_installation as installation
from digitalmodel.solvers.orcaflex.orcaflex_converter_enhanced import (
    OrcaFlexConverterEnhanced,
)


def line(**keys):
    model = {}
    reference = {
        "Lines": {
            "pipe": {
                "EndBX": 8,
                "EndBZ": -10,
                "Sections": [{"Length": 10}, {"Length": 80}],
            }
        }
    }
    installation.OrcInstallation().update_lines_for_installation(
        {"Lines": [{"name": "pipe", **keys}]}, model, reference, -5, "Lines"
    )
    return model["Lines"]["pipe"]


def test_one_based_sections():
    assert line(length_index=1)["Length[1]"] == 15
    assert line(length_index=2)["Length[2]"] == 85
    with pytest.raises(ValueError):
        line(length_index=0)


def test_vertical_displacement():
    assert line(EndBX=True, EndBZ=True) == {"EndBX": 8, "EndBZ": -15}


def test_fractional_paths(monkeypatch, tmp_path):
    saved = []
    monkeypatch.setattr(
        installation, "ymlInput", lambda path: {"6DBuoys": {"unit": {"InitialZ": -10}}}
    )
    monkeypatch.setattr(
        installation,
        "saveDataYaml",
        lambda data, name, **kw: saved.append((Path(name).name, data)),
    )
    cfg = {
        "Analysis": {"analysis_root_folder": str(tmp_path)},
        "structure": {
            "reference_model_file": "model.yml",
            "reference_elevation_file": "z.yml",
            "BaseFile": "base.yml",
            "delta_elevations": [-0.1, -0.3],
            "6DBuoys": ["unit"],
        },
    }
    generator = installation.OrcInstallation()
    generator.create_model_for_water_depth(cfg)
    assert len({name for name, data in saved}) == 6
    assert [data["BaseFile"] for _, data in saved[::3]] == ["base.yml"] * 2
    assert [data["6DBuoys"]["unit"]["InitialZ"] for _, data in saved[::3]] == [
        -10.1,
        -10.3,
    ]
    cfg["structure"]["delta_elevations"] = [-0.1, -0.1]
    saved.clear()
    with pytest.raises(ValueError):
        generator.create_model_for_water_depth(cfg)
    assert saved == []


def test_both_preserves_yaml(tmp_path):
    source, original = tmp_path / "A.sim", tmp_path / "A.yml"
    source.touch()
    original.write_text("Length[1]: 125")
    converter = OrcaFlexConverterEnhanced(use_mock=True, output_format="both")
    stats = converter.convert_batch([source, original])["statistics"]
    assert original.read_text() == "Length[1]: 125"
    assert stats["successful"] == 0


@pytest.mark.parametrize("exists", [False, True])
def test_invalid_export(tmp_path, exists):
    source = tmp_path / "A.sim"
    source.touch()
    if exists:
        source.with_suffix(".yml").write_text("[")

    def invalid(src, dest, fmt):
        dest.write_text("[")
        return True, dest, None

    converter = OrcaFlexConverterEnhanced(use_mock=True, validate=True)
    converter._mock_convert = invalid
    stats = converter.convert_batch([source])["statistics"]
    assert (stats["validation_failed"], stats["successful"], stats["status"]) == (
        1,
        0,
        "failed",
    )


@pytest.mark.parametrize(
    "method", ["create_installation_depth_model", "create_installation_depth_model2"]
)
def test_depth_paths(method, monkeypatch):
    saved = []
    reference = {
        "6DBuoys": {"unit": {"InitialZ": -10}},
        "3DBuoys": {"top": {"InitialZ": -5}},
        "Lines": {
            "wire": {"EndBZ": -5, "Sections": [{}, {"Length": 10}], "Length[2]": 10},
            "sling": {"EndBZ": -10},
        },
    }
    monkeypatch.setattr(installation, "ymlInput", lambda path: reference)
    monkeypatch.setattr(
        installation, "saveDataYaml", lambda data, name, **kw: saved.append(name)
    )
    getattr(installation.OrcInstallation(), method)(
        dict(
            reference_elevation_file="z.yml",
            output_basefile="case",
            structure="unit",
            delta_elevations=[0.1, 0.3],
            masterlink="top",
            crane_wire="wire",
            intermediate_sling="sling",
        )
    )
    assert saved == ["case_10.1m", "case_10.3m"]


@pytest.mark.parametrize(
    "initial, deltas",
    [
        (-10, [float("nan"), float("nan")]),
        (-10, [float("nan")]),
        (float("nan"), [-0.1, -0.3]),
        (None, [-0.1]),
        (-10, [None]),
        (-10, [np.inf]),
        (-10, [True]),
        (-10, [np.bool_(True)]),
        (-10, [np.timedelta64(1, "s")]),
        (-10, ["-0.1"]),
        (-10, [1 + 0j]),
        (np.datetime64("2026-01-01"), [-0.1]),
    ],
)
def test_installation_depths_must_be_finite(monkeypatch, tmp_path, initial, deltas):
    # Review round 4, point 6: NaN deltas wrote three "_el_0nanm" files twice.
    saved = []
    monkeypatch.setattr(
        installation, "ymlInput", lambda path: {"6DBuoys": {"unit": {"InitialZ": initial}}}
    )
    monkeypatch.setattr(installation, "saveDataYaml", lambda data, name, **kw: saved.append(name))
    cfg = {
        "Analysis": {"analysis_root_folder": str(tmp_path)},
        "structure": {
            "reference_model_file": "model.yml",
            "reference_elevation_file": "z.yml",
            "BaseFile": "base.yml",
            "delta_elevations": deltas,
            "6DBuoys": ["unit"],
        },
    }
    with pytest.raises((TypeError, ValueError)):
        installation.OrcInstallation().create_model_for_water_depth(cfg)
    assert saved == []


def test_installation_depths_numpy_integers():
    cases = installation._depths(np.int32(-10), [np.int32(-1), np.int64(2)], True)
    assert cases == [(-1, "-0011"), (2, "-008")]


@pytest.mark.parametrize("source", ["reference_model_file", "reference_elevation_file", "BaseFile"])
@pytest.mark.parametrize("target", ["_el_-10.1m.yml", "_el_-10.1m_str_orentation.yml", "el_-10.1m.yml"])
def test_installation_preserves_every_input(tmp_path, monkeypatch, source, target):
    # The second elevation (-10.1 + 0) must block even the first set of writes.
    monkeypatch.chdir(tmp_path)
    cases = tmp_path / "models"
    cases.mkdir()
    reference = "6DBuoys: {unit: {InitialZ: -10.1}}\n"
    (cases / target).write_text(reference, encoding="utf-8")
    (tmp_path / "ref.yml").write_text(reference, encoding="utf-8")
    structure = {
        "reference_model_file": "ref.yml",
        "reference_elevation_file": "ref.yml",
        "BaseFile": "../ref.yml",
        "delta_elevations": [1, 0],
        "6DBuoys": ["unit"],
    }
    structure[source] = f"../models/{target}" if source == "BaseFile" else f"models/{target}"
    cfg = {"Analysis": {"analysis_root_folder": str(cases)}, "structure": structure}
    with pytest.raises(ValueError, match="overwrite"):
        installation.OrcInstallation().create_model_for_water_depth(cfg)
    assert (cases / target).read_text(encoding="utf-8") == reference
    assert list(cases.iterdir()) == [cases / target]


def test_installation_numpy_delta_keeps_yaml_links(tmp_path):
    import yaml

    reference = tmp_path / "ref.yml"
    reference.write_text("6DBuoys: {unit: {InitialZ: -10.1}}\n", encoding="utf-8")
    cfg = {
        "Analysis": {"analysis_root_folder": str(tmp_path)},
        "structure": {
            "reference_model_file": str(reference),
            "reference_elevation_file": str(reference),
            "BaseFile": "ref.yml",
            "delta_elevations": [np.int32(0)],
            "6DBuoys": ["unit"],
        },
    }
    installation.OrcInstallation().create_model_for_water_depth(cfg)
    name = "el_-10.1m.yml"
    for base in ("_el_-10.1m_str_orentation.yml", "_el_-10.1m.yml", "ref.yml"):
        data = yaml.safe_load((tmp_path / name).read_text(encoding="utf-8"))
        assert data["BaseFile"] == base
        name = base
    assert data["6DBuoys"]["unit"]["InitialZ"] == -10.1


def test_installation_refuses_overflowing_elevation():
    with pytest.raises(ValueError, match="installation elevation"):
        installation._depths(1e308, [1e308], True)


def test_installation_requires_a_boolean_mode():
    with pytest.raises(TypeError, match="elevation"):
        installation._depths(-10, [np.int32(0)], "false")
