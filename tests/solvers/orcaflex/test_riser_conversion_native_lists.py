"""Riser conversion of native list-valued line-type data (#3980, #3985).

Native OrcaFlex line types carry ``EI`` as ``[x, ~]`` and ``Cd``/``Ca`` as
``[normal, ~, axial]``. The bridge accepted scalars only, so none of the
public example risers could be upgraded, and it wrote a typed axial drag
coefficient to the non-native data name ``CdAxial``. The comparators are the
public OrcaFlex example risers under docs/domains/orcaflex/library/model_library.
"""

from __future__ import annotations

from copy import deepcopy
from datetime import datetime, timedelta
from pathlib import Path

import numpy as np
import pytest
import yaml

from digitalmodel.solvers.orcaflex.modular_generator import ModularModelGenerator
from digitalmodel.solvers.orcaflex.modular_generator.extractor import GeneratedModelExtractor
from digitalmodel.solvers.orcaflex.modular_generator.schema import ProjectInputSpec
from digitalmodel.solvers.orcaflex.spec_upgrader import DetectedModelType, upgrade_spec
from digitalmodel.solvers.orcaflex.yaml_utils import load_yaml_document

LIBRARY = Path(__file__).resolve().parents[3] / "docs/domains/orcaflex/library/model_library"
# Single-line public examples whose referenced line types are General
# category. A05 catenary spar and A05 lazy wave use homogeneous-pipe line
# types, which the riser schema does not represent (see the review, #3990).
SINGLE_LINE_RISERS = ["a01_catenary_riser"]


def _spec(name: str) -> dict:
    return yaml.safe_load((LIBRARY / name / "spec.yml").read_text(encoding="utf-8"))


def _generated(spec: dict, output: Path) -> dict:
    ModularModelGenerator.from_spec(ProjectInputSpec(**spec)).generate(output)
    return {
        path.name: yaml.safe_load(path.read_text(encoding="utf-8"))
        for path in (output / "includes").glob("*.yml")
    }


def _numeric(value):
    """PyYAML (YAML 1.1) reads native '711.2e3' as a string; the typed schema
    stores the same number as 711200.0. Compare such strings as numbers."""
    if isinstance(value, dict):
        return {k: _numeric(v) for k, v in value.items()}
    if isinstance(value, list):
        return [_numeric(v) for v in value]
    if isinstance(value, str):
        try:
            return float(value)
        except ValueError:
            return value
    return value


def _native_line_type(spec: dict, name: str) -> dict:
    obj = next(lt for lt in spec["generic"]["line_types"] if lt["name"] == name)
    merged = dict(obj.get("properties", {}))
    for field, native in (("bending_stiffness", "EI"),):
        if obj.get(field) is not None:
            merged[native] = obj[field]
    return merged


@pytest.mark.parametrize("name", SINGLE_LINE_RISERS)
def test_public_example_riser_upgrades_with_native_cells(name):
    spec = _spec(name)
    upgraded = upgrade_spec(spec, DetectedModelType.RISER)
    for typed in upgraded["riser"]["line_types"]:
        native = _native_line_type(spec, typed["name"])
        if isinstance(native.get("EI"), list):
            assert typed["bending_stiffness"] == native["EI"][0]
        if isinstance(native.get("Cd"), list):
            assert typed["drag_coefficient"] == native["Cd"][0]
            assert typed["axial_drag_coefficient"] == native["Cd"][2]
        if isinstance(native.get("Ca"), list):
            assert typed["added_mass_coefficient"] == native["Ca"][0]


@pytest.mark.parametrize("name", SINGLE_LINE_RISERS)
def test_public_example_riser_upgrade_is_lossless(name, tmp_path):
    spec = _spec(name)
    before = _generated(spec, tmp_path / "before")
    upgraded = yaml.safe_load(yaml.safe_dump(upgrade_spec(spec, DetectedModelType.RISER)))
    assert _numeric(_generated(upgraded, tmp_path / "after")) == _numeric(before)


def test_typed_coefficient_edits_land_in_native_cells(tmp_path):
    upgraded = upgrade_spec(_spec("a01_catenary_riser"), DetectedModelType.RISER)
    line_type = upgraded["riser"]["line_types"][0]
    line_type.update(bending_stiffness=150.0, drag_coefficient=1.05,
                     axial_drag_coefficient=0.01, added_mass_coefficient=0.9)
    objects = _generated(upgraded, tmp_path / "edited")["20_generic_objects.yml"]
    emitted = next(lt for lt in objects["LineTypes"] if lt["Name"] == line_type["name"])
    assert emitted["EI"][0] == 150.0
    assert emitted["Cd"][0] == 1.05 and emitted["Cd"][2] == 0.01
    assert emitted["Ca"][0] == 0.9
    assert "CdAxial" not in emitted


def test_axial_added_mass_edit_lands_in_native_ca_cell(tmp_path):
    """An authored axial Ca reaches native Ca cell 2 through the fallback (#7290)."""
    spec = _a01_with_cells("Ca", [1.0, None, 0.0])
    upgraded = upgrade_spec(spec, DetectedModelType.RISER)
    line_type = upgraded["riser"]["line_types"][0]
    assert line_type["axial_added_mass_coefficient"] == 0.0
    line_type["axial_added_mass_coefficient"] = 0.4
    objects = _generated(upgraded, tmp_path / "axial_ca")["20_generic_objects.yml"]
    assert objects["LineTypes"][0]["Ca"] == [1.0, None, 0.4]


def test_axial_drag_on_scalar_cd_writes_native_list(tmp_path):
    """A scalar fallback Cd plus an authored axial value becomes [n, ~, a]."""
    spec = deepcopy(_spec("a01_catenary_riser"))
    spec["generic"]["line_types"][0].setdefault("properties", {})["Cd"] = 1.1
    upgraded = upgrade_spec(spec, DetectedModelType.RISER)
    upgraded["riser"]["line_types"][0]["axial_drag_coefficient"] = 0.02
    objects = _generated(upgraded, tmp_path / "axial")["20_generic_objects.yml"]
    emitted = objects["LineTypes"][0]
    assert emitted["Cd"] == [1.1, None, 0.02]
    assert "CdAxial" not in emitted


@pytest.mark.parametrize("native", ["Cd", "Ca"])
@pytest.mark.parametrize("cells", [[], [None, None, None], [None, None, 0.02]])
def test_coefficient_list_requires_normal_value(native, cells):
    with pytest.raises(ValueError, match=native):
        upgrade_spec(_a01_with_cells(native, cells), DetectedModelType.RISER)


@pytest.mark.parametrize("value", [
    yaml.safe_load("yes"), yaml.safe_load("off"), yaml.safe_load(".inf"),
    -float("inf"), float("nan"), -0.1, None, "", "bad", 1 + 0j,
    datetime(2026, 1, 1), timedelta(days=1), np.bool_(True), np.ma.masked,
    np.datetime64("2026-01-01"), np.timedelta64(1, "s"),
])
def test_invalid_legacy_axial_drag_is_rejected_before_migration(value):
    spec = _spec("a01_catenary_riser")
    spec["generic"]["line_types"][0]["properties"].update(Cd=1.1, CdAxial=value)
    with pytest.raises(ValueError, match="CdAxial must"):
        upgrade_spec(spec, DetectedModelType.RISER)


@pytest.mark.parametrize("token", ["12:30:00", "1:02", "1:02.5", "!!int 1:02"])
@pytest.mark.parametrize("encoding", ["utf-8", "cp1252"])
def test_time_form_axial_drag_rejected_at_load(tmp_path, token, encoding):
    spec = _spec("a01_catenary_riser")
    spec["generic"]["line_types"][0]["properties"].update(Cd=1.1, CdAxial="TOKEN")
    source = tmp_path / "spec.yml"
    text = yaml.safe_dump(spec).replace("CdAxial: TOKEN", f"CdAxial: {token}")
    source.write_text("# A01 – axial drag\n" + text, encoding=encoding)
    with pytest.raises(ValueError, match="time-form"):
        load_yaml_document(source)


@pytest.mark.parametrize("token", ["12:30:00", "1:02.5", "!!int 1:02"])
def test_generated_riser_rejects_time_form_axial_drag(tmp_path, token):
    spec = _spec("a01_catenary_riser")
    spec["generic"]["general_properties"].update(RestartStateRecordingTest="", StartTime=None)
    spec["generic"]["line_types"][0]["properties"].update(Cd=1.1, CdAxial=0.04)
    model = tmp_path / "generic"
    _generated(spec, model)
    objects = model / "includes/20_generic_objects.yml"
    text = objects.read_text(encoding="utf-8").replace(
        "RestartStateRecordingTest: ''", "RestartStateRecordingTest:"
    )
    assert "RestartStateRecordingTest:\n" in text
    objects.write_text(text, encoding="utf-8")
    master = model / "master.yml"
    extracted = GeneratedModelExtractor(master).extract()
    general = extracted["generic"]["general_properties"]
    assert general["RestartStateRecordingTest"] == ""
    assert general["StartTime"] is None
    upgraded = upgrade_spec(extracted, DetectedModelType.RISER)
    emitted = _generated(upgraded, tmp_path / "riser")["20_generic_objects.yml"]
    assert emitted["LineTypes"][0]["Cd"] == [1.1, None, 0.04]
    assert "CdAxial" not in emitted["LineTypes"][0]

    objects.write_text(text.replace("CdAxial: 0.04", f"CdAxial: {token}"), encoding="utf-8")
    with pytest.raises(ValueError, match="time-form"):
        GeneratedModelExtractor(master).extract()


def test_legacy_axial_drag_cannot_hide_a_boolean_native_cell():
    spec = _a01_with_cells("Cd", [1.1, None, False])
    spec["generic"]["line_types"][0]["properties"]["CdAxial"] = 0
    with pytest.raises(ValueError, match="CdAxial"):
        upgrade_spec(spec, DetectedModelType.RISER)


@pytest.mark.parametrize("legacy", [0.04, np.int32(0)])
def test_legacy_axial_drag_moves_to_editable_native_cell(tmp_path, legacy):
    spec = _spec("a01_catenary_riser")
    spec["generic"]["line_types"][0]["properties"].update(Cd=1.1, CdAxial=legacy)
    upgraded = upgrade_spec(spec, DetectedModelType.RISER)
    line_type = upgraded["riser"]["line_types"][0]
    assert line_type["axial_drag_coefficient"] == legacy
    line_type["axial_drag_coefficient"] = 0.02
    emitted = _generated(upgraded, tmp_path)["20_generic_objects.yml"]["LineTypes"][0]
    assert emitted["Cd"] == [1.1, None, 0.02]
    assert "CdAxial" not in emitted


@pytest.mark.parametrize("value", [-0.1, float("nan"), float("inf")])
@pytest.mark.parametrize("field", ["seabed_lateral_friction", "seabed_axial_friction"])
def test_riser_friction_edit_rejected(field, value, tmp_path):
    upgraded = upgrade_spec(_spec("a01_catenary_riser"), DetectedModelType.RISER)
    generator = ModularModelGenerator.from_spec(ProjectInputSpec(**upgraded))
    setattr(generator.spec.riser.line_types[0], field, value)
    with pytest.raises(ValueError, match=field):
        generator.generate(tmp_path / "model")


def test_stale_legacy_axial_drag_in_upgraded_fallback_is_rejected(tmp_path):
    upgraded = upgrade_spec(_spec("a01_catenary_riser"), DetectedModelType.RISER)
    upgraded["generic"]["line_types"][0]["properties"]["CdAxial"] = 0.04
    upgraded["riser"]["line_types"][0]["axial_drag_coefficient"] = 0.02
    with pytest.raises(ValueError, match="CdAxial"):
        _generated(upgraded, tmp_path)


def test_conflicting_legacy_axial_drag_is_rejected():
    spec = _a01_with_cells("Cd", [1.1, None, 0.02])
    spec["generic"]["line_types"][0]["properties"]["CdAxial"] = 0.04
    with pytest.raises(ValueError, match="CdAxial"):
        upgrade_spec(spec, DetectedModelType.RISER)


def test_anisotropic_ei_rejected():
    spec = _spec("a01_catenary_riser")
    spec = deepcopy(spec)
    lt = spec["generic"]["line_types"][0]
    if lt.get("bending_stiffness") is not None:
        lt["bending_stiffness"] = [100.0, 200.0]
    else:
        lt["properties"]["EI"] = [100.0, 200.0]
    with pytest.raises(ValueError, match="EI"):
        upgrade_spec(spec, DetectedModelType.RISER)


def test_axial_drag_without_normal_drag_cell_is_rejected(tmp_path):
    """An axial value needs a normal Cd cell; [~, ~, axial] is not emitted."""
    spec = deepcopy(_spec("a01_catenary_riser"))
    spec["generic"]["line_types"][0]["properties"].pop("Cd")
    upgraded = upgrade_spec(spec, DetectedModelType.RISER)
    line_type = upgraded["riser"]["line_types"][0]
    assert "drag_coefficient" not in line_type
    line_type["axial_drag_coefficient"] = 0.02
    with pytest.raises(ValueError, match="normal"):
        _generated(upgraded, tmp_path / "axial_only")


def _a01_with_ei(ei) -> dict:
    spec = deepcopy(_spec("a01_catenary_riser"))
    spec["generic"]["line_types"][0]["bending_stiffness"] = ei
    return spec


def test_typed_ei_edit_over_anisotropic_template_is_rejected(tmp_path):
    """A template edited to unequal cells after upgrade is not rendered.

    Isotropic edits are covered by test_typed_stiffness_edit_preserves_isotropy
    in test_spec_upgrader_v2.py.
    """
    upgraded = upgrade_spec(_a01_with_ei([120.0, 120.0]), DetectedModelType.RISER)
    upgraded["generic"]["line_types"][0]["properties"]["EI"] = [120.0, 130.0]
    upgraded["riser"]["line_types"][0]["bending_stiffness"] = 150.0
    with pytest.raises(ValueError, match="EI"):
        _generated(upgraded, tmp_path / "anisotropic")


# Native Cd/Ca are [normal x, normal y, axial]; ~ in cell 1 means "same as x".
# The typed riser carries one normal coefficient, so cell 1 follows EI's rule.
# Synthetic coefficients: (native, typed field, x, axial, edited value).
_NORMAL_COEFFICIENTS = [
    ("Cd", "drag_coefficient", 1.2, 0.008, 1.5),
    ("Ca", "added_mass_coefficient", 1.0, 0.0, 0.9),
]


def _a01_with_cells(native: str, cells: list) -> dict:
    spec = deepcopy(_spec("a01_catenary_riser"))
    spec["generic"]["line_types"][0]["properties"][native] = cells
    return spec


@pytest.mark.parametrize("native,field,x,axial,edited", _NORMAL_COEFFICIENTS,
                         ids=[c[0] for c in _NORMAL_COEFFICIENTS])
def test_unequal_normal_coefficient_cells_are_rejected(native, field, x, axial, edited):
    """A second normal cell that differs from the first is not one typed value."""
    spec = _a01_with_cells(native, [x, 0.7, axial])
    with pytest.raises(ValueError, match=native):
        upgrade_spec(spec, DetectedModelType.RISER)


@pytest.mark.parametrize("explicit_second", [False, True], ids=["inherited", "explicit"])
@pytest.mark.parametrize("native,field,x,axial,edited", _NORMAL_COEFFICIENTS,
                         ids=[c[0] for c in _NORMAL_COEFFICIENTS])
def test_typed_normal_coefficient_edit_preserves_isotropy(
    native, field, x, axial, edited, explicit_second, tmp_path
):
    """An edit updates both explicit normal cells, or retains ~ in cell 1."""
    second = x if explicit_second else None
    upgraded = upgrade_spec(_a01_with_cells(native, [x, second, axial]),
                            DetectedModelType.RISER)
    assert upgraded["riser"]["line_types"][0][field] == x
    upgraded["riser"]["line_types"][0][field] = edited
    original = deepcopy(upgraded)
    reloaded = yaml.safe_load(yaml.safe_dump(upgraded))
    objects = _generated(reloaded, tmp_path / "edited")["20_generic_objects.yml"]
    expected = [edited, edited if explicit_second else None, axial]
    assert objects["LineTypes"][0][native] == expected
    assert upgraded == original


@pytest.mark.parametrize("native,field,value", [
    ("Cd", "drag_coefficient", 1.5),
    ("Cd", "axial_drag_coefficient", 0.02),
    ("Ca", "added_mass_coefficient", 0.9),
])
def test_typed_coefficient_edit_over_unequal_template_is_rejected(
    native, field, value, tmp_path
):
    """A template edited to unequal normal cells after upgrade is not rendered."""
    x, axial = {"Cd": (1.2, 0.008), "Ca": (1.0, 0.0)}[native]
    upgraded = upgrade_spec(_a01_with_cells(native, [x, x, axial]), DetectedModelType.RISER)
    upgraded["generic"]["line_types"][0]["properties"][native] = [x, 0.7, axial]
    upgraded["riser"]["line_types"][0][field] = value
    with pytest.raises(ValueError, match=native):
        _generated(upgraded, tmp_path / "unequal")


@pytest.mark.parametrize("spec_only", [False, True], ids=["generated", "spec_yml"])
def test_campaign_sweep_keeps_unset_axial_drag_cell(spec_only, tmp_path):
    """An unrelated sweep does not author the 0.008 axial Cd default.

    The native Cd [1.2, ~, ~] has no axial value, so the typed axial field is
    unset; the authored native list is the expected output after a sweep.
    """
    from digitalmodel.solvers.orcaflex.modular_generator.schema.campaign import (
        CampaignGenerator,
    )

    spec = deepcopy(_spec("a01_catenary_riser"))
    spec["generic"]["line_types"][0]["properties"]["Cd"] = [1.2, None, None]
    upgraded = upgrade_spec(spec, DetectedModelType.RISER)
    assert "axial_drag_coefficient" not in upgraded["riser"]["line_types"][0]
    campaign = {
        "base": upgraded,
        "campaign": {"sweeps": [{"parameter": "environment.water.depth",
                                 "values": [180], "alias": "wd"}]},
        "output_naming": "{base_name}_wd{wd}",
    }
    campaign_file = tmp_path / "campaign.yml"
    campaign_file.write_text(yaml.safe_dump(campaign, sort_keys=False), encoding="utf-8")
    result = CampaignGenerator(campaign_file).generate(tmp_path / "out", spec_only=spec_only)
    assert result.errors == [] and result.run_count == 1
    (run_dir,) = result.run_dirs
    if spec_only:
        run_spec = yaml.safe_load((run_dir / "spec.yml").read_text(encoding="utf-8"))
        assert run_spec["environment"]["water"]["depth"] == 180
        objects = _generated(run_spec, tmp_path / "from_spec_yml")["20_generic_objects.yml"]
    else:
        objects = yaml.safe_load(
            (run_dir / "includes" / "20_generic_objects.yml").read_text(encoding="utf-8"))
    assert objects["LineTypes"][0]["Cd"] == [1.2, None, None]
