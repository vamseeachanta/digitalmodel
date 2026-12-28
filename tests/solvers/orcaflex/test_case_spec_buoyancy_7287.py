"""Buoyancy zones, clump types and clump attachments in the riser bridge (#7287).

The neutral values are those of two checked-in modular specs: the lazy-wave
template (discrete modules at 2.5 m spacing) and the typed lazy-wave zone
example (80 m to 130 m buoyant zone). The bridged blocks must equal the
references after validation, so no value is dropped or changed.
"""
import copy
from pathlib import Path

import pytest
import yaml

from digitalmodel.parametrics.case_spec import CaseSpecError
from digitalmodel.parametrics.case_spec_orcaflex import to_modular_spec
from digitalmodel.solvers.orcaflex.modular_generator.schema import ProjectInputSpec

from tests.solvers.orcaflex.test_case_spec_bridge_7287 import RISER

ROOT = Path(__file__).resolve().parents[3]
LAZY_WAVE = ROOT / "docs/domains/orcaflex/library/templates/riser_lazy_wave/spec.yml"
ZONE = ROOT / "docs/domains/orcaflex/examples/modular/typed/riser_lazy_wave_zone/spec.yml"

FLOATS = {
    "name": "10in_flexible_with_floats", "description": "floats line type",
    "outer_diameter_m": 0.8074, "inner_diameter_m": 0.254, "contact_diameter_m": 1.2,
    "mass_per_length_te_m": 0.3593, "bending_stiffness_kn_m2": 124.87,
    "axial_stiffness_kn": 711200, "stress_od_m": 0.3556, "stress_id_m": 0.254,
}
MODULE = {"name": "Module", "mass_te": 0.438, "volume_m3": 1.032, "height_m": 1.0,
          "drag_area_m2": [1.2, 1.031658689], "drag_coefficient": [0.6444, 1.027879287],
          "added_mass_coefficient": [1.0, 0.5]}


def _reference(path):
    return ProjectInputSpec(**yaml.safe_load(path.read_text(encoding="utf-8"))).riser


def _case(**line_extra):
    case = copy.deepcopy(RISER)
    case["line_types"].append(FLOATS)
    line = case["structure"]["lines"][0]
    line["sections"] = [{"line_type": "10in_flexible", "length_m": 200, "segment_length_m": 1}]
    line.update(line_extra)
    return case


def test_clump_types_and_attachments_rebuild_the_lazy_wave_template():
    case = _case(clump_attachments={"clump_type": "Module", "start_arc_length_m": 81.25,
                                    "end_arc_length_m": 128.75, "spacing_m": 2.5})
    case["structure"]["clump_types"] = [MODULE]
    riser = to_modular_spec(case).riser
    reference = _reference(LAZY_WAVE)
    assert [c.model_dump() for c in riser.clump_types] == \
        [c.model_dump() for c in reference.clump_types]
    assert riser.lines[0].clump_attachments.model_dump() == \
        reference.lines[1].clump_attachments.model_dump()
    assert riser.clump_types[0].volume == 1.032


def test_buoyancy_zone_rebuilds_the_typed_zone_example():
    case = _case(buoyancy_zone={"start_arc_length_m": 80, "end_arc_length_m": 130,
                                "line_type": "10in_flexible_with_floats"})
    riser = to_modular_spec(case).riser
    (reference,) = [line for line in _reference(ZONE).lines if line.buoyancy_zone]
    assert riser.lines[0].buoyancy_zone.model_dump() == reference.buoyancy_zone.model_dump()


@pytest.mark.parametrize("change, message", [
    ({"buoyancy_zone": {"start_m": 80, "end_arc_length_m": 130, "line_type": "x"}},
     "buoyancy_zone.start_m"),
    ({"clump_attachments": {"clump_type": "Module", "start_arc_length_m": 81.25,
                            "end_arc_length_m": 128.75, "spacing_ft": 8.2}},
     "clump_attachments.spacing_ft"),
])
def test_wrong_unit_or_unknown_key_is_refused(change, message):
    case = _case(**change)
    case["structure"]["clump_types"] = [MODULE]
    with pytest.raises(CaseSpecError, match=message):
        to_modular_spec(case)


def test_clump_type_in_kilograms_is_refused():
    case = _case()
    case["structure"]["clump_types"] = [{**MODULE, "mass_kg": 438.0}]
    with pytest.raises(CaseSpecError, match="clump_types.0.mass_kg"):
        to_modular_spec(case)


def test_attachment_to_an_undefined_clump_type_is_refused():
    case = _case(clump_attachments={"clump_type": "Missing", "start_arc_length_m": 10,
                                    "end_arc_length_m": 20, "spacing_m": 2.5})
    with pytest.raises(CaseSpecError, match="refused"):
        to_modular_spec(case)


@pytest.mark.parametrize("key, value", [
    ("spacing_m", True), ("spacing_m", float("inf")), ("start_arc_length_m", False),
    ("mass_te", False), ("volume_m3", float("inf")), ("drag_coefficient", [True, 1]),
    ("drag_area_m2", None),
])
def test_rejects_invalid_module_numbers_before_coercion(key, value):
    attachments = {"clump_type": "Module", "start_arc_length_m": 81.25,
                   "end_arc_length_m": 128.75, "spacing_m": 2.5}
    case = _case(clump_attachments=attachments)
    module = dict(MODULE)
    case["structure"]["clump_types"] = [module]
    target = attachments if key in attachments else module
    target[key] = value
    with pytest.raises(CaseSpecError, match=key):
        to_modular_spec(case)
