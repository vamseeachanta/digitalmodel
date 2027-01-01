# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Input domain of the pipeline segments and General line types (#8387 after-merge read).

Pydantic's lax mode wrote ``True`` as 1, accepted infinity and read numeric
text. Segment and General line type numbers now pass through
``digitalmodel.common.validate``: lengths, OD, mass and EA finite > 0; ID,
start position, EI, GJ, Cd, Ca and seabed friction finite >= 0; Poisson's ratio
finite in [0, 0.5]; segment count a whole number >= 1. Optional fields take
None as "not given".
"""

import datetime
from decimal import Decimal
from pathlib import Path

import numpy as np
import pytest
import yaml
from pydantic import ValidationError

from digitalmodel.data_systems import pipelay_cases
from digitalmodel.solvers.orcaflex.modular_generator.builders.context import BuilderContext
from digitalmodel.solvers.orcaflex.modular_generator.builders.linetype_builder import (
    LineTypeBuilder,
)
from digitalmodel.solvers.orcaflex.modular_generator.builders.vardata_builder import (
    VarDataBuilder,
)
from digitalmodel.solvers.orcaflex.modular_generator.schema import ProjectInputSpec
from digitalmodel.solvers.orcaflex.modular_generator.schema.pipeline import (
    GeneralLineType,
    Segment,
)

ROOT = Path(__file__).resolve().parents[2]
SLAY_SPEC = ROOT / "docs/domains/orcaflex/pipeline/installation/s-lay/SB-SA/spec.yml"
COATING = {"thickness": 0.003, "density": 0.94, "name": "assumed-coating"}
E02 = "e02-hinged-stinger-piggyback"

REFUSED = [
    True, False, np.bool_(True), np.ma.masked, float("nan"), float("inf"), float("-inf"),
    np.float64("inf"), None, np.timedelta64(1, "s"), np.datetime64("2020-01-01"),
    datetime.timedelta(seconds=1), datetime.date(2020, 1, 1), datetime.datetime(2020, 1, 1),
    1 + 0j, np.complex128(1), "1.0", "abc", "", [1.0],
]
POSITIVE = ["outer_diameter", "mass_per_length", "axial_stiffness"]
NON_NEGATIVE = ["inner_diameter", "bending_stiffness", "torsional_stiffness",
                "drag_coefficient_normal", "drag_coefficient_axial",
                "added_mass_coefficient_normal", "added_mass_coefficient_axial"]


def _slider():
    block = pipelay_cases.slay_pipeline(E02, material="X65", corrosion_coating=COATING)
    (general,) = block["pipeline"]["general_line_types"]
    return block, general


def _segment(**changes):
    return {"type": "p", "length": 10.0, "segment_length": 1.0, **changes}


@pytest.mark.parametrize("field", POSITIVE + NON_NEGATIVE + ["poissons_ratio"])
@pytest.mark.parametrize("value", REFUSED, ids=repr)
def test_general_line_type_refuses_non_finite_boolean_and_non_real(field, value):
    _, general = _slider()
    with pytest.raises(ValidationError, match=field):
        GeneralLineType.model_validate({**general, field: value})


@pytest.mark.parametrize("field", POSITIVE + NON_NEGATIVE + ["poissons_ratio"])
def test_general_line_type_refuses_a_missing_field(field):
    _, general = _slider()
    del general[field]
    with pytest.raises(ValidationError, match=field):
        GeneralLineType.model_validate(general)


@pytest.mark.parametrize("value", [v for v in REFUSED if v is not None], ids=repr)
def test_seabed_friction_refuses_non_finite_boolean_and_non_real(value):
    _, general = _slider()
    with pytest.raises(ValidationError, match="seabed_lateral_friction"):
        GeneralLineType.model_validate({**general, "seabed_lateral_friction": value})


def test_general_line_type_takes_numpy_integers_and_decimals_as_reals():
    _, general = _slider()
    model = GeneralLineType.model_validate(
        {**general, "mass_per_length": np.int64(1), "axial_stiffness": Decimal("2"),
         "bending_stiffness": np.float32(0.5), "seabed_lateral_friction": None})
    assert (model.mass_per_length, model.axial_stiffness, model.bending_stiffness) == (
        1.0, 2.0, 0.5)
    assert model.seabed_lateral_friction is None


@pytest.mark.parametrize("field", ["length", "segment_length", "start_arc_length",
                                   "number_of_segments"])
@pytest.mark.parametrize("value", [v for v in REFUSED if v is not None], ids=repr)
def test_segment_refuses_non_finite_boolean_and_non_real(field, value):
    changes = {field: value}
    if field == "number_of_segments":
        changes["segment_length"] = None
    with pytest.raises(ValidationError, match=field):
        Segment.model_validate(_segment(**changes))


def test_segment_count_takes_numpy_integers_and_refuses_fractions():
    model = Segment.model_validate(_segment(segment_length=None,
                                            number_of_segments=np.int64(2)))
    assert model.number_of_segments == 2 and type(model.number_of_segments) is int
    with pytest.raises(ValidationError, match="whole number"):
        Segment.model_validate(_segment(segment_length=None, number_of_segments=1.5))


def test_segment_length_is_required():
    segment = _segment()
    del segment["length"]
    with pytest.raises(ValidationError, match="length"):
        Segment.model_validate(segment)


def _e02_spec_data(**slider_changes):
    data = yaml.safe_load(SLAY_SPEC.read_text(encoding="utf-8"))
    block, general = _slider()
    general.update(slider_changes)
    data["pipeline"] = block["pipeline"]
    data["equipment"]["slay_end_b_x"] = -400
    return data


@pytest.mark.parametrize("changes", [
    {"mass_per_length": float("inf")}, {"mass_per_length": True},
    {"bending_stiffness": float("inf")}, {"drag_coefficient_normal": float("inf")},
], ids=repr)
def test_e02_spec_refuses_infinite_and_boolean_slider_properties(changes):
    # The second reader's reproduction: E02 slider row, End B at x = -400 m.
    with pytest.raises(ValidationError):
        ProjectInputSpec(**_e02_spec_data(**changes))


def test_e02_spec_refuses_a_boolean_slider_segment_count():
    data = _e02_spec_data()
    (slider,) = [s for s in data["pipeline"]["segments"] if "number_of_segments" in s]
    slider["number_of_segments"] = True
    with pytest.raises(ValidationError, match="number_of_segments"):
        ProjectInputSpec(**data)


def test_e02_slider_mass_is_unchanged():
    # 2.76 te source slider mass over 20 m = 0.138 te/m; 138 kg/m / 1000 = 0.138 te/m.
    spec = ProjectInputSpec(**_e02_spec_data())
    context = BuilderContext()
    VarDataBuilder(spec, context).build()
    types = {t["Name"]: t for t in LineTypeBuilder(spec, context).build()["LineTypes"]}
    assert types["Laypipe Slider"]["MassPerUnitLength"] == pytest.approx(0.138, rel=1e-12)
