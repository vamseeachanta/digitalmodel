"""Double-sided constraints with 6x6 matrices (digitalmodel #4819).

No OrcaFlex licence is used. Data names were read from the constraint data list
of the OrcFxAPI 12.0 package; order follows double-sided constraints saved by
OrcaFlex, where each setting comes before the data it makes available.
"""

from __future__ import annotations

import math
from pathlib import Path

import pytest
import yaml
from pydantic import ValidationError

from digitalmodel.solvers.orcaflex.modular_generator import ModularModelGenerator
from digitalmodel.solvers.orcaflex.modular_generator.builders.generic_builder import (
    GenericModelBuilder,
)
from digitalmodel.solvers.orcaflex.modular_generator.post_validator import (
    PostGenerationValidator,
)
from digitalmodel.solvers.orcaflex.modular_generator.schema.generic import (
    GenericConstraint,
)
from digitalmodel.solvers.orcaflex.yaml_validator import OrcaFlexYAMLValidator

REPO = Path(__file__).resolve().parents[4]
EXAMPLE = REPO / "docs/domains/orcaflex/examples/modular/typed/two_pontoon_hinge/spec.yml"
GOLDEN = Path(__file__).parent / "goldens/typed/two_pontoon_hinge"
STIFFNESS = ("StiffnessMatrixX, StiffnessMatrixY, StiffnessMatrixZ, "
             "StiffnessMatrixRx, StiffnessMatrixRy, StiffnessMatrixRz")
DAMPING = STIFFNESS.replace("Stiffness", "Damping")
DOFS = ["x", "y", "z", "Rx", "Ry", "Rz"]
JOINT = {"name": "Joint", "constraint_type": "Calculated DOFs",
         "in_frame_connection": "A", "out_frame_connection": "B"}


def _native(**fields) -> dict:
    return GenericModelBuilder._merge_object(GenericConstraint(**fields))


def _diagonal(*terms: float) -> list[list[float]]:
    return [[v if i == j else 0 for j in range(6)] for i, v in enumerate(terms)]


def test_settings_come_before_the_data_they_make_available():
    """OrcaFlex reads a file in order and refuses data that is still hidden."""
    native = _native(
        **JOINT, in_frame_initial_position=[1, 0, 0],
        out_frame_initial_position=[-1, 0, 0], free_dofs=DOFS,
        stiffness_matrix=[1, 1, 1, 1, 0, 1], damping_matrix=[0] * 6,
    )
    order = list(native)
    for first, second in (
        ("InFrameConnection", "InFrameInitialPosition"),
        ("ConstraintType", "SolutionMethod"),
        ("SolutionMethod", "DoubleSidedConnection"),
        ("DoubleSidedConnection", "OutFrameConnection"),
        ("OutFrameConnection", "OutFrameInitialPosition"),
        ("DOFFree, DOFInitialValue", "StiffnessAndDampingMethod"),
        ("StiffnessAndDampingMethod", STIFFNESS),
        ("StiffnessAndDampingMethod", DAMPING),
    ):
        assert order.index(first) < order.index(second), (first, second)


def test_raw_double_sided_constraint_is_reordered_too():
    """A model read back from OrcaFlex keeps its data in properties."""
    native = _native(name="Joint", properties={
        "OutFrameConnection": "B", "DoubleSidedConnection": True,
        "SolutionMethod": "Indirect", "ConstraintType": "Calculated DOFs",
    })
    assert list(native) == ["Name", "ConstraintType", "SolutionMethod",
                            "DoubleSidedConnection", "OutFrameConnection"]


def test_matrix_values_and_method():
    coupled = _diagonal(10, 10, 10, 5, 5, 5)
    coupled[0][4] = coupled[4][0] = 2.0
    native = _native(**JOINT, stiffness_matrix=coupled)
    assert native["StiffnessAndDampingMethod"] == "Matrices"
    assert native[STIFFNESS] == coupled
    assert native[DAMPING] == _diagonal(0, 0, 0, 0, 0, 0)
    assert native["SolutionMethod"] == "Indirect"
    assert native["DoubleSidedConnection"] is True


def test_six_numbers_are_the_diagonal():
    constraint = GenericConstraint(name="J", stiffness_matrix=[1, 2, 3, 4, 5, 6])
    assert constraint.stiffness_matrix == _diagonal(1, 2, 3, 4, 5, 6)


def test_free_dofs_rows():
    """Initial values exist only for a single-sided constraint."""
    key = "DOFFree, DOFInitialValue"
    assert _native(name="J", free_dofs=["Rz"])[key] == [[False]] * 5 + [[True, 0]]
    assert _native(**JOINT, free_dofs=["Ry"])[key] == (
        [[False]] * 4 + [[True], [False]])


def test_constraint_without_new_fields_is_unchanged():
    assert _native(name="J", in_frame_connection="A",
                   constraint_type="Calculated DOFs",
                   properties={"TranslationalStiffness": 5}) == {
        "Name": "J", "InFrameConnection": "A",
        "ConstraintType": "Calculated DOFs", "TranslationalStiffness": 5,
    }


def _asymmetric():
    matrix = _diagonal(1, 1, 1, 1, 1, 1)
    matrix[0][4] = 0.5
    return matrix


def _over_coupled():
    matrix = _diagonal(1, 1, 1, 1, 1, 1)
    matrix[0][4] = matrix[4][0] = 2.0
    return matrix


@pytest.mark.parametrize("fields, message", [
    ({"stiffness_matrix": _asymmetric()}, r"symmetric: \[x, Ry\] is 0.5"),
    ({"stiffness_matrix": _over_coupled()}, "positive semi-definite"),
    ({"damping_matrix": [1, 1, 1, 1, -1, 1]}, "positive semi-definite"),
    ({"stiffness_matrix": [1, 2, 3]}, "valid list|6x6"),
    ({"stiffness_matrix": [[1, 0], [0, 1]]}, "6x6"),
    ({"stiffness_matrix": [math.inf, 1, 1, 1, 1, 1]}, "finite"),
    ({"stiffness_matrix": [1] * 6, "free_dofs": ["x", "Ry"]}, "no effect"),
    ({"stiffness_matrix": [1] * 6, "constraint_type": "Imposed motion"},
     "Calculated DOFs"),
    ({"stiffness_matrix": [1] * 6,
      "properties": {"StiffnessAndDampingMethod": "Coefficients"}}, "conflicts"),
    ({"free_dofs": ["pitch"]}, "free_dofs"),
    ({"out_frame_connection": "B", "properties": {"SolutionMethod": "Direct"}},
     "Indirect"),
    ({"out_frame_connection": "B", "properties": {"DoubleSidedConnection": "No"}},
     "DoubleSidedConnection"),
    ({"out_frame_initial_position": [0, 0, 0]}, "needs out_frame_connection"),
])
def test_inconsistent_constraint_is_rejected(fields, message):
    with pytest.raises(ValidationError, match=message):
        GenericConstraint(name="Joint", **fields)


def test_mixed_units_do_not_hide_a_bad_coupling():
    """Scaling: a small rotational term next to a large translational one."""
    matrix = _diagonal(1e9, 1e9, 1e9, 1e-3, 1e-3, 1e-3)
    matrix[0][4] = matrix[4][0] = 2e3   # limit is sqrt(1e9 x 1e-3) = 1e3
    with pytest.raises(ValidationError, match="positive semi-definite"):
        GenericConstraint(name="J", stiffness_matrix=matrix)


# ----------------------------------------------------------------- example
@pytest.fixture(scope="module")
def generated(tmp_path_factory) -> Path:
    out = tmp_path_factory.mktemp("hinge")
    ModularModelGenerator(EXAMPLE).generate(out)
    return out


def _objects(generated: Path) -> dict:
    path = generated / "includes/20_generic_objects.yml"
    return yaml.safe_load(path.read_text(encoding="utf-8"))


def test_example_passes_both_validators(generated):
    assert PostGenerationValidator().validate_directory(generated / "includes") == []
    validator = OrcaFlexYAMLValidator()
    for path in (generated / "master.yml", *sorted((generated / "includes").iterdir())):
        assert validator.validate_file(path).errors == [], path.name


def test_example_matches_golden(generated):
    names = sorted(p.name for p in (generated / "includes").iterdir())
    assert names == sorted(p.name for p in GOLDEN.iterdir())
    for name in names:
        assert yaml.safe_load((generated / "includes" / name).read_text("utf-8")) == (
            yaml.safe_load((GOLDEN / name).read_text("utf-8"))), name


def test_unknown_second_body_is_reported(generated):
    data = _objects(generated)
    data["Constraints"][0]["OutFrameConnection"] = "Pontoon C"
    findings = PostGenerationValidator().validate_data({"model.yml": data})
    assert [f.level for f in findings] == ["error"]
    assert "Pontoon C" in findings[0].message


def test_example_frames_meet_and_pontoons_float(generated):
    """Both hinge frames start at one point, and weight equals buoyancy."""
    data = _objects(generated)
    buoys = {b["Name"]: b for b in data["6DBuoys"]}
    hinge = data["Constraints"][0]
    ends = [
        [p + q for p, q in zip(buoys[hinge[f"{side}FrameConnection"]]["InitialPosition"],
                               hinge[f"{side}FrameInitialPosition"])]
        for side in ("In", "Out")
    ]
    assert ends[0] == pytest.approx(ends[1])

    for deck in ("Pontoon A", "Pontoon B"):
        floats = [b for b in buoys.values() if b["Connection"] == deck]
        assert len(floats) == 4
        mass = buoys[deck]["Mass"] + sum(f["Mass"] for f in floats)
        displaced = 0.0
        for f in floats:
            draught = -(buoys[deck]["InitialPosition"][2] + f["InitialPosition"][2])
            diameter = f["Cylinders"][0]["CylinderOuterDiameter"]
            displaced += 1.025 * math.pi * diameter**2 / 4 * draught
        assert displaced == pytest.approx(mass, rel=2e-3)


def test_example_joint_is_stiff_except_about_the_hinge(generated):
    """About 100 times the pontoon's own heave and pitch stiffness."""
    matrix = _objects(generated)["Constraints"][0][STIFFNESS]
    heave = 1.025 * 9.80665 * 4 * math.pi
    pitch = heave * 4**2
    assert matrix[2][2] / heave > 100
    assert matrix[3][3] / pitch > 90
    assert matrix[4] == [0] * 6
