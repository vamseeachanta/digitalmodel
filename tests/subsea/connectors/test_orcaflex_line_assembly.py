# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""Fixed-end line assembly checks with synthetic inputs and hand-derived outputs.

All fixture quantities are arbitrary test inputs, not design recommendations.
Hubs (0, 0, -10) m and (3, 4, -10) m are sqrt(3^2 + 4^2) = 5 m apart, and
two 3 m sections give 6 m of unstretched line.
"""

import math
import os
from pathlib import Path
import subprocess
import sys

import pytest
import yaml

from digitalmodel.subsea.connectors import (
    JumperType,
    PipeSection,
    build_jumper_line,
    build_jumper_line_type,
    get_jumper_spec,
)

CONNECTION_KEY = (
    "Connection, ConnectionX, ConnectionY, ConnectionZ, "
    "ConnectionAzimuth, ConnectionDeclination, ConnectionGamma, "
    "ConnectionReleaseStage, ConnectionzRelativeTo"
)
STIFFNESS_KEY = (
    "ConnectionxBendingStiffness, ConnectionyBendingStiffness, "
    "ConnectionTwistingStiffness"
)
SECTION_KEY = "LineType, Length, TargetSegmentLength"


def line_type():
    """Synthetic structural fragment; values match test_orcaflex_export."""
    return build_jumper_line_type(
        get_jumper_spec(JumperType.FLEXIBLE), PipeSection(0.25, 0.025),
        name="dynamic-jumper", mass_per_length_kg_m=250.0,
        axial_stiffness_n=4_000_000.0, bending_stiffness_nm2=(20_000.0, 30_000.0),
        torsional_stiffness_nm2=10_000.0,
    )


def inputs(**changes):
    values = dict(
        name="jumper-line",
        end_a_m=(0.0, 0.0, -10.0),
        end_b_m=(3.0, 4.0, -10.0),
        end_a_orientation_deg=(0.0, 90.0, 0.0),
        end_b_orientation_deg=(180.0, 90.0, 0.0),
        section_lengths_m=(3.0, 3.0),
        target_segment_lengths_m=(0.5, 0.25),
    )
    values.update(changes)
    return values


def assemble(fragment=None, **changes):
    return build_jumper_line(fragment or line_type(), **inputs(**changes))


def test_line_tables_carry_supplied_values_and_line_type_reference():
    """Every value is an input copied into the installation table format."""
    assert assemble() == {
        "name": "jumper-line",
        "line_type_refs": ["dynamic-jumper"],
        "properties": {
            "IncludeTorsion": "Yes",
            "LengthAndEndOrientations": "Explicit",
            CONNECTION_KEY: [
                ["Fixed", 0.0, 0.0, -10.0, 0.0, 90.0, 0.0, None, None],
                ["Fixed", 3.0, 4.0, -10.0, 180.0, 90.0, 0.0, None, None],
            ],
            STIFFNESS_KEY: [["Infinity", None, "Infinity"], ["Infinity", None, "Infinity"]],
            SECTION_KEY: [
                ["dynamic-jumper", 3.0, 0.5],
                ["dynamic-jumper", 3.0, 0.25],
            ],
        },
    }


def test_generic_builder_emits_line_type_and_line_as_yaml():
    """The schema accepts both fragments and the builder emits them unchanged."""
    from digitalmodel.solvers.orcaflex.modular_generator.builders.context import (
        BuilderContext,
    )
    from digitalmodel.solvers.orcaflex.modular_generator.builders.generic_builder import (
        GenericModelBuilder,
    )
    from digitalmodel.solvers.orcaflex.modular_generator.schema import ProjectInputSpec

    # Environment values are synthetic schema inputs, not design defaults.
    spec = ProjectInputSpec(
        metadata=dict(name="jumper-example", description="Synthetic unit example",
                      structure="jumper", operation="generic"),
        environment=dict(water=dict(depth=100.0, density=1.0),
                         seabed=dict(stiffness=dict(normal=100.0, shear=100.0))),
        generic=dict(line_types=[line_type()], lines=[assemble()]),
    )
    result = yaml.safe_load(yaml.safe_dump(
        GenericModelBuilder(spec, BuilderContext()).build()
    ))
    assert [item["Name"] for item in result["LineTypes"]] == ["dynamic-jumper"]
    (line,) = result["Lines"]
    assert line["Name"] == "jumper-line"
    assert line[SECTION_KEY] == [
        ["dynamic-jumper", 3.0, 0.5], ["dynamic-jumper", 3.0, 0.25],
    ]
    assert line[CONNECTION_KEY][1][:4] == ["Fixed", 3.0, 4.0, -10.0]
    assert line["LengthAndEndOrientations"] == "Explicit"


def test_assembly_and_yaml_builder_neither_import_nor_probe_solver_binding():
    """Repeat the builder check with fresh imports guarded against the binding."""
    script = """
import importlib.abc
import importlib.util
import runpy
import sys

def reject_solver(name):
    if name.split('.')[0].lower() == 'orcfxapi':
        raise AssertionError('Solver binding must not be imported or probed')

class Guard(importlib.abc.MetaPathFinder):
    def find_spec(self, fullname, path=None, target=None):
        reject_solver(fullname)

original_find_spec = importlib.util.find_spec
def guarded_find_spec(name, package=None):
    reject_solver(name)
    return original_find_spec(name, package)

sys.meta_path.insert(0, Guard())
importlib.util.find_spec = guarded_find_spec
tests = runpy.run_path(sys.argv[1])
tests['test_generic_builder_emits_line_type_and_line_as_yaml']()
"""
    test_file = Path(__file__).resolve()
    env = dict(os.environ, PYTHONPATH=str(test_file.parents[3] / "src"))
    result = subprocess.run(
        [sys.executable, "-c", script, str(test_file)], env=env,
        capture_output=True, text=True, timeout=60,
    )
    assert result.returncode == 0, result.stderr


def test_line_equal_to_hub_distance_is_accepted():
    """A single 5 m section exactly spans the 5 m hub-to-hub distance."""
    result = assemble(section_lengths_m=(5.0,), target_segment_lengths_m=(0.5,))
    assert result["properties"][SECTION_KEY] == [["dynamic-jumper", 5.0, 0.5]]


def test_unequal_end_gammas_are_held_in_torsion():
    """Gamma needs torsion and a stiff twisting connection at both ends."""
    properties = assemble(end_a_orientation_deg=(0.0, 90.0, 30.0),
                          end_b_orientation_deg=(180.0, 90.0, -45.0))["properties"]
    assert [row[6] for row in properties[CONNECTION_KEY]] == [30.0, -45.0]
    assert properties["IncludeTorsion"] == "Yes"
    assert [row[2] for row in properties[STIFFNESS_KEY]] == ["Infinity", "Infinity"]


def test_line_equal_to_decimal_hub_distance_is_accepted():
    """0.4 - 0.1 rounds above 0.3, yet a 0.3 m section spans the hubs."""
    assert 0.4 - 0.1 > 0.3
    result = assemble(end_a_m=(0.1, 0.0, 0.0), end_b_m=(0.4, 0.0, 0.0),
                      section_lengths_m=(0.3,), target_segment_lengths_m=(0.1,))
    assert result["properties"][SECTION_KEY] == [["dynamic-jumper", 0.3, 0.1]]


def test_line_name_matching_its_line_type_is_rejected():
    with pytest.raises(ValueError, match="differ from the line_type"):
        assemble(name="Dynamic-Jumper")


def test_line_shorter_than_hub_distance_is_rejected():
    """2 m + 2.9 m = 4.9 m is shorter than the 5 m hub-to-hub distance."""
    with pytest.raises(ValueError, match="shorter than the hub-to-hub distance"):
        assemble(section_lengths_m=(2.0, 2.9))


@pytest.mark.parametrize("fragment", [{}, {"name": ""}, {"name": "  "},
                                      {"name": None}, {"name": 1}])
def test_line_type_reference_comes_from_a_named_fragment(fragment):
    with pytest.raises(ValueError, match="line_type"):
        build_jumper_line(fragment, **inputs())


@pytest.mark.parametrize("name", ["", "  ", None])
def test_blank_line_name_is_rejected(name):
    with pytest.raises(ValueError, match="name"):
        assemble(name=name)


@pytest.mark.parametrize("field", [
    "end_a_m", "end_b_m", "end_a_orientation_deg", "end_b_orientation_deg",
])
@pytest.mark.parametrize("value", [
    (0.0, 0.0), (0.0, 0.0, 0.0, 0.0), (0.0, math.nan, 0.0),
    (0.0, 0.0, math.inf), (True, 0.0, 0.0), "xyz", None,
])
def test_vectors_require_three_finite_values(field, value):
    with pytest.raises(ValueError, match=field):
        assemble(**{field: value})


@pytest.mark.parametrize("field", ["section_lengths_m", "target_segment_lengths_m"])
@pytest.mark.parametrize("value", [0.0, -1.0, math.nan, math.inf, True])
def test_lengths_must_be_finite_and_positive(field, value):
    with pytest.raises(ValueError, match=field):
        assemble(**{field: (value, 3.0)})


@pytest.mark.parametrize("lengths, targets", [
    ((), ()), ((3.0, 3.0), (0.5,)), ((6.0,), (0.5, 0.5)),
])
def test_one_target_segment_length_per_section(lengths, targets):
    with pytest.raises(ValueError, match="one value per section"):
        assemble(section_lengths_m=lengths, target_segment_lengths_m=targets)


@pytest.mark.parametrize("field", ["section_lengths_m", "target_segment_lengths_m"])
def test_length_tables_must_be_sequences(field):
    with pytest.raises(ValueError, match=field):
        assemble(**{field: 6.0})
