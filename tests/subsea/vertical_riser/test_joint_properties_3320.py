"""Auxiliary-line bore area and Weight Method checks for VerticalRiser (#3320).

All joints are synthetic: a 21 in x 0.875 in riser joint and two 4.5 in x
0.5 in auxiliary lines. Expected values are written out from
pi/4 * (OD - 2 WT)**2 with 1 in = 0.0254 m (NIST SP 811, Appendix B.8).
"""

import datetime as dt
import math

import numpy as np
import pandas as pd
import pytest

from digitalmodel.subsea.vertical_riser.vertical_riser_components import VerticalRiser

COLUMNS = [
    "Component", "Joint Type", "Weight Method", "Pipe OD", "Pipe WT", "Length",
    "Dry wt.", "Wet wt.", "Drag Diameter",
    "Lateral Drag Coefficient, Fatigue, Cd", "Axial Drag Coefficient, Fatigue, Cd",
    "Lateral Added mass, Ca", "Axial Added mass, Ca",
]
NAN = float("nan")
MATERIAL = {
    "Steel": {"E": 30e6, "Rho": 0.2817929, "Poissionsratio": 0.3,
              "Grades": {"API 5L X80": {"SMYS": 80000, "SMUS": 95000}}},
    "SeaWater": {"Rho": 1025.0},
}


def row(name, kind, method="calculated", od=21.0, wt=0.875):
    return [name, kind, method, od, wt, 75.0, NAN, NAN, NAN, 1.0, 0.0, 1.0, 0.0]


def riser(rows, aux_present=1):
    model = VerticalRiser({"Material": {k: dict(v) for k, v in MATERIAL.items()}})
    model.fea_type = "Fatigue"
    model.riser_joints = pd.DataFrame(rows, columns=COLUMNS)
    model.stack_up_table = pd.DataFrame({"Component": ["Riser"],
                                         "Aux Lines Present": [aux_present]})
    return model


ROWS = [row("Joint", "riser_joint"),
        row("Choke", "auxiliary_line", od=4.5, wt=0.5),
        row("Kill", "auxiliary_line", od=4.5, wt=0.5)]


def test_auxiliary_bore_area_is_summed_from_the_auxiliary_rows():
    model = riser(ROWS)
    model.calculate_auxiliary_line_properties()  # runs before any joint property
    # Two 3.5 in bores: 2 * pi/4 * 0.0889**2 = 1.24143e-2 m**2 (was 0.0).
    assert model.auxiliary_lines_properties["Ai"] == pytest.approx(
        2 * math.pi / 4 * 0.0889**2, rel=1e-12)


def test_no_auxiliary_rows_give_zero_area():
    model = riser([row("Joint", "riser_joint")])
    model.calculate_auxiliary_line_properties()
    assert model.auxiliary_lines_properties["Ai"] == 0.0


def test_effective_internal_diameter_includes_auxiliary_bores():
    model = riser(ROWS)
    model.calculate_auxiliary_line_properties()
    model.calculate_joint_properties()
    joint = model.pipe_properties[0]["section_properties"]["pipe"]
    # sqrt(0.48895**2 + 2 * 0.0889**2) = 0.504855 m; main bore alone 0.48895 m.
    assert joint["internal_fluid_ID"] == pytest.approx(
        math.sqrt(0.48895**2 + 2 * 0.0889**2), rel=1e-12)
    assert joint["ID"] == pytest.approx(0.48895, rel=1e-12)


def test_without_auxiliary_flag_the_internal_diameter_is_the_bore():
    model = riser(ROWS, aux_present=0)
    model.calculate_auxiliary_line_properties()
    model.calculate_joint_properties()
    joint = model.pipe_properties[0]["section_properties"]["pipe"]
    assert joint["internal_fluid_ID"] == pytest.approx(0.48895, rel=1e-12)


@pytest.mark.parametrize("method", ["", "estimated", NAN])
def test_unknown_weight_method_is_refused_with_the_joint_name(method):
    model = riser([row("Odd joint", "riser_joint", method=method)])
    model.calculate_auxiliary_line_properties()
    with pytest.raises(ValueError, match="Odd joint"):
        model.calculate_joint_properties()


def test_stack_adds_auxiliary_steel_once_only_on_calculated_carrier():
    from digitalmodel.infrastructure.base_solvers.marine.typical_riser_stack_up_calculations import (
        TypicalRiserStackUpCalculations,
    )

    measured = row("Measured", "riser_joint", "measured")
    measured[6:8] = [30, 5]
    model = riser([*ROWS, measured])
    model.cfg["Material"]["Fluid"] = {"Rho": 1025}
    model.stack_up_table = pd.DataFrame({
        "Component": ["Joint", "Joint", "Choke", "Measured"],
        "Aux Lines Present": [1, 0, 1, 1],
    })
    model.calculate_auxiliary_line_properties()
    model.calculate_joint_properties()
    stack = TypicalRiserStackUpCalculations(model)
    stack.stack_up_properties_df = pd.DataFrame()
    stack.assign_key_properties_to_df()
    # Wall areas in square inches, using the model's lb to kg conversion.
    main = math.pi / 4 * (21**2 - 19.25**2)
    line = math.pi / 4 * (4.5**2 - 3.5**2)
    for i, area in enumerate([main + 2 * line, main, line]):
        dry = area * 0.2817929 * 0.4536 / 0.0254
        wet = dry - 1025 * area * 0.0254**2
        for kind, mass in [("dry", dry), ("wet", wet)]:
            assert stack.stack_up_properties_df.loc[i, kind + "_weight_per_unit_length"] == (
                pytest.approx(mass * 9.81 / 1000)
            )
    assert stack.stack_up_properties_df.loc[3, "dry_weight_per_unit_length"] == (
        pytest.approx(30 * 0.4536 * 9.81 / (75 * 0.3048))
    )


@pytest.fixture
def measured_line_stack():
    from digitalmodel.infrastructure.base_solvers.marine.typical_riser_stack_up_calculations import (
        TypicalRiserStackUpCalculations,
    )

    line = row("Choke", "auxiliary_line", "measured", 4.5, 0.5)
    line[5:8] = [75, 1.6, 1]
    model = riser([ROWS[0], line], aux_present=np.int32(1))
    model.cfg["Material"]["Fluid"] = {"Rho": 1025}
    model.stack_up_table.loc[0, "Component"] = "Joint"
    model.water_depth = 100
    model.calculate_auxiliary_line_properties()
    stack = TypicalRiserStackUpCalculations(model)
    stack.stack_up_properties_df = pd.DataFrame({
        "component_bottom_elevation_above_mudline": [0.0],
        "component_top_elevation_above_mudline": [22.86],
        "stack_length": [22.86],
    })
    return stack


BAD_SCALARS = [
    NAN, math.inf, None, True, np.bool_(False), np.ma.masked, np.timedelta64(1, "D"),
    np.datetime64("2026-01-01"), dt.timedelta(days=1), dt.datetime(2026, 1, 1),
    1 + 0j, "1", "missing", "",
]


@pytest.mark.parametrize("field", ["Wet wt.", "Dry wt.", "Length"])
@pytest.mark.parametrize("bad", BAD_SCALARS)
def test_incomplete_measured_line_refused(measured_line_stack, field, bad):
    model = measured_line_stack.riser_model
    # Keep the original scalar type even for columns containing only numbers.
    model.riser_joints[field] = model.riser_joints[field].astype(object)
    model.riser_joints.at[1, field] = bad
    with pytest.raises(ValueError, match=f"Choke.*{field}"):
        model.calculate_joint_properties()
    assert model.pipe_properties == []


@pytest.mark.parametrize("field", ["Dry wt.", "Wet wt.", "Length"])
def test_missing_measurement_column_names_line_and_field(measured_line_stack, field):
    model = measured_line_stack.riser_model
    model.riser_joints = model.riser_joints.drop(columns=field)
    with pytest.raises(ValueError, match=f"Choke.*{field}"):
        model.calculate_joint_properties()


@pytest.mark.parametrize("field", ["MassPerUnitLength", "wet_weight_per_unit_length"])
@pytest.mark.parametrize("bad", BAD_SCALARS)
def test_invalid_auxiliary_mass_refused_before_addition(measured_line_stack, field, bad):
    model = measured_line_stack.riser_model
    model.calculate_joint_properties()
    model.pipe_properties[1]["section_properties"]["pipe"][field] = bad
    with pytest.raises(ValueError, match=f"Choke.*{field}"):
        measured_line_stack.assign_key_properties_to_df()


@pytest.mark.parametrize("wet_kip", [np.int32(1), 0, -0.5])
def test_submerged_carrier_includes_measured_line_once(measured_line_stack, wet_kip):
    stack = measured_line_stack
    model = stack.riser_model
    model.riser_joints["Wet wt."] = pd.Series([NAN, wet_kip], dtype=object)
    model.calculate_joint_properties()
    stack.assign_key_properties_to_df()
    stack.evaluate_stack_in_service_weights()
    # Flooded joint with seawater inside, so contents add no net weight.
    area = math.pi / 4 * (21**2 - 19.25**2)
    main_wet = area * (0.2817929 * 0.4536 / 0.0254 - 1025 * 0.0254**2)
    expected = (main_wet * 22.86 + float(wet_kip) * 1000 * 0.4536) * 9.81 / 1000
    assert stack.stack_up_properties_df.loc[0, "stack_in_service_weight"] == pytest.approx(expected)


@pytest.mark.parametrize("field", ["Dry wt.", "Length"])
@pytest.mark.parametrize("bad", [0, -1])
def test_measured_line_needs_positive_length_and_dry_mass(measured_line_stack, field, bad):
    model = measured_line_stack.riser_model
    model.riser_joints.at[1, field] = bad
    with pytest.raises(ValueError, match=f"Choke.*{field}"):
        model.calculate_joint_properties()


@pytest.mark.parametrize("field", ["stack_index", "joint_index", "Aux Lines Present"])
@pytest.mark.parametrize("bad", [*BAD_SCALARS, -1, 0.5, 2])
def test_assembly_requires_valid_positions_and_flag(measured_line_stack, field, bad):
    stack = measured_line_stack
    model = stack.riser_model
    model.calculate_joint_properties()
    args = {"stack_index": np.int32(0), "joint_index": np.int32(0)}
    if field == "Aux Lines Present":
        model.stack_up_table[field] = pd.Series([bad], dtype=object)
    else:
        args[field] = bad
    with pytest.raises(ValueError, match=field):
        stack._assembly_masses(**args)
