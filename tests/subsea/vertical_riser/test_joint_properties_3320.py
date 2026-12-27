"""Auxiliary-line bore area and Weight Method checks for VerticalRiser (#3320).

All joints are synthetic: a 21 in x 0.875 in riser joint and two 4.5 in x
0.5 in auxiliary lines. Expected values are written out from
pi/4 * (OD - 2 WT)**2 with 1 in = 0.0254 m (NIST SP 811, Appendix B.8).
"""

import math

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
