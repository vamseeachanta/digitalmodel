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
    model.stack_up_table = pd.DataFrame({"Component": ["Joint"],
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


def test_extreme_only_selects_static_soil_and_extreme_drag():
    model = riser(ROWS)
    model.cfg.update(default={"analysis": {
        "host": {"id": 1}, "well": {"id": 1},
        "riser": {"shape": "vertical", "type": {"drilling": True}},
        "loading_type": {"Extreme": True, "Fatigue": False}}},
        stack_up={"stroke_setting": {"initial_down_stroke": 0,
                                     "model_stroke_in_and_out_limits": False}})
    model.hosts = pd.DataFrame([dict(host_id=1, host_name="synthetic", construction_type="test")])
    model.stack_up_table = pd.DataFrame({"Component": ["Support Spring", "MSL", "Joint"],
        "No. Of. Joints": [1, 0, 1], "Component Top Elevation above Mudline": [0, 100, 0],
        "Aux Lines Present": [0, 0, 1]})
    model.riser_joints["Lateral Drag Coefficient, Extreme, Cd"] = 1.4
    model.riser_joints["Axial Drag Coefficient, Extreme, Cd"] = 0
    model.assign_key_properties_to_self()
    model.calculate_auxiliary_line_properties()
    model.calculate_joint_properties()
    assert model.pipe_properties[0]["section_properties"]["pipe"]["Cd"][0] == 1.4
    assert model.geotechnical_application_type == "static"


def test_only_matching_stack_component_includes_auxiliary_contents():
    model = riser([row("Bare", "riser_joint"), *ROWS])
    model.stack_up_table = pd.DataFrame({"Component": ["Bare", "Joint", "Choke"],
                                         "Aux Lines Present": [0, 1, 1]})
    model.calculate_auxiliary_line_properties()
    model.calculate_joint_properties()
    ids = [item["section_properties"]["pipe"]["internal_fluid_ID"] for item in model.pipe_properties]
    assert ids == pytest.approx([0.48895, math.hypot(0.48895, 0.0889, 0.0889), 0.0889, 0.0889])


def test_explicit_si_steel_density():
    model = riser(ROWS)
    model.cfg["default"] = {"units": {"Rho": "kg/m3", "SteelRho": "kg/m3"}}
    model.cfg["Material"]["Steel"]["Rho"] = 7850
    model.calculate_auxiliary_line_properties()
    model.calculate_joint_properties()
    dry = model.pipe_properties[0]["section_properties"]["pipe"]["MassPerUnitLength"]
    assert dry == pytest.approx(7850 * math.pi / 4 * (0.5334**2 - 0.48895**2), rel=3e-5)


def test_legacy_generic_density_unit_keeps_imperial_steel():
    # Main's YAML declares Rho: kg/m3 for seawater and no SteelRho; steel stays
    # 0.2817929 lb/in3 = 7800.13 kg/m3 (1 lb = 0.4536 kg, 1 in = 0.0254 m).
    model = riser(ROWS)
    model.cfg["default"] = {"units": {"Rho": "kg/m3"}}
    model.calculate_auxiliary_line_properties()
    model.calculate_joint_properties()
    pipe = model.pipe_properties[0]["section_properties"]["pipe"]
    area = math.pi / 4 * (0.5334**2 - 0.48895**2)
    assert pipe["MassPerUnitLength"] == pytest.approx(0.2817929 * 0.4536 / 0.0254**3 * area, rel=3e-5)
    assert pipe["MassPerUnitLength"] == pytest.approx(278.396, rel=1e-5)
    # Wet mass removes the seawater displaced by the steel annulus.
    assert pipe["wet_weight_per_unit_length"] == pytest.approx(278.396 - 1025.0 * area, rel=1e-5)


@pytest.mark.parametrize("unit", ["kg/m^3", "", None, True])
def test_unknown_steel_density_unit_is_refused(unit):
    model = riser(ROWS)
    model.cfg["default"] = {"units": {"SteelRho": unit}}
    model.calculate_auxiliary_line_properties()
    with pytest.raises(ValueError, match="SteelRho"):
        model.calculate_joint_properties()


@pytest.mark.parametrize("kind", ["riser_joint", "auxiliary_line"])
@pytest.mark.parametrize("wall", [-0.875, 0, 10.5, NAN])
def test_invalid_wall_has_no_section_properties(kind, wall):
    model = riser([row("Joint", kind, wt=wall)])
    with pytest.raises(ValueError, match="Pipe"):
        model.calculate_auxiliary_line_properties()
        if kind == "riser_joint":
            model.calculate_joint_properties()


@pytest.mark.parametrize("length, dry, wet", [(0, 14, 12), (75, 14, 15), (75, 0, -2), (75, 14, NAN)])
def test_measured_joint_needs_positive_length_mass_and_displacement(length, dry, wet):
    joint = row("Joint", "riser_joint", "measured")
    joint[5:8] = length, dry, wet
    model = riser([joint])
    model.calculate_auxiliary_line_properties()
    with pytest.raises(ValueError):
        model.calculate_joint_properties()


@pytest.mark.parametrize("diameter", [0, -21, None])
def test_drag_diameter_is_positive_or_defaults_to_buoyancy(diameter):
    model = riser([row("Joint", "riser_joint")])
    model.riser_joints["Drag Diameter"] = diameter
    model.calculate_auxiliary_line_properties()
    if diameter is None:
        model.calculate_joint_properties()
        assert model.pipe_properties[0]["section_properties"]["pipe"]["drag_diameter"] == pytest.approx(0.5334)
    else:
        with pytest.raises(ValueError):
            model.calculate_joint_properties()


@pytest.mark.parametrize("method", ["measured", "calculated"])
@pytest.mark.parametrize("density", [-1025, True, NAN])
def test_invalid_seawater_density(method, density):
    joint = row("Joint", "riser_joint", method)
    joint[6:8] = 14, 12
    model = riser([joint])
    model.cfg["Material"]["SeaWater"]["Rho"] = density
    model.calculate_auxiliary_line_properties()
    with pytest.raises((ValueError, TypeError), match="SeaWater"):
        model.calculate_joint_properties()
