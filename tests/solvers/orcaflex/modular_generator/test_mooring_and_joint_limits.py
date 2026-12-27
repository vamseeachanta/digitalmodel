"""Hand checks for Orcina studless chain, flooded wire and calculated DOFs."""

import math

import numpy as np
import pytest
import yaml

from digitalmodel.solvers.orcaflex.modular_generator.routers.fowt_attitude import buoy_attitude
from digitalmodel.solvers.orcaflex.modular_generator.routers.mooring_router import MooringRouter
from digitalmodel.solvers.orcaflex.modular_generator.schema.fowt import FowtHull, FowtRna
from digitalmodel.solvers.orcaflex.modular_generator.schema.generic import GenericLineType
from digitalmodel.solvers.orcaflex.modular_generator.schema.mooring import MooringLine, MooringSegment

from ._fowt_support import SPEC_FILE
from .routers.test_mooring_fibre_types_3977 import fibre
from .routers.test_mooring_router import (
    _chain_segment, _polyester_segment, _simple_mooring_line, _wire_segment,
)
from .test_matrix_constraints import DAMPING, JOINT, STIFFNESS, _diagonal, _native


def properties(segment):
    return MooringRouter()._segment_to_linetype(segment)["properties"]


@pytest.mark.parametrize("segment", [
    _chain_segment(), _polyester_segment(), _wire_segment(), fibre(), fibre("nylon"),
])
def test_no_compression(segment):
    # Orcina Line types, Limits. Euler capacity is zero for EI = 0.
    p = properties(segment)
    assert p["EI"][0] == 0 and p["CompressionIsLimited"] == "Yes"


def test_studless_drag():
    # Orcina Chain, studless. At 1 m/s, axial area per metre = pi * Dax.
    p = properties(_chain_segment(0.076))
    assert 0.5125 * p["NormalDragLiftDiameter"] * p["Cd"][0] == pytest.approx(0.09348)
    assert 0.5125 * math.pi * p["AxialDragLiftDiameter"] * p["Cd"][2] == pytest.approx(0.0447925)
    assert p["Ca"] == [1, None, 0.5]


def submerged_weight(p):
    return (p["MassPerUnitLength"] - 1.025 * math.pi * p["OD"]**2 / 4) * 9.80665


def test_studless_weight():
    # Orcina Chain, 19.9 d² te/m and displacement OD = 1.8 d.
    p = properties(_chain_segment(0.076))
    assert p["MassPerUnitLength"] == pytest.approx(0.1149424)
    assert p["OD"] == pytest.approx(0.1368)
    assert submerged_weight(p) == pytest.approx(0.97946, abs=5e-6)


def test_wire_weight():
    # Free-flooding steel volume = 0.02524112 / 7.85 m³/m.
    p = properties(_wire_segment(0.076))
    assert p["OD"] == pytest.approx(0.0639845)
    assert submerged_weight(p) == pytest.approx(0.21521, abs=5e-6)
    for key in ("OuterContactDiameter", "NormalDragLiftDiameter", "AxialDragLiftDiameter"):
        assert p[key] == 0.076


@pytest.mark.parametrize("field,value", [
    ("diameter", True), ("diameter", math.inf), ("length", "inf"),
    ("breaking_load", "inf"), ("breaking_load_kn", 4000),
])
def test_segment_data(field, value):
    data = dict(type="chain", diameter=0.076, length=200, grade="R4", breaking_load=4000)
    assert properties(MooringSegment(**data))["AllowableTension"] == 4000
    data.pop("breaking_load")
    data[field] = value
    with pytest.raises(ValueError, match=field):
        MooringSegment(**data)


@pytest.mark.parametrize("field", ["fairlead", "fixed", "line_end_position", "pretension"])
def test_line_data(field):
    data = _simple_mooring_line(pretension=500).model_dump()
    if field == "fixed":
        data["anchor"].update(type="fixed", position=[0, 0, math.nan])
    elif field == "fairlead":
        data["fairlead"]["position"][0] = math.nan
    elif field == "pretension":
        data[field] = True
    else:
        data[field][-1] = math.nan
    with pytest.raises(ValueError):
        MooringLine(**data)


def test_joint_companion():
    k = _diagonal(1000, 0, 0, 0, 0, 0)
    joint = _native(**JOINT, properties={STIFFNESS: k}, free_dofs=["x"],
                    damping_matrix=[200, 0, 0, 0, 0, 0])
    assert joint[STIFFNESS][0][0] * 0.1 == 100
    assert joint[DAMPING][0][0] == 200


def test_native_fixed_axis():
    rows = [[False], [True], [False], [False], [False], [False]]
    with pytest.raises(ValueError, match="fixed"):
        _native(**JOINT, properties={"DOFFree, DOFInitialValue": rows},
                stiffness_matrix=[1000, 0, 0, 0, 0, 0])


def test_override_od():
    with pytest.raises(ValueError, match="outer_diameter"):
        GenericLineType(name="rope", routed_mass_and_od=(0.02, 0.15),
                        mass_per_length=0.03, outer_diameter=True)


def test_positive_period_required():
    hull = yaml.safe_load(SPEC_FILE.read_text())["fowt"]["hull"]
    hull["radiation"] = [dict(hull["radiation"][0], period=0)]
    with pytest.raises(ValueError, match="period"):
        FowtHull(**hull)


@pytest.mark.parametrize("body,moments", [
    ("hull", [-4e6, 4e6, 6e6]), ("hull", [1, 1, 3]),
    ("rna", [100000, 30000, 40000]), ("rna", [10000, 10000, 30000]),
])
def test_principal_moments(body, moments):
    # Rotate the axes so checking only the diagonal cannot suffice.
    rotation = np.array([[1, 2, 2], [2, 1, -2], [-2, 2, -1]]) / 3
    tensor = (rotation @ np.diag(moments) @ rotation.T).tolist()
    data = (yaml.safe_load(SPEC_FILE.read_text())["fowt"]["hull"] if body == "hull"
            else dict(mass=100, centre_of_mass_from_tower_top=[0, 0, 0]))
    data["inertia_about_centre_of_mass"] = tensor
    with pytest.raises(ValueError, match="inertia"):
        (FowtHull if body == "hull" else FowtRna)(**data)


@pytest.mark.parametrize("sign", [-1, 1])
def test_singular_attitude(sign):
    # Rx(90) Ry(±90) Rz(0), Orcina 6D buoy axes.
    r = [[0, 0, sign], [sign, 0, 0], [0, 1, 0]]
    assert buoy_attitude(r) == pytest.approx([90, 90 * sign, 0])


def test_finite_attitude():
    with pytest.raises(ValueError, match="finite"):
        buoy_attitude([[1, 0, math.nan], [0, 1, 0], [0, 0, 1]])


def test_studlink_chain_keeps_its_construction():
    # Orcina Chain, studlink: 21.9 d² te/m, OD 1.89 d, Cd 2.6 normal, 1.4 axial.
    # 100 mm: 0.219 - 1.025 * pi/4 * 0.189² = 0.1902445 te/m -> 1.86565 kN/m.
    from digitalmodel.data_systems import mooring_chain_cases as chain

    (case,) = chain.expand_cases(water_depths_m=[500], diameters_mm=[100], grades=["R4"],
                                 constructions=["studlink"], line_length_m=[1000])
    segment = MooringSegment(**chain.to_modular_segment(case))
    linetype = MooringRouter()._segment_to_linetype(segment)
    p = linetype["properties"]
    assert p["MassPerUnitLength"] == pytest.approx(0.219)
    assert p["EA"] == pytest.approx(1_010_000)
    assert p["OD"] == pytest.approx(0.189)
    assert p["Cd"] == [2.6, None, 1.4]
    assert submerged_weight(p) == pytest.approx(1.86565, abs=5e-6)
    assert linetype["name"] != MooringRouter()._linetype_name(
        segment.model_copy(update={"construction": None}))


@pytest.mark.parametrize("value", ["studded", True, 1, math.nan])
def test_chain_construction_domain(value):
    data = dict(type="chain", diameter=0.1, length=200, grade="R4", construction=value)
    with pytest.raises(ValueError, match="construction"):
        MooringSegment(**data)


def test_construction_is_chain_only():
    with pytest.raises(ValueError, match="construction"):
        MooringSegment(type="wire_rope", diameter=0.076, length=200, construction="studless")
