"""Shared base of the DNV-RP-H103 6D buoy classes (issue #23).

The 23 methods that were byte-identical in the circular and rectangular classes
now live once in ``buoy_base.DNVRPH103BuoyBase``. These tests pin that move:

- each shared method resolves to the base and is not redefined by a shape;
- each shape keeps its own dimension, coefficient and inertia methods;
- the full exported buoy for one case matches literal values. The literals were
  produced by the circular and rectangular classes of main d28bf023, before the
  move; they are a characterization of existing behaviour, not a validation of
  any coefficient against DNV-RP-H103;
- the calculator digest of the structure workflow covers the base module, so a
  change to inherited calculation code still changes the recorded digest.
"""

import copy
import hashlib
import inspect
import math
from pathlib import Path

import pytest
import yaml

from digitalmodel.infrastructure.base_solvers.hydrodynamics.buoy_base import (
    DNVRPH103BuoyBase,
)
from digitalmodel.infrastructure.base_solvers.hydrodynamics.code_dnvrph103_hydrodynamics_circular import (
    DNVRPH103_hydrodynamics_circular,
)
from digitalmodel.infrastructure.base_solvers.hydrodynamics.code_dnvrph103_hydrodynamics_rectangular import (
    DNVRPH103_hydrodynamics_rectangular,
)
from digitalmodel.solvers.orcaflex.orcaflex_model_utilities import (
    OrcaflexModelUtilities,
)

SHAPES = [DNVRPH103_hydrodynamics_circular, DNVRPH103_hydrodynamics_rectangular]

SHARED = [
    "__init__", "get_orcaflex_6dbuoy", "get_properties", "save_6d_buoy_models",
    "save_6d_buoy_by_zone", "save_model", "update_6d_buoy_rotational",
    "update_6d_buoy_inertia", "update_6d_buoy_translational",
    "get_translational_properties", "get_translational_x", "get_translational_y",
    "get_translational_z", "get_splash_from_deep_drag",
    "get_translational_circular", "get_mass_added_with_perforation",
    "get_rotational_properties", "get_area_moment_of_intertia",
    "get_moment_coefficient", "get_ca_intertial_x", "get_ca_intertial_y",
    "get_ca_intertial_z", "get_newman_ca",
]

SHAPE_SPECIFIC = [
    "update_6d_buoy", "get_translational_ca", "get_translational_cd",
    "get_translational_x_ca", "get_translational_y_ca", "get_translational_z_ca",
    "get_translational_x_cd", "get_translational_y_cd", "get_translational_z_cd",
    "get_x_dimensions", "get_y_dimensions", "get_z_dimensions",
    "get_shape_coordinates", "get_mass_moment_of_inertia",
    "get_hydrodynamic_intertia", "get_area_moment_of_inertia_by_type",
    "get_added_inertia_coefficient",
]

LOOKUP = (
    Path(__file__).resolve().parents[2]
    / "src/digitalmodel/base_configs/modules/code_dnvrph103/code_dnvrph103.yml"
)


class Cfg(dict):
    """Attribute access as in the engine's configuration object."""

    def __getattr__(self, key):
        try:
            return self[key]
        except KeyError as error:
            raise AttributeError(key) from error


def make_cfg(**overrides):
    """Synthetic buoy, not engineering data; look-ups are the shipped table."""
    cfg = Cfg(yaml.safe_load(LOOKUP.read_text(encoding="utf-8")))
    cfg["inputs"] = Cfg({
        "l": 4.0, "w": 2.5, "h": 1.5, "r": 2.0, "m_air": 12000.0, "m_water": 400.0,
        "cog": {"x": 0.1, "y": -0.2, "z": 0.3},
        "cov": {"x": 0.0, "y": 0.0, "z": 0.25},
        "perforation_ratio": {"x": 0.0, "y": 0.1, "z": 0.4},
        "name": "buoy", "output_dir": None, "output_filename": "case",
        **overrides,
    })
    return cfg


# Exported deep-zone fields from main d28bf023 (before the move).
EXPECTED = {
    DNVRPH103_hydrodynamics_circular: {
        "Mass": 12.0, "Volume": 11.31707,
        "DragArea": [3.0, 2.7, 1.885],
        "DragForceCoefficient": [0.8, 0.8, 0.963],
        "AddedMassCoefficient": [0.265, 0.257, 0.121],
        "MomentsOfInertia": [5.25, 5.25, 6.0],
        "DragAreaMoment": [0.766, 0.766, 1.2],
        "DragMomentCoefficient": [1.0, 1.0, 1.0],
        "HydrodynamicInertia": [13.775, 13.775, 5.8],
        "AddedInertiaCoefficient": [0.003, 0.003, 0.104],
    },
    DNVRPH103_hydrodynamics_rectangular: {
        "Mass": 12.0, "Volume": 11.31707,
        "DragArea": [3.75, 5.4, 6.0],
        "DragForceCoefficient": [0.874, 1.143, 1.166],
        "AddedMassCoefficient": [0.456, 0.76, 0.599],
        "MomentsOfInertia": [8.5, 18.25, 22.25],
        "DragAreaMoment": [6.416, 23.666, 15.311],
        "DragMomentCoefficient": [1.0, 1.0, 1.0],
        "HydrodynamicInertia": [8.217, 17.642, 21.508],
        "AddedInertiaCoefficient": [0.189, 0.009, 0.496],
    },
}

SPLASH_CD = {
    DNVRPH103_hydrodynamics_circular: {"x": 2.5, "y": 2.5, "z": 2.8875},
    DNVRPH103_hydrodynamics_rectangular: {
        "x": 2.621806401235912, "y": 3.4277296157475696, "z": 3.4979999999999998,
    },
}


@pytest.mark.parametrize("shape", SHAPES, ids=lambda c: c.__name__)
@pytest.mark.parametrize("name", SHARED)
def test_shared_method_comes_from_the_base(shape, name):
    assert issubclass(shape, DNVRPH103BuoyBase)
    assert name in DNVRPH103BuoyBase.__dict__
    assert name not in shape.__dict__
    assert getattr(shape, name) is getattr(DNVRPH103BuoyBase, name)


@pytest.mark.parametrize("shape", SHAPES, ids=lambda c: c.__name__)
@pytest.mark.parametrize("name", SHAPE_SPECIFIC)
def test_shape_method_stays_in_the_shape(shape, name):
    assert name in shape.__dict__
    assert name not in DNVRPH103BuoyBase.__dict__


@pytest.mark.parametrize("shape", SHAPES, ids=lambda c: c.__name__)
def test_exported_buoy_matches_main_before_the_move(shape):
    calculator = shape()
    properties = calculator.get_properties(make_cfg())
    template = copy.deepcopy(OrcaflexModelUtilities().get_6d_buoy_template())
    buoy_6d = calculator.update_6d_buoy(template, properties, "deep")

    buoy = buoy_6d["6DBuoys"]["buoy"]
    assert {key: buoy[key] for key in EXPECTED[shape]} == EXPECTED[shape]
    assert buoy["CentreOfMass"] == [0.1, -0.2, 0.3]
    assert buoy["CentreOfVolume"] == [0.0, 0.0, 0.25]
    assert buoy["Height"] == 1.5
    assert properties["translational"]["cd"]["splash"] == SPLASH_CD[shape]
    assert "BaseFile" not in buoy_6d


@pytest.mark.parametrize("shape", SHAPES, ids=lambda c: c.__name__)
def test_saved_models_are_written_per_zone(shape, tmp_path):
    cfg = make_cfg(output_dir=str(tmp_path))
    cfg["zones"] = ["deep", "splash"]
    returned = shape().get_orcaflex_6dbuoy(cfg)

    assert returned is cfg
    assert set(cfg["code_dnvrph103"]["properties"]) == {
        "translational", "rotational", "I", "shape_coordinates",
    }
    written = sorted(path.name for path in tmp_path.iterdir())
    assert len(written) == 2
    assert written[0].startswith("case_deep") and written[1].startswith("case_splash")
    deep = yaml.safe_load((tmp_path / written[0]).read_text(encoding="utf-8"))
    splash = yaml.safe_load((tmp_path / written[1]).read_text(encoding="utf-8"))
    assert deep["6DBuoys"]["buoy"]["DragForceCoefficient"] == (
        EXPECTED[shape]["DragForceCoefficient"]
    )
    assert splash["6DBuoys"]["buoy"]["DragForceCoefficient"] == [
        round(SPLASH_CD[shape][axis], 3) for axis in "xyz"
    ]


def test_structure_workflow_digest_covers_the_base_module():
    from digitalmodel.workflows.structure_hydrodynamic_candidate import _calculate

    inputs = dict(make_cfg()["inputs"])
    _, _, _, digest = _calculate(inputs)

    shape_bytes = Path(inspect.getfile(DNVRPH103_hydrodynamics_rectangular)).read_bytes()
    base_bytes = Path(inspect.getfile(DNVRPH103BuoyBase)).read_bytes()
    assert digest == hashlib.sha256(shape_bytes + base_bytes).hexdigest()
    assert digest != hashlib.sha256(shape_bytes).hexdigest()


@pytest.mark.parametrize("shape, half_x, half_y", [
    (DNVRPH103_hydrodynamics_circular, 2, 2),
    (DNVRPH103_hydrodynamics_rectangular, 4, 3),
])
def test_template_keeps_base_file_and_vertex_order(shape, half_x, half_y):
    """Half spans of an 8 by 6 box or a diameter 4 cylinder, both 2 high."""
    calculator = shape()
    cfg = make_cfg(l=8, w=6, r=4, h=2, BaseFile="parent.yml")
    properties = calculator.get_properties(cfg)
    template = {"BaseFile": "old.yml", "6DBuoys": {"New": ["structure"], "structure": {}}}
    model = calculator.update_6d_buoy(template, properties, "splash")

    assert template["BaseFile"] == "old.yml"
    assert model["BaseFile"] == "parent.yml"
    assert model["6DBuoys"] is template["6DBuoys"]
    assert model["6DBuoys"]["New"] == ["buoy"]
    assert "structure" not in model["6DBuoys"]
    assert model["6DBuoys"]["buoy"]["VertexX, VertexY, VertexZ"] == [
        [half_x, half_y, 1], [-half_x, half_y, 1],
        [-half_x, -half_y, 1], [half_x, -half_y, 1],
        [half_x, half_y, -1], [-half_x, half_y, -1],
        [-half_x, -half_y, -1], [half_x, -half_y, -1],
    ]


def test_circular_axis_inputs_and_drag_tables():
    """Diameter 4, height 2, displaced volume (2500 - 500) / 1000 = 2.

    Side area 8 with 0 and 1/4 removed gives 8 and 6. The end area
    with half removed is 2 pi. Synthetic linear tables give 1 at side
    ratio 2 and 2 at axial ratio 1/2. Splash multiplies both by three.
    """
    calculator = DNVRPH103_hydrodynamics_circular()
    calculator.cfg = make_cfg(
        r=4, h=2, m_air=2500, m_water=500,
        perforation_ratio={"x": 0, "y": 0.25, "z": 0.5},
    )
    calculator.cfg["rho_water"] = 1000
    calculator.cfg["look_up"]["cylinder"]["drag"] = {
        "normal": {"ratio": [1, 3], "value": [0, 2]},
        "axial": {"ratio": [0, 1], "value": [1, 3]},
    }
    side = {"a": 2, "b": 4, "c": 4, "volume": 2}
    assert calculator.get_x_dimensions() == side
    assert calculator.get_y_dimensions() == side
    assert calculator.get_z_dimensions() == {"a": 4, "b": 4, "c": 2, "volume": 2}
    assert calculator.get_translational_x_cd() == (8, {"deep": 1, "splash": 3})
    assert calculator.get_translational_y_cd() == (6, {"deep": 1, "splash": 3})
    assert calculator.get_translational_z_cd() == (2 * math.pi, {"deep": 2, "splash": 6})


@pytest.mark.parametrize("shape", SHAPES, ids=lambda c: c.__name__)
@pytest.mark.parametrize(
    "cov, expected",
    [
        (None, [0.1, -0.2, 0.3]),
        ({"x": None, "y": None, "z": None}, [0.1, -0.2, 0.3]),
        ({"x": 0.0, "y": None, "z": 0.25}, [0.0, -0.2, 0.25]),
        ({"x": 0.0, "y": 0.0, "z": 0.25}, [0.0, 0.0, 0.25]),
    ],
)
def test_null_cov_takes_the_cog(shape, cov, expected):
    """Issue #20: a CoV equal to the CoG may be left null in the input."""
    calculator = shape()
    cfg = make_cfg(cov=cov)
    properties = calculator.get_properties(cfg)
    template = copy.deepcopy(OrcaflexModelUtilities().get_6d_buoy_template())
    buoy = calculator.update_6d_buoy(template, properties, "deep")["6DBuoys"]["buoy"]
    assert buoy["CentreOfVolume"] == expected
    assert buoy["CentreOfMass"] == [0.1, -0.2, 0.3]


@pytest.mark.parametrize("shape", SHAPES, ids=lambda c: c.__name__)
def test_omitted_cov_takes_the_cog(shape):
    calculator = shape()
    cfg = make_cfg()
    del cfg["inputs"]["cov"]
    properties = calculator.get_properties(cfg)
    template = copy.deepcopy(OrcaflexModelUtilities().get_6d_buoy_template())
    buoy = calculator.update_6d_buoy(template, properties, "deep")["6DBuoys"]["buoy"]
    assert buoy["CentreOfVolume"] == [0.1, -0.2, 0.3]
