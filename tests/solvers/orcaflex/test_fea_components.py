"""Synthetic OrcaFlex property checks in metres, tonnes and kN."""

from digitalmodel.solvers.fea_model.buoy_components import Buoy
from digitalmodel.solvers.fea_model.Constraint_components import Constraint
from digitalmodel.solvers.fea_model.environment_components import Environment
from digitalmodel.solvers.fea_model.line_components import Line


def test_centroidal_cylinder_inertia():
    # Solid cylinder, m=12, r=1, L=6. Shift a second cylinder by 6 m.
    def cylinder(z):
        return dict(Mass=12, CylinderMassDiameter=2, CylinderLength=6, CentreOfMass=[0, 0, z])

    for offset in (0, 6):
        stack = [cylinder(3 + offset)]
        buoy = Buoy(dict(StackedBuoy=dict(Cylinders=stack), MomentsOfInertia="Calculated"))
        assert buoy.get_inertia()["MomentsOfInertia"] == [39, 39, 6]
        stack.append(cylinder(9 + offset))
        assert buoy.get_inertia()["MomentsOfInertia"] == [294, 294, 12]


def test_side_drag_area_moment():
    # Orcina spar buoy drag, integral of D |z|^3 over -3 to 3 m.
    cfg = dict(CylinderOuterDiameter=2, CylinderLength=6, DragAreaMoment="Calculated")
    assert Buoy({}).get_cylinder(cfg)["DragAreaMoment"] == [81, 0]


def test_growth_applied_once():
    cfg = dict(CylinderOuterDiameter=2, MarineGrowthThickness=.1)
    assert [Buoy({}).get_cylinder(cfg)["CylinderOuterDiameter"] for _ in range(2)] == [2.2, 2.2]


def test_gamma_recomputed_per_case():
    train = dict(WaveHs=4, WaveTp=8, WaveGamma="Calculated")
    env = Environment(dict(Wave=[dict(WaveTrains=[train])], Current=[{}], Wind=[{}]))
    initial = env.wave()["WaveTrains"][0]
    changed = env.update_with_load_variation({"WaveTp": 12})["Environment"]["WaveTrains"][0]
    assert (initial["WaveTp"], initial["WaveGamma"]) == (8, 3.32)
    assert changed["WaveGamma"] == 1
    assert train["WaveGamma"] == "Calculated"


def test_constraint_coefficients():
    cfg = dict(TranslationalStiffness=100, TranslationalDamping=10)
    data = Constraint({"cfg": cfg}).get_orcaflex_properties()
    assert data["TranslationalStiffness"] * .1 == 10
    assert data["TranslationalDamping"] == 10


def test_contents_properties():
    cfg = dict(ContentsDensity=.85, ContentsPressure=5000, ContentsPressureRefZ=0)
    assert cfg.items() <= Line({"cfg": {"contents": cfg}}).get_contents().items()


def test_small_buoy_keeps_precision():
    """Review round 2, point 1: 20 kg, 0.4 m diameter, 0.3 m long solid cylinder."""
    import pytest

    cyl = dict(Mass=0.02, CylinderMassDiameter=0.4, CylinderLength=0.3,
               CentreOfMass=[0, 0, -0.15], CylinderOuterDiameter=0.4,
               DragAreaMoment="Calculated")
    cfg = dict(MomentsOfInertia="Calculated", StackedBuoy=dict(Cylinders=[cyl]))
    data = Buoy(cfg).get_orcaflex_properties()
    # m(3r^2 + L^2)/12 = 0.02 * 0.21 / 12 and m r^2 / 2 = 0.02 * 0.04 / 2.
    assert data["MomentsOfInertia"] == pytest.approx([0.00035, 0.00035, 0.0004], rel=1e-12)
    # D L^4 / 32 = 0.4 * 0.0081 / 32.
    assert data["Cylinders"][0]["DragAreaMoment"] == pytest.approx([0.00010125, 0], rel=1e-12)


def test_buoy_inputs_refused():
    import numpy as np
    import pytest

    def cylinder(**change):
        cyl = dict(Mass=12, CylinderMassDiameter=2, CylinderLength=6, CentreOfMass=[0, 0, 3])
        cyl.update(change)
        return Buoy(dict(StackedBuoy=dict(Cylinders=[cyl]), MomentsOfInertia="Calculated"))

    assert cylinder(Mass=np.int32(12)).get_inertia()["MomentsOfInertia"] == [39, 39, 6]
    for change in (dict(Mass=float("nan")), dict(Mass=None), dict(Mass=True),
                   dict(Mass=np.timedelta64(12)), dict(Mass=0), dict(Mass=1j),
                   dict(Mass="12"), dict(CylinderLength=np.bool_(True)),
                   dict(CentreOfMass=[0, 0, float("nan")]), dict(CentreOfMass=[0, 0])):
        with pytest.raises((TypeError, ValueError)):
            cylinder(**change).get_inertia()
    with pytest.raises(ValueError):
        Buoy(dict(StackedBuoy=dict(Cylinders=[]), MomentsOfInertia="Calculated")).get_inertia()
    for cfg in (dict(CylinderOuterDiameter=float("nan")), dict(CylinderOuterDiameter=2, MarineGrowthThickness=-.1),
                dict(CylinderOuterDiameter=2, CylinderLength=None, DragAreaMoment="Calculated")):
        with pytest.raises((TypeError, ValueError)):
            Buoy({}).get_cylinder(cfg)


def test_null_contents_uses_defaults():
    """Review round 2, point 5: a blank YAML "contents:" loads as None."""
    import pytest

    cfg = {"connectionData": {}, "sections": {}, "statics": {}}
    omitted = Line({"cfg": dict(cfg)}).get_contents()
    assert Line({"cfg": dict(cfg, contents=None)}).get_contents() == omitted
    assert omitted["ContentsDensity"] == 1
    with pytest.raises(ValueError):
        Line({"cfg": dict(cfg, contents=[1])}).get_contents()
