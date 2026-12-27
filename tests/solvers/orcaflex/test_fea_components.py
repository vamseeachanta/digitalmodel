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
