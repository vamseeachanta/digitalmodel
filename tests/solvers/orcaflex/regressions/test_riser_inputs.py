"""Riser inputs in SI. One foot is 0.3048 m and one lbf is 4.448221615 N."""

from types import SimpleNamespace

import numpy as np
import pandas as pd
import pytest
import yaml

from digitalmodel.solvers.orcaflex import orcaflex_model_components as models


def stack(counts):
    builder = models.OrcaflexModelComponents()
    builder.riser_model = SimpleNamespace(
        stack_up_table=pd.DataFrame(
            {
                "Component": ["Pipe", "Upper FJ"],
                "No. Of. Joints": counts,
                "Component Length": [50, 0],
                "FEA Segment Length": [1, 1],
            }
        ),
        project_flexible_joints=pd.DataFrame(
            {"Component": ["Upper FJ"], "Rotational Stiffness": [10000.0]}
        ),
    )
    builder.stack_up_properties_df = pd.DataFrame(
        {"component_bottom_elevation_from_end_A": [30.48, 0.0]}
    )
    return builder


def test_flex_joint_units():
    builder = stack(pd.Series([2, 1], dtype=object))
    builder.customize_fj_types()
    assert builder.fj_types[0]["BendStiffness"][0] == pytest.approx(
        10 * 0.3048 * 4.448221615
    )


@pytest.mark.parametrize("counts", [[2, 1], [2.0, 1.0]])
def test_joint_counts(counts):
    builder = stack(counts)
    assert builder.get_line_items_vertical()[0][1] == pytest.approx(30.48)
    builder.get_fj_line_definitions()
    builder.customize_fj_types()
    assert len(builder.fj_line_definitions) == len(builder.fj_types) == 1


def test_crossing_trains():
    trains = [
        dict(WaveType="Dean Stream", WaveHeight=h, WavePeriod=10, WaveDirection=d)
        for h, d in [(4, 90), (3, 0)]
    ]
    builder = models.OrcaflexModelComponents()
    builder.fea_type, builder.loading_index = "Extreme", 0
    builder.riser_model = SimpleNamespace(
        cfg={"EnvironmentLoad": {"Extreme": [{"Wave": {"WaveTrains": trains}}]}}
    )
    result = builder.wave()["WaveTrains"]
    assert [(t["Name"], t["WaveHeight"], t["WaveDirection"]) for t in result] == [
        ("Wave1", 4, 90),
        ("Wave2", 3, 0),
    ]


@pytest.fixture
def builder(tmp_path, monkeypatch):
    fragment = tmp_path / "vessel.yml"
    fragment.write_text("VesselTypes: []")
    directory = str(tmp_path) + "/"
    cases = [
        dict(
            Wave={
                "WaveTrains": [dict(WaveType="JONSWAP", Name=name, WaveHs=h, WaveTp=t)]
            },
            MultipleCurrentDataCanBeDefined=True,
            Currents=[],
            ActiveCurrent="A",
            Vessel=dict(Draft="D", InitialPosition=[0, 0, 0], Orientation=[0, 0, 90]),
        )
        for name, h, t in [("Mild", 2, 8), ("Storm", 6, 12)]
    ]
    cfg = dict(
        Analysis=dict(fe_folder=directory, file_name="case", result_folder=directory),
        default=dict(
            analysis=dict(
                loading_type=dict(Extreme=True),
                host=dict(raos=dict(Extreme=str(fragment))),
            )
        ),
        EnvironmentLoad=dict(Extreme=cases),
        Material=dict(SeaWater=dict(Rho=1025), Fluid=dict(Rho=900)),
        FEASettings=dict(
            Stage=dict(
                Extreme=dict(
                    Duration=[10, 100],
                    TargetLogSampleInterval=0.1,
                    ImplicitConstantTimeStep=0.1,
                )
            ),
            DesignPressure=dict(Surface=1000),
            Seabed=dict(Stiffness=dict(Extreme=100)),
            Damping=dict(
                Extreme=dict(
                    Name="d",
                    Mode="m",
                    DampingRatio=0.03,
                    Period1="WavePeriod1",
                    ApplyToGeometricStiffness="No",
                )
            ),
        ),
    )
    model = models.OrcaflexModelComponents()
    model.riser_model = SimpleNamespace(
        cfg=cfg,
        riser_shape="vertical",
        fea_type="Extreme",
        loading_index=0,
        host_name="host",
        riser_name="pipe",
        stack_up_table=[],
        stack_up_properties_df=None,
        water_depth=np.int64(100),
    )
    model.riser_joints_to_line_types = lambda: None
    model.customize_py_models = lambda: None
    model.py_models = []
    model.add_tensioners = model.add_support_spring = lambda: None
    monkeypatch.setattr(models.SaveData, "saveDataYaml", lambda *args: None)
    return model


def test_each_load_rebuilt(builder):
    builder.lines = lambda: {}
    builder.orcaflex_model(builder.riser_model)
    loads = []

    def capture(parts):
        env = parts[0]["Environment"]
        wave = env.get("Environment", env)["WaveTrains"][0]
        loads.append(
            (
                wave["WaveHs"],
                wave["WaveTp"],
                parts[2]["RayleighDampingCoefficients"][0]["Period1"],
            )
        )

    builder.WriteOrcaflexModel = capture
    builder.build_model(False)
    assert loads == [(2, 8, 8), (6, 12, 12)]


def test_safe_model_document(builder, tmp_path):
    builder.lines = lambda: {}
    builder.riser_model.cfg["EnvironmentLoad"]["Extreme"].pop()
    builder.orcaflex_model(builder.riser_model)
    builder.build_model(False)
    data = yaml.safe_load((tmp_path / "case_Mild_FE.yml").read_text())
    assert data["General"]["UnitsSystem"] == "SI"
    assert data["Environment"]["WaterDepth"] == 100
    assert data["VesselTypes"] == []


@pytest.fixture(params=["SCR", "SLWR"])
def catenary(builder, request):
    kind = request.param
    model = builder.riser_model
    model.riser_shape = "catenary"
    cfg = model.cfg
    cfg["default"]["Analysis"] = dict(
        SCR=kind == "SCR", SLWR=kind == "SLWR", Extreme=True
    )
    cfg["FEASettings"].update(
        AnchorAdjustment={kind: 0},
        FlexJointStiffness=dict(ConnectionLabel="joint"),
        EndOrientation={kind: dict(A=dict(Gamma=0), B=dict(Declination=90, Gamma=0))},
        Mesh={
            k: dict(L=50, Size=1) for k in ("Top", "BeforeTDP", "AfterTDP", "Buoyancy")
        },
    )
    cfg.update(
        MainPipe=dict(InsulationSection=dict(OD=10)),
        geometry=dict(Strakes=dict(BaseThickness=0)),
        catenaryResult=dict(S=800, X=400),
        lazyWaveCatenaryResult=dict(
            Summary=dict(
                HangoffToTDP=dict(X=400),
                HangOffToBuoyancy=dict(S=300),
                Buoyancy=dict(S=100),
                BuoyancyToTouchDown=dict(S=400),
            )
        ),
    )
    definition = dict(
        lay_azimuth_to_vessel=0,
        declinationAngle=10,
        TDPToAnchor=100,
        Hangoff=dict(from_midship=50, from_centerline=0, above_keel=0),
        TaperJoint=dict(L=2),
    )
    cfg["LazyWaveCatenaryDefinition"] = cfg["simpleCatenaryDefinition"] = definition
    builder.fea_type, builder.loading_index = "Extreme", 0
    return builder


def test_catenary_sections(catenary):
    sections = catenary.lines()["LineType, Length, TargetSegmentLength"]
    assert sum(row[1] for row in sections) == 800 + 100


def test_catenary_writer(catenary, tmp_path):
    catenary.build_model(False)
    paths = list(tmp_path.glob("case*.yml"))
    assert len(paths) == 2
    for path in paths:
        model = yaml.safe_load(path.read_text())
        line = model["Lines"][0]
        assert line["Name"] == "pipe"
        ends = next(v for k, v in line.items() if k.startswith("Connection,"))
        assert ends[0][0] == model["Vessels"][0]["Name"]


def test_global_anchor(catenary):
    line = {}
    catenary.line_items_catenary("Extreme", 0, catenary.riser_model.cfg, line)
    _, anchor = next(v for k, v in line.items() if k.startswith("Connection,"))
    assert anchor[1:3] == pytest.approx([0, 50 + 400 + 100])
