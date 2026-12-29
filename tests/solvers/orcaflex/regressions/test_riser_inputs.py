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
                "WaveTrains": [dict(WaveType="JONSWAP", Name=name, WaveHs=h, WaveTp=t,
                                    WaveDirection=0)]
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
    # Line types named by the catenary sections (properties are not read here).
    builder.riser_joints_to_line_types = lambda: builder.model2.update(
        LineTypes=[{"Name": name} for name in CATENARY_TYPES])
    return builder


CATENARY_TYPES = ["FJExtension1", "MainPipe", "BuoyPipe", "BuoyPipeStartEnd"]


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


def rename(model, names):
    for load, name in zip(model.cfg["EnvironmentLoad"]["Extreme"], names):
        load["Wave"]["WaveTrains"][0]["Name"] = name


def test_shared_vertical_name(builder, tmp_path):
    # Review round 2, point 2: two loads named Wave1 would share one file.
    builder.lines = lambda: {}
    rename(builder.riser_model, ["Wave1", "Wave1"])
    with pytest.raises(ValueError, match="overwrite"):
        builder.build_model(False)
    assert not list(tmp_path.glob("case*.yml"))


def test_shared_catenary_name(catenary, tmp_path):
    rename(catenary.riser_model, ["Wave1", "Wave1"])
    with pytest.raises(ValueError, match="overwrite"):
        catenary.build_model(False)
    assert not list(tmp_path.glob("case*.yml"))


@pytest.mark.parametrize(
    "heading, relative, azimuth",
    # Anchor at heading + relative from the hang-off; lay runs back from it.
    [(90, 0, 270), (90, 30, 300), (0, 0, 180), (np.int32(270), 0, 90), (300, 90, 210)],
)
def test_lay_azimuth(catenary, tmp_path, heading, relative, azimuth):
    # Review round 2, point 3: Orcina line statics lays the line away from
    # the bottom end, so the azimuth points from the anchor to the hang-off.
    cfg = catenary.riser_model.cfg
    cfg["simpleCatenaryDefinition"] = dict(cfg["simpleCatenaryDefinition"])
    for load in cfg["EnvironmentLoad"]["Extreme"]:
        load["Vessel"]["Orientation"] = [0, 0, heading]
    shape = "LazyWaveCatenaryDefinition" if cfg["default"]["Analysis"]["SLWR"] else "simpleCatenaryDefinition"
    cfg[shape]["lay_azimuth_to_vessel"] = relative
    catenary.build_model(False)
    for path in tmp_path.glob("case*.yml"):
        line = yaml.safe_load(path.read_text())["Lines"][0]
        assert line["LayAzimuth"] == pytest.approx(azimuth)
        _, anchor = next(v for k, v in line.items() if k.startswith("Connection,"))
        hang_off = np.array([0.0, 0.0]) + 50 * np.array(
            [np.cos(np.radians(heading)), np.sin(np.radians(heading))]
        )
        towards = np.degrees(np.arctan2(*(hang_off - anchor[1:3])[::-1])) % 360
        assert towards == pytest.approx(azimuth)


@pytest.mark.parametrize("heading", [np.nan, None, True, np.timedelta64(90, "s")])
def test_lay_azimuth_bad_heading(catenary, heading):
    for load in catenary.riser_model.cfg["EnvironmentLoad"]["Extreme"]:
        load["Vessel"]["Orientation"] = [0, 0, heading]
    with pytest.raises((TypeError, ValueError)):
        catenary.orcaflex_model(catenary.riser_model)


def dean(model, period=10):
    model.cfg["EnvironmentLoad"]["Extreme"][1]["Wave"]["WaveTrains"] = [
        dict(WaveType="Dean Stream", Name="Dean", WaveHeight=4, WavePeriod=period,
             WaveDirection=90)
    ]


def test_dean_stream_damping(catenary, tmp_path):
    # Review round 2, point 7: a regular wave's damping period is WavePeriod.
    dean(catenary.riser_model)
    periods = []
    catenary.WriteOrcaflexModel = lambda parts: periods.append(
        parts[2]["RayleighDampingCoefficients"][0]["Period1"]
    )
    catenary.build_model(False)
    assert periods == [8, 10]


@pytest.mark.parametrize("period", [np.nan, 0, -10, None, "10", True])
def test_dean_stream_bad_period(catenary, period):
    dean(catenary.riser_model, period)
    catenary.WriteOrcaflexModel = lambda parts: None
    with pytest.raises((TypeError, ValueError)):
        catenary.build_model(False)


# Orcina, Text data files: Examples of setting data. Wave drift RAOs of two
# directions; each RAOYawAmp[2] applies to the direction selected above it.
DIRECTIONAL_RAOS = """\
VesselTypes:
  Vessel type1:
    Draughts:
      Draught1:
        WaveDrift:
          SelectedDirection: 22.5
          RAOYawAmp[2]: 0.13
          SelectedDirectionIndex: 2
          RAOYawAmp[2]: 0.18
"""


@pytest.mark.parametrize("markers", [("", ""), ("%YAML 1.1\n---\n", "...\n")])
def test_repeated_assignments_kept(builder, tmp_path, markers):
    # Review round 3, point 2: loading and dumping kept only the 0.18.
    fragment = tmp_path / "vessel.yml"
    fragment.write_text(markers[0] + DIRECTIONAL_RAOS + markers[1], encoding="utf-8")
    builder.lines = lambda: {}
    builder.riser_model.cfg["EnvironmentLoad"]["Extreme"].pop()
    builder.build_model(False)
    text = (tmp_path / "case_Mild_FE.yml").read_text(encoding="utf-8")
    assert DIRECTIONAL_RAOS in text
    assert text.index("RAOYawAmp[2]: 0.13") < text.index("SelectedDirectionIndex: 2")
    data = yaml.safe_load(text)
    assert list(data)[:3] == ["General", "Environment", "VesselTypes"]
    assert "%YAML" not in text and "\n..." not in text


@pytest.mark.parametrize(
    "content", ["VesselTypes: []\n---\nLines: []\n", "General: {}\n", "- a\n"]
)
def test_bad_fragment_refused(builder, tmp_path, content):
    (tmp_path / "vessel.yml").write_text(content, encoding="utf-8")
    builder.lines = lambda: {}
    builder.riser_model.cfg["EnvironmentLoad"]["Extreme"].pop()
    builder.riser_model.cfg["Analysis"]["fe_filename"] = str(tmp_path / "out.yml")
    builder.orcaflex_model(builder.riser_model)
    with pytest.raises((ValueError, yaml.YAMLError)):
        builder.WriteOrcaflexModel([builder.model1, str(tmp_path / "vessel.yml"), builder.model2])
    assert not (tmp_path / "out.yml").exists()


def pipe(model, names=CATENARY_TYPES):
    # Real component methods: the named pipe joints, no flex joints, no soil,
    # no tensioner table (catenary configurations specify none).
    del model.riser_joints_to_line_types, model.customize_py_models, model.py_models
    del model.add_tensioners, model.add_support_spring
    riser = model.riser_model
    properties = dict(
        Name="pipe joint", Category="General", OD=0.3, internal_fluid_ID=0.25,
        MassPerUnitLength=100.0, EI=1e4, EA=1e6, PoissonRatio=0.3, GJ=1e4, Cd=1.2,
        Ca=1.0, drag_diameter=0.3, StressOD=0.3, StressID=0.25, SMYS=448e3,
        E=207e6, SMUS=531e3,
    )
    riser.riser_joints = pd.DataFrame({"Joint Type": ["pipe"] * len(names)})
    riser.pipe_properties = [
        {"section_properties": {"pipe": {**properties, "Name": name}}} for name in names
    ]
    riser.stack_up_table = pd.DataFrame(
        {"Component": ["Pipe"], "No. Of. Joints": [10], "Component Length": [90]}
    )
    riser.project_flexible_joints = pd.DataFrame(columns=["Component", "Rotational Stiffness"])
    riser.project_geotechnical = pd.DataFrame(columns=["depth_below_seabed", "y", "p"])
    riser.py_model_name = "soil"
    cfg = riser.cfg
    cfg["FEASettings"]["Seabed"]["FrictionCoefficient"] = dict(Normal=0.5, Axial=0.5)
    for load in cfg["EnvironmentLoad"]["Extreme"]:
        load["CodeChecks"] = dict(
            APISTD2RDFd1=0.6, APISTD2RDFd2=0.8, APISTD2RDDelta=0.004,
            APISTD2RDAlphaFab=1, APISTD2RDk=0.45,
        )
    assert not hasattr(riser, "project_tensioners")


def test_catenary_without_tensioners(catenary, tmp_path):
    # Review round 3, point 3: both shapes asked for project_tensioners.
    pipe(catenary)
    catenary.build_model(False)
    paths = sorted(tmp_path.glob("case*.yml"))
    assert len(paths) == 2
    for path in paths:
        model = yaml.safe_load(path.read_text(encoding="utf-8"))
        assert model["Links"] == []
        defined = {line_type["Name"] for line_type in model["LineTypes"]}
        used = {row[0] for row in model["Lines"][0]["LineType, Length, TargetSegmentLength"]}
        assert used <= defined


def test_undefined_line_types_write_nothing(catenary, tmp_path):
    # Review round 4, point 2: sections named FJExtension1 and MainPipe (and
    # BuoyPipe, BuoyPipeStartEnd for SLWR) while only "pipe joint" was defined.
    pipe(catenary, ["pipe joint"])
    with pytest.raises(ValueError, match="undefined line types"):
        catenary.build_model(False)
    assert not list(tmp_path.glob("case*.yml"))


@pytest.mark.parametrize(
    "mesh, value", [("AfterTDP", 100), ("AfterTDP", 75), ("BeforeTDP", 10), ("Top", 0)]
)
def test_impossible_section_writes_nothing(catenary, tmp_path, mesh, value):
    # Review round 4, point 3: AfterTDP L=100 with TDPToAnchor=100 gave a last
    # section of 100 - 30 - 100 = -30 m; 75 gives -5 m; BeforeTDP L=10 gives a
    # 10 - 10 = 0 m section; Top Size 0 gives a zero segment length.
    key = "Size" if mesh == "Top" else "L"
    catenary.riser_model.cfg["FEASettings"]["Mesh"][mesh] = {
        **catenary.riser_model.cfg["FEASettings"]["Mesh"][mesh], key: value}
    with pytest.raises(ValueError, match="line section"):
        catenary.build_model(False)
    assert not list(tmp_path.glob("case*.yml"))


def test_last_section_length(catenary):
    # Fixture AfterTDP L=50, TDPToAnchor=100: 100 - 30 - 50 = 20 m.
    catenary.orcaflex_model(catenary.riser_model)
    sections = catenary.model2["Lines"][0]["LineType, Length, TargetSegmentLength"]
    assert sections[-1] == ["MainPipe", 20, 20]
    assert min(row[1] for row in sections) > 0


def airy(model, period=10):
    model.cfg["EnvironmentLoad"]["Extreme"][1]["Wave"]["WaveTrains"] = [
        dict(WaveType="Airy", Name="Dean", WaveHeight=4, WavePeriod=period,
             WaveDirection=90)
    ]


@pytest.mark.parametrize("period", [10, np.int32(10), 10.0])
def test_airy_damping(catenary, period):
    # Review round 3, point 5: Airy left customData unbound after case 1.
    airy(catenary.riser_model, period)
    periods = []
    catenary.WriteOrcaflexModel = lambda parts: periods.append(
        parts[2]["RayleighDampingCoefficients"][0]["Period1"]
    )
    catenary.build_model(False)
    assert periods == [8, 10]


@pytest.mark.parametrize("kind", ["Torsethaugen", None])
def test_unknown_damping_wave_writes_nothing(catenary, tmp_path, kind):
    catenary.riser_model.cfg["EnvironmentLoad"]["Extreme"][1]["Wave"]["WaveTrains"][0][
        "WaveType"] = kind
    with pytest.raises(ValueError, match="WaveType|wave type"):
        catenary.build_model(False)
    assert not list(tmp_path.glob("case*.yml"))


@pytest.mark.parametrize("shape", [dean, airy])
@pytest.mark.parametrize(
    "period", [np.nan, None, 0, -10, np.inf, True, np.bool_(True), "10", 10 + 0j,
               np.timedelta64(10, "s"), np.ma.masked]
)
@pytest.mark.parametrize("damping", ["~", 5, "WavePeriod1"])
def test_regular_period_without_wave_damping(catenary, tmp_path, shape, period, damping):
    # Review round 3, point 6: with Period1 "~" a NaN Dean period was written.
    shape(catenary.riser_model, period)
    catenary.riser_model.cfg["FEASettings"]["Damping"]["Extreme"]["Period1"] = damping
    with pytest.raises((TypeError, ValueError)):
        catenary.build_model(False)
    assert not list(tmp_path.glob("case*.yml"))


def test_vertical_regular_period(builder, tmp_path):
    builder.lines = lambda: {}
    airy(builder.riser_model, np.nan)
    builder.riser_model.cfg["FEASettings"]["Damping"]["Extreme"]["Period1"] = "~"
    with pytest.raises(ValueError, match="WavePeriod"):
        builder.build_model(False)
    assert not list(tmp_path.glob("case*.yml"))


def test_missing_regular_period(builder):
    trains = [dict(WaveType="Dean Stream", WaveHeight=4, WaveDirection=0)]
    builder.fea_type, builder.loading_index = "Extreme", 0
    builder.riser_model.cfg["EnvironmentLoad"]["Extreme"][0]["Wave"]["WaveTrains"] = trains
    with pytest.raises(TypeError, match="WavePeriod"):
        builder.wave()


def jonswap(model, **data):
    train = dict(WaveType="JONSWAP", Name="Storm", WaveHs=6, WaveTp=12, WaveDirection=0)
    train.update(data)
    model.cfg["EnvironmentLoad"]["Extreme"][1]["Wave"]["WaveTrains"] = [train]


BAD = [np.nan, None, np.inf, True, np.bool_(True), 10 + 0j, np.timedelta64(10, "s"),
       np.datetime64("2026-01-01"), np.ma.masked]


def test_jonswap_writes_gamma_before_peak_period(builder, tmp_path):
    # Orcina, Data for JONSWAP and ISSC spectra: changing gamma holds Tz fixed.
    builder.lines = lambda: {}
    cases = builder.riser_model.cfg["EnvironmentLoad"]["Extreme"]
    for case, gamma in zip(cases, [1, 5]):
        train = case["Wave"]["WaveTrains"][0]
        train.update(WaveHs=np.int32(4), WaveTp=np.int32(10), WaveGamma=np.int32(gamma))
        train["WaveJONSWAPParameters"] = "Partially specified"
        train["WaveType"] = train.pop("WaveType")
    builder.build_model(False)
    for name, gamma in [("Mild", 1), ("Storm", 5)]:
        path = tmp_path / f"case_{name}_FE.yml"
        model = yaml.safe_load(path.read_text(encoding="utf-8"))
        train = model["Environment"]["WaveTrains"][0]
        assert list(train)[:4] == ["Name", "WaveType", "WaveJONSWAPParameters", "WaveGamma"]
        assert (train["WaveGamma"], train["WaveHs"], train["WaveTp"]) == (gamma, 4, 10)
        assert model["RayleighDampingCoefficients"][0]["Period1"] == 10


FULL = dict(WaveType="JONSWAP", Name="Sea", WaveDirection=np.int32(0),
            WaveJONSWAPParameters="Fully specified", WaveGamma=3.3,
            WaveAlpha=0.0081, WaveSigma1=0.07, WaveSigma2=0.09)


@pytest.mark.parametrize("peak", [{"WaveTp": np.int32(10)}, {"WaveFm": 0.1}, {"Wavefm": 0.1}])
def test_fully_specified_jonswap_derives_height(builder, tmp_path, peak):
    builder.lines = lambda: {}
    case = builder.riser_model.cfg["EnvironmentLoad"]["Extreme"][1]
    case["Wave"]["WaveTrains"] = [{**FULL, **peak}]
    builder.build_model(False)
    model = yaml.safe_load((tmp_path / "case_Sea_FE.yml").read_text(encoding="utf-8"))
    assert model["Environment"]["WaveTrains"] == [{**FULL, **peak}]
    assert model["RayleighDampingCoefficients"][0]["Period1"] == 10


@pytest.mark.parametrize("key", ["WaveAlpha", "WaveGamma", "WaveSigma1", "WaveSigma2",
                                 "WaveTp", "WaveFm"])
@pytest.mark.parametrize("value", BAD + ["bad", [1], 0, -1])
def test_fully_specified_jonswap_rejects_bad_scalar(key, value):
    train = dict(FULL) if key == "WaveFm" else dict(FULL, WaveTp=10)
    train[key] = value
    with pytest.raises((TypeError, ValueError), match=key):
        models._wave_data([train])


@pytest.mark.parametrize("missing", ["WaveAlpha", "WaveGamma", "WaveSigma1", "WaveSigma2"])
def test_fully_specified_jonswap_requires_shape(missing):
    train = dict(FULL, WaveTp=10)
    del train[missing]
    with pytest.raises((TypeError, ValueError), match=missing):
        models._wave_data([train])


@pytest.mark.parametrize("mode, data", [
    ("Automatic", {"WaveTp": 10}),
    ("Partially specified", {"WaveTp": 10}),
    ("Partially specified", {"WaveGamma": 5, "WaveTp": 10, "WaveTz": 7}),
    ("Fully specified", {"WaveTp": 10, "WaveGamma": 5}),
    ("unknown", {"WaveTp": 10}),
])
def test_jonswap_mode_refuses_incompatible_inputs(mode, data):
    train = dict(WaveType="JONSWAP", WaveDirection=0, WaveHs=4,
                 WaveJONSWAPParameters=mode, **data)
    with pytest.raises((TypeError, ValueError)):
        models._wave_data([train])


def test_automatic_jonswap_uses_hs_and_tz(builder):
    builder.fea_type, builder.loading_index = "Extreme", 0
    train = dict(WaveTz=8, WaveHs=4, WaveGamma=5, WaveDirection=0, Name="Sea",
                 WaveJONSWAPParameters="Automatic", WaveType="JONSWAP")
    builder.riser_model.cfg["EnvironmentLoad"]["Extreme"][0]["Wave"]["WaveTrains"] = [train]
    written, = builder.wave()["WaveTrains"]
    assert "WaveGamma" not in written
    assert written["WaveHs"] == 4 and written["WaveTz"] == 8
    assert train["WaveGamma"] == 5


@pytest.mark.parametrize("period", BAD + ["bad", 0, -1])
def test_jonswap_rejects_invalid_fixed_damping(builder, tmp_path, period):
    builder.lines = lambda: {}
    builder.riser_model.cfg["FEASettings"]["Damping"]["Extreme"]["Period1"] = period
    with pytest.raises((TypeError, ValueError), match="Period1"):
        builder.build_model(False)
    assert not list(tmp_path.glob("case*.yml"))


@pytest.mark.parametrize("value", BAD)
@pytest.mark.parametrize("key", ["WaveTp", "WaveHs", "WaveDirection", "WaveGamma"])
def test_bad_jonswap_data_writes_nothing(catenary, tmp_path, key, value):
    # Review round 4, point 4: with Period1 "~" a NaN WaveTp was written.
    jonswap(catenary.riser_model, **{key: value})
    catenary.riser_model.cfg["FEASettings"]["Damping"]["Extreme"]["Period1"] = "~"
    with pytest.raises((TypeError, ValueError), match=key):
        catenary.build_model(False)
    assert not list(tmp_path.glob("case*.yml"))


@pytest.mark.parametrize(
    "key, value",
    [("WaveHeight", v) for v in BAD + [-1]] + [("WaveDirection", v) for v in BAD],
)
def test_bad_regular_data_writes_nothing(catenary, tmp_path, key, value):
    # Review round 4, point 4: Airy WaveHeight=NaN with WavePeriod=10 was written.
    airy(catenary.riser_model)
    catenary.riser_model.cfg["EnvironmentLoad"]["Extreme"][1]["Wave"]["WaveTrains"][0][key] = value
    catenary.riser_model.cfg["FEASettings"]["Damping"]["Extreme"]["Period1"] = "~"
    with pytest.raises((TypeError, ValueError), match=key):
        catenary.build_model(False)
    assert not list(tmp_path.glob("case*.yml"))


def test_missing_wave_height_writes_nothing(catenary, tmp_path):
    airy(catenary.riser_model)
    del catenary.riser_model.cfg["EnvironmentLoad"]["Extreme"][1]["Wave"]["WaveTrains"][0]["WaveHeight"]
    with pytest.raises(TypeError, match="WaveHeight"):
        catenary.build_model(False)
    assert not list(tmp_path.glob("case*.yml"))


@pytest.mark.parametrize("value", [np.int32(0), np.int32(4), 0, 4.5])
def test_numpy_wave_data_accepted(catenary, tmp_path, value):
    jonswap(catenary.riser_model, WaveHs=value, WaveDirection=np.int32(90),
            WaveGamma="~", WaveOrigin=[0, 0])
    catenary.build_model(False)
    assert len(list(tmp_path.glob("case*.yml"))) == 2


def test_bad_wave_origin_writes_nothing(catenary, tmp_path):
    jonswap(catenary.riser_model, WaveOrigin=[0, np.nan])
    with pytest.raises(ValueError, match="WaveOrigin"):
        catenary.build_model(False)
    assert not list(tmp_path.glob("case*.yml"))


def test_catenary_keeps_vessel_fragment(catenary, tmp_path):
    # Review round 4, point 5: the Storm case was named after the fragment.
    kind = "SCR" if catenary.riser_model.cfg["default"]["Analysis"]["SCR"] else "SLWR"
    fragment = tmp_path / f"case_{kind}_FE_Storm{'_FE' if kind == 'SCR' else ''}.yml"
    fragment.write_text("VesselTypes: []", encoding="utf-8")
    catenary.riser_model.cfg["default"]["analysis"]["host"]["raos"]["Extreme"] = str(fragment)
    with pytest.raises(ValueError, match="overwrite"):
        catenary.build_model(False)
    assert fragment.read_text(encoding="utf-8") == "VesselTypes: []"
    assert [p.name for p in tmp_path.glob("case*.yml")] == [fragment.name]


def test_vertical_keeps_vessel_fragment(builder, tmp_path):
    builder.lines = lambda: {}
    fragment = tmp_path / "case_Storm_FE.yml"
    fragment.write_text("VesselTypes: []", encoding="utf-8")
    builder.riser_model.cfg["default"]["analysis"]["host"]["raos"]["Extreme"] = str(fragment)
    with pytest.raises(ValueError, match="overwrite"):
        builder.build_model(False)
    assert fragment.read_text(encoding="utf-8") == "VesselTypes: []"


def test_shear7_preserves_ordinary_meshes(builder, tmp_path):
    from digitalmodel.subsea.vertical_riser.vertical_riser_components import VerticalRiser

    riser = builder.riser_model
    riser.cfg["default"]["analysis"]["loading_type"]["VIV"] = True
    riser.stack_up_table = pd.DataFrame({
        "Component": ["Top", "Middle", "Bottom"],
        "No. Of. Joints": [1, 1, 1],
        "Component Length": [50, 50, 50],
        "FEA Segment Length": [4, 2, 1],
    })
    key = "LineType, Length, TargetSegmentLength"
    builder.lines = lambda: {key: builder.get_line_items_vertical()}
    builder.build_model(False)
    VerticalRiser.alter_properties_for_Shear7_software(riser)
    builder.build_model(True)

    for load in ("Mild", "Storm"):
        for suffix, lengths in [("", [4, 2, 1]), ("_shear7", [1, 1, 1])]:
            path = tmp_path / f"case_{load}{suffix}_FE.yml"
            model = yaml.safe_load(path.read_text(encoding="utf-8"))
            assert [row[2] for row in model["Lines"][0][key]] == lengths


def test_shear7_checks_both_builds_before_first_write(builder, tmp_path):
    builder.lines = lambda: {}
    builder.riser_model.cfg["default"]["analysis"]["loading_type"]["VIV"] = True
    rename(builder.riser_model, ["Mild", "Mild_shear7"])
    with pytest.raises(ValueError, match="overwrite"):
        builder.build_model(False)
    assert not list(tmp_path.glob("case*.yml"))


def test_single_shear7_keeps_vessel_fragment(builder, tmp_path):
    builder.lines = lambda: {}
    cfg = builder.riser_model.cfg
    cfg["EnvironmentLoad"]["Extreme"].pop()
    fragment = tmp_path / "case_shear7_FE.yml"
    fragment.write_text("VesselTypes: []", encoding="utf-8")
    cfg["default"]["analysis"]["host"]["raos"]["Extreme"] = str(fragment)
    with pytest.raises(ValueError, match="overwrite"):
        builder.build_model(True)
    assert fragment.read_text(encoding="utf-8") == "VesselTypes: []"


def test_configuration_keeps_vessel_fragment(catenary, tmp_path, monkeypatch):
    monkeypatch.undo()  # Use the real configuration writer, including its .yml suffix.
    fragment = tmp_path / "case.yml"
    fragment.write_text("VesselTypes: []", encoding="utf-8")
    catenary.riser_model.cfg["default"]["analysis"]["host"]["raos"]["Extreme"] = str(fragment)
    with pytest.raises(ValueError, match="overwrite"):
        catenary.build_model(False)
    assert fragment.read_text(encoding="utf-8") == "VesselTypes: []"
    assert list(tmp_path.glob("case*.yml")) == [fragment]


def test_one_configuration_per_campaign(catenary, monkeypatch):
    saved = []

    def record(_, cfg, *args):
        saved.append(cfg["Analysis"]["fe_filename"])

    monkeypatch.setattr(models.SaveData, "saveDataYaml", record)
    catenary.build_model(False)
    assert len(saved) == 1
    assert "Storm" in saved[0]


@pytest.mark.parametrize("flag", [None, np.bool_(True), np.int32(1), "false"])
def test_shear7_requires_a_boolean_flag(builder, tmp_path, flag):
    builder.lines = lambda: {}
    with pytest.raises(TypeError, match="shear7_flag"):
        builder.build_model(flag)
    assert not list(tmp_path.glob("case*.yml"))


@pytest.mark.parametrize("name", ["", " ", "a/b", None, True, np.nan])
def test_invalid_case_name_writes_nothing(builder, tmp_path, name):
    builder.lines = lambda: {}
    rename(builder.riser_model, ["Mild", name])
    with pytest.raises(ValueError, match="Name"):
        builder.build_model(False)
    assert not list(tmp_path.glob("case*.yml"))
