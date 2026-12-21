"""Hand values for the legacy catenary riser package: sections, forces, model text, data files.

The packaged configuration ``base_configs/modules/catenary/catenary_riser.yml`` supplies the model inputs;
every expected value is worked out from those inputs here, not read back from the code.
"""

from __future__ import annotations

import json
import math
from copy import deepcopy
from pathlib import Path

import pandas as pd
import pytest
import yaml

import digitalmodel
from digitalmodel.subsea.catenary_riser.legacy import catenaryMethods as methods
from digitalmodel.subsea.catenary_riser.legacy import getFatigueLoading as fatigue
from digitalmodel.subsea.catenary_riser.legacy import orcaflexModel as model
from digitalmodel.subsea.catenary_riser.legacy import saveData
from digitalmodel.subsea.catenary_riser.legacy.catenary import Catenary
from digitalmodel.subsea.catenary_riser.legacy.catenary_equation import CatenaryCalculator
from digitalmodel.subsea.catenary_riser.legacy.extractData import extractData, extractPlotData
from digitalmodel.subsea.catenary_riser.legacy.fileList import fileList
from digitalmodel.subsea.catenary_riser.legacy.pipeProperties import pipeProperties

IN = 0.0254
PI = math.pi
CONFIG = Path(digitalmodel.__file__).parent / "base_configs/modules/catenary/catenary_riser.yml"

pytestmark = pytest.mark.filterwarnings("ignore::DeprecationWarning")


# ---------------------------------------------------------------- sections and weights
def _pipe(**geometry):
    """10 in OD, 1 in wall, 1 in coating, 2 in foam; densities 8, 1, 0.5 and 1 (water), g = 2."""
    return {"geometry": {"NominalOD": 10, "NominalID": None, "DesignWT": 1, "ExternalCoating": {"Thickness": 1},
                         "Strakes": {"BaseThickness": None}, **geometry},
            "commonDefinition": {"UniformBuoyancy": {"Thickness": 2}}, "default": {"Constants": {"g": 2}},
            "Material": {"Steel": {"Rho": 8}, "ExternalCoating": {"Rho": 1}, "SeaWater": {"Rho": 1},
                         "Buoyancy": {"Rho": 0.5}, "Strakes": {"MassPerUnitLength": 5, "WeightPerUnitLength": -3}}}


def test_section_areas_by_hand():
    """Steel 10 / 8 in: A = pi/4 x 36 = 9 pi, I = pi/64 (10^4 - 8^4) = 92.25 pi; coating to 12 in: 11 pi;
    foam to 16 in: 28 pi."""
    cfg = pipeProperties(_pipe(), FluidDensity=0, Buoyancy=True)
    steel, coat, foam = cfg["SteelSection"], cfg["InsulationSection"], cfg["BuoyancySection"]
    assert (steel["ID"], steel["A"], steel["Ai"], steel["Ao"]) == (8, *map(pytest.approx, (9 * PI, 16 * PI, 25 * PI)))
    assert steel["I"] == pytest.approx(92.25 * PI)
    assert (coat["OD"], coat["A"], coat["Ao"]) == (12, pytest.approx(11 * PI), pytest.approx(36 * PI))
    assert (foam["OD"], foam["A"], foam["Ao"]) == (16, pytest.approx(28 * PI), pytest.approx(64 * PI))


def test_a_given_bore_is_used_before_the_wall_thickness():
    cfg = pipeProperties(_pipe(NominalID=6), FluidDensity=0)
    assert cfg["SteelSection"]["ID"] == 6 and cfg["BuoyancySection"] is None


def test_pipe_weights_by_hand():
    """Per pi in^2: steel 72, coating 11, water displaced 36, so 83 in air and (83 - 36) x 2 = 94 in water.
    With foam: 83 + 14 = 97 and (97 - 64) x 2 = 66. Strakes add their own mass 5 and weight -3."""
    k = PI * IN**2
    bare = pipeProperties(_pipe(), FluidDensity=0)["equivalentPipe"]["WithoutBuoyancy"]
    assert (bare["massPerUnitLength"], bare["weightPerUnitLength"]) == (pytest.approx(83 * k), pytest.approx(94 * k))
    foam = pipeProperties(_pipe(), FluidDensity=0, Buoyancy=True)["equivalentPipe"]["WithBuoyancy"]
    assert (foam["massPerUnitLength"], foam["weightPerUnitLength"]) == (pytest.approx(97 * k), pytest.approx(66 * k))
    strakes = pipeProperties(_pipe(Strakes={"BaseThickness": 0.5}), FluidDensity=0)["equivalentPipe"]["WithoutBuoyancy"]
    assert strakes["massPerUnitLength"] == pytest.approx(83 * k + 5)
    assert strakes["weightPerUnitLength"] == pytest.approx(94 * k - 3)


def test_top_forces_by_hand():
    """w = 5 N/m, S = 20 m, 30 deg from vertical: V = 100 N, T = V / cos 30 = 115.470 N, H = V tan 30 = 57.735 N."""
    out = methods.catenaryForces({"weightPerUnitLength": 5.0, "S": 20.0, "q": 30.0})
    assert (out["Fv"], out["F"], out["Fh"]) == tuple(map(pytest.approx, (100.0, 115.470054, 57.735027)))


def test_catenary_routes_that_cannot_be_solved():
    calc = CatenaryCalculator()
    with pytest.raises(NotImplementedError):
        calc.calculate({"X": 100.0})
    with pytest.raises(ValueError, match="Insufficient"):
        calc.calculate({})
    with pytest.raises(ValueError, match="d must be"):
        calc.calculate({"q": 10.0, "d": -5.0})


# ---------------------------------------------------------------- whole analysis
@pytest.fixture
def cfg(tmp_path, monkeypatch):
    """The packaged configuration as a plain SCR case, without plots or model export."""
    data = yaml.safe_load(CONFIG.read_text(encoding="utf-8"))
    data["calculation"] = "catenary_riser"
    data["default"]["Analysis"].update(SCR=True, SLWR=False, Extreme=False, Fatigue=False)
    data["Analysis"].update(result_folder=str(tmp_path) + "/", fe_folder=str(tmp_path) + "/", file_name="case")
    monkeypatch.setattr(methods, "genericPlot", lambda plot: None)
    return data


def _lazy(cfg):
    """Lazy-wave code reads these from its own section; the packaged file holds them in ``commonDefinition``."""
    cfg["default"]["Analysis"]["SLWR"] = True
    common = cfg["commonDefinition"]
    cfg["LazyWaveCatenaryDefinition"].update(TDPToAnchor=common["TDPToAnchor"]["SLWR"], Hangoff=common["Hangoff"],
                                             Spacing=10, HangoffBelowMeanSeaLevel=0)
    return Catenary().router(cfg)


def test_simple_catenary_run_by_hand(cfg):
    """d = 1874.64 m, 8 deg from vertical: a = d sin q / (1 - sin q), S = a / tan q, X = a asinh(S / a)."""
    out = Catenary().router(cfg)["catenaryResult"]
    q = math.radians(8.0)
    a = 1874.64 * math.sin(q) / (1.0 - math.sin(q))
    s = a / math.tan(q)
    assert (out["BendRadius"], out["S"], out["X"]) == tuple(map(pytest.approx, (a, s, a * math.asinh(s / a))))
    # submerged weight with the packaged fluid: 8.625 in OD, 1 in wall, 2.953 in coating, strakes -42.3375 N/m
    inch2 = PI / 4 * IN**2
    steel, bore = inch2 * (8.625**2 - 6.625**2), inch2 * 6.625**2
    coat, outer = inch2 * (14.531**2 - 8.625**2), inch2 * 14.531**2
    for case, rho in (("FluidFilled", 400.4616), ("SeaWaterFilled", 1025.0), ("Empty", 0.0)):
        w = 9.81 * (7850.0 * steel + 800.9 * coat + rho * bore - 1025.0 * outer) - 42.3375
        assert out[case]["Fv"] == pytest.approx(w * s), case
        assert out[case]["F"] ** 2 == pytest.approx(out[case]["Fv"] ** 2 + out[case]["Fh"] ** 2)


def test_lazy_wave_run_is_in_vertical_equilibrium(cfg):
    """The touchdown carries no vertical force, so the net weight of the suspended line is the top vertical force."""
    out = _lazy(cfg)["lazyWaveCatenaryResult"]
    part, w, wb = out["Summary"], out["WeightPerUnitLengthWithOutBuoyancy"], out["WeightPerUnitLengthWithBuoyancy"]
    assert wb == pytest.approx(-w)  # buoyancy factor 2: the uplift is twice the bare weight
    net = w * (part["HangOffToBuoyancy"]["S"] + part["BuoyancyToTouchDown"]["S"]) + wb * part["Buoyancy"]["S"]
    assert net == pytest.approx(part["Fv"])
    assert out["TotalBuoyancy"] == pytest.approx((wb - w) * part["Buoyancy"]["S"])


# ---------------------------------------------------------------- model text
CONNECTION = ("Connection, ConnectionX, ConnectionY, ConnectionZ, ConnectionAzm, ConnectionDec, ConnectionGamma, "
              "ReleaseStage")
MESH = "LineType, Length, TargetSegmentLength"


def test_exported_line_length_anchor_and_offset(cfg):
    """The sections add up to the suspended length plus 500 m on the seabed. Lay azimuth 90 deg: the anchor is
    X + 500 + 10 m along y from the hang-off at (80, 32). The offset is 6 % of 1347.2 m along the 270 deg wave."""
    data = Catenary().router(cfg)
    first, second = model.orcaflexModel(data, "Extreme")
    line, result = second["Lines"][0], data["catenaryResult"]
    assert sum(row[1] for row in line[MESH]) == pytest.approx(result["S"] + 500.0)
    assert all(row[1] > 0 and row[2] > 0 for row in line[MESH])
    top, anchor = line[CONNECTION]
    assert top[:6] == ["Vessel1", 80, 32, 11.21, 90, 172]
    assert anchor[0] == "Anchored" and anchor[1:3] == [pytest.approx(80.0), pytest.approx(32.0 + result["X"] + 510.0)]
    assert anchor[3] == pytest.approx(14.531 * IN / 2)
    assert second["Vessels"][0]["InitialPosition"] == [pytest.approx(0.0, abs=1e-9), pytest.approx(-80.832), -11.89]
    assert (line["Name"], line["ContentsDensity"], line["LayAzimuth"]) == ("SCR", pytest.approx(0.4004616), 270)
    assert line["ContentsPressure"] == pytest.approx(750 * 6.894757, rel=1e-5)
    assert first["Environment"]["Density"] == pytest.approx(1.025) and first["General"]["StageDuration"] == [8, 120]


def test_exported_pipe_properties_by_hand(cfg):
    """E = 30e6 psi = 206.8427e6 kPa; bore for stress = 6.625 + 2 x 0.236 in; drag diameter = coating + strakes."""
    _, second = model.orcaflexModel(Catenary().router(cfg), "Extreme")
    pipe, buoyed, ends, joint = second["LineTypes"]
    e = 30.0e6 * 6.894757293
    assert pipe["EA"] == pytest.approx(e * PI / 4 * (8.625**2 - 6.625**2) * IN**2, rel=1e-7)
    assert pipe["EI"] == [pytest.approx(e * PI / 64 * (8.625**4 - 6.625**4) * IN**4, rel=1e-7), "~"]
    assert pipe["GJ"] == pytest.approx(11538461.54 * 6.894757293 * PI / 32 * (8.625**4 - 6.625**4) * IN**4, rel=1e-7)
    assert pipe["OD"] == pytest.approx((14.531 + 2 * 0.5906) * IN)
    assert (pipe["StressOD"], pipe["StressID"]) == (pytest.approx(8.625 * IN), pytest.approx(7.097 * IN))
    assert (pipe["APISTD2RDS"], pipe["APISTD2RDk"]) == (pytest.approx(65300 * 6.894757, rel=1e-5), 0.45)
    assert (buoyed["Name"], ends["Name"], ends["Cd"][2]) == ("BuoyPipe", "BuoyPipeStartEnd", 0.080356352)
    assert joint["Category"] == "Homogeneous Pipe" and joint["OD"] == "FJExtension"


def test_a_riser_without_strakes_can_be_exported(cfg):
    """No strakes is a null base thickness; the drag diameter is then the coating diameter."""
    cfg["geometry"]["Strakes"]["BaseThickness"] = None
    first, second = model.orcaflexModel(Catenary().router(cfg), "Extreme")
    assert second["LineTypes"][0]["OD"] == pytest.approx(14.531 * IN)
    assert first["Environment"]["SeabedNormalStiffness"] == pytest.approx(10000 / (14.531 * IN))


@pytest.mark.parametrize("before_tdp", [250, 5000])
def test_lazy_wave_line_length(cfg, before_tdp):
    """Both mesh layouts (long and short length before touchdown) add up to the three parts plus the anchor length."""
    data = _lazy(cfg)
    data["default"]["Analysis"]["SCR"] = False
    data["commonDefinition"]["TDPToAnchor"] = 1500  # the lazy-wave mesh reads a number here
    data["FEASettings"]["Mesh"]["BeforeTDP"]["L"] = before_tdp
    line = model.lines(data, "Extreme", 0)
    total = data["lazyWaveCatenaryResult"]["Summary"]["HangoffToTDP"]
    assert line["Name"] == "SLWR"
    assert sum(row[1] for row in line[MESH]) == pytest.approx(total["S"] + 1500.0)
    assert line[CONNECTION][1][2] == pytest.approx(32.0 + total["X"] + 1500.0 + 25.0)


def _wave(kind, **train):
    waves = {"WaveTrains": [{"Name": "W", "WaveType": kind, "WaveDirection": 45, **train}], "WaveKinematicsCutoffDepth": 200}
    return {"EnvironmentLoad": {"Extreme": [{"Wave": waves}]}}


@pytest.mark.parametrize("kind, train", [("JONSWAP", {"WaveHs": 5.0, "WaveTp": 11.0}), ("Ochi-Hubble", {"WaveHs1": 4.0}),
                                         ("Dean Stream", {"WaveHeight": 12.0, "WavePeriod": 13.0})])
def test_the_supplied_wave_is_the_exported_wave(kind, train):
    data = _wave(kind, **train)
    written = model.wave(data, "Extreme", 0)["WaveTrains"][0]
    assert {k: written[k] for k in ("WaveType", "WaveDirection", *train)} == {"WaveType": kind, "WaveDirection": 45, **train}


@pytest.mark.parametrize("kind, train, period", [("JONSWAP", {"WaveTp": 11.0}, 11.0), ("Ochi-Hubble", {"Wavefm1": 0.1}, 10.0),
                                                 ("Dean Stream", {"WaveHeight": 12.0, "WavePeriod": 13.0}, 13.0)])
def test_damping_period_follows_the_wave(cfg, kind, train, period):
    data = Catenary().router(cfg)
    data["FEASettings"]["Damping"]["Extreme"]["Period1"] = "WavePeriod1"
    data["EnvironmentLoad"]["Extreme"][0]["Wave"]["WaveTrains"][0].update(WaveType=kind, **train)
    _, second = model.orcaflexModel(data, "Extreme")
    assert second["RayleighDampingCoefficients"][0]["Period1"] == pytest.approx(period)


def test_single_current_profile():
    profile = {"RefCurrentSpeed": 1.2, "RefCurrentDirection": 30, "CurrentDepth, CurrentFactor, CurrentRotation": [[0, 1, 0]]}
    load = {"EnvironmentLoad": {"Extreme": [{"MultipleCurrentDataCanBeDefined": False, "Current": profile}]}}
    out = model.current(load, "Extreme", 0)
    assert out["MultipleCurrentDataCanBeDefined"] == "No" and {k: out[k] for k in profile} == profile


@pytest.mark.parametrize("analysis", ["Extreme", "Fatigue"])
def test_exported_model_is_readable_text_in_model_order(cfg, monkeypatch, tmp_path, analysis):
    """The vessel-type file is not in the repository, so the package loader is given a short one."""
    vessel = b"VesselTypes:\n  - Name: Vessel Type1\n"
    monkeypatch.setattr(model.pkgutil, "get_data", lambda package, name: vessel)
    cfg["default"]["Analysis"][analysis] = True
    Catenary().router(cfg)
    text = (tmp_path / "case_SCR_FE_Wave1_FE.yml").read_text()
    assert "!!" not in text
    out = yaml.safe_load(text)
    assert list(out) == ["General", "VariableData", "Environment", "VesselTypes", "RayleighDampingCoefficients",
                         "LineTypes", "Vessels", "Lines"]
    assert out["VesselTypes"] == [{"Name": "Vessel Type1"}] and next(iter(out["General"])) == "UnitsSystem"


# ---------------------------------------------------------------- plots
def test_saved_plot_has_its_legend(monkeypatch):
    import matplotlib
    matplotlib.use("Agg")
    import matplotlib.pyplot as plt

    plt.close("all")
    saved = []
    monkeypatch.setattr(plt, "savefig", lambda name, dpi: saved.append((name, plt.gca().get_legend() is not None)))
    methods.genericPlot({"X": [0, 1], "Y": [0, -1], "label": None, "SaveAndShow": False})
    assert saved == []
    methods.genericPlot({"X": [0, 1], "Y": [0, -1], "label": "Riser", "SaveAndShow": True, "fileName": "shape"})
    assert saved == [("shape", True)] and plt.gca().get_ylabel() == "Distance from seabed [m]"
    plt.close("all")


# ---------------------------------------------------------------- files
@pytest.mark.parametrize("style", [None, False, True, "NonAlias", "ruamel", "round_trip_dump"])
def test_yaml_files_read_back(tmp_path, style):
    data = {"b": [1.5, 2], "a": {"name": "x"}}
    saveData.saveDataYaml(deepcopy(data), str(tmp_path / "out"), style)
    assert yaml.safe_load((tmp_path / "out.yml").read_text()) == data


def test_json_and_csv_files_read_back(tmp_path):
    saveData.saveDataJson({"a": [1, 2]}, str(tmp_path / "out"))
    saveData.saveDataFrame(pd.DataFrame({"a": [1, 2]}), str(tmp_path / "out"))
    assert json.loads((tmp_path / "out.json").read_text()) == {"a": [1, 2]}
    assert pd.read_csv(tmp_path / "out.csv", index_col=0)["a"].tolist() == [1, 2]


def test_file_list_filters_one_folder_and_returns_to_the_start(tmp_path, monkeypatch):
    (tmp_path / "in").mkdir()
    for name in ("a.yml", "b.txt"):
        (tmp_path / "in" / name).write_text("")
    monkeypatch.chdir(tmp_path)
    assert fileList({"Folder": "in", "FileNameFilter": "*.yml"}) == [str(tmp_path / "in" / "a.yml")]
    assert Path.cwd() == tmp_path


def _path(*keys):
    return dict(zip(("L1", "L2", "L3", "L4", "L5"), (*keys, *[None] * 5)))


NESTED = {"a": 1, "b": {"c": 2, "d": {"e": 3, "f": {"g": 4, "h": {"i": 5}}}}}
PATHS = [_path("a"), _path("b", "c"), _path("b", "d", "e"), _path("b", "d", "f", "g"), _path("b", "d", "f", "h", "i")]


def test_results_are_collected_at_every_depth(tmp_path):
    name = tmp_path / "case.yml"
    name.write_text(yaml.safe_dump(NESTED))
    table = extractData([name], {"dataFrame": {"columns": ["file", *"vwxyz"], "data": PATHS}})
    assert table.iloc[0].tolist() == [name, 1, 2, 3, 4, 5]
    columns = ["file", "type", "label", *"vwxyz"]
    plots = {"plot": {"columns": {"SLWR": columns, "SCR": columns}, "data": {"SLWR": PATHS, "SCR": PATHS}},
             "ymlFiles": [{"riser_type": "SCR", "label": "one"}, {"riser_type": "SLWR", "label": "two"}]}
    lazy, simple = extractPlotData([name, name], plots)
    assert simple.iloc[0].tolist() == [name, "SCR", "one", 1, 2, 3, 4, 5]
    assert lazy.iloc[0].tolist() == [name, "SLWR", "two", 1, 2, 3, 4, 5]


# ---------------------------------------------------------------- fatigue loading
def test_scatter_sheet_to_exposure_hours(tmp_path):
    """Rows are Hs, columns are Tp, cells are percent of the year: 10 % is 876.6 h of 8766 h."""
    book = tmp_path / "seas.xlsx"
    with pd.ExcelWriter(book) as writer:
        pd.DataFrame({"note": ["not the scatter"]}).to_excel(writer, sheet_name="Cover")
        pd.DataFrame([[10.0, 0.0], [2.5, 1.0]], index=[0.5, 1.5], columns=[4.5, 6.5]).to_excel(writer, sheet_name="Seas")
    seas = fatigue.getFatigueData({"WorkBook": book, "WorkSheet": "Seas"})
    assert seas.index.tolist() == [0.5, 1.5]
    template = {"Wave": {"WaveTrains": [{"WaveDirection": 45}]}}
    cfg = {"RANDOM250": [1, 2, 3], "EnvironmentLoadTemplate": {"Fatigue": [template]}, "SimFilePrefix": "run_",
           "SNCurves": ["curve"], "AnalysisData": ["data"], "Outputs": fatigue.Outputs(),
           "FEASettings": {"LoadCaseLineName": "SCR", "SimulationPeriod": {"From": 0, "To": 600}}}
    loads, table = fatigue.prepareFatigueLoading(seas, cfg)
    assert [x["Wave"]["WaveTrains"][0]["WaveHs"] for x in loads] == [0.5, 1.5, 1.5]
    out = fatigue.prepareFatiguePostProcessing(table, cfg)
    assert [c["LoadCaseExposureTime"] for c in out["LoadCases"]] == pytest.approx([876.6, 219.15, 87.66])
    assert out["LoadCases"][0]["LoadCaseFileName"] == "run_WH45 Hs=0.5 m, Tp=4.5 s.sim"
    assert (out["LoadCases"][0]["PeriodTo"], out["CriticalDamageFactor"], out["ThetaCount"]) == (600, 0.1, 16)
    assert out["LoadCaseDamageUnits"] == "Damage per year"
