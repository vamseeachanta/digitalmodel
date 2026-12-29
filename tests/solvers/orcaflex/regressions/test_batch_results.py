"""Batch regressions. Only the explicit solver test runs licensed OrcaFlex."""

from pathlib import Path
from types import SimpleNamespace
from unittest.mock import Mock

import numpy as np
import psutil
import pytest

from digitalmodel.common import validate
from digitalmodel.solvers.orcaflex import orcaflex_api
from digitalmodel.solvers.orcaflex import orcaflex_optimized_parallel as first
from digitalmodel.solvers.orcaflex import orcaflex_optimized_parallel_v2 as second
from digitalmodel.solvers.orcaflex import orcaflex_parallel_analysis as parallel
from digitalmodel.solvers.orcaflex import orcaflex_utilities as utilities
from digitalmodel.solvers.orcaflex import orcaflex_yml_converter as converter
from digitalmodel.solvers.orcaflex.orcaflex_installation import OrcInstallation
from digitalmodel.solvers.orcaflex.orcaflex_model_components import OrcaflexModelComponents
from digitalmodel.solvers.orcaflex.orcaflex_model_utilities import (
    OrcaflexModelUtilities,
)
from digitalmodel.solvers.orcaflex.output_control import OutputController
from digitalmodel.solvers.orcaflex.run_state import SimulationStateError


OPTIMIZED = [
    first.OrcaFlexOptimizedParallelAnalysis,
    second.OrcaFlexOptimizedParallelAnalysis,
]


@pytest.mark.parametrize("runner", OPTIMIZED + [parallel.OrcaFlexParallelAnalysis])
@pytest.mark.parametrize("other", ["b/case.dat", "case_processed.dat"])
def test_parallel_collision(runner, other, tmp_path):
    files = [tmp_path / "a/case.dat", tmp_path / other]
    for path in files:
        path.parent.mkdir(exist_ok=True)
        path.write_text(path.name)
    analysis = runner(num_threads=1, use_processes=False)
    with pytest.raises(ValueError, match="overwrite"):
        analysis.process_files_parallel(
            list(map(str, files)), dict(output_dir=tmp_path, save_dat=True)
        )
    assert files[1].read_text() == files[1].name


@pytest.mark.parametrize("runner", OPTIMIZED)
@pytest.mark.parametrize(
    "config",
    [
        dict(static=None),
        dict(static=False, dynamic=False),
        dict(save_dat=1),
        dict(save_sim="false"),
        dict(dynamic=0),
    ],
)
def test_analysis_flags(runner, config, tmp_path):
    path = tmp_path / "one.dat"
    path.touch()
    with pytest.raises(ValueError):
        runner(num_threads=1, use_processes=False).process_files_parallel(
            [str(path)], config
        )


def test_low_memory(monkeypatch, tmp_path):
    path = tmp_path / "one.dat"
    path.touch()
    monkeypatch.setattr(psutil, "cpu_count", lambda: 8)
    monkeypatch.setattr(
        psutil, "virtual_memory", lambda: SimpleNamespace(available=400_000_000)
    )
    assert second.SimpleResourceManager.calculate_optimal_threads([str(path)]) == 1


@pytest.mark.parametrize(
    "model", [{"General": {}}, {"IncludeFile": "waves.yml", "BaseFile": "base.yml"}]
)
def test_base_first(model):
    ordered = OrcaflexModelUtilities().get_BaseFile_first(model)
    assert ordered == model
    assert list(ordered) == (
        ["BaseFile", "IncludeFile"] if "BaseFile" in model else ["General"]
    )


@pytest.mark.parametrize("module", [parallel, utilities])
def test_paused_run(monkeypatch, module, tmp_path):
    model = Mock(state="SimulationStopped", simulationComplete=False)
    monkeypatch.setattr(module, "OrcFxAPI", SimpleNamespace(Model=lambda: model))
    if module is parallel:
        monkeypatch.setattr(module, "ORCAFLEX_AVAILABLE", True)
        result = parallel.OrcaFlexParallelAnalysis().process_single_file(
            dict(
                file_path=str(tmp_path / "one.dat"),
                config=dict(static=False, dynamic=True),
            )
        )
        assert result["status"] == "failed"
    else:
        with pytest.raises(SimulationStateError):
            utilities.OrcaflexUtilities().file_run_and_save(
                None, {"yml": "one.yml", "sim": "one.sim"}
            )
    model.SaveSimulation.assert_not_called()


def test_existing_export(monkeypatch, tmp_path):
    model = Mock()
    model.SaveData.side_effect = lambda path: Path(path).write_text(
        "replaced", encoding="utf-8"
    )
    monkeypatch.setattr(
        converter, "OrcFxAPI", SimpleNamespace(Model=lambda name: model)
    )
    original = tmp_path / "storm.yml"
    original.write_text("Length: 125")
    for ext in [".sim", ".dat"]:
        path = original.with_suffix(ext)
        path.touch()
        assert not converter.convert_to_yml(str(path))
    assert original.read_text() == "Length: 125"


@pytest.fixture
def window(monkeypatch):
    monkeypatch.setattr(
        utilities.omu, "get_wave_template", lambda _: {"WaveTrains": [{}]}
    )
    tool = utilities.OrcaflexUtilities()
    saved = {}
    tool.get_full_yaml_file_and_save = lambda entry, wave, current, name, cfg: (
        saved.update({name: (wave["WaveTrains"][0], current)})
    )
    wave = dict(
        WaveType="Airy",
        WaveDirection=[90],
        hs=[4],
        tp=[8],
        peakedness=dict(by_region=True, region="Gayana"),
    )
    current = dict(
        ActiveCurrent=["A"],
        current_type=["A"],
        RefCurrentDirection=[0],
        SurfaceCurrentFactor=[1.0],
    )
    loads = dict(wave=wave, current=current)
    entry = dict(output_dir="cases", loads=loads)
    return (
        tool,
        loads,
        saved,
        lambda: tool.prepare_operating_window_for_input_set(entry, {}),
    )


def test_factor_precision(window):
    _, loads, saved, run = window
    loads["current"]["SurfaceCurrentFactor"] = [1.0, 1.04]
    run()
    assert [c["Currents"]["A"]["CurrentFactor[1]"] for _, c in saved.values()] == [
        1.0,
        1.04,
    ]
    saved.clear()
    loads["current"]["SurfaceCurrentFactor"] = [1.0, 1.0]
    with pytest.raises(ValueError):
        run()
    assert not saved


@pytest.mark.parametrize("height", [-2, True, np.nan, np.inf])
def test_wave_height(height):
    with pytest.raises((TypeError, ValueError)):
        utilities.OrcaflexUtilities().get_theoretical_hmax(
            dict(hs=height, tp=10, peakedness=8)
        )


def test_theoretical_gamma(window):
    tool, loads, saved, run = window
    loads["wave"]["peakedness"]["by_region"] = False
    run()
    # exp(5.75 - 1.15 * 8 / sqrt(4)) = 3.16 to two places.
    period = tool.get_theoretical_tassociated(dict(tp=8, peakedness=3.16))
    assert next(iter(saved.values()))[0]["WavePeriod"] == period


def test_wave_only(window):
    _, loads, saved, run = window
    loads.update(current=[])
    loads["wave"].update(hs=[2.75, 2.50], tp=[13], WaveDirection=[255, 270])
    run()
    assert len(saved) == 4
    assert all(current == {} for _, current in saved.values())


def test_empty_error():
    progress = OutputController()
    progress.file_completed("bad.sim", str(TimeoutError()))
    assert (progress._completed, progress._failed) == (0, 1)
    assert progress._failed_files[0][1]


@pytest.mark.parametrize(
    "hs, tp",
    [
        (4, np.nan),
        (4, 0),
        (4, -8),
        (np.nan, 8),
        (4, None),
        (4, True),
        (4, "8"),
        (4, np.timedelta64(8, "s")),
        (4, 8 + 0j),
    ],
)
@pytest.mark.parametrize("by_region", [False, True])
def test_wave_period_required(window, hs, tp, by_region):
    # Review round 2, point 6: a case needs Hs >= 0 and a finite Tp > 0.
    _, loads, saved, run = window
    loads["wave"].update(hs=[hs], tp=[tp])
    loads["wave"]["peakedness"]["by_region"] = by_region
    with pytest.raises((TypeError, ValueError)):
        run()
    assert not saved


@pytest.mark.parametrize("tp", [np.int32(8), np.float32(8.0), 8])
def test_numpy_period(window, tp):
    _, loads, saved, run = window
    loads["wave"].update(hs=[np.int32(4)], tp=[tp])
    loads["wave"]["peakedness"]["by_region"] = False
    run()
    assert len(saved) == 1


class Solver:
    """Writes the loaded input's name into the simulation it saves."""

    def __init__(self, **kwargs):
        self.threadCount = kwargs.get("threadCount", 1)
        self.state = "InStaticState"

    def LoadData(self, path):
        self.source = Path(path).parent.name

    def CalculateStatics(self):
        pass

    def SaveSimulation(self, path):
        Path(path).write_text(self.source, encoding="utf-8")


@pytest.mark.parametrize("runner", OPTIMIZED + [parallel.OrcaFlexParallelAnalysis])
@pytest.mark.parametrize("folder", ["", None])
def test_empty_output_dir(monkeypatch, tmp_path, runner, folder):
    # Review round 2, point 4: an empty output_dir means the input's folder
    # for the collision check and the worker alike.
    module = {first.OrcaFlexOptimizedParallelAnalysis: first,
              second.OrcaFlexOptimizedParallelAnalysis: second}.get(runner, parallel)
    monkeypatch.setattr(module, "OrcFxAPI", SimpleNamespace(Model=Solver))
    monkeypatch.setattr(module, "ORCAFLEX_AVAILABLE", True)
    work = tmp_path / "work"
    work.mkdir()
    monkeypatch.chdir(work)
    files = []
    for name in "ab":
        path = tmp_path / name / "storm.dat"
        path.parent.mkdir()
        path.write_text(name)
        files.append(str(path))
    runner(num_threads=1, use_processes=False).process_files_parallel(
        files, dict(output_dir=folder)
    )
    assert [(tmp_path / n / "storm.sim").read_text() for n in "ab"] == ["a", "b"]
    assert not list(work.glob("*.sim"))


@pytest.mark.parametrize("source", ["BaseFile", "includefile", "IncludeFile", "wave", "current"])
def test_window_protects_all_inputs(tmp_path, source):
    # The first case must never replace a file used by a later input set.
    case = "Hs2.75-WD255-Tp13.0.yml"
    template = tmp_path / "template.yml"
    template.write_text("WaveTrains: [{}]\n", encoding="utf-8")
    original = "WaveTrains: [{}]\n" if source == "wave" else "General: {}\n"
    (tmp_path / case).write_text(original, encoding="utf-8")
    wave = dict(WaveType="Airy", WaveDirection=[np.int32(255)], hs=[2.75], tp=[13],
                template_file=str(template), peakedness=dict(by_region=True, region="Gayana"))
    entry = dict(output_dir=".", BaseFile="base.yml", loads=dict(wave=wave, current=[]),
                 general=dict(initial_tperiod_factor=2, analysis_tperiod_factor=5))
    later = dict(entry, output_dir="next", loads=dict(wave=wave.copy(), current=[]))
    if source == "wave":
        later["loads"]["wave"]["template_file"] = str(tmp_path / case)
    elif source == "current":
        later["loads"]["current"] = dict(
            template_file=str(tmp_path / case), ActiveCurrent=["A"], current_type=["A"],
            RefCurrentDirection=[0], SurfaceCurrentFactor=[1.0],
        )
    else:
        later[source] = f"../{case}"
    cfg = dict(Analysis=dict(analysis_root_folder=str(tmp_path)), inputs=[entry, later])
    with pytest.raises(ValueError, match="overwrite"):
        utilities.OrcaflexUtilities().prepare_operating_window_definition(cfg)
    assert (tmp_path / case).read_text(encoding="utf-8") == original
    assert not (tmp_path / "next").exists()


@pytest.mark.parametrize("field", ["WaveDirection", "RefCurrentDirection", "SurfaceCurrentFactor"])
@pytest.mark.parametrize("bad", [True, np.bool_(True), np.nan, None, np.ma.masked, "bad",
                                 np.timedelta64(1, "s"), np.datetime64("2026-01-01"), 1j])
def test_window_refuses_invalid_filename_inputs(window, field, bad):
    _, loads, saved, run = window
    data = loads["wave" if field == "WaveDirection" else "current"]
    data[field] = [0, bad]
    with pytest.raises((TypeError, ValueError), match=field):
        run()
    assert not saved


def test_window_integer_inputs_write_plain_yaml(tmp_path):
    import yaml

    template = tmp_path / "wave.yml"
    template.write_text("WaveTrains: [{}]\n", encoding="utf-8")
    wave = dict(WaveType="Airy", WaveDirection=[np.int32(255)], hs=[2.75], tp=[np.int32(13)],
                template_file=str(template), peakedness=dict(by_region=True, region="Gayana"))
    entry = dict(output_dir=".", BaseFile="base.yml", loads=dict(wave=wave, current=[]),
                 general=dict(initial_tperiod_factor=2, analysis_tperiod_factor=5))
    cfg = dict(Analysis=dict(analysis_root_folder=str(tmp_path)))
    utilities.OrcaflexUtilities().prepare_operating_window_for_input_set(entry, cfg)
    path = tmp_path / "Hs2.75-WD255-Tp13.0.yml"
    model = yaml.safe_load(path.read_text(encoding="utf-8"))
    assert model["BaseFile"] == "base.yml"
    assert model["Environment"]["WaveTrains"][0]["WaveDirection"] == 255


@pytest.fixture
def written_windows(tmp_path):
    """Use an empty test directory for a synthetic hanging line and two Airy headings."""
    base = tmp_path / "base.yml"
    writer = OrcaflexModelComponents()
    writer.riser_model = SimpleNamespace(cfg={"Analysis": {"fe_filename": str(base)}})
    writer.WriteOrcaflexModel([
        {"General": {"UnitsSystem": "SI", "StageDuration": [10, 10]}},
        {"6DBuoys": [dict(Name="Support", Connection="Fixed", InitialPosition=[0, 0, -10])]},
        {"Lines": [{
            "Name": "Pipe", "EndAConnection": "Support", "EndAX": 0, "EndAY": 0, "EndAZ": 0,
            "EndBConnection": "Free", "EndBX": 0, "EndBY": 0, "EndBZ": -30,
            "Length, TargetSegmentLength": [[20, 2]],
        }]},
    ])
    reference = tmp_path / "elevation.yml"
    reference.write_text("6DBuoys: {Support: {InitialZ: -10}}\n", encoding="utf-8")
    cfg = {
        "Analysis": {"analysis_root_folder": str(tmp_path)},
        "structure": {
            "reference_model_file": str(base),
            "reference_elevation_file": str(reference),
            "BaseFile": base.name,
            "delta_elevations": [-0.1],
            "6DBuoys": ["Support"],
        },
    }
    OrcInstallation().create_model_for_water_depth(cfg)
    template = tmp_path / "wave.yml"
    template.write_text("WaveTrains: [{Name: Sea}]\n", encoding="utf-8")
    wave = dict(WaveType="Airy", WaveDirection=[255, 270], hs=[2.75], tp=[13],
                template_file=str(template), peakedness=dict(by_region=False))
    entry = dict(output_dir=".", BaseFile="el_-10.1m.yml", loads=dict(wave=wave, current=[]),
                 general=dict(initial_tperiod_factor=1, analysis_tperiod_factor=1))
    utilities.OrcaflexUtilities().prepare_operating_window_for_input_set(entry, cfg)
    return sorted(tmp_path.glob("Hs*.yml"))


def test_written_window_chain(written_windows):
    """Check both synthetic case files. Licensed acceptance remains assumed here."""
    import yaml

    for path, heading in zip(written_windows, (255, 270), strict=True):
        case = yaml.safe_load(path.read_text(encoding="utf-8"))
        # gamma = 1, Tz = 9.25 s. 1.05 Tz = 9.71 s and 1.86 Hs = 5.12 m.
        assert case["Environment"]["WaveTrains"] == [
            dict(Name="Sea", WaveType="Airy", WaveDirection=heading,
                 WavePeriod=9.71, WaveHeight=5.12)
        ]
        assert case["General"]["StageDuration[2]"] == 19
        for parent in ("el_-10.1m.yml", "_el_-10.1m_str_orentation.yml", "_el_-10.1m.yml"):
            assert next(iter(case)) == "BaseFile"
            assert case["BaseFile"] == parent
            case = yaml.safe_load((path.parent / parent).read_text(encoding="utf-8"))
        assert case["6DBuoys"]["Support"]["InitialZ"] == -10.1
        assert next(iter(case)) == "BaseFile"
        assert case["BaseFile"] == "base.yml"
        base = yaml.safe_load((path.parent / case["BaseFile"]).read_text(encoding="utf-8"))
        assert base["Lines"][0]["EndAConnection"] == base["6DBuoys"][0]["Name"] == "Support"
        assert base["6DBuoys"][0]["Connection"] == "Fixed"
        assert base["Lines"][0]["EndAZ"] == 0


@pytest.mark.solver
def test_licensed_window_round_trip(written_windows):
    """With run approval, load both written chains and read back the saved simulations."""
    assert [p.name for p in written_windows] == [
        "Hs2.75-WD255-Tp13.0.yml", "Hs2.75-WD270-Tp13.0.yml",
    ]
    if not orcaflex_api.available():
        pytest.skip("OrcFxAPI is not installed. Licensed execution is unverified.")
    api = orcaflex_api.api()
    for path, heading in zip(written_windows, (255, 270), strict=True):
        sim = path.with_suffix(".sim")
        files = {"yml": str(path), "sim": str(sim)}
        utilities.OrcaflexUtilities().file_run_and_save(None, files)
        model = api.Model()
        model.LoadSimulation(str(sim))
        assert model.state == api.ModelState.SimulationStopped
        assert model.simulationComplete is True
        env = model.environment
        assert validate.finite("WaveDirection", env.WaveDirection) == heading
        assert validate.non_negative("WaveHeight", env.WaveHeight) == pytest.approx(5.12)
        assert validate.positive("WavePeriod", env.WavePeriod) == pytest.approx(9.71)
        # End A is at the fixed support origin, so global Z = -10 - 0.1 + 0 m throughout.
        history = model["Pipe"].TimeHistory("Z", objectExtra=api.oeEndA)
        z = validate.finite_values("End A Z", history)
        assert z.ndim == 1 and z.size > 1
        np.testing.assert_allclose(z, -10.1, rtol=0, atol=1e-8)


@pytest.mark.parametrize("column", ["WaveDirection", "hs", "tp"])
def test_window_refuses_missing_column(window, column):
    _, loads, saved, run = window
    del loads["wave"][column]
    with pytest.raises((TypeError, ValueError), match=column):
        run()
    assert not saved


@pytest.mark.parametrize("column", ["ActiveCurrent", "current_type"])
@pytest.mark.parametrize("bad", ["", None, True, np.nan, "a/b"])
def test_window_refuses_invalid_current_names(window, column, bad):
    _, loads, saved, run = window
    loads["current"][column] = [bad]
    with pytest.raises(ValueError, match=column):
        run()
    assert not saved


@pytest.mark.parametrize("column", ["hs", "tp", "WaveDirection"])
@pytest.mark.parametrize("values", [[], [[1]], 1])
def test_window_requires_vectors(window, column, values):
    _, loads, saved, run = window
    loads["wave"][column] = values
    with pytest.raises(ValueError, match=column):
        run()
    assert not saved
