"""Synthetic station histograms through the touchdown workflow."""

from concurrent.futures import ThreadPoolExecutor
from hashlib import sha256
from pathlib import Path
from threading import Event

import numpy as np
import pandas as pd
import pytest
import yaml

from digitalmodel.engine import engine

NAME = "riser_touchdown_fatigue"


@pytest.fixture
def settings():
    wave = dict(histogram_period_years=1, histogram_basis=dict(
        period_years=1, evidence="Synthetic annual counts"), cycles=[10000])
    points = [("tdp", 2100, "touchdown_zone", 60), ("top", 0, "hang_off", 40),
              ("sag", 1300, "sag_bend", 50), ("hog", 1700, "hog_bend", 45),
              ("far", 2200, "touchdown_zone", 55)]
    stations = [dict(id=key, arc_position_m=arc, location=location, outer_diameter_mm=300,
                     wall_thickness_mm=25, scf=1, scf_source=f"{key} <hot spot>",
                     wave=dict(wave, stress_ranges_mpa=[stress]))
                for key, arc, location, stress in points]
    return dict(riser_type="slwr", design_life_years=25, dff=10, stations=stations,
                sn_curve=dict(curve="F1", environment="seawater_cp", basis="Synthetic weld"))


@pytest.mark.parametrize("html", [True, False])
def test_station_outputs(tmp_path, html, settings):
    if html:
        settings["report"] = {"html": True}
    else:
        settings.update(riser_type="scr", stations=settings["stations"][:2])
    path = tmp_path / "case.yml"
    path.write_text(yaml.safe_dump({"basename": NAME, NAME: settings}))
    result = engine(inputfile=str(path))[NAME]
    assert (result["governing_station"], result["screening_status"]) == ("tdp", "fail")
    rows = pd.read_csv(result["profile_csv"])
    assert list(rows.station_id) == (["top", "sag", "hog", "tdp", "far"] if html else ["top", "tdp"])
    critical = pd.read_csv(result["summary_csv"]).iloc[-1]
    assert (critical["governs"], critical["scf_source"]) == ("overall", "tdp <hot spot>")
    assert "DNV-RP-C203" in critical["standard"] and critical["sn_class"] == "F1"
    # Assume the existing F1 high-stress intercept for this regression.
    annual = 10000 * 60**3 / 10**11.299
    assert float(critical["design_life_damage"]) == pytest.approx(25 * annual)
    assert float(critical["fatigue_life_years"]) == pytest.approx(1 / annual)
    assert len(pd.read_csv(result["results_csv"])) == len(rows)
    if html:
        page = Path(result["report_html"]).read_text(encoding="utf-8")
        assert "tdp &lt;hot spot&gt;" in page and "FAIL" in page
        assert sha256(path.read_bytes()).hexdigest() in page
        assert "<script" not in page and "cdn." not in page
    else:
        assert "report_html" not in result and not list(tmp_path.rglob("*.html"))


def test_bad_counts_refused_then_knee_at_usage_limit(tmp_path, settings):
    top = settings["stations"][1]
    settings["stations"] = [top]
    top["arc_position_m"] = np.int32(0)
    top["wave"]["stress_ranges_mpa"] = [10 ** ((11.299 - 6) / 3)]
    cfg = {"basename": NAME, NAME: settings, "_config_dir_path": str(tmp_path),
           "Analysis": dict(analysis_root_folder=str(tmp_path), file_name="knee")}
    for bad in (True, np.bool_(False), np.nan, None, np.ma.masked, 1j, "1",
                np.timedelta64(1, "D"), np.datetime64("2026-01-01")):
        top["wave"]["cycles"] = [bad]
        with pytest.raises(ValueError, match="cycles"):
            engine(cfg=cfg, config_flag=False)
    assert not list(tmp_path.rglob("*.csv"))
    settings["dff"] = top["scf"] = np.cumsum([0.1] * 10)[-1]
    top["wave"]["cycles"] = [np.int32(40000)]
    assert engine(cfg=cfg, config_flag=False)[NAME]["screening_status"] == "pass"


@pytest.mark.parametrize("key, value, cycles, dff", [
    # Corrected stress 48 MPa would give usage 0.938598 PASS against 2.712650 FAIL at SCF 1.
    ("scf", 0.8, 10000, 10),
    # Usage 0.868048 PASS despite a fatigue life of 23.0402 years against 25.
    ("dff", 0.8, 40000, 1),
    ("scf", 0.999999998, 10000, 10),
    ("dff", 0.999999998, 40000, 1),
])
def test_yaml_factor_below_one_refused_before_export(tmp_path, settings, key, value, cycles, dff):
    tdp = settings["stations"][0]
    settings.update(stations=[tdp], dff=dff, report={"html": True})
    tdp["wave"]["cycles"] = [cycles]
    (tdp if key == "scf" else settings)[key] = value
    path = tmp_path / "low.yml"
    path.write_text(yaml.safe_dump({"basename": NAME, NAME: settings}), encoding="utf-8")
    with pytest.raises(ValueError, match=f"{key} must be at least 1, got"):
        engine(inputfile=str(path))
    assert not list(tmp_path.rglob("*.csv"))
    assert not list(tmp_path.rglob("*.html"))


@pytest.mark.parametrize("scf, dff, cycles, expected_dff", [
    (0.999999999, 10, 10000, 10),
    (1, 0.999999999, 40000, 1),
])
def test_yaml_factor_at_tolerance_exports_fail(tmp_path, settings, scf, dff, cycles, expected_dff):
    tdp = settings["stations"][0]
    settings.update(stations=[tdp], dff=dff, report={"html": True})
    tdp["scf"] = scf
    tdp["wave"]["cycles"] = [cycles]
    path = tmp_path / "limit.yml"
    path.write_text(yaml.safe_dump({"basename": NAME, NAME: settings}), encoding="utf-8")
    result = engine(inputfile=str(path))[NAME]
    assert result["screening_status"] == "fail"
    # The assumed F1 high-stress branch applies at 60 MPa and unity SCF.
    annual = cycles * 60**3 / 10**11.299
    for output in ("profile_csv", "summary_csv"):
        row = pd.read_csv(result[output]).iloc[-1]
        assert (row["scf"], row["dff"]) == (1, expected_dff)
        assert row["pass_fail"] == "FAIL"
        assert row["usage_factor"] == pytest.approx(25 * annual * expected_dff)
        assert row["fatigue_life_years"] == pytest.approx(1 / annual)
    assert "FAIL" in Path(result["report_html"]).read_text(encoding="utf-8")


@pytest.mark.parametrize("column", ["stress_ranges_mpa", "cycles"])
def test_missing_histogram_column_refused(tmp_path, settings, column):
    del settings["stations"][0]["wave"][column]
    path = tmp_path / "missing.yml"
    path.write_text(yaml.safe_dump({"basename": NAME, NAME: settings}), encoding="utf-8")
    with pytest.raises(ValueError, match=column):
        engine(inputfile=str(path))
    assert not list(tmp_path.rglob("*.csv"))


@pytest.mark.parametrize("key", ["scf", "dff"])
@pytest.mark.parametrize("bad", [True, np.bool_(True), np.nan, None, np.ma.masked, 1 + 0j, "1",
                                 np.timedelta64(1, "D"), np.datetime64("2026-01-01")])
def test_factor_type_refused(tmp_path, settings, key, bad):
    settings["stations"] = settings["stations"][:1]
    (settings["stations"][0] if key == "scf" else settings)[key] = bad
    cfg = {"basename": NAME, NAME: settings, "_config_dir_path": str(tmp_path),
           "Analysis": dict(analysis_root_folder=str(tmp_path), file_name="bad")}
    with pytest.raises((TypeError, ValueError), match=key):
        engine(cfg=cfg, config_flag=False)


def test_factor_at_one_within_tolerance(tmp_path, settings):
    tdp = settings["stations"][0]
    settings.update(stations=[tdp], dff=0.999999999)
    tdp.update(scf=np.float32(1))
    tdp["wave"]["cycles"] = [np.int32(10000)]
    cfg = {"basename": NAME, NAME: settings, "_config_dir_path": str(tmp_path),
           "Analysis": dict(analysis_root_folder=str(tmp_path), file_name="one")}
    result = engine(cfg=cfg, config_flag=False)[NAME]
    assert result["dff"] == 1.0
    critical = pd.read_csv(result["summary_csv"]).iloc[-1]
    # Same station at DFF 1: 25 * 10000 * 60**3 / 10**11.299 = 0.271265.
    assert float(critical["usage_factor"]) == pytest.approx(25 * 10000 * 60**3 / 10**11.299, rel=1e-6)


@pytest.mark.parametrize("mode", ["yaml", "embed", "configured"])
def test_distinct_runs_keep_their_own_exports(tmp_path, settings, mode):
    path = tmp_path / "case.yml"
    tdp = settings["stations"][0]
    settings.update(stations=[tdp], report={"html": True})
    saved = {}
    for label, stress, verdict in [("A", 60, "FAIL"), ("B", 40, "PASS")]:
        tdp["wave"]["stress_ranges_mpa"] = [stress]
        cfg = {"basename": NAME, NAME: settings, "meta": {"label": label},
               "default": {"log_level": "INFO", "config": {"overwrite": {"output": False}}}}
        path.write_text(yaml.safe_dump(cfg), encoding="utf-8")
        cfg["_config_file_path"] = str(path)
        if mode == "yaml":
            run = engine(inputfile=str(path))
        elif mode == "embed":
            run = engine(cfg=cfg, embed=True, root_folder=str(tmp_path), log_to_file=False)
        else:
            cfg["Analysis"] = dict(analysis_root_folder=str(tmp_path), file_name=label)
            run = engine(cfg=cfg, config_flag=False)
        name = run["Analysis"]["file_name"]
        record = tmp_path / "results" / f"{name}.yml"
        result = yaml.safe_load(record.read_text(encoding="utf-8"))[NAME]
        paths = [Path(result[key]) for key in ("results_csv", "profile_csv", "summary_csv", "report_html")]
        assert result["screening_status"] == verdict.lower()
        assert verdict in paths[-1].read_text(encoding="utf-8")
        summary = pd.read_csv(result["summary_csv"]).iloc[-1]
        # Assumed F1 seawater CP curve, continuous at the million-cycle knee.
        knee = 10 ** ((11.299 - 6) / 3)
        usage = 25 * 10 * 10000 / 1e6 * (stress / knee) ** (3 if stress >= knee else 5)
        assert summary["usage_factor"] == pytest.approx(usage)
        assert summary["pass_fail"] == verdict
        if label == "A":
            saved = {p: p.read_bytes() for p in [record, *paths]}
        else:
            assert all(p.read_bytes() == content for p, content in saved.items())
            assert saved.keys().isdisjoint([record, *paths])
            assert all(p.name.startswith(name + "_") for p in paths)


@pytest.mark.parametrize("mode", ["combined", "separate_root", "in_memory"])
@pytest.mark.parametrize("output_dir", [None, "exports"])
def test_same_name_in_separate_folders_preserves_exports(tmp_path, monkeypatch, settings, mode, output_dir):
    monkeypatch.chdir(tmp_path)
    tdp = settings["stations"][0]
    settings.update(stations=[tdp], report={"html": mode == "combined"})
    if output_dir is not None:
        settings["output_dir"] = output_dir
    saved = {}
    exports = {}
    for label, stress, verdict in [("A", 60, "FAIL"), ("B", 40, "PASS")]:
        folder = tmp_path / label
        folder.mkdir()
        tdp["wave"]["stress_ranges_mpa"] = [stress]
        root = folder / "analysis" if mode == "separate_root" else folder
        if mode == "in_memory":
            cfg = {"basename": NAME, NAME: settings,
                   "Analysis": dict(analysis_root_folder=root, file_name="case"),
                   "default": {"config": {"overwrite": {"output": True}}}}
            engine(cfg=cfg, config_flag=False)
        else:
            path = folder / "case.yml"
            path.write_text(yaml.safe_dump({"basename": NAME, NAME: settings}), encoding="utf-8")
            engine(inputfile=str(path), cfg={"basename": NAME},
                   root_folder=str(root) if mode == "separate_root" else None)

        record = root / "results/case.yml"
        result = yaml.safe_load(record.read_text(encoding="utf-8"))[NAME]
        assert result["screening_status"] == verdict.lower()
        assert pd.read_csv(result["summary_csv"]).iloc[-1]["pass_fail"] == verdict
        paths = [Path(result[key]) for key in ("results_csv", "profile_csv", "summary_csv")]
        if mode == "combined":
            paths.append(Path(result["report_html"]))
            assert verdict in paths[-1].read_text(encoding="utf-8")
        exports[folder] = paths
        if label == "A":
            saved = {p: p.read_bytes() for p in [record, *paths]}

    for path, content in saved.items():
        assert path.read_bytes() == content, path.name
    for folder, paths in exports.items():
        assert all(p.parent == folder / (output_dir or "results") for p in paths)


@pytest.mark.parametrize("bad", [
    None, " ", "dir\0name", True, np.bool_(False), np.nan, np.ma.masked, 1j,
    np.int32(1), np.timedelta64(1, "D"), np.datetime64("2026-01-01"),
])
def test_invalid_config_directory_refused_before_export(tmp_path, monkeypatch, settings, bad):
    monkeypatch.chdir(tmp_path)
    cfg = {"basename": NAME, NAME: settings, "_config_dir_path": bad,
           "Analysis": dict(analysis_root_folder=tmp_path, file_name="case")}
    with pytest.raises(ValueError, match="_config_dir_path"):
        engine(cfg=cfg, config_flag=False)
    assert not list(tmp_path.rglob("*.csv"))
    assert not (tmp_path / "results/case.yml").exists()


@pytest.mark.parametrize("overwrite", [False, True])
def test_custom_exports_create_record_under_fresh_root(tmp_path, settings, overwrite):
    root = tmp_path / "analysis"
    settings.update(stations=settings["stations"][:1], output_dir="exports", report={"html": True})
    path = tmp_path / "case.yml"
    path.write_text(yaml.safe_dump({NAME: settings}), encoding="utf-8")
    cfg = {"basename": NAME, NAME: settings, "_config_file_path": str(path),
           "Analysis": dict(analysis_root_folder=root, file_name="run"),
           "default": {"config": {"overwrite": {"output": overwrite}}}}

    result = engine(cfg=cfg, config_flag=False)[NAME]

    record = yaml.safe_load((root / "results/run.yml").read_text(encoding="utf-8"))
    assert record[NAME] == result
    assert result["screening_status"] == "fail"
    for key in ("results_csv", "profile_csv", "summary_csv", "report_html"):
        output = Path(result[key])
        assert output.parent == tmp_path / "exports" and output.is_file()


def test_concurrent_embed_reserves_record_before_first_csv(tmp_path, settings, monkeypatch):
    from assetutilities.common.ApplicationManager import ConfigureApplicationInputs

    # Fix only the run name so crossing a minute boundary cannot hide the race.
    configure = ConfigureApplicationInputs.configure_embed

    def same_name(*args, **kwargs):
        cfg = configure(*args, **kwargs)
        cfg["Analysis"]["file_name"] = "shared"
        return cfg

    monkeypatch.setattr(ConfigureApplicationInputs, "configure_embed", same_name)

    def run(folder, stress):
        tdp = settings["stations"][0]
        station = dict(tdp, wave=dict(tdp["wave"], stress_ranges_mpa=[stress]))
        cfg = {"basename": NAME, NAME: dict(settings, stations=[station], output_dir=folder),
               "default": {"log_level": "INFO", "config": {"overwrite": {"output": False}}}}
        return engine(cfg=cfg, embed=True, root_folder=str(tmp_path), log_to_file=False)[NAME]

    # Hold the first run inside its first write until the second run finishes.
    exporting, resume = Event(), Event()
    to_csv = pd.DataFrame.to_csv

    def overlapping_write(frame, path, **kwargs):
        if path == tmp_path / "first" / f"shared_{NAME}.csv":
            exporting.set()
            assert resume.wait(timeout=10)
        return to_csv(frame, path, **kwargs)

    monkeypatch.setattr(pd.DataFrame, "to_csv", overlapping_write)
    with ThreadPoolExecutor(max_workers=1) as pool:
        pending = pool.submit(run, "first", 60)
        try:
            assert exporting.wait(timeout=10)
            with pytest.raises(FileExistsError, match=r"shared\.yml"):
                run("second", 40)
        finally:
            resume.set()
        first = pending.result()
    record = yaml.safe_load((tmp_path / "results/shared.yml").read_text(encoding="utf-8"))
    assert record[NAME] == first
    assert first["screening_status"] == "fail"
    assert pd.read_csv(first["summary_csv"]).iloc[-1]["pass_fail"] == "FAIL"
    assert not list((tmp_path / "second").glob("*.csv"))


@pytest.mark.parametrize("html", [False, True])
@pytest.mark.parametrize("configured", [False, True])
def test_record_cannot_replace_input(tmp_path, settings, html, configured):
    settings.update(stations=settings["stations"][:1], report={"html": html})
    path = tmp_path / "results/case.yml"
    path.parent.mkdir()
    cfg = {"basename": NAME, NAME: settings}
    original = yaml.safe_dump(cfg).encode("utf-8")
    path.write_bytes(original)

    with pytest.raises(ValueError, match="input file and outputs must be distinct"):
        if configured:
            cfg["_config_file_path"] = str(path)
            cfg["Analysis"] = dict(analysis_root_folder=tmp_path, file_name="case")
            cfg["default"] = {"config": {"overwrite": {"output": True}}}
            engine(cfg=cfg, config_flag=False)
        else:
            engine(inputfile=str(path), root_folder=str(tmp_path))

    assert path.read_bytes() == original
    assert not list(tmp_path.rglob("*.csv"))
    assert not list(tmp_path.rglob("*.html"))


@pytest.mark.parametrize("destination", ["case.yml", f"case_{NAME}.csv", f"case_{NAME}_report.html"])
def test_output_link_to_input_refused_before_any_write(tmp_path, settings, destination):
    settings["report"] = {"html": True}
    path = tmp_path / "case.yml"
    original = yaml.safe_dump({"basename": NAME, NAME: settings}).encode("utf-8")
    path.write_bytes(original)
    target = tmp_path / "results" / destination
    target.parent.mkdir()
    target.hardlink_to(path)

    with pytest.raises(ValueError, match="input file and outputs must be distinct"):
        engine(inputfile=str(path), root_folder=str(tmp_path))

    assert path.read_bytes() == original
    assert [p for p in target.parent.rglob("*") if p.is_file()] == [target]


@pytest.mark.parametrize("html", [False, True])
@pytest.mark.parametrize("with_cfg", [False, True])
@pytest.mark.parametrize("shadow", [False, True])
def test_record_preserves_both_yaml_inputs(tmp_path, settings, html, with_cfg, shadow, monkeypatch):
    monkeypatch.chdir(tmp_path)
    settings.update(stations=settings["stations"][:1], report={"html": html})
    defaults = tmp_path / "results/case.yml"
    defaults.parent.mkdir()
    data = {NAME: settings}
    if shadow:
        # A key from the defaults can replace the original path in Analysis.
        data["default_yaml"] = "other.yml"
    defaults.write_text(yaml.safe_dump(data), encoding="utf-8")
    case = tmp_path / "case.yml"
    case.write_text(yaml.safe_dump({"basename": NAME, "default_yaml": str(defaults)}), encoding="utf-8")
    original = {p: p.read_bytes() for p in (case, defaults)}
    cfg = {"basename": NAME} if with_cfg else None

    with pytest.raises(ValueError, match="input file and outputs must be distinct"):
        engine(inputfile=str(case), cfg=cfg)

    assert {p: p.read_bytes() for p in original} == original
    assert not list(tmp_path.rglob("*.csv"))
    assert not list(tmp_path.rglob("*.html"))


def test_html_can_read_engine_case_without_config_path(tmp_path, settings):
    settings.update(output_dir=str(tmp_path / "exports"), report={"html": True})
    case = tmp_path / "case.yml"
    case.write_text(yaml.safe_dump({"basename": NAME, NAME: settings}), encoding="utf-8")
    original = case.read_bytes()

    result = engine(inputfile=str(case), cfg={"basename": NAME})[NAME]

    assert case.read_bytes() == original
    assert sha256(original).hexdigest() in Path(result["report_html"]).read_text(encoding="utf-8")


def test_preconfigured_record_preserves_declared_defaults(tmp_path, settings):
    defaults = tmp_path / "results/run.yml"
    defaults.parent.mkdir()
    original = yaml.safe_dump({NAME: settings}).encode()
    defaults.write_bytes(original)
    cfg = {"basename": NAME, **yaml.safe_load(original), "default_yaml": defaults,
           "_config_dir_path": str(tmp_path),
           "Analysis": dict(analysis_root_folder=tmp_path, file_name="run"),
           "default": {"config": {"overwrite": {"output": True}}}}

    with pytest.raises(ValueError, match="input file and outputs must be distinct"):
        engine(cfg=cfg, config_flag=False)

    assert defaults.read_bytes() == original
    assert list(defaults.parent.iterdir()) == [defaults]


@pytest.mark.parametrize("source", ["case", "defaults"])
@pytest.mark.parametrize("suffix", [".csv", "_profile.csv", "_summary.csv", "_report.html"])
def test_export_preserves_engine_inputs(tmp_path, settings, source, suffix):
    folder = tmp_path / "exports"
    folder.mkdir()
    settings.update(output_dir=str(folder), report={"html": suffix == "_report.html"})
    defaults = tmp_path / "settings.yml"
    defaults.write_text(yaml.safe_dump({NAME: settings}), encoding="utf-8")
    case = tmp_path / "case.yml"
    case.write_text(yaml.safe_dump({"basename": NAME, "default_yaml": str(defaults)}), encoding="utf-8")
    target = folder / f"case_{NAME}{suffix}"
    target.hardlink_to(case if source == "case" else defaults)
    original = {p: p.read_bytes() for p in (case, defaults, target)}

    # With both arguments the engine reports the case as Analysis.CustomInputFile.
    with pytest.raises(ValueError, match="input file and outputs must be distinct"):
        engine(inputfile=str(case), cfg={"basename": NAME})

    assert {p: p.read_bytes() for p in original} == original
    assert list(folder.iterdir()) == [target]
    assert not (tmp_path / "results/case.yml").exists()


@pytest.mark.parametrize("alias", [f"run_{NAME}_summary.csv", "run.yml"])
def test_in_memory_output_alias_refused_before_any_write(tmp_path, settings, alias):
    folder = tmp_path / "results"
    folder.mkdir()
    profile = folder / f"run_{NAME}_profile.csv"
    profile.write_bytes(b"previous profile")
    other = folder / alias
    other.hardlink_to(profile)
    cfg = {"basename": NAME, NAME: settings, "_config_dir_path": str(tmp_path),
           "Analysis": dict(analysis_root_folder=tmp_path, file_name="run"),
           "default": {"config": {"overwrite": {"output": True}}}}

    with pytest.raises(ValueError, match="outputs must be distinct"):
        engine(cfg=cfg, config_flag=False)

    assert set(folder.iterdir()) == {profile, other}
    assert profile.read_bytes() == other.read_bytes() == b"previous profile"


def test_record_preserves_application_yaml(tmp_path, settings, monkeypatch):
    # The engine loads this local base configuration in place of the packaged one.
    monkeypatch.chdir(tmp_path)
    base = tmp_path / f"src/digitalmodel/tests/test_data/{NAME}.yml"
    base.parent.mkdir(parents=True)
    original = yaml.safe_dump({NAME: settings, "default": {
        "log_level": "INFO", "config": {"overwrite": {"output": True}}}}).encode()
    base.write_bytes(original)
    case = tmp_path / "case.yml"
    case.write_text(f"basename: {NAME}\n", encoding="utf-8")
    record = tmp_path / "results/case.yml"
    record.parent.mkdir()
    record.hardlink_to(base)

    with pytest.raises(ValueError, match="input file and outputs must be distinct"):
        engine(inputfile=str(case))

    assert base.read_bytes() == record.read_bytes() == original
    assert not list(tmp_path.rglob("*.csv"))


@pytest.mark.parametrize("existing", [
    f"run_{NAME}.csv", f"run_{NAME}_profile.csv", f"run_{NAME}_summary.csv",
    f"run_{NAME}_report.html", "run.yml",
])
def test_collision_refused_before_any_export(tmp_path, settings, existing):
    path = tmp_path / "case.yml"
    settings["report"] = {"html": True}
    path.write_text(yaml.safe_dump(settings), encoding="utf-8")
    folder = tmp_path / "results"
    folder.mkdir()
    protected = folder / existing
    protected.write_bytes(b"previous run")
    cfg = {"basename": NAME, NAME: settings, "_config_file_path": str(path),
           "Analysis": dict(analysis_root_folder=str(tmp_path), file_name="run"),
           "default": {"config": {"overwrite": {"output": False}}}}
    with pytest.raises(FileExistsError, match=existing):
        engine(cfg=cfg, config_flag=False)
    assert list(folder.iterdir()) == [protected]
    assert protected.read_bytes() == b"previous run"


@pytest.mark.parametrize("field, bad", [
    ("output", "false"), ("output", np.bool_(True)), ("output", 1),
    ("file_name", "../run"), ("file_name", r"..\run"), ("file_name", " "),
    ("file_name", None), ("file_name", np.nan), ("file_name", np.timedelta64(1)),
    ("analysis_root_folder", None), ("analysis_root_folder", " "),
    ("DefaultInputFile", " "), ("CustomInputFile", "case\0.yml"),
    ("DefaultInputFile", np.nan), ("CustomInputFile", np.timedelta64(1)),
])
def test_invalid_export_settings_refused(tmp_path, settings, field, bad):
    from digitalmodel.riser_fatigue.touchdown_workflow import router

    analysis = dict(analysis_root_folder=str(tmp_path), file_name="run")
    overwrite = {"output": False}
    (overwrite if field == "output" else analysis)[field] = bad
    cfg = {NAME: settings, "_config_dir_path": str(tmp_path), "Analysis": analysis,
           "default": {"config": {"overwrite": overwrite}}}
    with pytest.raises(ValueError, match=field):
        router(cfg)
    assert not list(tmp_path.rglob("*.csv"))
