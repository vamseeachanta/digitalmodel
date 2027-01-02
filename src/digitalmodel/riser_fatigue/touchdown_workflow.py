"""Station-based wave fatigue screening for supplied SCR and SLWR histograms."""

from dataclasses import asdict
from hashlib import sha256
from html import escape
from math import isclose
from os.path import lexists
from pathlib import Path

import pandas as pd
import yaml
from assetutilities.common.ApplicationManager import ConfigureApplicationInputs

from digitalmodel import __version__
from digitalmodel._output_paths import validate_output_paths
from digitalmodel.common import validate
from digitalmodel.common.workflow_inputs import refuse_unknown_keys
from digitalmodel.reporting import Provenance, ReportSection, SectionMode, assemble_report
from .arc_profile import ArcStation, assess_arc_profile
from .touchdown import RiserSection, TouchdownFatigueInput
from .validation import evidence_text

NAME = "riser_touchdown_fatigue"


def router(cfg: dict, *, base_config: str | Path | None = None) -> dict:
    """Screen a workflow mapping with scr/slwr stations and optional report.html.

    Require finite inputs, positive life and period (years), S-N and histogram
    evidence, station id, location, nonnegative arc (m), positive dimensions (mm)
    and paired nonnegative ranges (MPa) and counts with a loaded bin. Diameter
    must exceed twice the wall thickness. DFF and sourced SCF must be at least
    one (round up within 1e-9 relative). HTML requires a readable input file.

    Analysis supplies a nonempty root folder (str or Path) and a plain file_name.
    The optional output_dir is a nonempty string and defaults to "results".
    Resolve relative exports against _config_dir_path (nonempty str or Path),
    then the parent of _config_file_path or Analysis.CustomInputFile, then
    the analysis root for in-memory cases. Absolute paths stand as given.
    The YAML record stays under results at the analysis root. The configuration
    must be YAML serializable after the engine's path and NumPy conversions.
    Both report.html and default.config.overwrite.output require booleans.
    Input paths are nonempty strings or Paths. The engine supplies base_config
    when it loads an application YAML. Analysis.CustomInputFile and
    Analysis.DefaultInputFile are None when unused. Protect the case's original
    default_yaml too. HTML reads _config_file_path or the engine's custom file.
    Outputs must be distinct from each other and from every input even with
    overwrite. Inputs may name the same file.
    Unless overwrite is enabled, exclusively create the record before exporting.
    """
    settings = cfg.get(NAME) if isinstance(cfg, dict) else None
    if not isinstance(settings, dict) or not isinstance(settings.get("stations"), list):
        raise ValueError("Expected touchdown settings with a station list")
    refuse_unknown_keys(NAME, settings, ("riser_type", "stations", "sn_curve", "design_life_years",
                                         "dff", "report", "output_dir"))
    kind = evidence_text(settings.get("riser_type"), "riser_type")
    if kind not in ("scr", "slwr"):
        raise ValueError("riser_type must be scr or slwr")
    report = settings.get("report", {"html": False})
    if not isinstance(report, dict) or set(report) != {"html"} or type(report["html"]) is not bool:
        raise ValueError("report requires a boolean html flag")
    curve = settings.get("sn_curve")
    if not isinstance(curve, dict) or set(curve) != {"curve", "environment", "basis"}:
        raise ValueError("sn_curve requires curve, environment and basis")
    life = validate.positive("design_life_years", settings.get("design_life_years"))
    dff = validate.positive("dff", settings.get("dff"))
    if dff < 1 and not isclose(dff, 1, rel_tol=1e-9):
        raise ValueError(f"dff must be at least 1, got {dff!r}")
    dff = 1.0 if dff < 1 else dff
    stations, sources = [], {}
    for row in settings["stations"]:
        if not isinstance(row, dict) or not isinstance(row.get("wave"), dict):
            raise ValueError("Each station requires a wave histogram")
        refuse_unknown_keys("station", row, ("id", "location", "arc_position_m", "outer_diameter_mm",
                                             "wall_thickness_mm", "scf", "scf_source", "wave"))
        sid = evidence_text(row.get("id"), "id")
        sources[sid] = evidence_text(row.get("scf_source"), "scf_source")
        wave = row["wave"]
        refuse_unknown_keys("wave", wave, ("stress_ranges_mpa", "cycles", "histogram_period_years", "histogram_basis"))
        basis = wave.get("histogram_basis")
        if not isinstance(basis, dict):
            raise ValueError("histogram_basis required")
        period = validate.positive("histogram_period_years", wave.get("histogram_period_years"))
        recorded = validate.positive("period_years", basis.get("period_years"))
        if not isclose(recorded, period, rel_tol=1e-9):
            raise ValueError("histogram_basis period must match histogram_period_years")
        scf = validate.positive("scf", row.get("scf"))
        if scf < 1 and not isclose(scf, 1, rel_tol=1e-9):
            raise ValueError(f"scf must be at least 1, got {scf!r}")
        scf = 1.0 if scf < 1 else scf
        inp = TouchdownFatigueInput(
            section=RiserSection(validate.positive("outer_diameter_mm", row.get("outer_diameter_mm")),
                                 validate.positive("wall_thickness_mm", row.get("wall_thickness_mm"))),
            sn_class=curve["curve"], environment=curve["environment"], sn_basis=curve["basis"],
            design_life_years=life, dff=dff, scf=scf, scf_basis=sources[sid],
            histogram_period_years=period, histogram_basis=dict(basis, period_years=period),
            cycles=validate.non_negative_values("cycles", wave.get("cycles")),
            stress_ranges_mpa=validate.non_negative_values("stress_ranges_mpa", wave.get("stress_ranges_mpa")))
        stations.append(ArcStation(sid, row.get("arc_position_m"), row.get("location"), inp))

    profile = assess_arc_profile(stations)
    critical = profile.critical
    result = dict(riser_type=kind, design_life_years=life, dff=dff,
                  governing_station=critical.station_id, governing_location=critical.location,
                  screening_status=profile.screening_status, scf_sources=sources)
    frames = {"results": pd.DataFrame([dict(station_id=s.station_id, **asdict(b))
                                      for s in profile.stations for b in s.result.bins]),
              "profile": profile.profile_frame(), "summary": profile.summary_frame()}
    output_dir = settings.get("output_dir", "results")
    evidence_text(output_dir, "output_dir")
    analysis = cfg.get("Analysis")
    if not isinstance(analysis, dict):
        raise ValueError("Analysis requires a root folder and file_name")
    root = analysis.get("analysis_root_folder")
    name = evidence_text(analysis.get("file_name"), "Analysis.file_name")
    if name != analysis["file_name"] or name in (".", "..") or any(c in name for c in "/\\:\0\r\n"):
        raise ValueError("Analysis.file_name must be a plain filename")
    try:
        overwrite = cfg["default"]["config"]["overwrite"]["output"]
    except KeyError:
        overwrite = False
    if type(overwrite) is not bool:
        raise ValueError("default.config.overwrite.output must be a boolean")

    inputs = {key: analysis[key] for key in ("CustomInputFile", "DefaultInputFile")
              if analysis.get(key) is not None}
    case = cfg
    if base_config is not None:
        inputs["base_config"] = base_config
        # The loader merges defaults last. Read the case's original path
        # because the defaults can overwrite their own name in Analysis.
        if "CustomInputFile" in inputs:
            case = yaml.safe_load(Path(inputs["CustomInputFile"]).read_text(encoding="utf-8"))
    if case.get("default_yaml") is not None:
        inputs["default_yaml"] = case["default_yaml"]
    source = cfg.get("_config_file_path", inputs.get("CustomInputFile"))
    if "_config_file_path" in cfg or report["html"]:
        inputs["_config_file_path"] = source
    path_fields = {"Analysis.analysis_root_folder": root, **inputs}
    if "_config_dir_path" in cfg:
        path_fields["_config_dir_path"] = cfg["_config_dir_path"]
    for key, value in path_fields.items():
        if not isinstance(value, (str, Path)) or not str(value).strip() or "\0" in str(value):
            raise ValueError(f"{key} requires a nonempty path")

    case_dir = Path(source).parent if source is not None else root
    folder = Path(cfg.get("_config_dir_path", case_dir)) / output_dir
    stem = f"{name}_{NAME}"
    paths = {"results": folder / f"{stem}.csv", "profile": folder / f"{stem}_profile.csv",
             "summary": folder / f"{stem}_summary.csv"}
    if report["html"]:
        paths["report"] = folder / f"{stem}_report.html"
    record = Path(root) / "results" / f"{name}.yml"
    outputs = (record, *paths.values())
    try:
        validate_output_paths(*outputs)
        # Several engine fields can point to the same input. Compare each
        # input only with the outputs, never with the other inputs.
        for path in {Path(value) for value in inputs.values()}:
            validate_output_paths(path, *outputs)
    except ValueError as exc:
        raise ValueError("Touchdown input file and outputs must be distinct") from exc
    if not overwrite:
        for path in paths.values():
            if lexists(path):
                raise FileExistsError(f"Run output already exists: {path}")
    mode = "w" if overwrite else "x"
    provenance = Provenance(code_edition=f"digitalmodel {__version__}", validated_path="screening",
                            units_system="m, mm, MPa, years")
    if report["html"]:
        source = Path(source)
        provenance.add("spec", source.name, digest="sha256:" + sha256(source.read_bytes()).hexdigest())
    record.parent.mkdir(exist_ok=True, parents=True)
    folder.mkdir(exist_ok=True, parents=True)
    # Different export folders can share a run name. Claim it once and keep
    # the same file open through the last export, including the optional HTML.
    with record.open(mode, encoding="utf-8") as run_record:
        for key, frame in frames.items():
            frame["scf_source"] = frame.station_id.map(sources)
            path = paths[key]
            frame.to_csv(path, index=False, mode=mode)
            result[f"{key}_csv"] = str(path)
            if report["html"]:
                provenance.add("file", path.name, digest="sha256:" + sha256(path.read_bytes()).hexdigest())
        if report["html"]:
            title = f"{kind.upper()} touchdown fatigue screening"
            body = (f"<h1>{title}</h1><h2>Executive summary</h2><p>{critical.result.pass_fail} at "
                    f"{escape(critical.station_id)} ({critical.arc_position_m} m). "
                    f"Usage {critical.result.usage_factor} against a limit of 1.</p>"
                    f"<p>Supplied wave histograms only. Design life {life} years. DFF {dff}. "
                    f"S-N basis {escape(curve['basis'])}. Standard references are assumed.</p>")
            for key, heading in (("profile", "Results at assessed stations"), ("summary", "Critical-location findings")):
                body += f"<h2>{heading}</h2>" + frames[key].to_html(index=False, float_format=str)
            section = ReportSection("screen", title, SectionMode.ALWAYS, lambda data, **_: data, reads=["spec", "file"])
            page = assemble_report(title, provenance=provenance, sections=[section], data=body,
                css="body{font:1em sans-serif}table{display:block;overflow:auto}td,th{padding:.4em}")
            with paths["report"].open(mode, encoding="utf-8") as stream:
                stream.write(page)
            result["report_html"] = str(paths["report"])
        cfg[NAME] = result
        yaml.safe_dump(ConfigureApplicationInputs().standardize_yml_data(cfg), run_record, sort_keys=False)
    return cfg
