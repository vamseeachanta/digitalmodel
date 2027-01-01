"""Station-based wave fatigue screening for supplied SCR and SLWR histograms."""

from dataclasses import asdict
from hashlib import sha256
from html import escape
from math import isclose
from pathlib import Path

import pandas as pd

from digitalmodel import __version__
from digitalmodel.common import validate
from digitalmodel.common.workflow_inputs import refuse_unknown_keys
from digitalmodel.reporting import Provenance, ReportSection, SectionMode, assemble_report
from .arc_profile import ArcStation, assess_arc_profile
from .touchdown import RiserSection, TouchdownFatigueInput
from .validation import evidence_text
from .workflow import _input_stem, _output_dir

NAME = "riser_touchdown_fatigue"


def router(cfg: dict) -> dict:
    """Screen a workflow mapping with scr/slwr stations and optional report.html.

    Require finite inputs, positive life and period (years), S-N and histogram
    evidence, station id, location, nonnegative arc (m), positive dimensions (mm)
    and paired nonnegative ranges (MPa) and counts. DFF and sourced SCF must be
    at least one (round up within 1e-9 relative). HTML requires an input file.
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
    evidence_text(settings.get("output_dir", "results"), "output_dir")
    folder = _output_dir(cfg, settings)
    stem = f"{_input_stem(cfg)}_{NAME}"
    provenance = Provenance(code_edition=f"digitalmodel {__version__}", validated_path="screening",
                            units_system="m, mm, MPa, years")
    if report["html"]:
        path = Path(evidence_text(cfg.get("_config_file_path"), "input path"))
        provenance.add("spec", path.name, digest="sha256:" + sha256(path.read_bytes()).hexdigest())
    folder.mkdir(exist_ok=True, parents=True)
    for key, frame in frames.items():
        frame["scf_source"] = frame.station_id.map(sources)
        suffix = "" if key == "results" else f"_{key}"
        path = folder / f"{stem}{suffix}.csv"
        frame.to_csv(path, index=False)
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
        result["report_html"] = str(assemble_report(title, provenance=provenance, sections=[section],
            data=body, output_path=folder / f"{stem}_report.html",
            css="body{font:1em sans-serif}table{display:block;overflow:auto}td,th{padding:.4em}"))
    cfg[NAME] = result
    return cfg
