#!/usr/bin/env python3
"""Check every module page offline or refresh the public incident snapshot.

Run --refresh PATH with the Python environment of the worldenergydata checkout
at PATH. Its equipment dataset reader verifies the stored CSV against the
manifest. No live downloads or raw case narratives enter this workflow.
"""

import argparse
import json
import re
import subprocess
import sys
from numbers import Integral
from pathlib import Path

import yaml

ROOT = Path(__file__).resolve().parents[2]
if __name__ == "__main__":
    sys.path.insert(0, str(ROOT / "src"))

from digitalmodel.common.validate import non_negative  # noqa: E402
from digitalmodel.reporting.public_incidents import (  # noqa: E402
    BSEE,
    PHMSA,
    PILOTS,
    SNAPSHOT,
    Snapshot,
)

REPORTS = ROOT / "docs/reports"
RELEVANCE = REPORTS / "hse-relevance.yml"

# Reviewed gaps in the offshore extract. A snapshot entry takes precedence
# when a source for one of these modes becomes available.
MODES_WITHOUT_DATA = {
    "berthing_impact",
    "blackout",
    "cable_parting",
    "cavitation",
    "cooling_loss",
    "crack_growth",
    "fatigue_fracture",
    "flange_leak",
    "flowline_erosion",
    "frame_overload",
    "gangway_disconnect",
    "hookload_overload",
    "hull_corrosion",
    "member_buckling",
    "motion_exceedance",
    "mudmat_failure",
    "pile_failure",
    "pipe_collapse",
    "pipelay_overbend",
    "plate_buckling",
    "rov_loss",
    "subsea_control_loss",
    "tank_shell_failure",
    "towline_parting",
    "umbilical_leak",
    "vortex_fatigue",
    "wave_in_deck",
    "weather_exceedance",
}


def check_coverage(reports=REPORTS, table=RELEVANCE, snapshot=SNAPSHOT):
    """Check Paths to the report tree, YAML relevance rows and JSON snapshot.

    Each page needs a one-line reason, a known mode if relevant (null otherwise),
    its source list and a non-negative integer count matching the snapshot.
    """
    if not all(isinstance(path, Path) for path in (reports, table, snapshot)):
        raise TypeError("reports, table and snapshot must be Paths")
    data = Snapshot.model_validate_json(snapshot.read_bytes())
    known_modes = data.modes.keys() | MODES_WITHOUT_DATA
    rows = yaml.safe_load(table.read_text(encoding="utf-8"))
    if not isinstance(rows, list):
        raise ValueError("expected a list of relevance rows")
    pages = {
        p.relative_to(reports / "modules").as_posix()
        for p in (reports / "modules").rglob("*.html")
    }
    seen = set()
    relevant = without_data = 0
    for row in rows:
        module = row["module"]
        page = module + "/" + row.get("page", "index.html")
        if page in seen:
            raise ValueError(f"duplicate report: {page}")
        seen.add(page)
        reason = row.get("reason")
        if (
            not isinstance(reason, str)
            or not reason.strip()
            or len(reason.splitlines()) != 1
        ):
            raise ValueError(f"{page}: give one line of reasoning")
        if "failure_mode" not in row:
            raise ValueError(f"{row['module']}: missing failure_mode")
        mode = row["failure_mode"]
        if type(row["relevant"]) is not bool or row["relevant"] != (mode is not None):
            raise ValueError(f"{page}: only relevant reports need a failure mode")
        if mode is not None and (not isinstance(mode, str) or mode not in known_modes):
            raise ValueError(f"{page}: unknown failure mode {mode!r}")
        if module in PILOTS and mode != PILOTS[module].mode:
            raise ValueError(f"{page}: pilot mode disagrees with its section")
        counts = data.modes[mode].matched if mode in data.modes else {}
        if "records_matched" not in row:
            raise ValueError(f"{page}: missing records_matched")
        count = row["records_matched"]
        non_negative(f"{page}: records_matched", count)
        if not isinstance(count, Integral):
            raise ValueError(f"{page}: records_matched must be an integer")
        if row.get("sources_held") != list(counts) or count != sum(counts.values()):
            raise ValueError(f"{page}: sources or matches disagree with snapshot")
        if row["relevant"]:
            relevant += 1
            without_data += not count
    if pages != seen:
        raise ValueError(
            f"missing rows: {sorted(pages - seen)}, stale rows: {sorted(seen - pages)}"
        )
    return relevant, len(rows) - relevant, without_data


def refresh_counts(text, data):
    """Update known modes in relevance YAML text from a validated Snapshot."""
    if not isinstance(text, str) or not isinstance(data, Snapshot):
        raise TypeError("expected YAML text and a Snapshot")
    known_modes = data.modes.keys() | MODES_WITHOUT_DATA
    rows = yaml.safe_load(text)
    if not isinstance(rows, list):
        raise ValueError("expected a list of relevance rows")
    lines = text.splitlines(keepends=True)
    # Use the YAML nodes' line numbers so that only the reviewed fields change.
    for row, node in zip(rows, yaml.compose(text).value, strict=True):
        if "failure_mode" not in row:
            raise ValueError(f"{row['module']}: missing failure_mode")
        mode = row["failure_mode"]
        if mode is not None and (not isinstance(mode, str) or mode not in known_modes):
            raise ValueError(f"{row['module']}: unknown failure mode {mode!r}")
        group = data.modes.get(mode)
        counts = group.matched if group else {}
        fields = {k.value: v.start_mark.line for k, v in node.value}
        lines[fields["sources_held"]] = f"  sources_held: [{', '.join(counts)}]\n"
        lines[fields["records_matched"]] = (
            f"  records_matched: {sum(counts.values())}\n"
        )
    return "".join(lines)


def select_pilots(rows):
    """Select each event once per check, retaining the first matching CSV line."""
    groups = {p.mode: {} for p in PILOTS.values()}
    production = {
        r.source_record_id
        for r in rows
        if r.source_id == BSEE and r.equipment_subclass == "production_riser"
    }
    for row in rows:
        key = row.source_id, row.source_record_id
        if row.source_id == PHMSA:
            if (
                row.equipment_class == "pipeline"
                and row.equipment_subclass == "offshore"
            ):
                groups["pipeline_damage"].setdefault(key, row)
            continue
        if row.source_id != BSEE:
            continue

        modes = set(row.failure_modes.split(";"))
        if "unplanned_disconnect" in modes and row.source_record_id not in production:
            groups["riser_disconnect"].setdefault(key, row)
        if "loss_of_station" in modes:
            groups["mooring_station_keeping"].setdefault(key, row)
        if "loss_of_well_control" in modes:
            groups["well_control"].setdefault(key, row)
        # A release alone does not identify a pipeline. Keep the upstream
        # subsea leak candidates and disclose their uncertain equipment.
        if re.search(r"\bpipelines?\b|\bsubsea leak\b", row.event_text, re.I):
            groups["pipeline_damage"].setdefault(key, row)
        # The upstream rules also match a fluid spill as a dropped object
        # and a deck opening as a crane event.
        if modes & {"lifting_event", "dropped_object"} and not re.search(
            r"\bSBM lost overboard\b|\bopen hole on crane deck\b", row.event_text, re.I
        ):
            groups["lifting_rigging"].setdefault(key, row)
    return {mode: list(matches.values()) for mode, matches in groups.items()}


def export(checkout):
    """Run the upstream table queries and grounding rules at the stated commit."""

    def git(*args):
        return subprocess.check_output(
            ["git", "-C", checkout, *args], text=True
        ).strip()

    folder = "data/modules/hse/equipment_failures"
    if git("status", "--porcelain", "--", "src", "packages", folder):
        raise ValueError("worldenergydata sources and incident data must be clean")
    commit = git("rev-parse", "HEAD")
    sys.path[:0] = [
        str(checkout / "src"),
        *map(str, sorted(checkout.glob("packages/*/src"))),
    ]
    from worldenergydata.hse import grounding
    from worldenergydata.safety_analysis.equipment import dataset, table

    for package in (grounding, dataset, table):
        if not Path(package.__file__).resolve().is_relative_to(checkout):
            raise ValueError("wrong worldenergydata import path")
    rows, sources, manifest = dataset.read_dataset(checkout / folder)
    # Links address physical lines in the immutable CSV. Refuse multi-line records.
    if (
        len((checkout / folder / dataset.TABLE).read_bytes().splitlines())
        != len(rows) + 1
    ):
        raise ValueError("cannot link multi-line CSV records by row number")
    lines = {id(row): n for n, row in enumerate(rows, 2)}
    result = {
        "worldenergydata_commit": commit,
        "table_sha256": manifest["table_sha256"],
        "sources": {
            s.source_id: {
                k: getattr(s, k)
                for k in (
                    "url",
                    "retrieved",
                    "sha256",
                    "records_read",
                    "first_date",
                    "last_date",
                )
            }
            for s in sources
        },
        "modes": {},
    }

    def severity(row):
        # The PHMSA event label is generic. Use only its coded consequences.
        text = row.event_text
        if row.source_id == PHMSA:
            flags = [k for k in ("fatality", "injury", "pollution") if getattr(row, k)]
            text = " ".join(flags + row.failure_modes.split(";"))
        return grounding.severity_of(text)[0], row.date

    def public(row):
        record = dict(
            line=lines[id(row)],
            source=row.source_id,
            date=row.date,
            place=row.location,
            event=row.event_text,
            cause=row.mechanism,
        )
        if row.source_id == PHMSA:
            record["cause_detail"] = row.mechanism_source_text
            record["fire"] = "fire" in row.failure_modes.split(";")
        return record

    def add(mode, candidates, routed=(BSEE,)):
        summary = table.summarise(candidates)
        entry = {"matched": {key: summary["by_source"].get(key, 0) for key in routed}}
        result["modes"][mode] = entry
        if mode not in {p.mode for p in PILOTS.values()}:
            return
        # Same disjoint selection and tie break as hse.grounding.ground.
        recent = sorted(candidates, key=lambda r: r.date, reverse=True)[:2]
        remaining = [r for r in candidates if r not in recent]
        severe = sorted(remaining, key=severity, reverse=True)[:2]
        entry.update(
            first_date=summary["first_date"] or None,
            last_date=summary["last_date"] or None,
            newest=list(map(public, recent)),
            most_severe=list(map(public, severe)),
            causes={c["key"]: c["records"] for c in summary["by_coded_cause"]},
        )

    pilots = select_pilots(rows)
    add("mooring_station_keeping", pilots["mooring_station_keeping"])
    add("riser_disconnect", pilots["riser_disconnect"])
    pipes = pilots["pipeline_damage"]
    add("pipeline_damage", pipes, (BSEE, PHMSA))
    add(
        "pipeline_corrosion",
        [r for r in pipes if r.mechanism.startswith("corrosion_")],
        (PHMSA,),
    )
    add("lifting_rigging", pilots["lifting_rigging"])
    add("well_control", pilots["well_control"])
    # A single investigation may occur in several equipment classes.
    investigations = {r.source_record_id: r for r in rows if r.source_id == BSEE}
    for key in (
        "riser_fatigue",
        "riser_viv_fatigue",
        "fire_explosion",
        "structural_overpressure",
    ):
        match = grounding.FAILURE_MODES[key].include.search
        add(key, [r for r in investigations.values() if match(r.event_text)])
    return result


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    action = parser.add_mutually_exclusive_group(required=True)
    action.add_argument("--check", action="store_true")
    action.add_argument("--refresh", type=Path, metavar="WORLDENERGYDATA")
    args = parser.parse_args()
    if args.refresh:
        text = (
            json.dumps(export(args.refresh.resolve()), ensure_ascii=False, indent=2)
            + "\n"
        )
        data = Snapshot.model_validate_json(text)
        table = refresh_counts(RELEVANCE.read_text(encoding="utf-8"), data)
        RELEVANCE.write_text(table, encoding="utf-8", newline="\n")
        SNAPSHOT.write_text(text, encoding="utf-8", newline="\n")
    else:
        yes, no, missing = check_coverage()
        print(f"{yes} relevant, {no} not relevant, {missing} relevant without data")


if __name__ == "__main__":
    main()
