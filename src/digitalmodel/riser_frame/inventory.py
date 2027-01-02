"""Regenerate data/riser_capability/riser_types.yml from the riser frame.

The riser types, their status, modules, tests, example inputs and frame
coverage come from :data:`digitalmodel.riser_frame.runner.TYPES` and a run of
the frame. Curated fields (databases, public solver examples, worked
configurations, open issues) are kept from the current file. The curated solver
and gap texts are kept while the status is unchanged; when the frame raises a
type's status, they are replaced by text generated from the adapter.

``python -m digitalmodel.riser_frame.inventory --write`` rewrites the file;
``--check`` fails on drift.
"""
from __future__ import annotations

import argparse
import sys

import yaml

from digitalmodel.riser_frame.load_cases import ROOT
from digitalmodel.riser_frame.result_table import FIELDS
from digitalmodel.riser_frame.runner import TYPES, run

SOURCE = ROOT / "data" / "riser_capability" / "riser_types.yml"
MARK = "Riser frame J0, not computed:"
RANK = {"absent": 0, "components_only": 1, "static_screen": 2}
HEADER = """\
# Riser capability inventory. GENERATED: do not edit by hand.
#
# Rebuild with `PYTHONPATH=src python -m digitalmodel.riser_frame.inventory --write`;
# tests/riser_frame/test_riser_frame.py (the drift tests) fails when this file or
# docs/domains/risers/riser-capability-inventory.md drifts from the code.
# Riser types, status, modules, tests, example inputs and the frame block come from
# src/digitalmodel/riser_frame/runner.py and a run of the frame. Status vocabulary:
#   static_screen   the frame computes a static operating row from an open-source solver
#   components_only calculation parts exist; no end-to-end configuration solver
#   absent          no calculation exists in this repository
# Curated fields (databases, public_solver_examples, worked_configurations,
# open_issues, excluded folders, database rows) are carried over from this file.
# worked_configurations lists committed, reproducible cases only.
"""


def _merge(*groups) -> list[str]:
    out: list[str] = []
    for group in groups:
        for item in group:
            if item not in out:
                out.append(item)
    return out


def _text(value: str) -> str:
    return " ".join(value.split())


def generate(current: dict | None = None) -> dict:
    """Return the regenerated inventory mapping."""
    current = current if current is not None else yaml.safe_load(SOURCE.read_text(encoding="utf-8"))
    old = {entry["id"]: entry for entry in current["riser_types"]}
    rows = run()
    entries = []
    for kind in TYPES:
        before = old.get(kind.id, {})
        own = [r for r in rows if r.riser_type == kind.id]
        operating = [r for r in own if r.load_case == "operating"]
        status = "static_screen" if any("tension_n" in r.values for r in operating) else (
            "components_only" if kind.modules else "absent")
        computed = [f for f in FIELDS if any(f in r.values for r in own)]
        gaps = {}
        for f in FIELDS:
            if f not in computed:
                # Prefer the operating rows' reason: it is the type's own gap, not one of a load case.
                ran = ([r for r in operating if r.station != "all" and f in r.reasons]
                       or [r for r in own if r.station != "all" and f in r.reasons]
                       or [r for r in own if f in r.reasons])
                gaps[f] = sorted({r.reasons[f] for r in ran})[0]
        generated_gap = MARK + " " + "; ".join(f"{f} ({why})" for f, why in gaps.items()) + "."
        kept = before and RANK.get(before.get("status"), -1) >= RANK[status]
        doc = (kind.adapter.__doc__ or kind.name).strip().splitlines()[0]
        entries.append({
            "id": kind.id,
            "name": kind.name,
            "family": kind.family,
            "status": status,
            "open_source_solver": _text(before["open_source_solver"]) if kept else doc,
            "modules": _merge(kind.modules, before.get("modules", [])),
            "tests": _merge(kind.tests, before.get("tests", []), ["tests/riser_frame"]),
            "example_inputs": _merge(kind.example_inputs, before.get("example_inputs", [])),
            "public_solver_examples": list(before.get("public_solver_examples", [])),
            "databases": list(before.get("databases", [])),
            "worked_configurations": list(before.get("worked_configurations", [])),
            "open_issues": list(before.get("open_issues", [])),
            "not_established": " ".join(filter(None, (
                _text(before["not_established"]).split(MARK)[0].strip() if kept else "", generated_gap))),
            "frame": {
                "adapter": f"riser_frame.adapters.{kind.adapter.__name__}",
                "stations": _merge([r.station for r in own]),
                "computed_fields": computed,
                "not_computed_fields": list(gaps),
            },
        })
    out = {key: value for key, value in current.items() if key != "riser_types"}
    ordered = {"schema_version": out.pop("schema_version"), "tracker_issue": out.pop("tracker_issue"),
               "excluded_model_folders": out.pop("excluded_model_folders"), "riser_types": entries}
    ordered.update(out)
    return ordered


def dump(data: dict) -> str:
    return HEADER + yaml.safe_dump(data, sort_keys=False, allow_unicode=True, width=100)


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("--write", action="store_true")
    parser.add_argument("--check", action="store_true")
    args = parser.parse_args(argv)
    text = dump(generate())
    if args.check:
        if SOURCE.read_text(encoding="utf-8") != text:
            sys.stderr.write("riser_types.yml is out of date\n")
            return 1
        return 0
    if args.write:
        SOURCE.write_text(text, encoding="utf-8", newline="\n")
        return 0
    sys.stdout.write(text)
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
