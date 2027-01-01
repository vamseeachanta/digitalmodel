"""Run every riser type through every load case and return the common result table.

``python -m digitalmodel.riser_frame.runner`` prints the type-by-result matrix;
``--write`` regenerates ``docs/domains/risers/riser-frame-matrix.md`` and
``--check`` fails when that page has drifted from the code.

An adapter that raises ``NotImplementedError`` (an event its solver does not
model) or ``ValueError`` (the solver refused the input) gives one row in which
every field is not computed with that reason; the run never stops on one type.
A case that names a current (extreme, survival) also gives that gap row when no
station of the adapter applied it: the frame never copies an operating result
into a case whose loads the solver did not take. No adapter applies waves.
"""
from __future__ import annotations

import argparse
import sys
from dataclasses import dataclass
from typing import Callable, Iterable, Mapping

from digitalmodel.common import validate
from digitalmodel.drilling_riser.riser_response import SMALL_ANGLE_LIMIT_DEG
from digitalmodel.riser_frame import adapters
from digitalmodel.riser_frame.load_cases import ROOT, catalogue, check_factors, sea_state, site as catalogue_site
from digitalmodel.riser_frame.result_table import ADAPTER_FIELDS, FIELDS, NOT_COMPUTED, ResultRow, make_row

PAGE = ROOT / "docs" / "domains" / "risers" / "riser-frame-matrix.md"
WORKED = "examples/workflows/riser-worked-configurations/"


@dataclass(frozen=True)
class RiserType:
    id: str
    name: str
    family: str
    adapter: Callable
    modules: tuple[str, ...]
    tests: tuple[str, ...]
    example_inputs: tuple[str, ...]


TYPES = (
    RiserType("drilling", "Marine drilling riser", "drilling", adapters.drilling,
              ("src/digitalmodel/drilling_riser/riser_response.py", "src/digitalmodel/drilling_riser/stackup.py",
               "src/digitalmodel/drilling_riser/global_model/spec.py"),
              ("tests/drilling_riser",), (WORKED + "drilling-1524m.yml",)),
    RiserType("completion_workover", "Completion and workover riser and landing string", "completion",
              adapters.landing_string, ("src/digitalmodel/drilling_riser/landing_string.py",),
              ("tests/drilling_riser/test_landing_string.py",), (WORKED + "landing-string-2000m.yml",)),
    RiserType("ttr", "Top-tensioned riser", "production", adapters.ttr,
              ("src/digitalmodel/subsea/riser/ttr_screening.py",), ("tests/subsea/riser",),
              (WORKED + "ttr-1500m.yml",)),
    RiserType("scr", "Steel catenary riser", "production", adapters.scr,
              ("src/digitalmodel/riser_configuration_screen/workflow.py",
               "src/digitalmodel/riser_configuration_screen/static.py"),
              ("tests/riser_configuration_screen",), (WORKED + "scr-1500m-10in.yml",)),
    RiserType("slwr", "Steel lazy-wave riser", "production", adapters.slwr,
              ("src/digitalmodel/riser_configuration_screen/workflow.py",
               "src/digitalmodel/riser_configuration_screen/static.py"),
              ("tests/riser_configuration_screen",), (WORKED + "slwr-2000m-10in.yml",)),
    RiserType("flexible", "Flexible riser", "production", adapters.flexible,
              ("src/digitalmodel/subsea/flexible_pipes/static_configuration.py",), ("tests/subsea/flexible_pipes",),
              (WORKED + "flexible-free.yml",)),
    RiserType("hybrid_tower_slor", "Hybrid riser tower and free-standing riser", "production",
              adapters.hybrid_tower, ("src/digitalmodel/subsea/riser/free_standing_riser.py",),
              ("tests/subsea/riser/test_free_standing_riser.py",), (WORKED + "hybrid-slor-1500m.yml",)),
    RiserType("buoyancy_supported", "Buoyancy-supported riser", "production", adapters.buoyancy_supported,
              ("src/digitalmodel/subsea/riser/buoyancy_supported_riser.py",),
              ("tests/subsea/riser/test_buoyancy_supported_riser.py",), (WORKED + "bsr-1500m.yml",)),
    RiserType("umbilical_cable", "Umbilical and dynamic cable", "production", adapters.umbilical_cable,
              ("src/digitalmodel/subsea/umbilicals/cable_cases.py",), ("tests/subsea/umbilicals",),
              (WORKED + "umbilical-cable-200m.yml",)),
    RiserType("jumper", "Jumper", "production", adapters.jumper,
              ("src/digitalmodel/subsea/riser/free_standing_riser.py",),
              ("tests/subsea/riser/test_free_standing_riser.py",), (WORKED + "hybrid-slor-1500m.yml",)),
)
TYPE_IDS = tuple(t.id for t in TYPES)


def _gap_row(kind: RiserType, ctx, reason: str) -> ResultRow:
    reason = " ".join(reason.split())
    return make_row(riser_type=kind.id, load_case=ctx.load_case, site=ctx.site, station="all", values={},
                    reasons={name: reason for name in ADAPTER_FIELDS}, adapter=kind.adapter.__name__, notes=ctx.sources)


def environment_not_applied(kind: RiserType, ctx) -> str:
    """Reason of the gap row of a case whose current the adapter's solver does not take."""
    speed = validate.non_negative("load-case current", ctx.current_m_s)
    return (f"{kind.adapter.__name__} does not apply the {ctx.load_case} environment (current {speed:g} m/s); "
            "no result is given for loads that were not applied")


def run(types: Iterable[str] | None = None, load_cases: Iterable[str] | None = None,
        site: str | None = None, factors: Mapping[str, float] | None = None) -> list[ResultRow]:
    """Use catalogue type, case and site IDs and optional positive finite design factors."""
    data = catalogue()
    wanted = list(types) if types is not None else list(TYPE_IDS)
    unknown = [t for t in wanted if t not in TYPE_IDS]
    if unknown or not wanted:
        raise ValueError(f"unknown riser types {unknown or wanted}; known: {', '.join(TYPE_IDS)}")
    cases = list(load_cases) if load_cases is not None else [c["id"] for c in data["load_cases"]]
    where = data["sites"][0]["id"] if site is None else site
    supplied = check_factors(factors)
    contexts = [sea_state(case, where) for case in cases]
    rows = []
    for kind in (t for t in TYPES if t.id in wanted):
        for ctx in contexts:
            if ctx.current_gap:
                rows.append(_gap_row(kind, ctx, ctx.current_gap))
                continue
            try:
                stations = kind.adapter(ctx, supplied)
            except NotImplementedError as exc:
                rows.append(_gap_row(kind, ctx, f"not modelled: {exc}"))
                continue
            except ValueError as exc:
                rows.append(_gap_row(kind, ctx, f"solver refused the input: {exc}"))
                continue
            if ctx.current_m_s is not None and not any(s["environment_applied"] for s in stations):
                rows.append(_gap_row(kind, ctx, environment_not_applied(kind, ctx)))
                continue
            for s in stations:
                rows.append(make_row(riser_type=kind.id, load_case=ctx.load_case, site=ctx.site,
                                     station=s["station"], adapter=f"riser_frame.adapters.{kind.adapter.__name__}",
                                     values=s["values"], reasons=s["reasons"], checks=s["checks"],
                                     required=s["required"], environment_applied=s["environment_applied"],
                                     notes=(*ctx.sources, *s["notes"])))
    return rows


def matrix(rows: list[ResultRow]) -> dict[str, dict[str, str]]:
    """Type by result field: 'yes' when computed in every row of the type, 'part' in some, 'no' in none."""
    out: dict[str, dict[str, str]] = {}
    for kind in TYPE_IDS:
        own = [r for r in rows if r.riser_type == kind]
        if not own:
            continue
        cells = {}
        for name in FIELDS:
            hits = sum(name in r.values for r in own)
            cells[name] = "yes" if hits == len(own) else ("part" if hits else "no")
        statuses = {r.static_status for r in own}
        cells["static_status"] = "/".join(s for s in ("pass", "fail", NOT_COMPUTED) if s in statuses)
        cells["status"] = "/".join(s for s in ("pass", "fail", NOT_COMPUTED) if s in {r.status for r in own})
        out[kind] = cells
    return out


def operating_static_row(kind: str) -> bool:
    """True when the operating case of the type gives a computed tension at some station."""
    return any("tension_n" in r.values for r in run([kind], ["operating"]))


def _fmt(value) -> str:
    return "-" if value is None else f"{value:.4g}"


SHORT = {"tension_n": "Tension", "bending_moment_nm": "Moment", "von_mises_pa": "Von Mises",
         "von_mises_utilisation": "VM util.", "combined_utilisation": "Combined util.", "angle_deg": "Angle",
         "clearance_m": "Clearance", "wave_fatigue_damage": "Wave fatigue", "viv_fatigue_damage": "VIV fatigue"}


def render(rows: list[ResultRow]) -> str:
    """Render a nonempty list of result rows for one catalogue site."""
    names = {t.id: t.name for t in TYPES}
    grid = matrix(rows)
    lines = ["# Riser frame: result matrix by riser type", "",
             "Generated by `python -m digitalmodel.riser_frame.runner --write` from the code. "
             "Edit the adapters or the load cases, not this page.", "",
             "Each cell says whether the field is computed in every row of the type (yes), in some rows (part) "
             "or in none (no). A field that is not computed carries its reason in the row; it is never zero "
             "and never a pass. No factor values are supplied for this page, so every von Mises utilisation "
             "is not computed (no citation getter holds the API STD 2RD design case factors).", "",
             "No adapter applies waves: the Hs and Tp of each load case are computed but no static solver "
             "takes them. Only the drilling riser and the hybrid tower take the load-case current; every other "
             "type gives one not-computed row for the extreme and survival cases, never a copy of its "
             f"operating row. A drilling row beyond the {SMALL_ANGLE_LIMIT_DEG:g} deg small-angle limit of its "
             "linear beam-column "
             "gives tension only.", "",
             "| Riser type | " + " | ".join(SHORT[f] for f in FIELDS) + " | Static status | Status |",
             "| --- |" + " --- |" * (len(FIELDS) + 2)]
    for kind, cells in grid.items():
        lines.append(f"| {names[kind]} | " + " | ".join(cells[f] for f in FIELDS)
                     + f" | {cells['static_status']} | {cells['status']} |")
    lines += ["", "Table 1. Result fields computed by riser type, over the four load cases at the "
              f"{rows[0].site} selection.", "", catalogue_site(rows[0].site)["label"], "",
              "## Operating rows", "",
              "| Riser type | Station | Tension (kN) | Moment (kN.m) | Von Mises (MPa) | Angle (deg) | "
              "Clearance (m) | Governing limit | Combined util. | Static status |",
              "| --- | --- | ---: | ---: | ---: | ---: | ---: | --- | ---: | --- |"]
    for r in (r for r in rows if r.load_case == "operating"):
        v = r.values
        lines.append(f"| {names[r.riser_type]} | {r.station} | {_fmt(v.get('tension_n') and v['tension_n'] / 1e3)} | "
                     f"{_fmt(None if 'bending_moment_nm' not in v else v['bending_moment_nm'] / 1e3)} | "
                     f"{_fmt(None if 'von_mises_pa' not in v else v['von_mises_pa'] / 1e6)} | "
                     f"{_fmt(v.get('angle_deg'))} | {_fmt(v.get('clearance_m'))} | {r.governing_limit} | "
                     f"{_fmt(v.get('combined_utilisation'))} | {r.static_status} |")
    lines += ["", "Table 2. Operating rows; '-' is not computed (reasons in the row). Ratios use the limits "
              "held in each worked configuration, which are assumed values, not code values.", "",
              "## Rows not computed (event not modelled or environment not applied)", ""]
    for r in (r for r in rows if r.station == "all"):
        lines.append(f"- {names[r.riser_type]}, {r.load_case}: {r.reasons['tension_n']}")
    lines += ["", "## Reproduce", "", "```bash", "PYTHONPATH=src python -m digitalmodel.riser_frame.runner --check",
              "PYTHONPATH=src python -m pytest tests/riser_frame -q", "```", "",
              "## Continual improvement", "",
              "Replace the geographic proxy when co-located wave scatter and extremes are available.", ""]
    return "\n".join(lines)


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("--write", action="store_true")
    parser.add_argument("--check", action="store_true")
    args = parser.parse_args(argv)
    text = render(run())
    if args.check:
        if not PAGE.exists() or PAGE.read_text(encoding="utf-8") != text:
            sys.stderr.write(f"{PAGE.relative_to(ROOT)} is out of date\n")
            return 1
        return 0
    if args.write:
        PAGE.write_text(text, encoding="utf-8", newline="\n")
        return 0
    print(text)
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
