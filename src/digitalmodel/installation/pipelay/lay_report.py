"""One S-lay case from one YAML file to checks, a lay table and a short HTML report.

Usage::

    python -m digitalmodel.installation.pipelay.lay_report CASE.yml --out DIR

Every input carries a value, a unit and a source. Units are converted to SI
here, once; an unknown unit or a missing input stops the run and names the key.

Every number comes from an existing digitalmodel function:

* wet weight: ``orcaflex.pipelay_analysis.PipelayPipeProperties`` and, for a
  flooded bore, ``installation.pipelay.integrity.displaced_weight_per_length``;
* catenary: ``installation.pipelay.screening.lay_geometry``;
* criteria: ``installation.pipelay.ils.criteria`` (DNV-OS-F101 (2012)
  simplified laying criteria, as reproduced in an open-access paper);
* limit search and lay table: ``installation.pipelay.lay_table``;
* report: ``reporting.write_report`` (the standard engine).

No licensed program is run. Results that need one are reported NOT EVALUATED.
"""

from __future__ import annotations

import argparse
import hashlib
import importlib.util
import json
import math
import sys
import time
from dataclasses import dataclass
from pathlib import Path
from typing import Any, Mapping

import yaml
from scipy.optimize import brentq

from digitalmodel.common.limits import display_round

from digitalmodel.installation.pipelay.ils.criteria import (
    GRADE_SMYS_PA,
    OVERBEND_STRAIN_LIMITS,
    SAGBEND_STRESS_FRACTION,
    SOURCE as CRITERIA_SOURCE,
    SOURCE_LOCATOR as CRITERIA_LOCATOR,
    Check,
    overbend_check,
    sagbend_check,
)
from digitalmodel.installation.pipelay.ils.section import PipeSection
from digitalmodel.installation.pipelay.integrity import displaced_weight_per_length
from digitalmodel.installation.pipelay.lay_table import (
    LayLimitError,
    LayLimits,
    LayRow,
    find_limits,
    lay_table,
)
from digitalmodel.installation.pipelay.screening import (
    CATENARY_SOURCE,
    LayGeometry,
    lay_geometry,
)
from digitalmodel.orcaflex.pipelay_analysis import PipelayPipeProperties

NOT_EVALUATED = "NOT EVALUATED"
CRITERIA_STANDARD = "DNV-OS-F101 (2012), simplified laying criteria"

# Unit -> factor to SI, per dimension. Anything else is a unit error.
_UNITS: dict[str, dict[str, float]] = {
    "length": {"m": 1.0, "mm": 1e-3},
    "force": {"N": 1.0, "kN": 1e3},
    "stress": {"Pa": 1.0, "MPa": 1e6, "GPa": 1e9},
    "density": {"kg/m3": 1.0},
}

# (group, key) -> dimension. These are the required numeric inputs.
_FIELDS: dict[tuple[str, str], str] = {
    ("pipe", "outer_diameter"): "length",
    ("pipe", "wall_thickness"): "length",
    ("pipe", "smys"): "stress",
    ("pipe", "youngs_modulus"): "stress",
    ("pipe", "steel_density"): "density",
    ("pipe", "coating_thickness"): "length",
    ("pipe", "coating_density"): "density",
    ("environment", "water_depth"): "length",
    ("environment", "seawater_density"): "density",
    ("vessel", "stinger_tip_depth"): "length",
    ("vessel", "stinger_radius"): "length",
    ("vessel", "tensioner_capacity"): "force",
    ("lay_table", "base_touchdown_distance"): "length",
    ("lay_table", "step"): "length",
}
_CONTENTS = ("empty", "flooded")


class CaseInputError(ValueError):
    """The case file cannot be used; the message names the key."""


class MissingInputError(CaseInputError):
    """A required input or its source is absent."""


class UnitError(CaseInputError):
    """An input carries a unit that is not accepted for its quantity."""


# ---------------------------------------------------------------------------
# Input
# ---------------------------------------------------------------------------


@dataclass(frozen=True)
class Quantity:
    value: float  # SI
    given: str  # as written, e.g. "323.9 mm"
    unit_si: str
    source: str


@dataclass(frozen=True)
class LoadCase:
    case_id: str
    description: str
    contents: str


@dataclass(frozen=True)
class Case:
    case_id: str
    title: str
    document: Mapping[str, str]
    grade: str
    grade_source: str
    q: Mapping[tuple[str, str], Quantity]
    rows: int
    load_cases: tuple[LoadCase, ...]
    raw: Mapping[str, Any]

    def si(self, group: str, key: str) -> float:
        return self.q[(group, key)].value


_SI_UNIT = {"length": "m", "force": "N", "stress": "Pa", "density": "kg/m3"}


def _entry(data: Mapping, group: str, key: str) -> Mapping:
    section = data.get(group)
    if not isinstance(section, Mapping) or key not in section:
        raise MissingInputError(f"missing input {group}.{key}")
    item = section[key]
    if not isinstance(item, Mapping):
        raise CaseInputError(f"{group}.{key} must be a mapping with value, unit and source")
    source = item.get("source")
    if not isinstance(source, str) or not source.strip():
        raise MissingInputError(f"missing source for {group}.{key}")
    return item


def _quantity(data: Mapping, group: str, key: str, dimension: str) -> Quantity:
    item = _entry(data, group, key)
    value, unit = item.get("value"), item.get("unit")
    if isinstance(value, bool) or not isinstance(value, (int, float)) or not math.isfinite(value):
        raise CaseInputError(f"{group}.{key} value must be a finite number")
    factors = _UNITS[dimension]
    if unit not in factors:
        raise UnitError(f"{group}.{key}: unit {unit!r} is not a {dimension} unit; "
                        f"use one of {', '.join(factors)}")
    return Quantity(float(value) * factors[unit], f"{value:g} {unit}", _SI_UNIT[dimension],
                    item["source"].strip())


def load_case(data: Mapping[str, Any]) -> Case:
    """Validate a parsed case file and convert every quantity to SI."""
    if not isinstance(data, Mapping):
        raise CaseInputError("case file must hold a mapping")
    for key in ("case_id", "title", "document", "load_cases"):
        if key not in data:
            raise MissingInputError(f"missing input {key}")
    q = {field: _quantity(data, *field, dimension) for field, dimension in _FIELDS.items()}
    grade_item = _entry(data, "pipe", "grade")
    grade = grade_item.get("value")
    if grade not in OVERBEND_STRAIN_LIMITS:
        raise CaseInputError(f"pipe.grade must be one of {', '.join(OVERBEND_STRAIN_LIMITS)}")
    if not math.isclose(q[("pipe", "smys")].value, GRADE_SMYS_PA[grade], rel_tol=1e-9):
        raise CaseInputError(
            f"pipe.smys {q[('pipe', 'smys')].given} does not match grade {grade} "
            f"({GRADE_SMYS_PA[grade] / 1e6:g} MPa)")
    for field in (("pipe", "outer_diameter"), ("pipe", "wall_thickness"),
                  ("environment", "water_depth"), ("vessel", "stinger_radius"),
                  ("vessel", "tensioner_capacity"), ("lay_table", "base_touchdown_distance"),
                  ("lay_table", "step")):
        if q[field].value <= 0:
            raise CaseInputError(f"{'.'.join(field)} must be positive")
    if not 0 <= q[("vessel", "stinger_tip_depth")].value < q[("environment", "water_depth")].value:
        raise CaseInputError("vessel.stinger_tip_depth must be in [0, water depth)")
    table = data.get("lay_table", {})
    rows = table.get("rows")
    if isinstance(rows, bool) or not isinstance(rows, int) or rows < 2:
        raise MissingInputError("lay_table.rows must be an integer of at least 2")
    cases = []
    for i, item in enumerate(data["load_cases"] or []):
        try:
            lc = LoadCase(str(item["id"]), str(item["description"]), item["contents"])
        except (KeyError, TypeError) as exc:
            raise MissingInputError(f"load_cases[{i}] needs id, description and contents") from exc
        if lc.contents not in _CONTENTS:
            raise CaseInputError(f"load_cases[{i}].contents must be one of {', '.join(_CONTENTS)}")
        cases.append(lc)
    if not cases:
        raise MissingInputError("load_cases must list at least one case")
    document = data["document"]
    for key in ("number", "revision", "date"):
        if not isinstance(document, Mapping) or not str(document.get(key, "")).strip():
            raise MissingInputError(f"missing input document.{key}")
    return Case(str(data["case_id"]), str(data["title"]),
                {k: str(v) for k, v in document.items()}, grade,
                grade_item["source"].strip(), q, rows, tuple(cases), data)


# ---------------------------------------------------------------------------
# Calculation
# ---------------------------------------------------------------------------


def pipe_properties(case: Case) -> PipelayPipeProperties:
    return PipelayPipeProperties(
        outer_diameter=case.si("pipe", "outer_diameter"),
        wall_thickness=case.si("pipe", "wall_thickness"),
        steel_density=case.si("pipe", "steel_density"),
        youngs_modulus=case.si("pipe", "youngs_modulus"),
        smys=case.si("pipe", "smys"),
        coating_thickness=case.si("pipe", "coating_thickness"),
        coating_density=case.si("pipe", "coating_density"),
        seawater_density=case.si("environment", "seawater_density"),
    )


def submerged_weight(case: Case, contents: str) -> float:
    """Wet weight [N/m]; a flooded bore adds the weight of the seawater it holds."""
    if contents not in _CONTENTS:
        raise CaseInputError("contents must be empty or flooded")
    pipe = pipe_properties(case)
    weight = pipe.submerged_weight_per_m
    if contents == "flooded":
        weight += displaced_weight_per_length(pipe.inner_diameter,
                                              case.si("environment", "seawater_density"))
    if weight <= 0:
        raise CaseInputError("submerged weight must be positive for the catenary")
    return weight


def suspended_height(case: Case) -> float:
    return case.si("environment", "water_depth") - case.si("vessel", "stinger_tip_depth")


def section(case: Case) -> PipeSection:
    return PipeSection(case.si("pipe", "outer_diameter"), case.si("pipe", "wall_thickness"),
                       case.si("pipe", "smys"), case.si("pipe", "youngs_modulus"))


def catenary(case: Case, weight: float, touchdown_distance: float) -> LayGeometry:
    """Natural catenary whose touchdown is ``touchdown_distance`` from the stinger tip."""
    if touchdown_distance <= 0:
        raise ValueError("touchdown distance must be positive")

    def geometry(h_n: float) -> LayGeometry:
        return lay_geometry(method="S-Lay", outer_diameter_m=case.si("pipe", "outer_diameter"),
                            suspended_height_m=suspended_height(case),
                            submerged_weight_n_per_m=weight, horizontal_tension_n=h_n,
                            stinger_radius_m=case.si("vessel", "stinger_radius"))

    def gap(h_n: float) -> float:
        return geometry(h_n).touchdown_offset_m - touchdown_distance

    low, high = weight * 1e-3, weight * 1e3
    for _ in range(40):
        if gap(high) > 0:
            break
        high *= 10
    else:
        raise ValueError("no horizontal tension reaches this touchdown distance")
    if gap(low) > 0:
        raise ValueError("touchdown distance is shorter than the catenary allows")
    return geometry(brentq(gap, low, high, xtol=1e-6, rtol=1e-13))


SAGBEND = "Sagbend equivalent stress"


def checks(case: Case, weight: float, touchdown_distance: float,
           contents: str = "empty") -> tuple[list[Check], dict]:
    """Criteria and tabulated values at one touchdown distance.

    ``sagbend_stress`` models an empty pipe (no internal pressure), so a flooded
    pipe gets no sagbend check here; :func:`run_case` reports it NOT EVALUATED.
    """
    if contents not in _CONTENTS:
        raise CaseInputError("contents must be empty or flooded")
    geo = catenary(case, weight, touchdown_distance)
    sec = section(case)
    horizontal = geo.top_tension_n - weight * suspended_height(case)
    result = [
        sagbend_check(SAGBEND, bending_strain=geo.sagbend_strain,
                      effective_tension_n=horizontal,
                      depth_m=case.si("environment", "water_depth"), section=sec,
                      seawater_weight_n_per_m3=case.si("environment", "seawater_density") * 9.80665),
        overbend_check("Overbend strain", bending_strain=geo.overbend_strain,
                       tension_n=geo.top_tension_n, section=sec, grade=case.grade,
                       analysis="static"),
        Check("Top tension", geo.top_tension_n / 1e3,
              case.si("vessel", "tensioner_capacity") / 1e3, "kN"),
    ]
    if contents != "empty":
        result = result[1:]
    values = {
        "horizontal_tension_kn": horizontal / 1e3,
        "top_tension_kn": geo.top_tension_n / 1e3,
        "departure_angle_deg": geo.departure_angle_from_horizontal_deg,
        "suspended_length_m": geo.suspended_length_m,
        "sagbend_radius_m": geo.sagbend_radius_m,
        "sagbend_strain": geo.sagbend_strain,
        "overbend_bending_strain": geo.overbend_strain,
    }
    return result, values


def solver_status() -> str:
    """Why solver-dependent results are not evaluated here."""
    if importlib.util.find_spec("OrcFxAPI") is None:
        return "no OrcaFlex licence or OrcFxAPI is present"
    return "OrcFxAPI is importable, but this example runs no licensed solver"


@dataclass(frozen=True)
class CaseResult:
    case: Case
    weights: Mapping[str, float]
    limits: LayLimits
    table: list[LayRow]
    load_cases: list[tuple[LoadCase, LayRow]]
    not_evaluated: list[tuple[str, str, str]]
    solver: str


def run_case(case: Case) -> CaseResult:
    weights = {contents: submerged_weight(case, contents) for contents in _CONTENTS}

    def evaluate(distance: float):
        return checks(case, weights["empty"], distance)

    base = case.si("lay_table", "base_touchdown_distance")
    limits = find_limits(evaluate, base, case.si("lay_table", "step"))
    table = lay_table(evaluate, limits, case.rows)
    load_rows = []
    for lc in case.load_cases:
        result, values = checks(case, weights[lc.contents], base, lc.contents)
        load_rows.append((lc, LayRow(base, tuple(result), values)))
    solver = solver_status()
    dynamic_limit = OVERBEND_STRAIN_LIMITS[case.grade][1]
    not_evaluated = [
        ("Dynamic overbend and sagbend in waves",
         f"Needs a time-domain finite-element lay analysis; {solver}.",
         f"Dynamic overbend strain limit {dynamic_limit:.5f} and 87 % SMYS, {CRITERIA_STANDARD}"),
        ("Stinger roller reactions and tip clearance",
         f"Needs a stinger contact model; {solver}.", "Project roller and clearance limits"),
        ("Tension at the tensioner",
         "Stinger friction and supported-pipe weight are outside the natural catenary; "
         f"{solver}.", "Tensioner rating"),
        ("Touchdown bending with pipe bending stiffness",
         "The natural catenary has no bending stiffness and can underestimate touchdown "
         f"strain; {solver}.", f"87 % SMYS, {CRITERIA_STANDARD}"),
    ]
    not_evaluated += [
        (f"Sagbend stress, {lc.case_id} ({lc.contents} pipe)",
         "The existing sagbend stress function models an empty pipe; internal pressure "
         "in a flooded bore is not modelled.", f"87 % SMYS, {CRITERIA_STANDARD}")
        for lc in case.load_cases if lc.contents != "empty"]
    return CaseResult(case, weights, limits, table, load_rows, not_evaluated, solver)


# ---------------------------------------------------------------------------
# Report
# ---------------------------------------------------------------------------


def _f(value: float, digits: int) -> str:
    return f"{value:.{digits}f}"


def _beside(value: float, digits: int, limit: float) -> str:
    """``value`` to ``digits`` decimals; one that differs from ``limit`` never
    reads as it -- digits are added until the two differ (#5438)."""
    shown = display_round(value, digits, limit)
    while digits < 12 and round(value, digits) != shown:
        digits += 1
    return f"{shown:.{digits}f}"


def _uc(value: float) -> str:
    """Utilisation to 0.001; above 1 it never reads "1.000" (#5438)."""
    return _beside(value, 3, 1.0)


def _verdict(row: LayRow) -> str:
    return "PASS" if row.passes else "FAIL"


def _check_cells(row: LayRow) -> list[str]:
    by_name = {c.name: c for c in row.checks}
    over, top = by_name["Overbend strain"], by_name["Top tension"]
    sag = by_name.get(SAGBEND)
    sag_cells = ((_f(sag.demand, 1), _uc(sag.utilisation)) if sag else
                 (NOT_EVALUATED, NOT_EVALUATED))
    return [_f(row.values["top_tension_kn"], 1), sag_cells[0], _f(over.demand * 100, 4),
            sag_cells[1], _uc(over.utilisation), _uc(top.utilisation)]


# Short headers keep the numeric tables inside the page; the legend explains them.
_CHECK_COLS = ["T top", "Sag VM", "Over strain", "Sag UC", "Over UC", "T UC"]
_CHECK_UNITS = ["kN", "MPa", "%", "-", "-", "-"]
_LEGEND = (
    "H is the horizontal tension and T top the tension at the stinger tip. Sag VM is the "
    "sagbend von Mises stress. Over strain is the overbend strain, bending plus T/EA. "
    "UC is utilisation, demand over limit; a row passes when every UC is at most 1.")


def answer(result: CaseResult) -> str:
    lim = result.limits
    near_fail, far_fail = lim.beyond_near.failed, lim.beyond_far.failed
    failing = [(lc, row) for lc, row in result.load_cases if not row.passes]
    lines = [
        f"**For empty pipe only, the static checks pass for touchdown between "
        f"{lim.near.position_m} m and {lim.far.position_m} m from the stinger tip "
        f"(static, natural catenary, {lim.step_m} m resolution).**",
        f"The near limit is set by {', '.join(near_fail).lower()} at "
        f"{lim.beyond_near.position_m} m. The far limit is set by "
        f"{', '.join(far_fail).lower()} at {lim.beyond_far.position_m} m.",
    ]
    for lc, row in failing:
        reasons = "; ".join(
            f"{c.name.lower()} {_beside(c.demand, 1 if c.unit != 'strain' else 5, c.limit)} {c.unit} "
            f"exceeds the limit {_f(c.limit, 1 if c.unit != 'strain' else 5)} {c.unit} "
            f"(utilisation {_uc(c.utilisation)})"
            for c in row.checks if not c.passes)
        lines.append(f"Load case {lc.case_id} ({lc.description}) fails: {reasons}.")
    lines.append(f"Dynamic and stinger contact results are {NOT_EVALUATED}: {result.solver}.")
    lines.append("All inputs are synthetic. No result applies to a real vessel or pipeline.")
    return "\n\n".join(lines)


def build_spec(result: CaseResult, case_bytes: bytes, runtime_s: float):
    from digitalmodel.reporting import (
        DocumentMeta,
        Provenance,
        ReportSpec,
        Section,
        StandardLabel,
    )
    from digitalmodel.reporting.spec import StatusBlock, TableBlock, TextBlock

    case, lim = result.case, result.limits
    smys = case.si("pipe", "smys") / 1e6
    over_limit = OVERBEND_STRAIN_LIMITS[case.grade][0]
    status = []
    for lc, row in result.load_cases:
        gov = row.governing
        detail = (f"Touchdown {row.position_m} m, wet weight "
                  f"{_f(result.weights[lc.contents], 1)} N/m. Highest utilisation "
                  f"{_f(gov.utilisation, 3)} ({gov.name.lower()}).")
        status.append(StatusBlock(
            label=f"{lc.case_id}: {lc.description}", status=_verdict(row),
            governing_case=None if row.passes else f"{lc.case_id}: {', '.join(row.failed)}",
            detail=detail))

    load_table = TableBlock(
        title="Load cases at the base touchdown distance",
        columns=["Case", "Contents", "Wet weight", "H", *_CHECK_COLS, "Result"],
        units=["", "", "N/m", "kN", *_CHECK_UNITS, ""],
        rows=[[lc.case_id, lc.contents, _f(result.weights[lc.contents], 1),
               _f(row.values["horizontal_tension_kn"], 1), *_check_cells(row), _verdict(row)]
              for lc, row in result.load_cases])

    def lay_rows(rows):
        return [[str(r.position_m), _f(r.values["horizontal_tension_kn"], 1),
                 _f(r.values["departure_angle_deg"], 2), *_check_cells(r), _verdict(r)]
                for r in rows]

    lay_cols = ["Touchdown", "H", "Angle", *_CHECK_COLS, "Result"]
    lay_units = ["m from tip", "kN", "deg", *_CHECK_UNITS, ""]
    table_block = TableBlock(title="Lay table between the near and far limits, empty pipe",
                             columns=lay_cols, units=lay_units, rows=lay_rows(result.table))
    bracket_block = TableBlock(
        title="Limit search: last passing and first failing positions",
        columns=["Row", "Touchdown", "Highest UC", "Governing criterion", "Result"],
        units=["", "m from tip", "-", "", ""],
        rows=[[name, str(r.position_m), _f(r.governing.utilisation, 3),
               r.governing.name, _verdict(r)] for name, r in (
            ("Beyond near", lim.beyond_near), ("Near limit", lim.near), ("Base", lim.base),
            ("Far limit", lim.far), ("Beyond far", lim.beyond_far))])

    criteria_block = TextBlock(markdown="\n".join([
        f"- **Sagbend von Mises stress** at most {SAGBEND_STRESS_FRACTION:.2f} x SMYS = "
        f"{SAGBEND_STRESS_FRACTION * smys:.1f} MPa, static. {CRITERIA_STANDARD}, as reproduced "
        f"in {CRITERIA_SOURCE}, {CRITERIA_LOCATOR}. Function: "
        "`installation.pipelay.ils.criteria.sagbend_check`.",
        f"- **Overbend strain** at most {over_limit:.5f} for {case.grade}, static. "
        f"{CRITERIA_STANDARD}, same source. Function: "
        "`installation.pipelay.ils.criteria.overbend_check`.",
        f"- **Top tension** at most {_f(case.si('vessel', 'tensioner_capacity') / 1e3, 1)} kN. "
        "No code clause; synthetic project limit ("
        + case.q[("vessel", "tensioner_capacity")].source + ").",
        f"- **Catenary** geometry and tensions: natural catenary, no code clause, {CATENARY_SOURCE}. "
        "Function: `installation.pipelay.screening.lay_geometry`, solved for the touchdown "
        "distance.",
        "- **Wet weight**: Archimedes buoyancy, no code clause. Functions: "
        "`orcaflex.pipelay_analysis.PipelayPipeProperties.submerged_weight_per_m`; the flooded "
        "bore adds `installation.pipelay.integrity.displaced_weight_per_length` of the bore.",
        f"- **SMYS** {smys:.0f} MPa: " + case.q[("pipe", "smys")].source
        + ". Checked against `installation.pipelay.ils.criteria.GRADE_SMYS_PA`.",
        "- **Limit search and lay table**: `installation.pipelay.lay_table`.",
    ]))

    ne_block = TextBlock(markdown="\n".join(
        f"- **{NOT_EVALUATED}: {name}.** {why} Criterion it would meet: {crit}."
        for name, why, crit in result.not_evaluated))

    input_lines = [f"- `pipe.grade`: {case.grade}. Source: {case.grade_source}."]
    for (g, k), q in case.q.items():
        si = f"{q.value:.6g} {q.unit_si}"
        shown = q.given if q.given == si else f"{q.given} = {si}"
        input_lines.append(f"- `{g}.{k}`: {shown}. Source: {q.source}.")
    input_lines.append(f"- `lay_table.rows`: {case.rows}.")
    input_block = TextBlock(markdown="\n".join(input_lines))

    pipe = pipe_properties(case)
    base = lim.base
    h = suspended_height(case)
    flooded_kn = result.weights["flooded"] * (base.values["sagbend_radius_m"] + h) / 1e3
    hand = TextBlock(markdown="\n".join([
        "`tests/installation/test_pipelay_lay_report.py` checks these values by hand:",
        "",
        f"- Wet weight, empty: (steel {_f(pipe.steel_density * pipe.steel_area, 3)} kg/m + "
        f"coating {_f(pipe.coating_density * (pipe.total_od**2 - pipe.outer_diameter**2) * math.pi / 4, 3)}"
        f" kg/m - displaced water "
        f"{_f(pipe.seawater_density * pipe.total_od**2 * math.pi / 4, 3)} kg/m) x g = "
        f"{_f(result.weights['empty'], 1)} N/m.",
        f"- Base row: a = H/w = {_f(base.values['sagbend_radius_m'], 3)} m gives touchdown "
        f"a asinh(sqrt(h(h + 2a))/a) = {base.position_m} m with h = {_f(h, 1)} m, and "
        f"top tension H + w h = {_f(base.values['top_tension_kn'], 1)} kN.",
        f"- Flooded case at the same touchdown: T = w_flooded (a + h) = "
        f"{_f(result.weights['flooded'], 1)} N/m x {_f(base.values['sagbend_radius_m'] + h, 3)} m"
        f" = {_f(flooded_kn, 1)} kN.",
        "",
        "The tests also show that a wrong unit and a missing input stop the run "
        "and name the key.",
    ]))

    replaces = TextBlock(markdown="\n".join([
        "The run replaces these manual steps:",
        "",
        "1. Typing inputs into a spreadsheet and converting units by hand.",
        "2. Adjusting tension by trial until each criterion just fails, both ways.",
        "3. Building the lay table row by row between the two limits.",
        "4. Checking each row and load case against the criteria.",
        "5. Copying tables, sources and statuses into the report.",
        "",
        f"This run took {runtime_s:.2f} s, from reading the YAML file to writing the report; "
        "Python start-up and imports are not included. "
        "The time of the manual steps is not established; no time study is held.",
    ]))

    limits_text = TextBlock(markdown="\n".join([
        "- Static only. The natural catenary has no bending stiffness and no current.",
        "- Tension is at the stinger tip, not at the tensioner; the tensioner check is "
        "therefore incomplete.",
        "- The DNV-OS-F101 (2012) limits come from an open-access reproduction. "
        "The licensed standard was not consulted; confirm them against the governing edition.",
        "- The flooded case holds the vessel at the base touchdown distance.",
    ]))

    improve = TextBlock(markdown="\n".join([
        "1. Run the same limit search with an OrcaFlex static model when a licence is present, "
        "and report dynamic strains. Tracked by #4823.",
        "2. Review `installation/pipelay` as a module and give every criterion its edition, "
        "including the %SMYS defaults in `stress.py`. Tracked by #3312.",
        "3. Give the jumper lift the same one-command report: crane utilisation, the "
        "DNVGL-ST-N001 (2016) Table 16-1 lift factor and the Go/No-Go list. Tracked by #479.",
    ]))

    provenance = Provenance(
        code_edition="DNV-OS-F101 (2012) simplified laying criteria; API Spec 5L 46th (2018)",
        units_system="SI", validated_path="screening")
    provenance.add("file", f"{case.case_id}.yml",
                   digest="sha256:" + hashlib.sha256(case_bytes).hexdigest(),
                   description="Synthetic case file: every value carries a unit and a source")
    doc = case.document
    return ReportSpec(
        document=DocumentMeta(number=doc["number"], revision=doc["revision"],
                              title=case.title, project="Synthetic S-lay example",
                              client="None (synthetic case)", date=doc["date"],
                              prepared_by="digitalmodel lay_report"),
        standards=[
            StandardLabel(code_id="DNV-OS-F101", edition="2012",
                          provenance="open-access reproduction, doi:10.2478/IJNAOE-2013-0156"),
            StandardLabel(code_id="API Spec 5L", edition="46th (2018)",
                          provenance="case file source for SMYS"),
        ],
        sections=[
            Section(key="answer", title="Answer", blocks=[TextBlock(markdown=answer(result)),
                                                          *status]),
            Section(key="load-cases", title="Load cases",
                    blocks=[load_table, TextBlock(markdown=_LEGEND)]),
            Section(key="lay-table", title="Lay table", blocks=[
                table_block, TextBlock(markdown=_LEGEND), bracket_block]),
            Section(key="criteria", title="Criteria and sources", blocks=[criteria_block]),
            Section(key="not-evaluated", title="Not evaluated", blocks=[ne_block]),
            Section(key="inputs", title="Inputs", blocks=[input_block]),
            Section(key="hand-checks", title="Hand checks", blocks=[hand]),
            Section(key="replaces", title="Manual steps replaced and run time",
                    blocks=[replaces]),
            Section(key="limitations", title="Limitations", blocks=[limits_text]),
            Section(key="improvement", title="Continual improvement", blocks=[improve]),
        ],
        provenance=provenance,
        input_echo=dict(case.raw),
    )


def result_payload(result: CaseResult) -> dict:
    def row(r: LayRow) -> dict:
        return {"touchdown_m": r.position_m, "passes": r.passes, "values": dict(r.values),
                "checks": [c.as_dict() for c in r.checks]}

    lim = result.limits
    return {
        "case_id": result.case.case_id,
        "wet_weight_n_per_m": dict(result.weights),
        "limits": {name: row(getattr(lim, name)) for name in
                   ("base", "near", "far", "beyond_near", "beyond_far")},
        "lay_table": [row(r) for r in result.table],
        "load_cases": [{"id": lc.case_id, "contents": lc.contents, **row(r)}
                       for lc, r in result.load_cases],
        "not_evaluated": [{"result": n, "status": NOT_EVALUATED, "reason": why}
                          for n, why, _ in result.not_evaluated],
    }


def run(case_path: Path, out_dir: Path) -> dict:
    """Run one case file and write ``<case_id>.html`` and ``<case_id>_results.json``."""
    from digitalmodel.reporting import write_report

    start = time.perf_counter()
    case_bytes = Path(case_path).read_bytes()
    case = load_case(yaml.safe_load(case_bytes))
    result = run_case(case)
    payload = result_payload(result)
    runtime = time.perf_counter() - start
    spec = build_spec(result, case_bytes, runtime)
    artifacts = write_report(spec, out_dir, case.case_id, pdf="off")
    json_path = Path(out_dir) / f"{case.case_id}_results.json"
    json_path.write_text(json.dumps(payload, indent=2, sort_keys=True) + "\n", encoding="utf-8")
    return {"html": artifacts.html_path, "json": json_path, "runtime_s": runtime,
            "answer": answer(result), "payload": payload}


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("case", type=Path, help="case YAML file")
    parser.add_argument("--out", type=Path, default=Path("lay_report_out"))
    args = parser.parse_args(argv)
    try:
        out = run(args.case, args.out)
    except CaseInputError as exc:
        print(f"input error: {exc}", file=sys.stderr)
        return 2
    except LayLimitError as exc:
        print(f"lay table stopped: {exc}", file=sys.stderr)
        return 3
    print(out["answer"].replace("**", ""))
    print(f"\nreport: {out['html']}\nresults: {out['json']}\nrun time: {out['runtime_s']:.2f} s")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
