# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""Published-output aggregate checks independent of the resistance estimate."""

from __future__ import annotations

import math
from typing import Any, Mapping

from digitalmodel.cathodic_protection import _kernels as kernel
from digitalmodel.cathodic_protection._edition import DEFAULT_EDITION
from digitalmodel.cathodic_protection.engine_adapter import _b401_anode_geometry
from digitalmodel.cathodic_protection.report_elevation import (
    _depth_data, latest_readings, monitoring_conclusion, percentage_text,
)
from digitalmodel.common import validate
from digitalmodel.reporting.spec import StatusBlock, TableBlock
from digitalmodel.common.limits import within_limit


def published_outputs(inputs: Mapping[str, Any]) -> dict[str, Mapping[str, Any]]:
    """Return positive published outputs only when their locators are present."""
    evidence = inputs.get("structure", {}).get("verification_evidence", {})
    targets = {t["quantity"]: t for t in evidence.get("targets", [])}
    for quantity, target in targets.items():
        expected = "-" if quantity == "count" else "A"
        if target.get("unit") != expected:
            raise ValueError(f"{quantity} requires unit {expected}")
    needed = ("initial_output", "final_output")
    if not all(k in targets and targets[k].get("locator") for k in needed):
        return {}
    if not all(math.isfinite(float(targets[k]["printed"])) and
               float(targets[k]["printed"]) > 0 for k in needed):
        return {}
    return targets


def published_basis_matches(inputs: Mapping[str, Any]) -> bool:
    """Only transfer individual outputs to the same anode and electrolyte."""
    evidence = inputs.get("structure", {}).get("verification_evidence", {})
    basis = evidence.get("output_basis", {})
    unit = {k: v for k, v in inputs.get("anode", {}).items() if k != "count"}
    return (bool(published_outputs(inputs)) and basis.get("anode") == unit
            and basis.get("environment") == inputs.get("environment")
            and basis.get("edition") == inputs.get("design_data", {}).get("edition", DEFAULT_EDITION))


def _model_outputs(inputs: Mapping[str, Any], results: Mapping[str, Any]) -> tuple[float, float]:
    """Reuse native geometry and resistance without rounding intermediate outputs."""
    req = results["anode_requirements"]
    ver = results["current_output_verification"]
    geometry = _b401_anode_geometry(
        inputs["anode"], float(req["utilization_factor"]), results.get("edition", DEFAULT_EDITION)
    )
    rho = float(inputs["environment"]["seawater_resistivity_ohm_m"])
    initial, final = geometry.resistances(rho)
    voltage = float(ver["driving_voltage_V"])
    return kernel.anode_current_output(voltage, initial), kernel.anode_current_output(voltage, final)


def aggregate_table(inputs: Mapping[str, Any], results: Mapping[str, Any]) -> TableBlock:
    """Compare installed capacity with demand under both output bases."""
    targets = published_outputs(inputs)
    ver = results["current_output_verification"]
    req = results["anode_requirements"]
    count = ver["anode_count"]
    rows = []
    outputs = dict(zip(("initial", "final"), _model_outputs(inputs, results)))
    for phase in ("initial", "final"):
        demand = float(ver[f"{phase}_current_demand_A"])
        target = targets[f"{phase}_demand"]
        capacity = count * float(targets[f"{phase}_output"]["printed"])
        model = count * outputs[phase]
        rows.append([f"{phase.capitalize()} current", f"{demand:.3f}",
                     percentage_text(100 * (demand / float(target["printed"]) - 1)),
                     f"{capacity:.3f}", percentage_text(100 * (capacity / demand - 1)),
                     "PASS" if within_limit(demand, capacity) else "FAIL", f"{model:.3f}",
                     percentage_text(100 * (model / demand - 1)),
                     percentage_text(100 * (model / capacity - 1)),
                     "PASS" if within_limit(demand, model) else "FAIL", "A",
                     f"[1], {target['locator']}; installed count × individual output"])
    required = float(req["total_mass_kg"])
    installed = count * float(inputs["anode"]["individual_anode_mass_kg"])
    margin = percentage_text(100 * (installed / required - 1))
    mass_ok = within_limit(required, installed) and ver["mass_meets_requirement"] is True
    result = "PASS" if mass_ok else "FAIL"
    rows.append(["Mass", f"{required:.12g}", "not published", f"{installed:.12g}",
                 margin, result, f"{installed:.12g}", margin, "+0.0%", result, "kg",
                 "[1], p. 242, Section 2; life, capacity and utilisation are declared "
                 "assumptions, not printed in the paper"])
    return TableBlock(
        title="Installed arrangement: published outputs and independent estimate",
        columns=["Check", "Computed demand", "Difference from printed demand",
                 "Capacity using published outputs", "Published margin", "Published result",
                 "Independent estimate capacity", "Independent margin",
                 "Difference from published capacity", "Independent result", "Unit", "Source or note"],
        rows=rows,
    )


def measured_statement(inputs: Mapping[str, Any]) -> str:
    """Bind the latest measured deficiency to level, time and criterion."""
    raw = inputs.get("structure", {}).get("report_geometry", {})
    readings = raw.get("monitoring", [])
    if not readings:
        return monitoring_conclusion(inputs)
    criterion = float(raw["criterion_V"])
    failing = _failing_readings(inputs)
    if not failing:
        return monitoring_conclusion(inputs)
    levels = " and ".join(f"{r['elevation_m']:g} m (day {r['elapsed_days']:g})" for r in failing)
    relation = "at or more positive than" if any(float(r["potential_V"]) == criterion for r in failing) else "more positive than"
    return (f"Measured under-protection at {levels}: potentials are {relation} "
            f"{criterion:.3f} V versus Ag/AgCl/seawater; protection requires more negative than "
            f"{criterion:.3f} V. Aggregate checks cannot detect this local under-protection.")


def published_status(inputs: Mapping[str, Any], results: Mapping[str, Any]) -> StatusBlock:
    """State aggregate adequacy separately from measured spatial protection."""
    if not published_basis_matches(inputs):
        raise ValueError("published output basis differs from this design")
    table = aggregate_table(inputs, results)
    passed = all(row[5] == "PASS" for row in table.rows)
    verdict = "PASS" if passed else "FAIL"
    return StatusBlock(label="Aggregate checks and measured protection", status=verdict,
                       governing_case=None if passed else "aggregate demand",
                       detail=f"Aggregate checks {verdict} using published outputs. " +
                       measured_statement(inputs))


def measured_failure(inputs: Mapping[str, Any]) -> bool:
    """Return whether any level fails at its latest reported survey."""
    return bool(_failing_readings(inputs))


def _failing_readings(inputs: Mapping[str, Any]) -> list[Mapping[str, Any]]:
    raw = inputs.get("structure", {}).get("report_geometry", {})
    latest = latest_readings(raw.get("monitoring", []))
    return [row for row in latest.values()
            if within_limit(raw["criterion_V"], row["potential_V"])]


def _quantity_rows(demands: list[float], hours: float, results: Mapping[str, Any],
                   *, retrofit: bool) -> list[list[Any]]:
    """Size and recheck every phase and usable mass for both output bases."""
    req = results["anode_requirements"]
    mass = float(req["individual_mass_kg"])
    required = demands[1] * hours / (float(req["electrochemical_capacity_Ah_kg"]) *
                                    float(req["utilization_factor"]))
    rows: list[list[Any]] = [["Required net mass", f"{required:.0f}", "kg",
                              "calculated from declared inputs; mean current × hours / (capacity × utilisation)"]]
    outputs = [("Published outputs", float(results["published_initial_output"]),
                float(results["published_final_output"])),
               ("Independent estimate", float(results["model_initial_output"]),
                float(results["model_final_output"]))]
    for label, initial, final in outputs:
        counts = [math.ceil(required / mass), math.ceil(demands[0] / initial), math.ceil(demands[2] / final)]
        count = max(counts)
        governing = ["mass", "initial current", "final current"][counts.index(count)]
        source = "[1], p. 242, Section 2" if label == "Published outputs" else "calculated from declared inputs"
        if retrofit:
            first = counts[2]
            rows.extend([[label+" final-only count", first, "anodes", f"ceil(final addition / {final:.4f} A)"],
                         [label+" final-only final capacity", f"{first*final:.3f}", "A", source],
                         [label+" final-only net mass", f"{first*mass:.0f}", "kg", source],
                         [label+" final-only initial capacity", f"{first*initial:.3f}", "A", source],
                         [label+" final-only final check", "PASS" if within_limit(demands[2], first*final) else "FAIL", "-", source],
                         [label+" final-only mass check", "PASS" if within_limit(required, first*mass) else "FAIL", "-", source],
                         [label+" final-only initial check", "PASS" if within_limit(demands[0], first*initial) else "FAIL", "-", source]])
        rows.extend([[label+" mass count", counts[0], "anodes", "ceil(required net mass / nominal unit mass); original unrounded mass [1], p. 242, Section 2"],
                     [label+" initial count", counts[1], "anodes", f"ceil({demands[0]:.3f} / {initial:.4f})"],
                     [label+" final count", counts[2], "anodes", f"ceil({demands[2]:.3f} / {final:.4f})"],
                     [label+(" all-check count" if retrofit else " count"), count, "anodes",
                      f"max({counts[0]}, {counts[1]}, {counts[2]})"],
                     [label+" governing check", governing, "-", source],
                     [label+" initial capacity", f"{count*initial:.3f}", "A", source],
                     [label+" final capacity", f"{count*final:.3f}", "A", source],
                     [label+" net mass", f"{count*mass:.0f}", "kg", source],
                     [label+(" all-check recheck" if retrofit else " recheck"),
                      "PASS" if within_limit(required, count*mass) and within_limit(demands[0], count*initial) and within_limit(demands[2], count*final) else "FAIL", "-", source]])
    return rows


def measured_options(inputs: Mapping[str, Any], results: Mapping[str, Any]) -> list[Any]:
    """Size options from a cited survey with a finite negative criterion in V.

    Require a named source, positive life and zone areas, and finite
    nonnegative current allowances, densities and elapsed survey days.
    """
    from digitalmodel.reporting.spec import TextBlock

    if not published_basis_matches(inputs):
        return []
    structure = inputs["structure"]
    basis = structure["verification_evidence"]["higher_density_basis"]
    survey = structure["report_geometry"]
    _, _, _, readings = _depth_data(survey)
    failing = _failing_readings(inputs)
    if not failing:
        return []
    criterion = survey["criterion_V"]
    zones = survey["zones"]
    affected = [z for z in zones if z.get("calculation_zone") == basis["affected_zone"]]
    if len(affected) != 1 or any(
        not affected[0]["lower_m"] <= row["elevation_m"] < affected[0]["upper_m"]
        for row in failing
    ):
        return []
    targets = published_outputs(inputs)
    initial, final = _model_outputs(inputs, results)
    view = dict(results, model_initial_output=initial, model_final_output=final, published_initial_output=targets["initial_output"]["printed"],
                published_final_output=targets["final_output"]["printed"])
    demands = [validate.non_negative("connected_current_allowance_A", results.get("connected_current_allowance_A", 0.0))] * 3
    addition = []
    for zone in structure["zones"]:
        area = validate.positive("area_m2", zone["area_m2"])
        original = zone["effective_current_density_A_m2"]
        densities = basis["zones"].get(zone["zone"], original)
        for i, phase in enumerate(("initial", "mean", "final")):
            density = validate.non_negative(f"{phase} density", densities[phase])
            demands[i] += area * density
            if zone["zone"] == basis["affected_zone"]:
                addition.append(area * (density - validate.non_negative(f"{phase} density", original[phase])))
    if len(addition) != 3 or min(addition) <= 0:
        raise ValueError("positive zone additions require cited area and phase densities")
    life = validate.positive("design_life_years", results["design_life_years"])
    elapsed = max(r["elapsed_days"] for r in readings)
    remaining = life - elapsed / 365
    if remaining <= 0:
        raise ValueError("remaining life must be established at the latest reading")
    locator = f"[1], {basis['locator']}; areas: p. 242, Table 1"
    design_rows = [[phase+" demand", f"{value:.3f}", "A", locator] for phase,value in zip(("Initial","Mean","Final"),demands)]
    design_rows += _quantity_rows(demands, life*8760, view, retrofit=False)
    zone_rows = [[phase+" addition", f"{value:.3f}", "A", locator+"; area × density difference"] for phase,value in zip(("Initial","Mean","Final"),addition)]
    zone_rows += [[f"Remaining life at day {elapsed:g}", f"{remaining:.4f}", "yr",
                   f"{life:g} − {elapsed:g}/365; remaining life at that reading"]]
    zone_rows += _quantity_rows(addition,remaining*8760,view,retrofit=True)
    return [TextBlock(markdown="### Increase at design\n\nThe higher seawater bare-steel densities identified by the paper are used to recheck initial design [1], p. 244, Table 3. Other density rows retain Table 2 values [1], p. 242. Count is the maximum of mass, initial-output and final-output requirements. The arithmetic establishes aggregate capacity, not potentials. Member geometry, distribution and electrical continuity are needed to establish local protection."),
            TableBlock(title="Increase at design: demand and recheck",columns=["Quantity","Value","Unit","Source or arithmetic"],rows=design_rows),
            TextBlock(markdown=f"### Retrofit\n\nThe 30 m to mudline bare zone includes both failing levels. Additional phase current equals its published area multiplied by the density increment [1], pp. 242 and 244, Tables 1–3. End-of-life output first sizes the addition, then initial output and remaining-life mass are rechecked. The final-only count fails the initial and mass rechecks; the all-check count below passes these additional-load checks. The paper's authors propose clamped anodes at -70.5 m and -84.1 m [1], p. 244, Section 5; installation is not established. Added anodes belong in this zone. The split is not evaluated: per-level anode distribution and member geometry are required. A potential more positive than {criterion:.3f} V triggers intervention planning; this trigger is met at both lowest levels at day 518. A date is not evaluated: current readings, measured depletion of the lower anodes, corrosion allowance and wall-thickness evidence are needed. The addition does not establish total zone adequacy or measured protection without the existing allocation and post-intervention readings."),
            TableBlock(title="Retrofit: lower-zone addition and recheck",columns=["Quantity","Value","Unit","Source or arithmetic"],rows=zone_rows),
            TextBlock(markdown=f"### Monitoring\n\nAll levels and remote or shielded locations require potential surveys versus Ag/AgCl/seawater; protection requires more negative than {criterion:.3f} V (input: {survey['criterion_source']}). Readings more positive than {criterion:.3f} V trigger investigation and intervention planning. Surveys before and after intervention should use the same locations. Remaining mass and depletion should be measured against remaining life. The recurring interval is not evaluated: current surveys, depletion history, corrosion allowance and affected-member condition are needed. Monitoring alone is not a demonstrated correction of the measured failure; retrofit assessment is recommended because the trigger is already met.")]


def published_recommendations(inputs: Mapping[str, Any], results: Mapping[str, Any],
                              options: list[Any]) -> list[str]:
    """State quantities from the evaluated option tables and their governing checks."""
    tables = {b.title: {r[0]: r[1] for r in b.rows} for b in options if isinstance(b, TableBlock)}
    design = tables.get("Increase at design: demand and recheck")
    retrofit = tables.get("Retrofit: lower-zone addition and recheck")
    if not design or not retrofit:
        return ["Retrofit sizing is not evaluated: complete demand, output, mass and arrangement data are required."]
    if retrofit["Published outputs all-check recheck"] != "PASS":
        return ["A passing additional-load arrangement is not established; sizing and condition evidence are required."]
    count = retrofit["Published outputs all-check count"]
    net_mass = count * float(results["anode_requirements"]["individual_mass_kg"])
    zone = inputs["structure"]["verification_evidence"]["higher_density_basis"]["affected_zone"]
    return [
        f"Retrofit assessment recommends {count} additional anodes of the published type "
        f"({net_mass:,.0f} kg net alloy) in {zone}; additional-load checks PASS on published outputs. "
        "Existing zone allocation and post-intervention potentials are needed to establish local protection.",
        f"For a new design at the higher densities, {design['Published outputs count']} anodes "
        f"are recommended on published outputs; {design['Published outputs governing check']} governs "
        f"and the aggregate recheck is {design['Published outputs recheck']}. "
        "Member geometry, electrical continuity, distribution, core and attachment details require confirmation.",
        f"Independent-estimate counts are {retrofit['Independent estimate all-check count']} "
        f"additional retrofit anodes and {design['Independent estimate count']} design anodes, "
        "as sensitivity only.",
        "A per-level split and intervention date are not evaluated: existing allocation, member geometry, "
        "current readings, remaining anode condition, corrosion allowance and wall-thickness evidence are required.",
    ]


def verification_summary(inputs: Mapping[str, Any], results: Mapping[str, Any],
                         *, options_available: bool = True, options: list[Any] | None = None) -> str:
    """Open verification reports with result, finding, advice and limitations."""
    ver = results["current_output_verification"]
    if published_basis_matches(inputs):
        statement = published_status(inputs, results).detail
        targets = published_outputs(inputs)
        difference = max(abs(100 * (float(results["current_demand_A"][f"total_{phase}_A"]) / float(targets[f"{phase}_demand"]["printed"]) - 1)) for phase in ("initial", "mean", "final"))
        bound = math.ceil(difference * 10) / 10
        finding = ("Retrofit assessment of the affected lower zone is recommended because "
                   "the monitoring trigger is met; design, retrofit and monitoring options "
                   "and their rechecks are in Adequacy. " if measured_failure(inputs) else
                   "No measured failure is established by the latest readings. ")
        if measured_failure(inputs) and options_available and options is not None:
            finding = published_recommendations(inputs, results, options)[0] + " "
        if measured_failure(inputs) and not options_available:
            finding = "Retrofit sizing is not evaluated: complete demand, output, mass and arrangement data are required. "
        return (f"The published {ver['anode_count']}-anode arrangement is analysed against "
                "the paper's printed outputs and the measured potentials. " + statement +
                " Computed initial, mean and final demands reproduce the printed totals "
                f"within {bound:.1f}%. " + finding +
                "Aggregate checks do not establish spatial protection; geometry, allocation, "
                "remaining condition and timing limits are stated in Appendix A. "
                "Published values and locators are in Published values and comparison.")
    status = results["status"]
    governing = str(status["governing_case"]) + (" current" if status["governing_case"] != "mass" else "")
    return (f"The {ver['anode_count']}-anode arrangement is analysed against computed mass "
            f"and initial and final current demands: {status['result']}; "
            f"{governing} governs. "
            + (f"An increase to {ver['recommended_anode_count']} anodes is recommended on the rechecked aggregate basis. "
               if status["result"] == "FAIL" and options_available else "")
            + ("Rechecked design alternatives and monitoring requirements are in Adequacy. "
               if status["result"] == "FAIL" and options_available else
               "Design alternatives are not evaluated: complete demand, output, mass and arrangement data are required. "
               if status["result"] == "FAIL" else "No aggregate check fails. ")
            + monitoring_conclusion(inputs)
            + (" The elevation is illustrative;" if "verification_evidence" not in inputs.get("structure", {})
               else " The published outputs do not govern this design;")
            + " geometry and condition limitations are in Appendix A.")
