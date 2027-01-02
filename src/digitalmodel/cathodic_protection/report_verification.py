# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""Published-output aggregate checks independent of the resistance estimate."""

from __future__ import annotations

import math
from typing import Any, Mapping

from digitalmodel.cathodic_protection import _kernels as kernel
from digitalmodel.cathodic_protection._edition import DEFAULT_EDITION, normalize_edition
from digitalmodel.cathodic_protection.anode_sizing import AnodeType
from digitalmodel.cathodic_protection.engine_adapter import (
    DEFAULT_B401_SEAWATER_TEMPERATURE_C, _b401_anode_geometry, _lookup, _MATERIAL_BY_NAME,
)
from digitalmodel.cathodic_protection.marine_structure_cp import (
    DEFAULT_SEAWATER_RESISTIVITY_OHM_M,
)
from digitalmodel.cathodic_protection.report_elevation import (
    _depth_data, latest_readings, monitoring_conclusion, percentage_text,
)
from digitalmodel.common import validate
from digitalmodel.reporting.spec import StatusBlock, TableBlock
from digitalmodel.common.limits import within_limit


def published_outputs(inputs: Mapping[str, Any]) -> dict[str, Mapping[str, Any]]:
    """Require finite positive checkpoints in amperes and a positive integral count."""
    evidence = inputs.get("structure", {}).get("verification_evidence", {})
    targets = {t["quantity"]: t for t in evidence.get("targets", [])}
    for quantity, target in targets.items():
        expected = "-" if quantity == "count" else "A"
        if target.get("unit") != expected:
            raise ValueError(f"{quantity} requires unit {expected}")
        value = validate.positive(quantity, target.get("printed"))
        if quantity == "count" and not value.is_integer():
            raise ValueError("published count must be an integer")
    needed = ("initial_output", "final_output")
    if not all(k in targets and targets[k].get("locator") for k in needed):
        return {}
    return targets


def published_basis_matches(inputs: Mapping[str, Any]) -> bool:
    """Compare resolved B401 inputs, independent of count and input spelling.

    Both designs require a supported edition alias or integer year, a known
    anode material and type, finite temperature and positive resistivity, mass,
    density and dimensions. A null or omitted radius requests the equivalent
    cylinder. An explicit utilisation factor must be strictly between 0 and 1.
    """
    evidence = inputs.get("structure", {}).get("verification_evidence", {})
    basis = evidence.get("output_basis", {})
    if not published_outputs(inputs) or not isinstance(basis, Mapping) or "edition" not in basis:
        return False
    # Defaults can resolve design inputs, but cannot supply missing evidence.
    for group, required in (
        ("anode", {"material", "type", "individual_anode_mass_kg", "length_m"}),
        ("environment", {"seawater_temperature_C", "seawater_resistivity_ohm_m"}),
    ):
        record = basis.get(group)
        if not isinstance(record, Mapping) or not required.issubset(record):
            return False

    resolved = []
    requested = inputs.get("design_data", {}).get("edition", DEFAULT_EDITION)
    for data, token in ((inputs, requested), (basis, basis["edition"])):
        if not isinstance(token, str):
            validate.positive("edition", token)
        edition = normalize_edition(str(token))
        env = data.get("environment", {})
        temperature = validate.finite("seawater_temperature_C", env.get(
            "seawater_temperature_C", DEFAULT_B401_SEAWATER_TEMPERATURE_C))
        rho = validate.positive("seawater_resistivity_ohm_m", env.get(
            "seawater_resistivity_ohm_m", DEFAULT_SEAWATER_RESISTIVITY_OHM_M))
        anode = data["anode"]
        material = _lookup(_MATERIAL_BY_NAME, anode.get("material", "aluminium"), "anode material")
        utilization = None
        if "utilization_factor" in anode:
            utilization = validate.in_range("utilization_factor", anode["utilization_factor"],
                                            0, 1, low_inclusive=False, high_inclusive=False)
        geometry = _b401_anode_geometry(anode, utilization, edition)
        # Compare dimensions and factors independently of how they were supplied.
        resolved.append((
            edition, temperature, rho, material, geometry.kind, geometry.net_mass_kg,
            geometry.utilization.factor, geometry.stand_off_factor, geometry,
        ))
    *design, actual = resolved[0]
    *published, reference = resolved[1]
    if design != published:
        return False
    if actual.kind is AnodeType.STAND_OFF:
        # Only cylinder length and radius govern. Allow roundoff when the
        # remaining mass is supplied as a decimal instead of (1 - u) * mass.
        return all(
            math.isclose(a, b, rel_tol=1e-14)
            for x, y in ((actual.initial, reference.initial), (actual.final, reference.final))
            for a, b in ((x.length_m, y.length_m), (x.radius_m, y.radius_m))
        )
    return (actual.initial == reference.initial
            and actual.final._replace(basis="", warning=None)
            == reference.final._replace(basis="", warning=None))


def _model_outputs(inputs: Mapping[str, Any], results: Mapping[str, Any]) -> tuple[float, float]:
    """Use a B401 edition token and utilisation strictly between 0 and 1.

    Dimensions, resistivity and driving voltage must be finite and positive.
    """
    req = results["anode_requirements"]
    ver = results["current_output_verification"]
    utilization = validate.in_range("utilization_factor", req["utilization_factor"],
                                    0, 1, low_inclusive=False, high_inclusive=False)
    edition = results.get("edition", DEFAULT_EDITION)
    if not isinstance(edition, str):
        raise TypeError("results.edition must be a B401 edition token")
    geometry = _b401_anode_geometry(inputs["anode"], utilization, normalize_edition(edition))
    rho = validate.positive(
        "seawater_resistivity_ohm_m", inputs["environment"]["seawater_resistivity_ohm_m"]
    )
    initial, final = geometry.resistances(rho)
    voltage = validate.positive("driving_voltage_V", ver["driving_voltage_V"])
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
    """Recheck three nonnegative phase demands against positive hours, mass and ratings.

    Utilisation is strictly between 0 and 1. The retrofit flag is Boolean.
    """
    phases = validate.non_negative_values("phase demands", demands)
    if phases.shape != (3,):
        raise ValueError("initial, mean and final phase demands are required")
    demands = phases.tolist()
    hours = validate.positive("hours", hours)
    if not isinstance(retrofit, bool):
        raise TypeError("retrofit must be a Boolean")
    req = results["anode_requirements"]
    mass = validate.positive("individual_mass_kg", req["individual_mass_kg"])
    capacity = validate.positive("electrochemical_capacity_Ah_kg", req["electrochemical_capacity_Ah_kg"])
    utilization = validate.in_range("utilization_factor", req["utilization_factor"],
                                    0, 1, low_inclusive=False, high_inclusive=False)
    required = demands[1] * hours / (capacity * utilization)
    rows: list[list[Any]] = [["Required net mass", f"{required:.0f}", "kg",
                              "calculated from declared inputs; mean current × hours / (capacity × utilisation)"]]
    for label, prefix in (("Published outputs", "published"), ("Independent estimate", "model")):
        initial = validate.positive("initial output", results[f"{prefix}_initial_output"])
        final = validate.positive("final output", results[f"{prefix}_final_output"])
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

    Require a named source, finite potentials and elevations within the water
    column, nonnegative days, current allowances and phase densities, positive
    zone areas, life, mass, capacity and outputs, and utilisation in (0, 1).
    """
    from digitalmodel.reporting.spec import TextBlock

    if not published_basis_matches(inputs):
        return []
    structure = inputs["structure"]
    basis = structure["verification_evidence"]["higher_density_basis"]
    survey = structure["report_geometry"]
    _, _, zones, readings = _depth_data(survey)
    failing = _failing_readings(inputs)
    if not failing:
        return []
    criterion = validate.finite("criterion_V", survey["criterion_V"])
    affected = next((z for z in zones if z.calculation_zone == basis["affected_zone"]), None)
    if affected is None or any(
        not affected.lower <= row["elevation_m"] < affected.upper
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
            TextBlock(markdown=(
                f"### Retrofit\n\n{measured_statement(inputs)} "
                "The intervention trigger is met at the listed locations in the lower bare zone. "
                "The additional phase current equals the published zone area multiplied by the "
                "density increment [1], pp. 242 and 244, Tables 1–3. The table checks the "
                "final-output count against initial output and remaining-life mass. "
                "The paper proposes clamped anodes [1], p. 244, Section 5. Installation is "
                "not established. A split requires per-level anode distribution and member "
                "geometry. An intervention date requires current readings, measured depletion "
                "of the lower anodes, corrosion allowance and wall-thickness evidence. "
                "Total zone adequacy and local protection require the existing allocation "
                "and post-intervention readings."
            )),
            TableBlock(title="Retrofit: lower-zone addition and recheck",columns=["Quantity","Value","Unit","Source or arithmetic"],rows=zone_rows),
            TextBlock(markdown=(
                "### Monitoring\n\nSurvey all levels and remote or shielded locations versus "
                "Ag/AgCl/seawater. Protection requires a potential more negative than "
                f"{criterion:.3f} V ({survey['criterion_source']}). Readings at or more positive "
                "than this limit trigger investigation and intervention planning. Use the same "
                "locations before and after intervention. Compare remaining mass and depletion "
                "with remaining life. The recurring interval is not evaluated because it requires "
                "current surveys, depletion history, corrosion allowance and member condition. "
                "The measured failure warrants retrofit assessment."
            ))]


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
        count = ver["anode_count"]
        source = "published" if count == targets.get("count", {}).get("printed") else "checked"
        return (f"The {source} {count}-anode arrangement is analysed against "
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
