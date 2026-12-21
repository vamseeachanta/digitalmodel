"""Rebuild the sensitivity tables, plots and index from the repository root.

Run with Python 3.12 and the digitalmodel test environment. Each adapter returns
the primary result, a state or warning, and optionally a second result.
"""

from __future__ import annotations

import calendar
import csv
import math
import sys
from concurrent.futures import ProcessPoolExecutor
from copy import deepcopy
from datetime import datetime
from pathlib import Path
from typing import NamedTuple

import numpy as np
import yaml

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "src"))
DOMAINS = ROOT / "docs/domains"
OUT = DOMAINS / "sensitivity"
STEPS = (-10, -4, -3, -2, -1, 1, 2, 3, 4, 10)
BASIS = "Synthetic sensitivity case. Project basis not established."


class Result(NamedTuple):
    value: float
    state: str = ""
    secondary: float | None = None


def stability_weight(p):
    from digitalmodel.subsea.on_bottom_stability.dnv_rp_f109 import absolute_stability_margin

    r = absolute_stability_margin(
        p["submerged_weight_n_per_m"],
        p["horizontal_peak_n_per_m"],
        p["lift_peak_n_per_m"],
        p["mu_soil"],
        p["gamma_sc"],
        F_R_N_m=p["passive_resistance_n_per_m"],
        passive_resistance_basis=p["passive_resistance_basis"],
    )
    return Result(r.weight_margin_ratio, f"{r.governing_check}, stable={r.is_stable}")


def cathodic_protection_anode_design(p):
    from digitalmodel.cathodic_protection.anode_sizing import AnodeSizingInput, design_cp_system

    values = p["code_values"]["values"]
    inputs = AnodeSizingInput(
        surface_area_m2=p["surface_area_m2"],
        initial_current_density_mA_m2=p["initial_current_density_ma_m2"],
        current_density_mA_m2=p["mean_current_density_ma_m2"],
        final_current_density_mA_m2=p["final_current_density_ma_m2"],
        initial_breakdown_factor=p["initial_coating_breakdown_factor"],
        coating_breakdown_factor=p["mean_coating_breakdown_factor"],
        final_breakdown_factor=p["final_coating_breakdown_factor"],
        design_life_years=p["design_life_years"],
        resistivity_ohm_m=p["seawater_resistivity_ohm_m"],
        anode_type=p["anode_type"],
        anode_length_m=p["anode_length_m"],
        anode_net_mass_kg=p["anode_net_mass_kg"],
        utilization_factor=p["anode_utilisation_factor"],
        anode_radius_m=p["anode_equivalent_radius_m"] or p["anode_width_m"] / 2,
        anode_width_m=p.get("anode_width_m"),
        anode_thickness_m=p.get("anode_thickness_m"),
        anode_capacity_Ah_kg=values["anode_capacity_ah_per_kg"],
        driving_voltage_V=values["design_driving_voltage_v"],
    )
    r = design_cp_system(inputs, edition=p["b401_edition"])
    return Result(
        r.number_of_anodes, " / ".join(filter(None, (r.governing_case, r.final_geometry_warning)))
    )


def sn_fatigue_life(p):
    from digitalmodel.common.limits import within_limit
    from digitalmodel.fatigue.damage import miner_damage
    from digitalmodel.fatigue.sn_library import SNCurveRecord
    from digitalmodel.fatigue.weld_fatigue_quickcheck import StressBin, weld_fatigue_quickcheck

    v = p.get("code_values", {}).get("values")
    overrides = {}
    if v:
        overrides = dict(
            t_ref_mm=v["reference_thickness_mm"], thickness_exponent=v["thickness_exponent_k"]
        )
    r = weld_fatigue_quickcheck(
        [StressBin(b["stress_range_mpa"], b["cycles"]) for b in p["stress_histogram"]],
        p["detail_class"],
        environment=p["environment"],
        thickness_mm=p["thickness_mm"],
        block_years=p["histogram_period_years"],
        design_life_years=p["design_life_years"],
        allowable_damage=p["allowable_damage"],
        **overrides,
    )
    if not v:
        return Result(r.life_factor, r.pass_fail)

    # The quick check has no curve override. Reuse its corrected stress bins
    # with the library's cycle-based knee and the user-supplied coefficients.
    curve = SNCurveRecord(
        curve_id="synthetic",
        standard="DNV-RP-C203",
        curve_class=p["detail_class"],
        environment=p["environment"],
        m1=v["m1"],
        m2=v["m2"],
        log_a1=v["log10_a1"],
        log_a2=v["log10_a2"],
        n_transition=v["slope_change_cycles"],
    )
    bins = r.bins.rename(columns={"applied_stress_range": "stress_range"})
    block = miner_damage(bins[["stress_range", "cycles"]], curve)
    damage = block.attrs["total_damage"] * r.design_life_years / r.block_years
    verdict = "PASS" if within_limit(damage, r.allowable_damage) else "FAIL"
    return Result(r.allowable_damage / damage, verdict)


def semisub_heave(p):
    from digitalmodel.naval_architecture.semisub_heave import HeaveInput, heave_screen

    r = heave_screen(HeaveInput.from_dict(p))
    peak = max(r.rao_m_m)
    return Result(peak, f"peak at {r.periods_s[r.rao_m_m.index(peak)]:g} s")


def semisub_stability(p):
    from digitalmodel.naval_architecture.semisub_stability import (
        FloodedSpace,
        SemiInput,
        Tank,
        semisub_stability as solve,
    )

    semi = SemiInput(
        pontoon=p["pontoon"],
        draft_m=p["draft_m"],
        weight_t=p["weight_t"],
        kg_m=p["kg_m"],
        lcg_m=p["lcg_m"],
        **{f"column_{key}_m": value for key, value in p["columns_m"].items()},
        **{f"pontoon_{key}_m": value for key, value in p["pontoon_m"].items()},
        tanks=[Tank(t["name"], *t["box_m"], t["usable_fraction"]) for t in p["tanks"]],
        compartments=[
            FloodedSpace(c["name"], *c["box_m"], c["permeability"]) for c in p["compartments"]
        ],
    )
    r = solve(semi)
    (flooded,) = r.flooded
    if flooded.equilibrium_heel_deg is None:
        raise ValueError(flooded.note)
    state = [
        f"one tank out sufficient={r.ballast.sufficient_with_one_unavailable}",
        *r.notes,
        flooded.note,
    ]
    return Result(flooded.gm_damaged_m, " / ".join(state), r.gm_trans_m)


def mudmat_bearing_capacity(p):
    from digitalmodel.geotechnical.mudmat import mudmat_bearing_capacity as solve

    r = solve(**p)
    return Result(r.vertical_capacity_kn, " / ".join(r.notes), r.sliding_capacity_kn)


def jtube_pull_in(p):
    from digitalmodel.marine_ops.installation.jtube_pull_in import (
        Arc,
        Declared,
        LineSection,
        Product,
        Straight,
        check_bending,
        jtube_pull_in as solve,
    )

    straight, bend = p["path"]
    if (straight["kind"], bend["kind"], bend["start_inclination_deg"]) != (
        "straight",
        "arc",
        "previous",
    ):
        raise ValueError("Expected a straight followed by a tangent arc")
    tangent = math.radians(straight["inclination_deg"])
    path = [
        Straight(straight["length_m"], tangent),
        Arc(bend["radius_m"], tangent, math.radians(bend["end_inclination_deg"])),
    ]
    line = []
    for section in p["line"]:
        fields = section.copy()
        args = [fields.pop(k) for k in ("name", "length_m", "submerged_weight_kn_m")]
        line.append(LineSection(*args, product=Product(**fields) if fields else None))
    r = solve(
        path,
        line,
        friction=Declared(p["friction_coefficient"], BASIS),
        back_tension_kn=Declared(p["back_tension_kn"], BASIS),
        radial_clearance_m=Declared(p["radial_clearance_m"], BASIS),
    )
    bending = check_bending(r, Declared(p["allowable_bending_stress_mpa"], BASIS))
    return Result(r["top_tension_kn"], bending["status"], bending["utilisation"])


def scatter_workability(p):
    from digitalmodel.marine_ops.installation.models import OperabilityResult
    from digitalmodel.marine_ops.installation.operability import weather_window_operability

    limits = p["limits"]
    curve = OperabilityResult(
        min(limits["Hs"]),
        np.array(limits["Hs"]),
        "input curve",
        0,
        {"tp_range_s": np.array(limits["Tp"])},
    )
    return Result(
        weather_window_operability(curve, np.array(p["Hs"]), np.array(p["Tp"]), np.array(p["counts"]))
    )


def weather_window(p):
    from digitalmodel.weather_window.workflow import assess_weather_window

    r = assess_weather_window(
        p["hs_series_m"],
        p["hs_limit_m"],
        p["required_duration_hours"],
        p["time_step_hours"],
        p["required_workability_pct"],
    )
    return Result(r["workability_pct"], r["screening_status"])


def casing_kick_tolerance(p):
    from digitalmodel.common.limits import within_limit
    from digitalmodel.well.drilling.casing_seats import CasingSection, kick_tolerance

    mud = p["pore_emw_at_bottom_ppg"] + p["trip_margin_ppg"]
    section = CasingSection(
        p["shoe_depth_ft"],
        p["section_bottom_depth_ft"],
        mud,
        mud + p["kick_margin_ppg"],
        p["fracture_emw_at_shoe_ppg"],
        "fracture_gradient",
    )
    r = kick_tolerance(
        section,
        influx_density_ppg=p["influx_density_ppg"],
        hole_diameter_in=p["hole_diameter_in"],
        pipe_diameter_in=p["pipe_diameter_in"],
        design_kick_intensity_ppg=p["kick_intensity_ppg"],
        minimum_volume_bbl=p["minimum_volume_bbl"],
        influx_density_basis=BASIS,
        kick_intensity_basis=BASIS,
        minimum_volume_basis=BASIS,
    )
    shoe = within_limit(section.required_fracture_ppg, section.fracture_at_shoe_ppg)
    return Result(r.volume_bbl, f"{r.status}, shoe margin met={shoe}")


def decline_and_eur(p):
    from digitalmodel.marine_ops.reservoir.modeling import ProductionData, ProductionForecast
    from digitalmodel.production_engineering.marginal_well_economics import monthly_rate

    start = datetime.strptime(p["first_month"], "%Y-%m")
    history = []
    volume = 0.0
    for i, rate in enumerate(p["monthly_oil_rate_bopd"]):
        years, month = divmod(start.month - 1 + i, 12)
        date = datetime(start.year + years, month + 1, 1)
        history.append(ProductionData("synthetic", date, oil_rate=rate))
        volume += rate * calendar.monthrange(date.year, date.month)[1]
    model = ProductionForecast()
    model.add_production_data(history)
    fit = model.arps_decline_analysis(p["model"])
    for i in range(len(history), len(history) + int(p["max_forecast_months"])):
        rate = monthly_rate(
            fit["initial_rate"], fit["decline_rate"] * 365.25, fit["hyperbolic_exponent"], i
        )
        if rate < p["economic_limit_bopd"]:
            return Result(volume, f"limit after {i - len(history)} months")
        volume += rate * (365.25 / 12)
    return Result(volume, "month cap")


def cash_flow_value(p):
    # The map points outside this package. Use the in-tree periodic NPV engine
    # directly so the result is independent of optional sister packages.
    from digitalmodel.field_development.economics import _numpy_financial_metrics

    periods = {"annual": 1, "monthly": 12}[p["period"]]
    rate = (1 + p["discount_rate_percent"] / 100) ** (1 / periods) - 1
    r = _numpy_financial_metrics(np.array(p["cash_flows"]), rate)
    return Result(r["npv"])


# The secondary result explains inputs that do not drive the primary metric.
CALCULATIONS = {
    fn.__name__: (fn, primary, secondary)
    for fn, primary, secondary in (
        (stability_weight, "Supplied / required weight", ""),
        (cathodic_protection_anode_design, "Anode count", ""),
        (sn_fatigue_life, "Life factor", ""),
        (semisub_heave, "Peak heave RAO (m/m)", ""),
        (semisub_stability, "Damaged GM (m)", "Intact GM (m)"),
        (mudmat_bearing_capacity, "Vertical capacity (kN)", "Sliding capacity (kN)"),
        (jtube_pull_in, "Top tension (kN)", "Bending utilisation"),
        (scatter_workability, "Operable share (%)", ""),
        (weather_window, "Usable time (%)", ""),
        (casing_kick_tolerance, "Influx volume (bbl)", ""),
        (decline_and_eur, "Recovery (bbl)", ""),
        (cash_flow_value, "NPV (index units)", ""),
    )
}


def load_cases():
    tools = yaml.safe_load((DOMAINS / "sensitivity-map.yaml").read_text())["tools"]
    inputs = yaml.safe_load((OUT / "inputs.yaml").read_text())
    selected = {k: v for k, v in tools.items() if v["sensitivity"] == "full_sweep"}
    if selected.keys() != inputs.keys() or selected.keys() != CALCULATIONS.keys():
        raise ValueError("Full sweep selection, inputs and calculation adapters must agree")
    for name, spec in selected.items():
        cases = inputs[name]
        fields = set().union(*cases.values())
        missing = set(spec["inputs"]) - fields
        extra = fields - set(spec["inputs"]) - set(spec.get("context_only", []))
        for field in spec.get("code_fields", []):
            if not any(
                field in p or field in p.get("code_values", {}).get("values", {}) for p in cases.values()
            ):
                missing.add(field)
        if missing or extra:
            raise ValueError(f"{name} input mismatch, missing {missing}, extra {extra}")
    return {name: inputs[name] for name in selected}


def drivers(data, path=()):
    """Include each numeric leaf, even if the selected result does not move."""
    if isinstance(data, (list, dict)):
        items = enumerate(data) if isinstance(data, list) else data.items()
        for key, child in items:
            yield from drivers(child, (*path, key))
    elif type(data) in (int, float):
        if not math.isfinite(data) or data == 0:
            raise ValueError(f"Need a finite nonzero baseline for {path}")
        yield path, data


def perturbations(case, path, value):
    for step in STEPS:
        fresh = deepcopy(case)
        target = fresh
        for key in path[:-1]:
            target = target[key]
        varied = value * (100 + step) / 100
        if path == ("max_forecast_months",):
            if not varied.is_integer():
                raise ValueError("Use an integer forecast horizon at every step")
            varied = int(varied)
        target[path[-1]] = varied
        yield fresh


def change(base, value):
    if not base or not math.isfinite(base) or not math.isfinite(value):
        raise ValueError(f"Undefined relative change from {base} to {value}")
    delta = 100 * (value - base) / base
    return 0.0 if abs(delta) < 1e-10 else delta


def classify(y):
    """Fit endpoints, check all intermediate samples. x and y are percentages."""
    tol = 1e-8 + 1e-6 * max(map(abs, y))
    slope = y[-1] / STEPS[-1]
    if all(abs(v - slope * x) <= tol for x, v in zip(STEPS, y, strict=True)):
        return "linear"
    # For a rectangular hyperbola through the origin, x/y = c + d*x.
    if y[0] * y[-1] < 0:
        lo, hi = STEPS[0] / y[0], STEPS[-1] / y[-1]
        c, d = (lo + hi) / 2, (hi - lo) / (STEPS[-1] - STEPS[0])
        if all(abs(v - x / (c + d * x)) <= tol for x, v in zip(STEPS, y, strict=True)):
            return "hyperbolic"
    return "nonlinear"


class Curve(NamedTuple):
    case: str
    driver: str
    nominal: float
    baseline: Result
    results: list[Result]
    changes: list[float]
    shape: str

    @property
    def peak(self):
        return max(map(abs, self.changes))

    @property
    def secondary(self):
        if self.baseline.secondary is None:
            return []
        return [change(self.baseline.secondary, r.secondary) for r in self.results]


def sweep(fn, cases, evaluate=map):
    curves = []
    for name, case in cases.items():
        base = fn(case)
        for path, value in drivers(case):
            label = "".join(f"[{k}]" if isinstance(k, int) else f".{k}" for k in path)[1:]
            try:
                results = list(evaluate(fn, perturbations(case, path, value)))
                changes = [change(base.value, r.value) for r in results]
                curves.append(Curve(name, label, value, base, results, changes, classify(changes)))
            except Exception as exc:
                raise ValueError(f"{fn.__name__} / {name} / {label} failed") from exc
    return curves


def number(value):
    return f"{value:.12g}"


def write_table(path, curves, primary, secondary):
    with path.open("w", encoding="utf-8", newline="") as file:
        writer = csv.writer(file, lineterminator="\n")
        header = [
            "case",
            "input",
            "input_base",
            "input_change_pct",
            "input_value",
            "metric",
            "baseline",
            "result",
            "result_change_pct",
            "response",
            "baseline_state",
            "state",
        ]
        if secondary:
            header += ["secondary_metric", "secondary_base", "secondary_result", "secondary_change_pct"]
        writer.writerow(header)
        for c in curves:
            for step, result, delta in zip(STEPS, c.results, c.changes, strict=True):
                row = [
                    c.case,
                    c.driver,
                    number(c.nominal),
                    step,
                    number(c.nominal * (100 + step) / 100),
                    primary,
                    number(c.baseline.value),
                    number(result.value),
                    number(delta),
                    c.shape,
                    c.baseline.state,
                    result.state,
                ]
                if secondary:
                    row.extend(
                        [
                            secondary,
                            number(c.baseline.secondary),
                            number(result.secondary),
                            number(change(c.baseline.secondary, result.secondary)),
                        ]
                    )
                writer.writerow(row)


def leaders(curves):
    peak = max(c.peak for c in curves)
    return [c for c in curves if math.isclose(c.peak, peak, abs_tol=1e-8)]


def write_plot(path, curves, primary, secondary):
    """Separate axes keep overlapping, stepped and flat traces visible."""
    from matplotlib.figure import Figure

    blue, orange, ink = "#005e83", "#b84d13", "#132f43"
    height = 1.76 * math.ceil(len(curves) / 3) + 1.15
    fig = Figure(figsize=(13.8, height))
    fig.text(
        0.04,
        1 - 0.34 / height,
        path.stem.replace("_", " ").title(),
        color=ink,
        weight="bold",
        fontsize=17,
    )
    fig.text(
        0.04,
        1 - 0.64 / height,
        "Input change (%) along x   /   Result change (%) along y   /   Vertical scale varies by panel",
        color=ink,
        fontsize=10,
    )
    fig.text(0.04, 1 - 0.9 / height, f"●  {primary}", color=blue, weight="bold")
    if secondary:
        fig.text(0.32, 1 - 0.9 / height, f"– –  {secondary}", color=orange, weight="bold")
    x = [*STEPS[:5], 0, *STEPS[5:]]
    for i, c in enumerate(curves):
        ax = fig.add_axes(
            (0.059 + i % 3 * 0.328, 1 - (2.52 + 1.76 * (i // 3)) / height, 0.257, 1.04 / height)
        )
        label = c.driver.removeprefix("code_values.values.")
        title = f"{c.case}  /  {label}"
        ax.set_title(title, loc="left", fontsize=8.2 if len(title) > 44 else 9.2, color=ink, pad=7)
        ax.set_facecolor("#f3f7fa")
        ax.spines[:].set_visible(False)
        ax.axvline(0, color="#c3d1d9", lw=0.9)
        ax.axhline(0, color="#9bafb9", lw=0.9)
        ax.set_xticks([-10, -4, 0, 4, 10], ["−10", "−4", "0", "+4", "+10"])
        ax.tick_params(colors="#496172", length=0, labelsize=8, pad=4)
        for y, style, color in [(c.changes, "o-", blue), (c.secondary, "--", orange)]:
            if y:
                ax.plot(x, [*y[:5], 0, *y[5:]], style, color=color, lw=1.7, ms=3.4)
        scale = max(c.peak, max(map(abs, c.secondary), default=0))
        peak = scale if scale > 1e-8 else 1
        ax.set_yticks([-peak, 0, peak], [f"−{peak:.3g}", "0", f"{peak:.3g}"])
        ax.set_ylim(-1.13 * peak, 1.13 * peak)
    fig.savefig(path, dpi=115, metadata={"Software": "digitalmodel"})
    fig.clear()


def summary_rows(name, curves, metric):
    for case in dict.fromkeys(c.case for c in curves):
        group = [c for c in curves if c.case == case]
        for c in leaders(group):
            yield (
                f"| [{name}]({name}.png) · [CSV]({name}.csv) | {case} | "
                f"{metric} | {c.baseline.value:.6g} | {c.shape} | "
                f"`{c.driver}` | {c.changes[0]:+.2f} | {c.changes[-1]:+.2f} |"
            )


def main():
    inputs = load_cases()
    rows = []
    count = 0
    for name, cases in inputs.items():
        fn, primary, secondary = CALCULATIONS[name]
        if fn is semisub_stability:
            # Independent flood equilibria are the only expensive part.
            with ProcessPoolExecutor(max_workers=4) as pool:
                curves = sweep(fn, cases, pool.map)
        else:
            curves = sweep(fn, cases)
        write_table(OUT / f"{name}.csv", curves, primary, secondary)
        write_plot(OUT / f"{name}.png", curves, primary, secondary)
        rows.extend(summary_rows(name, curves, primary))
        count += len(curves)
        print(f"{name}  {len(curves)} inputs", flush=True)
    report = f"""# Input sensitivity

**{len(inputs)} calculations, {count} input curves and {count * len(STEPS):,} perturbations.**
Each calculation links to its line plot. The first case for each calculation is the reference.
Each row identifies the input with the largest absolute percentage change in the
primary result over all ten steps. Ties share the lead. The response class describes
that input. Each CSV gives the class for every input, including those with no effect.
The state columns record available verdicts, governing checks and solver notes.

| Plot and data | Case | Primary result | Baseline | Response | Dominant input | At −10% | At +10% |
|---|---|---|---:|---|---|---:|---:|
{chr(10).join(rows)}

The last two columns are relative changes in the result (%), including for results
that are already percentages. A negative input multiplied by 1.10 becomes more negative.
Indices start at zero. Each plot joins the sampled points through the baseline.
The lines between samples do not locate thresholds. Compare magnitudes using the
axis labels or the tables. Each panel has its own vertical scale.

## Reproduction and scope

Run `python scripts/sensitivity/sweep.py` from the repository root with Python 3.12
and the digitalmodel test environment. The script reads the [map](../sensitivity-map.yaml)
and [fixed inputs](inputs.yaml). It changes one numeric value at a time, including
each bin, coordinate, observation and signed flow. Dates, labels, methods, editions
and other categories stay fixed within each case. These are synthetic examples.
Field provenance, applicable design ranges and joint uncertainty are not established.

For input change x and result change y, both in percent, the script uses
`y = 100 × (result − baseline) / baseline`. A linear trace follows `y = a x`
(including zero slope). A hyperbolic trace follows `y = x / (c + d x)`
with no pole in the interval. Changes below 1e-10 percentage points are reported as zero.
Endpoint fits must reproduce every sample to
`1e-8 + 1e-6 × max(abs(y))` percentage points. Other curves, including steps,
are nonlinear. These classifications apply only to the sampled interval.

## Reading the cases

- Pipeline weight compares supplied and required submerged weight. The initial penetration
  basis is assumed for this example.
- Anode counts include rounding and the governing mass or current check. The flush case
  derives half-width in place of an independent radius. The synthetic capacity and voltage
  supplement the phase inputs. Each shared field varies once.
- The S–N life factor is allowable damage divided by design-life damage. The library case
  uses the weld quick check. The separate synthetic curve passes corrected bins through
  the library curve and Miner damage functions. Varying one coefficient can break continuity
  at the knee. The synthetic coefficients carry no standard or project qualification.
- Heave uses the largest damped response sampled from 5 to 30 s in 0.5 s steps.
  Stability uses the flooded equilibrium and also reports intact GM. Tank boxes use
  usable fraction and flooded spaces use permeability. The table records trim, ballast
  and centreline assumptions from the solver.
- Mudmat capacity includes the sliding result separately. The two soil conditions use
  different strength inputs. J-tube bending utilisation accompanies top tension. The
  arc entry and preceding straight share one tangent so the path stays continuous.
- Scatter bins use the interpolated height limit. Weather windows require consecutive
  samples. Target workability affects the verdict. The casing screen checks shoe margin
  independently of influx volume and reports the minimum-volume verdict.
- Recovery includes calendar-month production, then the refitted Arps forecast at
  monthly intervals using 365.25 days per year. The first rate below the limit is excluded.
  The horizon counts forecast months only.
- Annual cash flows are dimensionless. Period zero is undiscounted. The calculation uses
  digitalmodel's `field_development.economics._numpy_financial_metrics` for periodic NPV.
  For comparison with the mapped `worldenergydata.fdas.core.financial.calculate_npv`,
  use the annual period and divide the discount rate in percent by 100.
"""
    (OUT / "README.md").write_text(report, encoding="utf-8")


if __name__ == "__main__":
    main()
