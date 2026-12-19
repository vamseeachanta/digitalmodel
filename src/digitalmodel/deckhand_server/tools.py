"""The five pilot tools.

Each tool maps its validated inputs onto existing digitalmodel functions and
states the basis of the answer. Adapter arithmetic includes unit conversion,
flush-anode exposed area, mass-versus-geometry validation and monthly EUR
integration. Calculation assumptions and unsupported inputs are reported.
"""

from __future__ import annotations

import calendar
import math
from collections.abc import Callable
from dataclasses import dataclass
from datetime import datetime
from typing import Any

from digitalmodel.cathodic_protection._kernels import resistance_proximity_factor
from digitalmodel.cathodic_protection.anode_sizing import (
    AnodeSizingInput,
    AnodeType,
    anode_shape,
    design_cp_system,
)
from digitalmodel.cathodic_protection.b401_tables import (
    AnodeEnvironment,
    AnodeMaterial,
    anode_capacity,
    anode_resistance_citation,
    citation_label,
    design_driving_voltage,
    utilisation_factor,
)
from digitalmodel.cathodic_protection.dnv_rp_b401 import (
    ANODE_DENSITY_ALZNI,
    equivalent_radius_from_mass,
)
from digitalmodel.deckhand_server import models
from digitalmodel.deckhand_server.bsee import load_table
from digitalmodel.deckhand_server.envelope import Outcome
from digitalmodel.fatigue.c203_editions import (
    DNV_RP_C203_VERIFIED_EDITION,
    c203_label,
    c203_sn_table,
)
from digitalmodel.fatigue.c203_sn_tables import (
    BILINEAR,
    FREE_CORROSION,
    M_FREE_CORROSION,
    N_KNEE_AIR,
    N_KNEE_SEAWATER_CP,
)
from digitalmodel.fatigue.sn_curves import get_sn_curve
from digitalmodel.fatigue.weld_fatigue_quickcheck import (
    StressBin,
    weld_fatigue_quickcheck,
)
from digitalmodel.marine_ops.reservoir.modeling import (
    ProductionData,
    ProductionForecast,
)

# assess_weather_window imports this inside the function; loading it here keeps
# file access out of tool calls.
from digitalmodel.orcaflex import weather_window as _persistence  # noqa: F401
from digitalmodel.production_engineering.marginal_well_economics import monthly_rate
from digitalmodel.weather_window.workflow import assess_weather_window

SITE = "https://www.aceengineer.com"

#: Bins with fewer allowable cycles are refused as low-cycle fatigue.
MIN_ALLOWABLE_CYCLES = 1e4
#: Below this, DNV-RP-C203 caps the curves; the fatigue package has no cap.
LOW_CYCLE_CAP_CYCLES = 1e5

#: Month length and year length of ``marginal_well_economics``.
DAYS_PER_YEAR = 365.25
DAYS_PER_MONTH = DAYS_PER_YEAR / 12.0


class RefusedInput(ValueError):
    """The inputs are well formed but outside what the method covers.

    The message goes back to the caller and must not repeat input values.
    """


@dataclass(frozen=True)
class ToolSpec:
    """One tool: its contract, its calculation and its links."""

    name: str
    title: str
    description: str
    input_model: type[models.StrictInput]
    compute: Callable[[Any], Outcome]
    functions: tuple[str, ...]
    links: dict[str, str | None]
    open_world: bool = False


# --- 1. S-N fatigue life -----------------------------------------------------


def _sn_curve(detail_class: str, environment: str) -> dict[str, float | None]:
    if environment == "free_corrosion":
        free = FREE_CORROSION[detail_class]
        return {
            "m1": M_FREE_CORROSION,
            "log10_a1": free.log_a,
            "m2": None,
            "log10_a2": None,
            "slope_change_cycles": None,
        }
    curve = BILINEAR[detail_class]
    in_air = environment == "air"
    return {
        "m1": curve.m1,
        "log10_a1": curve.log_a1_air if in_air else curve.log_a1_cp,
        "m2": curve.m2,
        "log10_a2": curve.log_a2,
        "slope_change_cycles": N_KNEE_AIR if in_air else N_KNEE_SEAWATER_CP,
    }


def sn_fatigue_life(data: models.FatigueInput) -> Outcome:
    """Miner damage and life of a welded detail from the C203 S-N curve."""
    check = weld_fatigue_quickcheck(
        [StressBin(b.stress_range_mpa, b.cycles) for b in data.stress_histogram],
        data.detail_class,
        environment=data.environment,
        thickness_mm=data.thickness_mm,
        design_life_years=data.design_life_years,
        block_years=data.histogram_period_years,
        allowable_damage=data.allowable_damage,
    )
    active = check.bins.loc[check.bins["cycles"] > 0]
    allowable = active["allowable_cycles"]
    if allowable.min() < MIN_ALLOWABLE_CYCLES:
        raise RefusedInput(
            "a stress range gives fewer than 1e4 allowable cycles; low-cycle "
            "fatigue is outside this S-N screen"
        )
    if data.environment != "free_corrosion" and data.detail_class != "B1":
        # B1 has k = 0, so its limit uses the nominal stress at every thickness.
        b1 = get_sn_curve("B1", data.environment)
        b1_cycles = b1.cycles(active["nominal_stress_range"].to_numpy())
        # Class C in air crosses B1 at about 1.04e5 cycles, above the 1e5 cap.
        if (b1_cycles < allowable).any():
            raise RefusedInput("the B1 low-cycle cap governs a populated stress bin")
    warnings = []
    if allowable.min() < LOW_CYCLE_CAP_CYCLES:
        warnings.append(
            "A populated bin gives fewer than 1e5 allowable cycles. "
            "The B1 low-cycle cap does not reduce its allowable life."
        )
    edition = DNV_RP_C203_VERIFIED_EDITION
    return Outcome(
        result={
            "pass_fail": check.pass_fail,
            "miner_damage_over_design_life": check.total_damage,
            "allowable_damage": check.allowable_damage,
            "fatigue_life_years": check.life_factor * data.design_life_years,
            "fatigue_life_basis": "time for Miner damage to reach allowable_damage",
            "sn_curve": {
                **_sn_curve(data.detail_class, data.environment),
                "thickness_exponent_k": check.thickness_exponent,
                "reference_thickness_mm": check.t_ref_mm,
            },
            "bins": [
                {
                    "stress_range_mpa": float(row.nominal_stress_range),
                    "thickness_corrected_stress_range_mpa": float(
                        row.applied_stress_range
                    ),
                    "cycles": float(row.cycles),
                    "allowable_cycles": float(row.allowable_cycles),
                    "damage_per_histogram_period": float(row.damage),
                }
                for row in check.bins.itertuples()
            ],
        },
        method=(
            "log10 N = log10 a - m log10 S with the thickness correction S (t/t_ref)^k "
            "for t above t_ref; Palmgren-Miner sum, scaled linearly from the histogram "
            "period to the design life."
        ),
        references=[
            f"{c203_label(edition)} {c203_sn_table(data.environment, edition)} (S-N curve)",
            f"{c203_label(edition)} Eq. (2.4.3) (thickness effect)",
        ],
        assumptions=[
            "The stress ranges are already those the detail class calls for (nominal "
            "or hot-spot); no stress concentration factor is applied.",
            "The histogram repeats unchanged over the design life.",
            "allowable_damage already includes the design fatigue factor.",
        ],
        validity_range=[
            "Welded steel details other than tubular joints; the T curve and the 32 mm "
            "reference thickness are not covered.",
            "Thickness 3 to 200 mm; stress range up to 1000 MPa; at least 1e4 "
            "allowable cycles per populated bin. Bins governed by the B1 low-cycle "
            "cap are outside this screen.",
        ],
        warnings=warnings,
    )


# --- 2. Weather window -------------------------------------------------------


def weather_window(data: models.WeatherWindowInput) -> Outcome:
    """Persistence of calm windows and workability for one Hs limit."""
    screen = assess_weather_window(
        hs_timeseries=data.hs_series_m,
        hs_limit=data.hs_limit_m,
        required_duration_hours=data.required_duration_hours,
        time_step_hours=data.time_step_hours,
        required_workability_pct=data.required_workability_pct,
    )
    return Outcome(
        result={
            "pass_fail": screen["screening_status"].upper(),
            "operation_fits_a_window": screen["operation_fits_window"],
            "workability_pct": screen["workability_pct"],
            "calm_hours_pct": screen["calm_hours_pct"],
            "record_hours": screen["record_hours"],
            "number_of_windows": screen["num_windows"],
            "number_of_windows_long_enough": screen["num_viable_windows"],
            "longest_window_hours": screen["longest_window_hours"],
            "mean_window_hours": screen["mean_window_hours"],
            "p10_window_hours": screen["p10_window_hours"],
            "p90_window_hours": screen["p90_window_hours"],
        },
        method=(
            "Persistence count: a window is an unbroken run of points with Hs at or "
            "below the limit. workability_pct counts only hours in windows at least as "
            "long as the operation; calm_hours_pct counts every hour at or below the "
            "limit. PASS needs one window at least as long as the operation and, when "
            "given, the workability target, judged on workability_pct."
        ),
        references=[
            "DNV-OS-H101 / DNV-ST-N001, Marine operations (weather windows)",
        ],
        assumptions=[
            "Each point holds for one time step.",
            "Windows cut off by the start or end of the series count at the length "
            "seen.",
            "No forecast-uncertainty (alpha) factor and no contingency time are added; "
            "include them in hs_limit_m and required_duration_hours.",
            "Wind, current, swell period and daylight are not considered.",
        ],
        validity_range=[
            f"At most {models.MAX_HS_POINTS} points at a constant step of 0.5 to 24 h; "
            "longer series are refused.",
            "The result describes the series given. A few weeks of data do not "
            "establish seasonal or long-term workability.",
        ],
    )


# --- 3. Cathodic protection anode design -------------------------------------


def cathodic_protection_anode_design(data: models.AnodeDesignInput) -> Outcome:
    """Current demand, anode mass and anode count to DNV-RP-B401."""
    edition = data.b401_edition
    exposed_area = None
    if data.anode_type == "stand_off":
        clearance = data.stand_off_clearance_m
        if clearance is None or resistance_proximity_factor(clearance) != 1.0:
            raise RefusedInput(
                "stand_off_clearance_m requires a proximity correction that is not "
                "implemented by this screening tool"
            )
        radius = data.anode_equivalent_radius_m
        alloy_radius = equivalent_radius_from_mass(
            data.anode_net_mass_kg, data.anode_length_m, edition=edition
        )
        fits = alloy_radius <= radius * 1.001
    else:
        radius = data.anode_width_m / 2.0
        back_area = data.anode_length_m * data.anode_width_m
        volume = back_area * data.anode_thickness_m
        exposed_area = back_area + 2 * data.anode_thickness_m * (data.anode_length_m + data.anode_width_m)
        fits = data.anode_net_mass_kg <= volume * ANODE_DENSITY_ALZNI * 1.001
    if not fits:
        raise RefusedInput(
            "anode_net_mass_kg is more aluminium alloy than the anode dimensions hold"
        )
    capacity = anode_capacity(
        AnodeMaterial.ALUMINIUM, AnodeEnvironment.SEAWATER, edition
    )
    voltage = design_driving_voltage(AnodeMaterial.ALUMINIUM, edition)
    kind = AnodeType(data.anode_type)
    shape = anode_shape(kind, data.anode_length_m, radius, data.anode_width_m, data.anode_thickness_m)
    table_factor = utilisation_factor(shape, edition)
    factor = table_factor.value
    warnings = []
    if data.anode_utilisation_basis is not None:
        # The factor affects mass and depleted geometry, so every override needs a basis.
        factor = data.anode_utilisation_factor
    elif (
        data.anode_utilisation_factor is not None
        and data.anode_utilisation_factor != table_factor.value
    ):
        warnings.append(f"The shape-specific utilisation factor {factor:g} applies because no override basis was supplied.")
    design = design_cp_system(
        AnodeSizingInput(
            surface_area_m2=data.surface_area_m2,
            coating_breakdown_factor=data.mean_coating_breakdown_factor,
            initial_breakdown_factor=data.initial_coating_breakdown_factor,
            final_breakdown_factor=data.final_coating_breakdown_factor,
            current_density_mA_m2=data.mean_current_density_ma_m2,
            initial_current_density_mA_m2=data.initial_current_density_ma_m2,
            final_current_density_mA_m2=data.final_current_density_ma_m2,
            design_life_years=data.design_life_years,
            anode_type=kind,
            anode_exposed_area_m2=exposed_area,
            anode_length_m=data.anode_length_m,
            anode_radius_m=radius,
            anode_width_m=data.anode_width_m,
            anode_thickness_m=data.anode_thickness_m,
            anode_net_mass_kg=data.anode_net_mass_kg,
            resistivity_ohm_m=data.seawater_resistivity_ohm_m,
            anode_capacity_Ah_kg=capacity.value,
            utilization_factor=factor,
            driving_voltage_V=voltage.value,
        ),
        edition=edition,
    )
    assumptions = [
        "Aluminium-based anodes in seawater at ambient temperature.",
        f"Depleted resistance: {design.final_geometry_basis}. Anode insert volume is neglected.",
        "Current densities and coating breakdown factors are taken as given; the tool "
        "does not check them against the tables of the edition.",
        "All anodes are electrically continuous with the whole area, and no current "
        "drains to other steel.",
        "Anode spacing and shielding between anodes are not considered.",
    ]
    if design.final_geometry_warning:
        warnings.append(design.final_geometry_warning)
    if data.component == "flange":
        assumptions += [
            "Flange: the area given includes both flanges and the exposed bolting. No "
            "flange geometry is calculated.",
            "Flange: the joint is electrically continuous. An isolating flange or "
            "coated bolting without a bonding strap breaks the path, and each side "
            "then needs its own anodes.",
            "Flange: this is corrosion protection only. The pressure, bolt load and "
            "seal capacity of the flange are not checked, nor is hydrogen "
            "embrittlement of high-strength bolting under cathodic protection.",
        ]
    return Outcome(
        result={
            "number_of_anodes": design.number_of_anodes,
            "governing_case": design.governing_case,
            "number_of_anodes_by_case": {
                "mass": design.number_of_anodes_mass,
                "initial_current": design.number_of_anodes_initial,
                "final_current": design.number_of_anodes_final,
            },
            "required_total_net_anode_mass_kg": design.total_anode_mass_kg,
            "installed_net_anode_mass_kg": (
                design.number_of_anodes * data.anode_net_mass_kg
            ),
            "current_demand_a": {
                "initial": design.initial_current_demand_A,
                "mean": design.current_demand_A,
                "final": design.final_current_demand_A,
            },
            "one_anode": {
                "initial_resistance_ohm": design.anode_resistance_ohm,
                "initial_current_output_a": design.anode_current_output_A,
                "final_resistance_ohm": design.final_anode_resistance_ohm,
                "final_current_output_a": design.final_anode_current_output_A,
            },
            "anode_capacity_ah_per_kg": capacity.value,
            "anode_utilisation_factor": factor,
            "design_driving_voltage_v": voltage.value,
            "standard": design.standard,
        },
        method=(
            "Current demand I = A i f for the initial, mean and final phases; net mass "
            "from the mean demand, design life, capacity and utilisation; anode "
            "resistance and current output when new and when depleted. The count is "
            "the largest of the mass, initial and final cases."
        ),
        references=[
            f"{design.standard}, design procedure (Sec. 7 in the 2005 and 2010 "
            "editions)",
            f"{citation_label(capacity.citation)} (anode capacity)",
            f"{citation_label(voltage.citation)} (design driving voltage)",
            citation_label(anode_resistance_citation(edition)),
            citation_label(table_factor.citation),
            *([data.anode_utilisation_basis] if data.anode_utilisation_basis else []),
        ],
        assumptions=assumptions,
        warnings=warnings,
        validity_range=[
            "Stand-off clearances requiring a proximity correction are refused.",
            "Depleted geometry follows DNV-RP-B401 (October 2010, amended April 2011) "
            "Sec. 7.9.3 to 7.9.6 for every edition; the clause numbers of the 2017 and "
            "2021 editions were not checked.",
            "Galvanic anodes, stand-off or flush-mounted. Bracelet anodes, pipelines "
            "to DNV-RP-F103, buried steel and impressed current are not covered.",
            "Seawater resistivity 0.1 to 1.0 ohm m; utilisation factor 0.5 to 0.9 "
            "(Deckhand input limits).",
        ],
    )


# --- 4. Decline and EUR ------------------------------------------------------


def _months_from(first_month: str, count: int) -> list[tuple[int, int]]:
    year, month = (int(part) for part in first_month.split("-"))
    start = year * 12 + month - 1
    return [((start + i) // 12, (start + i) % 12 + 1) for i in range(count)]


def decline_and_eur(data: models.DeclineInput) -> Outcome:
    """Arps fit of monthly rates, forecast to the economic limit, and EUR."""
    rates = data.monthly_oil_rate_bopd
    months = _months_from(data.first_month, len(rates))
    forecaster = ProductionForecast()
    forecaster.add_production_data(
        [
            ProductionData(
                well_id="input", date=datetime(year, month, 1), oil_rate=rate
            )
            for (year, month), rate in zip(months, rates)
        ]
    )
    try:
        fit = forecaster.arps_decline_analysis(data.model)
    except ValueError as error:
        # The library refuses a rising or non-positive fit instead of returning
        # a negative decline rate; report it as the same refusal.
        if "nonincreasing" in str(error):
            raise RefusedInput(
                "the fitted rate does not decline, so it never reaches an economic limit"
            ) from None
        raise RefusedInput("the model does not fit these rates") from None
    qi = float(fit["initial_rate"])
    di_per_day = float(fit["decline_rate"])
    b = float(fit["hyperbolic_exponent"])
    if not (math.isfinite(qi) and math.isfinite(di_per_day) and qi > 0):
        raise RefusedInput("the model does not fit these rates")
    if di_per_day <= 0:
        raise RefusedInput(
            "the fitted rate does not decline, so it never reaches an economic limit"
        )

    produced = sum(
        rate * calendar.monthrange(year, month)[1]
        for (year, month), rate in zip(months, rates)
    )
    remaining = 0.0
    monthly: list[dict[str, float]] = []
    limit_reached = False
    for step in range(1, data.max_forecast_months + 1):
        # Month 0 of the fit is the first month of the history.
        rate = monthly_rate(qi, di_per_day * DAYS_PER_YEAR, b, len(rates) - 1 + step)
        if rate < data.economic_limit_bopd:
            limit_reached = True
            break
        remaining += rate * DAYS_PER_MONTH
        monthly.append(
            {
                "forecast_month": step,
                "oil_rate_bopd": rate,
                "cumulative_forecast_oil_bbl": remaining,
            }
        )
    # Every twelfth month and the last one keep the answer short.
    forecast = [row for row in monthly if row["forecast_month"] % 12 == 0]
    if monthly and monthly[-1] not in forecast:
        forecast.append(monthly[-1])

    warnings = []
    if not limit_reached:
        warnings.append(
            "The forecast ends at max_forecast_months, above the economic limit. The "
            "EUR stops there and is not the recovery at the economic limit."
        )
    if any(rate == 0 for rate in rates):
        warnings.append("Months with a zero rate were left out of the fit.")
    r_squared = float(fit["r_squared"]) if data.model == "exponential" else None
    return Outcome(
        result={
            "model": data.model,
            "initial_rate_qi_bopd": qi,
            "nominal_decline_di_per_year": di_per_day * DAYS_PER_YEAR,
            "b_exponent": b,
            "r_squared": r_squared,
            "r_squared_basis": (
                "on the logarithm of the rates"
                if r_squared is not None
                else "not available: the library computes no r-squared for this model"
            ),
            "eur_bbl": produced + remaining,
            "produced_in_history_bbl": produced,
            "remaining_bbl": remaining,
            "economic_limit_reached": limit_reached,
            "months_to_economic_limit": len(monthly) if limit_reached else None,
            "forecast": forecast,
        },
        method=(
            "Straight-line fit of ln q (exponential) or 1/q (harmonic) against time; "
            "month-by-month Arps rates from the fit, summed until the rate falls below "
            "the economic limit. EUR is the history given plus that sum."
        ),
        references=[
            "Arps, J.J., Analysis of Decline Curves, Trans. AIME 160, 1945",
        ],
        assumptions=[
            "Each monthly rate is placed on the first day of its month; qi is the "
            "fitted rate on the first day of first_month.",
            "A forecast month is 365.25/12 days long.",
            "EUR counts only the months given. Production before first_month is not "
            "included.",
            "Operating conditions stay as they were over the history, in boundary-"
            "dominated flow.",
        ],
        validity_range=[
            "Oil rates of one well or one unchanged group of wells, 6 to 480 months.",
            "Exponential (b = 0) and harmonic (b = 1) only. A hyperbolic fit is "
            "refused because the library does not fit its parameters.",
            "Not a reserves estimate.",
        ],
        warnings=warnings,
    )


# --- 5. BSEE production lookup -----------------------------------------------


def bsee_production_lookup(data: models.BseeLookupInput) -> Outcome:
    """Annual oil, gas and water of a Gulf field or lease from BSEE's files."""
    table = load_table()
    first, last = min(table.sources), max(table.sources)
    if data.first_year < first or data.last_year > last:
        raise RefusedInput(f"the data on file covers {first} to {last}")
    years = range(data.first_year, data.last_year + 1)
    missing = [str(year) for year in years if year not in table.sources]
    if missing:
        raise RefusedInput(f"missing archive coverage for {', '.join(missing)}")
    totals = table.annual_totals(data.lookup_by, data.code)
    if totals is None:
        raise RefusedInput(
            f"no production is on file for this {data.lookup_by} code from {first} to "
            f"{last}; check the code and lookup_by"
        )
    rows = []
    for year in years:
        oil, gas, water = totals.get(year, (0, 0, 0))
        rows.append(
            {
                "year": year,
                "oil_bbl": oil,
                "gas_mcf": gas,
                "water_bbl": water,
                "months_covered": table.sources[year]["months_covered"],
            }
        )
    partial = [row["year"] for row in rows if row["months_covered"] < 12]
    return Outcome(
        result={
            "lookup_by": data.lookup_by,
            "code": data.code,
            "annual_production": rows,
            "total": {
                key: sum(row[key] for row in rows)
                for key in ("oil_bbl", "gas_mcf", "water_bbl")
            },
            "source": {
                "publisher": table.publisher,
                "licence": table.licence,
                "files": [
                    {
                        "year": year,
                        **{
                            key: table.sources[year][key]
                            for key in ("source_url", "retrieved_utc", "sha256")
                        },
                    }
                    for year in years
                ],
            },
        },
        method=(
            "Sum of the monthly volumes in BSEE's OGOR-A files by field or lease and "
            "production year."
        ),
        references=[
            "BSEE Data Center, OGOR-A production data, https://www.data.bsee.gov/",
        ],
        assumptions=[
            "Volumes are as operators reported them to BSEE; later corrections appear "
            "only after the data on file is refreshed.",
            "A year with zero volumes means that no production was reported for the "
            "code in that year.",
            "A lease total covers only that lease; a field can span several leases.",
        ],
        validity_range=[
            f"US federal offshore production, {first} to {last}, as retrieved on the "
            "dates listed under source.",
        ],
        warnings=[
            f"{year} is a part year: {table.sources[year]['months_covered']} months "
            "are on file."
            for year in partial
        ],
    )


TOOLS: tuple[ToolSpec, ...] = (
    ToolSpec(
        name="sn_fatigue_life",
        title="S-N fatigue life (DNV-RP-C203)",
        description=(
            "Screen the fatigue life of a welded steel detail: DNV-RP-C203 S-N curve, "
            "thickness effect and Miner damage from a stress-range histogram. Returns "
            "damage, life, PASS or FAIL and the curve parameters. Not for tubular "
            "joints or low-cycle fatigue. Show the notice in the result word for word."
        ),
        input_model=models.FatigueInput,
        compute=sn_fatigue_life,
        functions=(
            "digitalmodel.fatigue.weld_fatigue_quickcheck.weld_fatigue_quickcheck",
        ),
        links={
            "calculator": f"{SITE}/calculators/fatigue-life-calculator.html",
            "standards_page": f"{SITE}/standards/dnv-rp-c203-fatigue.html",
            "article": None,
        },
    ),
    ToolSpec(
        name="weather_window",
        title="Weather window for a marine operation",
        description=(
            "Count the calm windows in a short wave-height series and check whether a "
            "marine operation fits one. Takes at most 300 Hs points at a constant time "
            "step. Returns window statistics, workability and PASS or FAIL. Do not "
            "shorten, resample or fill in a longer series to make it fit. Show the "
            "notice in the result word for word."
        ),
        input_model=models.WeatherWindowInput,
        compute=weather_window,
        functions=(
            "digitalmodel.weather_window.workflow.assess_weather_window",
            "digitalmodel.orcaflex.weather_window.analyse_persistence",
        ),
        links={"calculator": None, "standards_page": None, "article": None},
    ),
    ToolSpec(
        name="cathodic_protection_anode_design",
        title="Cathodic protection anode design (DNV-RP-B401)",
        description=(
            "Size aluminium galvanic anodes for submerged steel, including flanged "
            "joints: current demand, net anode mass and number of anodes to "
            "DNV-RP-B401. For a flange, give the exposed area of both flanges and "
            "their bolting. This is not a flange strength or leak check. Show the "
            "notice in the result word for word."
        ),
        input_model=models.AnodeDesignInput,
        compute=cathodic_protection_anode_design,
        functions=(
            "digitalmodel.cathodic_protection.anode_sizing.design_cp_system",
            "digitalmodel.cathodic_protection.b401_tables.anode_capacity",
            "digitalmodel.cathodic_protection.b401_tables.design_driving_voltage",
            "digitalmodel.cathodic_protection.dnv_rp_b401.equivalent_radius_from_mass",
        ),
        links={
            "calculator": None,
            "standards_page": f"{SITE}/standards/dnv-rp-b401-cathodic-protection.html",
            "article": None,
        },
    ),
    ToolSpec(
        name="decline_and_eur",
        title="Decline fit and EUR (Arps)",
        description=(
            "Fit an exponential or harmonic Arps decline to monthly oil rates, "
            "forecast to an economic limit and give the estimated ultimate recovery. "
            "Hyperbolic decline is not offered, because the library does not fit its "
            "parameters. Not a reserves estimate. Show the notice in the result word "
            "for word."
        ),
        input_model=models.DeclineInput,
        compute=decline_and_eur,
        functions=(
            "digitalmodel.marine_ops.reservoir.modeling.ProductionForecast."
            "arps_decline_analysis",
            "digitalmodel.production_engineering.marginal_well_economics.monthly_rate",
        ),
        links={
            "calculator": f"{SITE}/calculators/decline-curve.html",
            "standards_page": f"{SITE}/standards/arps-decline-curve.html",
            "article": None,
        },
    ),
    ToolSpec(
        name="bsee_production_lookup",
        title="BSEE production lookup",
        description=(
            "Look up annual oil, gas and water production of a US Gulf field or lease "
            "in BSEE's public OGOR-A data, by BOEM field code or lease number and "
            "year. Returns the totals with source file and retrieval date. Show the "
            "notice in the result word for word."
        ),
        input_model=models.BseeLookupInput,
        compute=bsee_production_lookup,
        functions=("digitalmodel.deckhand_server.bsee.load_table",),
        links={
            "calculator": None,
            "standards_page": f"{SITE}/standards/bsee-gom-production-data.html",
            "article": None,
        },
        open_world=True,
    ),
)
