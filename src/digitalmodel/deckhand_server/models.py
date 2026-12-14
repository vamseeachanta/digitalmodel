"""Typed inputs: units in the field names, bounds on each value, listed codes.

A value outside its bounds is refused, never clipped or extrapolated. Messages
written here name the rule and the limit, not the value that broke it.
"""

from __future__ import annotations

from typing import Annotated, Literal, get_args

from pydantic import BaseModel, ConfigDict, Field, model_validator

from digitalmodel.cathodic_protection._edition import Edition, standard_for_edition
from digitalmodel.cathodic_protection._kernels import PROXIMITY_FACTOR_MIN_DISTANCE_M
from digitalmodel.cathodic_protection.b401_tables import anode_resistance_citation

#: Longest Hs series accepted: 12.5 days hourly, or about 37 days at 3 hours.
MAX_HS_POINTS = 300

_ANODE_RESISTANCE_REFERENCES = "; ".join(
    f"{standard_for_edition(edition)}, {anode_resistance_citation(edition).section}"
    for edition in get_args(Edition)
)


class StrictInput(BaseModel):
    """No unknown fields, no text or booleans for numbers, no NaN or infinity."""

    model_config = ConfigDict(extra="forbid", strict=True, allow_inf_nan=False)


# --- 1. S-N fatigue life -----------------------------------------------------


class StressBinInput(StrictInput):
    """One bin of the stress-range histogram."""

    stress_range_mpa: float = Field(gt=0, le=1000, description="Stress range [MPa]")
    cycles: float = Field(ge=0, le=1e10, description="Cycles in the histogram period")


class FatigueInput(StrictInput):
    """Inputs of ``sn_fatigue_life``."""

    detail_class: Literal[
        "B1", "B2", "C", "C1", "C2", "D", "E", "F", "F1", "F3", "G", "W1", "W2", "W3"
    ] = Field(description="DNV-RP-C203 detail class (non-tubular welded details)")
    environment: Literal["air", "seawater_cp", "free_corrosion"] = Field(
        description="In air, seawater with cathodic protection, or free corrosion"
    )
    thickness_mm: float = Field(
        ge=3, le=200, description="Plate thickness at the weld [mm]"
    )
    stress_histogram: list[StressBinInput] = Field(
        min_length=1,
        max_length=200,
        description="Stress ranges at the detail and their cycle counts",
    )
    histogram_period_years: float = Field(
        gt=0, le=100, description="Time the histogram covers [years]"
    )
    design_life_years: float = Field(gt=0, le=100, description="Design life [years]")
    allowable_damage: float = Field(
        gt=0,
        le=1,
        description="Miner damage limit: 1 divided by the design fatigue factor",
    )

    @model_validator(mode="after")
    def _some_cycles(self) -> FatigueInput:
        if not any(entry.cycles > 0 for entry in self.stress_histogram):
            raise ValueError("at least one bin must have more than zero cycles")
        return self


# --- 2. Weather window -------------------------------------------------------


class WeatherWindowInput(StrictInput):
    """Inputs of ``weather_window``."""

    hs_series_m: list[Annotated[float, Field(ge=0, le=30)]] = Field(
        min_length=2,
        max_length=MAX_HS_POINTS,
        description=(
            "Significant wave height at a constant time step [m], at most "
            f"{MAX_HS_POINTS} points"
        ),
    )
    time_step_hours: float = Field(
        ge=0.5, le=24, multiple_of=0.5, description="Time step of the series [h]"
    )
    hs_limit_m: float = Field(
        gt=0,
        le=15,
        description="Operational Hs limit, after any forecast-uncertainty factor [m]",
    )
    required_duration_hours: float = Field(
        gt=0, le=2000, description="Continuous time the operation needs [h]"
    )
    required_workability_pct: float | None = Field(
        default=None, ge=0, le=100, description="Optional workability target [%]"
    )

    @model_validator(mode="after")
    def _record_covers_operation(self) -> WeatherWindowInput:
        if len(self.hs_series_m) * self.time_step_hours < self.required_duration_hours:
            raise ValueError(
                "the series is shorter than required_duration_hours, so it cannot "
                "show whether a window exists"
            )
        return self


# --- 3. Cathodic protection anode design -------------------------------------


class AnodeDesignInput(StrictInput):
    """Inputs of ``cathodic_protection_anode_design``."""

    component: Literal["flange", "pipework", "structure", "other"] = Field(
        description="What the area belongs to; a flange adds flange-specific notes"
    )
    b401_edition: Literal["2005", "2010", "2017", "2021"] = Field(
        description="DNV-RP-B401 edition"
    )
    surface_area_m2: float = Field(
        ge=0.1,
        le=1e6,
        description=(
            "Seawater-exposed steel area to protect [m2]. For a flanged joint: both "
            "flanges with their bolting"
        ),
    )
    initial_current_density_ma_m2: float = Field(
        ge=1, le=1000, description="Design initial current density, bare steel [mA/m2]"
    )
    mean_current_density_ma_m2: float = Field(
        ge=1, le=1000, description="Design mean current density, bare steel [mA/m2]"
    )
    final_current_density_ma_m2: float = Field(
        ge=1, le=1000, description="Design final current density, bare steel [mA/m2]"
    )
    initial_coating_breakdown_factor: float = Field(
        ge=0, le=1, description="Initial coating breakdown factor; 1 is bare steel"
    )
    mean_coating_breakdown_factor: float = Field(
        gt=0, le=1, description="Mean coating breakdown factor; 1 is bare steel"
    )
    final_coating_breakdown_factor: float = Field(
        gt=0, le=1, description="Final coating breakdown factor; 1 is bare steel"
    )
    design_life_years: float = Field(ge=1, le=100, description="Design life [years]")
    seawater_resistivity_ohm_m: float = Field(
        ge=0.1, le=1.0, description="Seawater resistivity [ohm m]"
    )
    anode_type: Literal["stand_off", "flush_mount"] = Field(
        description="Aluminium anode mounting"
    )
    anode_net_mass_kg: float = Field(
        ge=0.5, le=2000, description="Net alloy mass of one anode [kg]"
    )
    anode_length_m: float = Field(ge=0.05, le=5, description="Anode length [m]")
    anode_utilisation_factor: float | None = Field(
        default=None, ge=0.5, le=0.9,
        description=(
            "Anode utilisation override; ignored without anode_utilisation_basis. "
            "The factor affects both required mass and depleted anode geometry."
        ),
    )
    anode_utilisation_basis: str | None = Field(
        default=None, min_length=1, max_length=256, pattern=r"\S",
        description="Reference to qualification of the design-specific utilisation factor",
    )
    stand_off_clearance_m: float | None = Field(
        default=None, ge=PROXIMITY_FACTOR_MIN_DISTANCE_M, le=1e6,
        description=(
            "Required for stand-off anodes: clearance from the protected steel [m]. "
            "Values inside the proximity band are refused because the proximity "
            "correction is not implemented; the free-distance limit applies "
            "(Cathodic protection design, Anode resistance, stand-off anodes: "
            f"{_ANODE_RESISTANCE_REFERENCES})."
        ),
    )
    anode_equivalent_radius_m: float | None = Field(
        default=None, ge=0.01, le=0.5, description="Stand-off only: radius [m]"
    )
    anode_width_m: float | None = Field(
        default=None, ge=0.02, le=1, description="Flush-mounted only: width [m]"
    )
    anode_thickness_m: float | None = Field(
        default=None, ge=0.01, le=0.5, description="Flush-mounted only: thickness [m]"
    )

    @model_validator(mode="after")
    def _consistent(self) -> AnodeDesignInput:
        if not (
            self.initial_coating_breakdown_factor
            <= self.mean_coating_breakdown_factor
            <= self.final_coating_breakdown_factor
        ):
            raise ValueError(
                "coating breakdown factors must not fall from initial to mean to final"
            )
        radius = self.anode_equivalent_radius_m
        section = (self.anode_width_m, self.anode_thickness_m)
        if self.anode_type == "stand_off":
            if radius is None or section != (None, None):
                raise ValueError(
                    "a stand_off anode needs anode_equivalent_radius_m, without "
                    "anode_width_m or anode_thickness_m"
                )
            if self.stand_off_clearance_m is None:
                raise ValueError("a stand_off anode needs stand_off_clearance_m")
        elif self.stand_off_clearance_m is not None:
            raise ValueError("stand_off_clearance_m applies only to stand_off anodes")
        elif radius is not None or None in section:
            raise ValueError(
                "a flush_mount anode needs anode_width_m and anode_thickness_m, "
                "without anode_equivalent_radius_m"
            )
        if self.anode_utilisation_basis is not None and self.anode_utilisation_factor is None:
            raise ValueError("anode_utilisation_basis needs anode_utilisation_factor")
        return self


# --- 4. Decline and EUR ------------------------------------------------------


class DeclineInput(StrictInput):
    """Inputs of ``decline_and_eur``."""

    first_month: str = Field(
        pattern=r"^(19[5-9]\d|20\d\d)-(0[1-9]|1[0-2])$",
        description="First month of the history, YYYY-MM",
    )
    monthly_oil_rate_bopd: list[Annotated[float, Field(ge=0, le=1e6)]] = Field(
        min_length=6,
        max_length=480,
        description=(
            "Average oil rate of each consecutive calendar month [bbl/day]; 0 for a "
            "month shut in"
        ),
    )
    model: Literal["exponential", "harmonic"] = Field(
        description="Arps model. Hyperbolic is not offered: see the tool description"
    )
    economic_limit_bopd: float = Field(
        gt=0, le=1e5, description="Rate at which production stops [bbl/day]"
    )
    max_forecast_months: int = Field(
        ge=1, le=600, description="Longest forecast after the history [months]"
    )

    @model_validator(mode="after")
    def _enough_history(self) -> DeclineInput:
        positive = [rate for rate in self.monthly_oil_rate_bopd if rate > 0]
        if len(positive) < 6:
            raise ValueError("at least 6 months must have a rate above zero")
        if min(positive) == max(positive):
            raise ValueError("the rates are constant, so there is no decline to fit")
        return self


# --- 5. BSEE production lookup -----------------------------------------------


class BseeLookupInput(StrictInput):
    """Inputs of ``bsee_production_lookup``."""

    lookup_by: Literal["field", "lease"] = Field(description="Kind of code given")
    code: str = Field(
        pattern=r"^[A-Z0-9]{4,8}$",
        description="BOEM field code (e.g. GC478) or lease number (e.g. G35662)",
    )
    first_year: int = Field(ge=1947, le=2100, description="First production year")
    last_year: int = Field(ge=1947, le=2100, description="Last production year")

    @model_validator(mode="after")
    def _ordered(self) -> BseeLookupInput:
        if self.first_year > self.last_year:
            raise ValueError("first_year must not be after last_year")
        return self
