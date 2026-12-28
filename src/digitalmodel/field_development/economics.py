# ABOUTME: Economics facade wiring worldenergydata backends into digitalmodel.
# ABOUTME: Issue #1858 — NPV/IRR/MIRR evaluation, CAPEX/OPEX/ABEX adapter layer.
"""
digitalmodel.field_development.economics
========================================

Thin facade over worldenergydata economics backends:

- **CAPEX**: ``worldenergydata.cost.CostPredictor`` (71 sanctioned-project ML model)
  or ``digitalmodel.field_development.capex_estimator`` (GoM benchmark fallback).
- **OPEX**: ``digitalmodel.field_development.opex_estimator`` (GoM benchmark).
- **ABEX**: ``worldenergydata.decommissioning.DecommissioningCostEstimator``.
- **Financial metrics**: ``worldenergydata.economics.dcf`` (CashFlowSchedule → NPV/MIRR).

Production profiles and annual oil/gas prices override the screening decline
and flat oil price. Revenue interests apply before optional regime-specific
tax adjustments in evaluate_economics. The DCF schedule is pre-tax.

Usage
-----
>>> from digitalmodel.field_development.economics import (
...     EconomicsInput, FiscalRegime, evaluate_economics,
... )
>>> inp = EconomicsInput(
...     field_name="Whale",
...     water_depth_m=2100.0,
...     host_type="Spar",
...     production_capacity_bopd=100_000.0,
...     reservoir_size_mmbbl=400.0,
...     oil_price_usd_per_bbl=75.0,
...     discount_rate=0.10,
...     fiscal_regime=FiscalRegime.US,
...     field_life_years=30,
... )
>>> result = evaluate_economics(inp)
>>> print(f"NPV ${result.metrics.npv_usd_mm:,.0f} MM")

Example with synthetic well starts, a 365-day grid and annual prices:

>>> from dataclasses import replace
>>> from digitalmodel.field_development import (
...     AnnualPrices, WellSchedule, generate_production_profile,
... )
>>> wells = [WellSchedule(day, 90, 730, 5000, 0.001, b_factor=0.5)
...          for day in (0, 180)]
>>> profile = generate_production_profile(
...     wells, period_ends_days=range(365, 365 * (inp.field_life_years + 1), 365),
...     associated_gor_scf_per_bbl=500,
... )
>>> deck = (AnnualPrices(70, 3, net_revenue_interest=0.8),) * inp.field_life_years
>>> result = evaluate_economics(replace(inp, production_profile=profile, price_deck=deck))
"""

from __future__ import annotations

import logging
from copy import deepcopy
from dataclasses import dataclass, field
from enum import Enum
from importlib import import_module, resources
from importlib.util import module_from_spec
from math import isfinite, log1p
from numbers import Integral
from pkgutil import iter_modules
from typing import TYPE_CHECKING, Callable, Optional

import numpy as np

from .production_profile import ProductionPeriod, _validate_number

if TYPE_CHECKING:
    from worldenergydata.brazil_anp.analysis.field_economics import ParticipationSchedule
    from worldenergydata.economics.carbon import CarbonSensitivityResult
    from worldenergydata.economics.dcf import CashFlowSchedule

logger = logging.getLogger(__name__)


# ---------------------------------------------------------------------------
# Enums
# ---------------------------------------------------------------------------


class DeclineType(str, Enum):
    """Production decline curve type after plateau period.

    Controls how production tapers from plateau rate to end-of-life:
    - EXPONENTIAL: q(t) = q_i * exp(-D*t)
    - HYPERBOLIC:  q(t) = q_i / (1 + b*D*t)^(1/b)
    - HARMONIC:    q(t) = q_i / (1 + D*t)       (hyperbolic with b=1)
    - LINEAR:      straight-line decline to 20% of plateau (legacy default)
    """

    EXPONENTIAL = "exponential"
    HYPERBOLIC = "hyperbolic"
    HARMONIC = "harmonic"
    LINEAR = "linear"


class FiscalRegime(str, Enum):
    """Supported fiscal regimes.

    Maps to per-country modules in worldenergydata:
    - US:      ``worldenergydata.eia_us``
    - Norway:  ``worldenergydata.sodir`` (78% marginal)
    - UK:      ``worldenergydata.ukcs`` (RFCT + SC + EPL)
    - Brazil:  ``worldenergydata.brazil_anp`` (illustrative concession)
    - Nigeria: ``worldenergydata.west_africa`` (deepwater PSC)
    """

    US = "US"
    Norway = "Norway"
    UK = "UK"
    Brazil = "Brazil"
    Nigeria = "Nigeria"


# ---------------------------------------------------------------------------
# EUR-based decline rate derivation
# ---------------------------------------------------------------------------


DEFAULT_RECOVERY_FACTOR = 0.15


def _derive_decline_rate_from_eur(
    reservoir_size_mmbbl: float,
    production_capacity_bopd: float,
    field_life_years: int,
    recovery_factor: float = DEFAULT_RECOVERY_FACTOR,
) -> float:
    """Derive exponential decline rate D so cumulative production ≈ EUR.

    EUR = reservoir_size_mmbbl * recovery_factor. Fit the tail after the
    nominal 60% plateau by bisection. If the plateau exhausts EUR or the
    field can run at capacity throughout, use a volume-limited flat profile.
    """
    annual_prod = production_capacity_bopd * 365.0 / 1e6  # MMbbl/yr
    eur = reservoir_size_mmbbl * recovery_factor
    plateau_years = max(1, int(field_life_years * 0.6))
    decline_years = field_life_years - plateau_years
    plateau_cum = annual_prod * plateau_years

    if plateau_cum >= eur or annual_prod * field_life_years <= eur:
        # No declining tail. The volume budget truncates the plateau at EUR.
        return 0.0

    target_decline_cum = eur - plateau_cum

    # Bisection: find D where annual_prod * Σ exp(-D*t) = target_decline_cum
    target_sum = target_decline_cum / annual_prod
    t = np.arange(1, decline_years + 1, dtype=float)
    # The infinite geometric tail at the upper bound sums to target_sum.
    d_low, d_high = 0.0, log1p(1 / target_sum)
    for _ in range(50):
        d_mid = (d_low + d_high) / 2.0
        cum = float(np.sum(np.exp(-d_mid * t)))
        if cum > target_sum:
            d_low = d_mid
        else:
            d_high = d_mid
    return (d_low + d_high) / 2.0


# ---------------------------------------------------------------------------
# Input
# ---------------------------------------------------------------------------


def _numeric_series(name, values, *, signed=False) -> list[float]:
    """Check before coercion so text and booleans cannot become amounts."""
    if isinstance(values, (str, bytes)):
        raise ValueError(f"{name} requires a numeric sequence")
    try:
        items = list(values)
    except TypeError as exc:
        raise ValueError(f"{name} requires a numeric sequence") from exc
    for item in items:
        _validate_number(name, item, signed=signed)
    return items


def _check_discount(rate: float) -> None:
    _validate_number("discount_rate", rate)
    if rate > 1:
        raise ValueError("discount_rate must be in [0, 1]")


@dataclass(frozen=True)
class AnnualPrices:
    """Realized prices and retained share of sales for one producing year.

    Exclude deductions already modeled by the selected fiscal calculator.
    Gas is priced per thousand standard cubic feet.
    """

    oil_usd_per_bbl: float
    gas_usd_per_mcf: float = 0.0
    net_revenue_interest: float = 1.0

    def __post_init__(self) -> None:
        _validate_number("oil_usd_per_bbl", self.oil_usd_per_bbl)
        _validate_number("gas_usd_per_mcf", self.gas_usd_per_mcf)
        _validate_number("net_revenue_interest", self.net_revenue_interest)
        if self.net_revenue_interest > 1:
            raise ValueError("net_revenue_interest must be in [0, 1]")


@dataclass
class EconomicsInput:
    """Normalised input for field development economics evaluation.

    Required fields establish the minimum parameters for a screening-level
    evaluation.  Optional fields allow user-provided overrides that bypass
    backend estimation.

    production_profile overrides the decline model. Include every 365-day
    year end through field_life_years. The optional price_deck has one entry
    per producing year. Without it, oil earns the flat input price and gas
    earns zero. Production capacity remains the cost estimation basis.

    Brazil is pre-tax unless a worldenergydata ParticipationSchedule is
    supplied with currency="USD", period="annual" and band limits in dollars.
    The concession screen does not establish statutory quarterly liability.
    """

    # Required
    field_name: str
    water_depth_m: float
    host_type: str  # validated against HostType.value in __post_init__
    production_capacity_bopd: float
    oil_price_usd_per_bbl: float
    discount_rate: float
    fiscal_regime: FiscalRegime
    field_life_years: int

    # Optional original oil in place (OOIP) for EUR-based decline derivation
    reservoir_size_mmbbl: Optional[float] = None

    # Optional overrides — bypass backend estimation when provided
    opex_usd_per_bbl: Optional[float] = None
    capex_usd_mm: Optional[float] = None
    abex_usd_mm: Optional[float] = None
    carbon_cost_usd_per_tonne: Optional[float] = None
    region: Optional[str] = None

    # Decline curve parameters (default preserves legacy linear behaviour)
    # decline_rate=None means "not explicitly provided by caller"; auto-derive
    # fires only in that case, preventing silent mutation of explicit choices.
    decline_type: DeclineType = DeclineType.LINEAR
    decline_rate: Optional[float] = None
    b_factor: float = 0.5
    reservoir_recovery_factor: float = DEFAULT_RECOVERY_FACTOR  # Fraction of OOIP used to derive EUR
    production_profile: tuple[ProductionPeriod, ...] | None = None
    price_deck: tuple[AnnualPrices, ...] | None = None
    tieback_distance_km: Optional[float] = None
    brazil_participation_schedule: ParticipationSchedule | None = None

    def __post_init__(self) -> None:
        try:
            self.fiscal_regime = FiscalRegime(self.fiscal_regime)
        except ValueError as exc:
            raise ValueError(f"invalid fiscal_regime {self.fiscal_regime!r}") from exc
        self.decline_type = DeclineType(self.decline_type)
        for name in ("price_deck", "production_profile"):
            items = getattr(self, name)
            if items is not None:
                try:
                    setattr(self, name, tuple(items))
                except TypeError as exc:
                    raise ValueError(f"{name} requires a sequence") from exc
        self._validate_inputs()
        if self.production_profile is not None:
            _annual_volumes(self.production_profile, self.field_life_years)

        # Fit only when no profile or decline rate was supplied.
        if (
            self.production_profile is None
            and self.reservoir_size_mmbbl is not None
            and self.decline_rate is None
            and self.decline_type == DeclineType.LINEAR
        ):
            self.decline_type = DeclineType.EXPONENTIAL
            self.decline_rate = _derive_decline_rate_from_eur(
                self.reservoir_size_mmbbl,
                self.production_capacity_bopd,
                self.field_life_years,
                recovery_factor=self.reservoir_recovery_factor,
            )

        # For LINEAR with no rate provided: default to 0.0 (not used in calc)
        if self.decline_type == DeclineType.LINEAR and self.decline_rate is None:
            self.decline_rate = 0.0

        # dataclasses.replace carries the derived rate into price sweeps.
        flat_eur = (
            self.decline_type == DeclineType.EXPONENTIAL
            and self.decline_rate == 0
            and self.reservoir_size_mmbbl is not None
            and _derive_decline_rate_from_eur(
                self.reservoir_size_mmbbl, self.production_capacity_bopd,
                self.field_life_years, self.reservoir_recovery_factor,
            ) == 0
        )
        if not flat_eur and self.decline_type != DeclineType.LINEAR and not self.decline_rate:
            raise ValueError(f"decline_rate must be > 0 for {self.decline_type.value} decline")

    def _validate_inputs(self) -> None:
        """Recheck mutable inputs at evaluation as well as construction."""
        from .concept_selection import HostType

        if not isinstance(self.host_type, str) or self.host_type not in {h.value for h in HostType}:
            raise ValueError(f"invalid host_type {self.host_type!r}")
        if not isinstance(self.field_name, str) or not self.field_name.strip():
            raise ValueError("field_name must be nonempty text")
        if not isinstance(self.fiscal_regime, FiscalRegime):
            raise ValueError(f"invalid fiscal_regime {self.fiscal_regime!r}")
        for name in ("water_depth_m", "production_capacity_bopd", "oil_price_usd_per_bbl"):
            value = getattr(self, name)
            _validate_number(name, value)
            if value <= 0:
                raise ValueError(f"{name} must be positive")
        _check_discount(self.discount_rate)
        years = self.field_life_years
        if isinstance(years, bool) or not isinstance(years, Integral) or years < 1:
            raise ValueError("field_life_years must be a positive integer")
        self.field_life_years = int(years)
        if self.price_deck is not None and (
            len(self.price_deck) != years
            or not all(isinstance(prices, AnnualPrices) for prices in self.price_deck)
        ):
            raise ValueError("price_deck requires one AnnualPrices per producing year")
        if not isinstance(self.decline_type, DeclineType):
            raise ValueError("invalid decline_type")
        if self.decline_type != DeclineType.LINEAR and self.decline_rate is None:
            raise ValueError("decline_rate is required for nonlinear decline")
        for name in ("reservoir_size_mmbbl", "opex_usd_per_bbl", "capex_usd_mm",
                     "abex_usd_mm", "carbon_cost_usd_per_tonne", "decline_rate"):
            value = getattr(self, name)
            if value is not None:
                _validate_number(name, value)
        if self.reservoir_size_mmbbl == 0:
            raise ValueError("reservoir_size_mmbbl must be positive")
        _validate_number("reservoir_recovery_factor", self.reservoir_recovery_factor)
        if not 0 < self.reservoir_recovery_factor < 1:
            raise ValueError("reservoir_recovery_factor must be in (0, 1)")
        _validate_number("b_factor", self.b_factor)
        if self.b_factor > 1:
            raise ValueError("b_factor must be in [0, 1]")
        if self.decline_type == DeclineType.HYPERBOLIC and self.b_factor == 0:
            raise ValueError("b_factor must be in (0, 1] for hyperbolic decline")


def _check_scenario(inp: EconomicsInput) -> None:
    if not isinstance(inp, EconomicsInput):
        raise ValueError("inp must be an EconomicsInput")
    inp._validate_inputs()


# ---------------------------------------------------------------------------
# Output
# ---------------------------------------------------------------------------


@dataclass
class CostEstimates:
    """Aggregated cost estimates from backend adapters."""

    capex_usd_mm: float
    opex_usd_mm_per_yr: float
    abex_usd_mm: float
    capex_source: str
    abex_source: str


@dataclass
class EvaluationMetrics:
    """Financial evaluation metrics from DCF analysis."""

    npv_usd_mm: float
    irr: Optional[float]
    mirr: Optional[float]
    payback_years: Optional[float]
    discount_rate: float
    pre_tax_npv_usd_mm: Optional[float] = None
    pre_tax_irr: Optional[float] = None
    #: Why ``irr`` is None: no rate gives a zero NPV, or no unique rate (#5235).
    irr_error: Optional[str] = None
    #: Other rates that also give a zero NPV (e.g. one added by ABEX) (#5235).
    irr_other: list[float] = field(default_factory=list)
    pre_tax_irr_error: Optional[str] = None
    pre_tax_irr_other: list[float] = field(default_factory=list)


@dataclass
class EconomicsResult:
    """Complete economics evaluation result."""

    field_name: str
    fiscal_regime: FiscalRegime
    costs: CostEstimates
    metrics: EvaluationMetrics
    basis: str


# ---------------------------------------------------------------------------
# Adapter resolution — pluggable backend selection
# ---------------------------------------------------------------------------

# Region mapping from fiscal regime to worldenergydata region string
_REGIME_TO_REGION: dict[FiscalRegime, str] = {
    FiscalRegime.US: "gom",
    FiscalRegime.Norway: "ncs",
    FiscalRegime.UK: "ukcs",
    FiscalRegime.Brazil: "brazil",
    FiscalRegime.Nigeria: "west_africa",
}

# Host type to decommissioning asset type mapping
_HOST_TO_DECOM_ASSET: dict[str, str] = {
    "TLP": "tlp",
    "Spar": "spar",
    "Semi": "spar",  # Semi uses spar-class decom estimates
    "FPSO": "fpso",
    "Subsea_Tieback": "subsea_tree",
}


def _resolve_capex_adapter() -> Callable[[EconomicsInput], tuple[float, str]]:
    """Return a callable that estimates CAPEX in USD MM.

    Tries worldenergydata.cost.CostPredictor (71-project ML model) first,
    then falls back to the digitalmodel GoM benchmark.
    """

    def _estimate_capex(
        inp: EconomicsInput, money_year: Optional[int] = None
    ) -> tuple[float, str]:
        """Estimate CAPEX trying CostPredictor, then GoM benchmark fallback.

        ``money_year`` restates only the 2024-basis GoM benchmark (#3961);
        the CostPredictor figure is returned as the predictor gives it.
        """
        # The predictor has no distance feature. Use the distance bands when supplied.
        if inp.host_type == "Subsea_Tieback" and inp.tieback_distance_km is not None:
            return _benchmark(inp, money_year)

        # --- Primary: worldenergydata ML cost predictor ---
        try:
            from worldenergydata.cost import CostPredictor, CostDataPoint, load_public_dataset
            from worldenergydata.cost.data_collection.calibration_schema import (
                WaterDepthBand, RigType, ActivityType, SubseaType,
                CostType, Confidence,
            )

            dataset = load_public_dataset()
            if len(dataset) >= 5:
                predictor = CostPredictor()
                predictor.fit(dataset)
                region = inp.region or _REGIME_TO_REGION.get(inp.fiscal_regime, "gom")

                # Map water depth to band
                wd = inp.water_depth_m
                if wd <= 300:
                    depth_band = WaterDepthBand.SHALLOW
                elif wd <= 1000:
                    depth_band = WaterDepthBand.MID
                elif wd <= 2000:
                    depth_band = WaterDepthBand.DEEP
                else:
                    depth_band = WaterDepthBand.ULTRA_DEEP

                # Map host type to subsea/rig defaults
                host = inp.host_type
                subsea = (
                    SubseaType.SUBSEA if host == "Subsea_Tieback"
                    else SubseaType.DRY_TREE
                )
                rig = (
                    RigType.DRILLSHIP if wd > 1000
                    else RigType.SEMI_SUB if wd > 300
                    else RigType.JACK_UP
                )

                probe = CostDataPoint(
                    project_name=inp.field_name,
                    region=region,
                    water_depth_m=wd,
                    water_depth_band=depth_band,
                    operator="screening",
                    year_sanction=2024,
                    rig_type=rig,
                    activity_type=ActivityType.DRILLING,
                    hpht=wd > 2000,
                    subsea=subsea,
                    cost_usd_mm=1.0,  # placeholder — not used for prediction
                    cost_type=CostType.TOTAL_CAPEX,
                    source="digitalmodel screening",
                    confidence=Confidence.LOW,
                )
                result = predictor.predict(probe)
                return result.cost_usd_mm, (
                    f"worldenergydata.cost.CostPredictor "
                    f"({predictor._n_train} projects)"
                )
        except ImportError:
            pass

        return _benchmark(inp, money_year)

    def _benchmark(inp: EconomicsInput, money_year: Optional[int]) -> tuple[float, str]:
        from digitalmodel.field_development.capex_estimator import estimate_capex
        from digitalmodel.field_development.concept_selection import HostType

        host = HostType(inp.host_type)
        tieback_km = inp.tieback_distance_km
        if host is HostType.SUBSEA_TIEBACK and tieback_km is None:
            tieback_km = 15.0
        est = estimate_capex(
            host_type=host,
            production_capacity_bopd=inp.production_capacity_bopd,
            water_depth=inp.water_depth_m,
            tieback_distance_km=tieback_km,
            money_year=money_year,
        )
        # Convert from USD billions to USD millions
        capex_mm = est.base_usd_bn * 1_000.0
        return capex_mm, f"digitalmodel GoM benchmark ({est.basis[:60]}...)"

    return _estimate_capex


def _resolve_abex_adapter() -> Callable[[EconomicsInput], tuple[float, str]]:
    """Return a callable that estimates ABEX (decommissioning) in USD MM."""

    def _estimate_abex(inp: EconomicsInput) -> tuple[float, str]:
        """Estimate ABEX using worldenergydata decommissioning model."""
        try:
            from worldenergydata.decommissioning import DecommissioningCostEstimator

            estimator = DecommissioningCostEstimator()
            asset_type = _HOST_TO_DECOM_ASSET.get(inp.host_type, "tlp")
            region = inp.region or _REGIME_TO_REGION.get(
                inp.fiscal_regime, "gom"
            )
            est = estimator.estimate(
                asset_type=asset_type,
                water_depth_m=inp.water_depth_m,
                weight_tonnes=0.0,  # unknown at screening level
                region=region,
            )
            return est.estimated_cost_musd, "worldenergydata.decommissioning"
        except ImportError:
            # Fallback: rule-of-thumb 5-10% of CAPEX
            return 0.0, "fallback (worldenergydata not available)"

    return _estimate_abex


def _resolve_financial_adapter() -> Callable:
    """Return a callable that computes NPV/IRR/MIRR from a cashflow array."""
    providers = []
    calculate = None
    try:
        package = import_module("worldenergydata")
        for child in iter_modules(package.__path__):
            if not child.ispkg or not child.name.isidentifier():
                continue
            spec = child.module_finder.find_spec(f"{package.__name__}.{child.name}")
            if spec is None:
                continue
            # Read the marker without executing unrelated package initializers.
            root = resources.files(module_from_spec(spec))
            if root.joinpath("core").joinpath("financial.py").is_file():
                providers.append(spec.name)
        if len(providers) == 1:
            provider = import_module(providers[0])
            calculate = getattr(provider, "calculate_all_metrics", None)
    except ImportError:
        pass

    if len(providers) != 1:
        logger.debug("Using NumPy metrics after finding %d financial providers", len(providers))
    if not callable(calculate):
        return _numpy_financial_metrics

    def _compute_metrics(
        cashflows: np.ndarray,
        discount_rate: float,
    ) -> dict:
        try:
            return calculate(cashflows, discount_rate_annual=discount_rate, period="annual")
        except ImportError:
            return _numpy_financial_metrics(cashflows, discount_rate)

    return _compute_metrics


# IRR rule of worldenergydata #2420 (worldenergydata.common.finance), ported so
# the fallback agrees with the provider (#5235).
# A root this close below zero is a stream that breaks even, not a loss.
_ZERO_RATE = -1e-9
# The solver splits a repeated root into a close pair, real or complex, about the
# square root of the double-precision rounding error (1.5e-8) apart.
_SAME_ROOT = 1e-7


def internal_rates_of_return(cash_flows) -> list[float]:
    """Return every rate above -1 at which the net present value is zero, ascending.

    The rates are the positive real roots x = 1 / (1 + rate) of sum(CF[t] * x**t),
    found as in NumPy Financial 1.0.0 ``irr``, which keeps only the one closest
    to zero. A stream that changes sign more than once, such as one that ends
    with an abandonment (ABEX) cost, can have several. A repeated root is one rate.
    """
    values = np.asarray(_numeric_series("cash_flows", cash_flows, signed=True), dtype=float)
    if not (np.any(values > 0) and np.any(values < 0)):
        return []
    roots = np.roots(values[::-1])
    real = np.abs(roots.imag) <= _SAME_ROOT * np.abs(roots)
    distinct: list[list[float]] = []
    for root in np.sort(roots[real & (roots.real > 0)].real):
        if distinct and root - distinct[-1][-1] <= _SAME_ROOT * root:
            distinct[-1].append(root)
        else:
            distinct.append([root])
    return sorted(float(1.0 / np.mean(group) - 1.0) for group in distinct)


def select_internal_rate(rates: list[float]) -> tuple[float, list[float]]:
    """Return the internal rate of return and the other rates that also give a zero NPV.

    A single rate is the answer. Of several, the only one at or above zero is
    the answer: a payment at the end of the stream, such as abandonment, adds a
    negative rate that does not describe the investment. Anything else has no
    unique answer (worldenergydata #2420).

    Raises:
        ValueError: If there is no rate, or no unique one. The message lists them.
    """
    rates = _numeric_series("rates", rates, signed=True)
    if any(rate <= -1 for rate in rates):
        raise ValueError("rates must exceed -1")
    if not rates:
        raise ValueError("no rate gives a net present value of zero")
    chosen = rates if len(rates) == 1 else [r for r in rates if r >= _ZERO_RATE]
    if len(chosen) != 1:
        listed = ", ".join(f"{rate:.6g}" for rate in rates)
        raise ValueError(f"not unique; rates per period: {listed}")
    others = list(rates)
    others.remove(chosen[0])
    return chosen[0], others


def _numpy_financial_metrics(cashflows: np.ndarray, discount_rate: float) -> dict:
    """Pure-numpy fallback for NPV and IRR when worldenergydata is unavailable.

    The IRR follows worldenergydata #2420: the single rate, or of several the
    only one at or above zero; otherwise ``irr_annual`` is None and
    ``irr_error`` gives the reason (#5235).
    """
    # NumPy Financial 1.0.0, npv, Notes (first cash flow at time zero).
    n = len(cashflows)
    t = np.arange(n, dtype=float)
    discount_factors = (1.0 + discount_rate) ** t
    discounted = cashflows / discount_factors
    npv = float(np.sum(discounted))

    irr: Optional[float] = None
    irr_other: list[float] = []
    irr_error: Optional[str] = None
    try:
        irr, irr_other = select_internal_rate(internal_rates_of_return(cashflows))
    except ValueError as exc:
        irr_error = f"IRR calculation failed: {exc}"

    # Payback
    cumulative = np.cumsum(cashflows)
    positive_idx = np.where(cumulative >= 0)[0]
    payback = float(positive_idx[0]) if positive_idx.size > 0 else None

    return {
        "npv": npv,
        "irr_annual": irr,
        "irr_other_annual": irr_other,
        "irr_error": irr_error,
        "mirr_annual": None,
        "payback_years": payback,
    }


# ---------------------------------------------------------------------------
# OPEX estimation
# ---------------------------------------------------------------------------


def _estimate_opex_mm_per_yr(
    inp: EconomicsInput, money_year: Optional[int] = None
) -> float:
    """Estimate annual OPEX in USD MM.

    Uses user-provided opex_usd_per_bbl if available, otherwise falls back
    to the digitalmodel GoM OPEX benchmark. ``money_year`` restates only that
    2024-basis benchmark (#3961); a user-provided rate is taken as given.
    """
    if inp.opex_usd_per_bbl is not None:
        annual_bbl = inp.production_capacity_bopd * 365.0
        return inp.opex_usd_per_bbl * annual_bbl / 1_000_000.0

    from digitalmodel.field_development.opex_estimator import estimate_opex
    from digitalmodel.field_development.concept_selection import HostType

    host = HostType(inp.host_type)
    est = estimate_opex(
        host_type=host,
        production_capacity_bopd=inp.production_capacity_bopd,
        field_age_years=5,  # mid-life reference
        money_year=money_year,
    )
    return est.base_usd_mm_per_yr


# ---------------------------------------------------------------------------
# Production decline helpers
# ---------------------------------------------------------------------------


def _production_factors(inp: EconomicsInput, n: int) -> list[float]:
    """Return per-year production multipliers for years 0..n.

    Year 0 is always 0.0 (development).  Years 1..plateau are 1.0.
    Post-plateau behaviour depends on ``inp.decline_type``:

    - LINEAR (default, legacy): straight-line from 1.0 to 0.2
    - EXPONENTIAL: exp(-D * t)  where t = years past plateau
    - HYPERBOLIC:  (1 + b*D*t)^(-1/b)
    - HARMONIC:    1 / (1 + D*t)
    """
    plateau_years = max(1, int(n * 0.6))
    decline_years = n - plateau_years
    dt = inp.decline_type
    if (dt == DeclineType.EXPONENTIAL and inp.decline_rate == 0
            and inp.reservoir_size_mmbbl is not None):
        # Budget in full-capacity years, including a partial final year.
        eur = inp.reservoir_size_mmbbl * inp.reservoir_recovery_factor
        years = eur * 1e6 / (inp.production_capacity_bopd * 365.0)
        return [0.0] + [min(1.0, max(0.0, years - i)) for i in range(n)]

    factors: list[float] = [0.0]  # year 0

    for yr in range(1, n + 1):
        if yr <= plateau_years:
            factors.append(1.0)
        else:
            t = yr - plateau_years

            if dt == DeclineType.LINEAR:
                if decline_years > 0:
                    frac_decline = t / decline_years
                    factors.append(1.0 - 0.8 * frac_decline)
                else:
                    factors.append(0.2)

            elif dt == DeclineType.EXPONENTIAL:
                factors.append(np.exp(-inp.decline_rate * t))

            elif dt == DeclineType.HYPERBOLIC:
                factors.append(
                    (1.0 + inp.b_factor * inp.decline_rate * t)
                    ** (-1.0 / inp.b_factor)
                )

            elif dt == DeclineType.HARMONIC:
                factors.append(1.0 / (1.0 + inp.decline_rate * t))

    return factors


# ---------------------------------------------------------------------------
# Cashflow construction
# ---------------------------------------------------------------------------


def _annual_volumes(
    profile: tuple[ProductionPeriod, ...], years: int
) -> list[tuple[float, float]]:
    """Sum bbl and scf without prorating a period across a price boundary."""
    volumes = []
    start = oil = gas = 0.0
    for period in profile:
        if not isinstance(period, ProductionPeriod):
            raise ValueError("production_profile requires ProductionPeriod entries")
        year_end = (len(volumes) + 1) * 365
        if period.start_day != start or not start < period.end_day <= year_end:
            raise ValueError("production_profile must be contiguous with 365-day year ends")
        oil += period.oil_bbl
        gas += period.gas_scf
        start = period.end_day
        if start == year_end:
            _validate_number("annual oil", oil)
            _validate_number("annual gas", gas)
            volumes.append((oil, gas))
            oil = gas = 0.0
    if start != years * 365:
        raise ValueError("production_profile must cover exactly field_life_years")
    return volumes


def _annual_sales(inp: EconomicsInput) -> list[tuple[float, float]]:
    """Return oil utilization and retained USD revenue, including year zero."""
    capacity = inp.production_capacity_bopd * 365.0
    n = inp.field_life_years
    if inp.production_profile is None:
        volumes = [(capacity * f, 0.0) for f in _production_factors(inp, n)[1:]]
    else:
        volumes = _annual_volumes(inp.production_profile, n)
    deck = inp.price_deck or (AnnualPrices(inp.oil_price_usd_per_bbl),) * n
    sales = [(0.0, 0.0)]
    for (oil, gas), prices in zip(volumes, deck, strict=True):
        gross = oil * prices.oil_usd_per_bbl + gas / 1000 * prices.gas_usd_per_mcf
        sales.append((oil / capacity, gross * prices.net_revenue_interest))
    return sales


def _capex_fractions(years: int) -> tuple[float, ...]:
    """Assumed screening phasing. Settle any outstanding CAPEX by shutdown."""
    return (0.30, 0.70) if years == 1 else (0.30, 0.50, 0.20)


def _build_annual_cashflows(
    inp: EconomicsInput,
    capex_mm: float,
    opex_mm_yr: float,
    abex_mm: float,
) -> np.ndarray:
    """Build a simplified annual cashflow array for screening-level evaluation.

    Assumptions:
    - Year 0-2: CAPEX spread 30/50/20 (30/70 for a one-year life)
    - Year 1 onwards: supplied profile or screening decline model
    - Final year: ABEX
    - Carbon cost applied if provided
    """
    n = inp.field_life_years
    cashflows = np.zeros(n + 1)  # year 0..n

    for i, frac in enumerate(_capex_fractions(n)):
        cashflows[i] -= capex_mm * frac

    # Revenue and OPEX from year 1 onwards
    sales = _annual_sales(inp)
    for yr in range(1, n + 1):
        prod_factor, revenue_usd = sales[yr]
        revenue = revenue_usd / 1_000_000.0
        opex = opex_mm_yr * prod_factor

        # Carbon cost
        carbon = 0.0
        if inp.carbon_cost_usd_per_tonne is not None:
            # Typical offshore: ~0.04 tCO2/bbl Scope 1+2
            emission_intensity = 0.04
            annual_bbl = inp.production_capacity_bopd * 365.0 * prod_factor
            carbon = (
                annual_bbl * emission_intensity * inp.carbon_cost_usd_per_tonne
                / 1_000_000.0
            )

        cashflows[yr] += revenue - opex - carbon

    # ABEX in final year
    cashflows[n] -= abex_mm

    return cashflows


# ---------------------------------------------------------------------------
# Fiscal regime tax adjustment (#2050)
# ---------------------------------------------------------------------------


def _resolve_fiscal_calculator(
    inp: EconomicsInput,
) -> Optional[Callable[[float, float, float, float], float]]:
    """Resolve a fiscal calculator for the given regime.

    Returns a callable ``(revenue_mm, opex_mm, capex_mm, prod_rate_bpd) ->
    government_take_mm`` or ``None`` if the regime's worldenergydata module
    is unavailable or the Brazil participation schedule is absent.
    """
    regime = inp.fiscal_regime

    try:
        if regime == FiscalRegime.US:
            from worldenergydata.eia_us.analysis.us_fiscal import (
                FederalOnshoreFiscal,
            )

            fiscal = FederalOnshoreFiscal()

            def _us(rev: float, opex: float, capex: float, _pr: float) -> float:
                return fiscal.calculate(rev, opex, capex).total_government_take

            return _us

        if regime == FiscalRegime.UK:
            from worldenergydata.ukcs.analysis.field_economics import (
                UKFiscalRegime,
            )

            fiscal = UKFiscalRegime()

            def _uk(rev: float, opex: float, capex: float, _pr: float) -> float:
                return fiscal.calculate(rev, opex, capex).total_government_take

            return _uk

        if regime == FiscalRegime.Brazil:
            schedule = inp.brazil_participation_schedule
            if schedule is None:
                return None
            from worldenergydata.brazil_anp.analysis.field_economics import (
                ConcessionRegime,
                ParticipationSchedule,
            )

            if not isinstance(schedule, ParticipationSchedule):
                raise ValueError("brazil_participation_schedule requires a ParticipationSchedule")
            fiscal = ConcessionRegime()

            def _br(rev: float, opex: float, capex: float, pr: float) -> float:
                # The schedule thresholds are in USD. The facade uses USD MM.
                result = fiscal.calculate(
                    rev * 1e6, opex * 1e6, capex * 1e6, pr,
                    participation_schedule=schedule, currency="USD", period="annual",
                )
                _validate_number("government_take", result.total_government_take)
                return result.total_government_take / 1e6

            return _br

        if regime == FiscalRegime.Nigeria:
            from worldenergydata.west_africa.analysis.field_economics import (
                NigeriaDeepwaterPSC,
            )

            fiscal = NigeriaDeepwaterPSC(water_depth_m=int(inp.water_depth_m))

            def _ng(rev: float, opex: float, capex: float, pr: float) -> float:
                return fiscal.calculate(
                    rev, opex, capex, int(pr),
                ).total_government_take

            return _ng

        if regime == FiscalRegime.Norway:
            from worldenergydata.sodir.npv_norway import (
                NorwayNPVCalculator,
                NorwegianFinancialParameters,
            )

            calc_obj = NorwayNPVCalculator(NorwegianFinancialParameters())

            def _no(rev: float, opex: float, capex: float, _pr: float) -> float:
                taxable = rev - opex - capex
                if taxable <= 0:
                    return 0.0
                # The breakdown also contains both components and a unitless rate.
                return calc_obj.calculate_taxes(taxable)["total_tax"]

            return _no

    except ImportError:
        return None

    return None


def _apply_fiscal_regime(
    cashflows: np.ndarray,
    inp: EconomicsInput,
    capex_mm: float,
    opex_mm_yr: float,
    abex_mm: float,
) -> np.ndarray:
    """Apply per-year fiscal regime tax adjustment to annual cashflows.

    Dispatches to worldenergydata fiscal modules by regime.  Returns
    adjusted (post-tax) cashflows.  If the module is unavailable or
    the regime is unsupported, returns the original cashflows unchanged.
    """
    calc = _resolve_fiscal_calculator(inp)
    if calc is None:
        return cashflows  # passthrough — no tax adjustment

    n = inp.field_life_years
    adjusted = cashflows.copy()
    sales = _annual_sales(inp)

    capex_schedule = _capex_fractions(n)

    for yr in range(n + 1):
        prod_factor, revenue_usd = sales[yr]
        revenue_yr = revenue_usd / 1e6
        opex_yr = opex_mm_yr * prod_factor

        capex_yr = 0.0
        if yr < len(capex_schedule):
            capex_yr = capex_mm * capex_schedule[yr]
        if yr == n:
            capex_yr += abex_mm

        if revenue_yr <= 0:
            continue  # no revenue, no tax

        prod_rate_yr = inp.production_capacity_bopd * prod_factor

        gov_take = calc(revenue_yr, opex_yr, capex_yr, prod_rate_yr)
        _validate_number(f"government_take for year {yr}", gov_take)
        adjusted[yr] -= gov_take

    return adjusted


# ---------------------------------------------------------------------------
# Main entry point
# ---------------------------------------------------------------------------


def evaluate_economics(inp: EconomicsInput) -> EconomicsResult:
    """Evaluate field development economics through worldenergydata backends.

    This is the single entry point for screening-level economic evaluation.
    It resolves CAPEX, OPEX, and ABEX estimates, builds an annual cashflow
    schedule, and computes NPV/IRR/MIRR metrics.

    Parameters
    ----------
    inp : EconomicsInput
        Normalised field parameters.

    Returns
    -------
    EconomicsResult
        Complete economics evaluation with cost breakdown and financial metrics.
    """
    _check_scenario(inp)
    # --- Cost estimation ---
    if inp.capex_usd_mm is not None:
        capex_mm = inp.capex_usd_mm
        capex_source = "User-provided override"
    else:
        capex_adapter = _resolve_capex_adapter()
        capex_mm, capex_source = capex_adapter(inp)

    _validate_number("capex_usd_mm", capex_mm)
    opex_mm_yr = _estimate_opex_mm_per_yr(inp)
    _validate_number("opex_usd_mm_per_yr", opex_mm_yr)

    if inp.abex_usd_mm is not None:
        abex_mm = inp.abex_usd_mm
        abex_source = "User-provided override"
    else:
        abex_adapter = _resolve_abex_adapter()
        abex_mm, abex_source = abex_adapter(inp)
        _validate_number("abex_usd_mm", abex_mm)
        if abex_mm == 0:
            # Fallback: 7% of CAPEX as rule-of-thumb
            abex_mm = capex_mm * 0.07
            abex_source = "Rule-of-thumb (7% of CAPEX)"

    costs = CostEstimates(
        capex_usd_mm=capex_mm,
        opex_usd_mm_per_yr=opex_mm_yr,
        abex_usd_mm=abex_mm,
        capex_source=capex_source,
        abex_source=abex_source,
    )

    # --- Cashflow construction ---
    cashflows = _build_annual_cashflows(inp, capex_mm, opex_mm_yr, abex_mm)

    # --- Fiscal regime tax adjustment (#2050) ---
    post_tax_cashflows = _apply_fiscal_regime(
        cashflows, inp, capex_mm, opex_mm_yr, abex_mm,
    )
    fiscal_applied = post_tax_cashflows is not cashflows

    # --- Financial metrics ---
    financial_adapter = _resolve_financial_adapter()

    def checked_metrics(flows):
        if not np.isfinite(flows).all():
            raise ValueError("cashflows must be finite")
        result = financial_adapter(flows, inp.discount_rate)
        if not isinstance(result, dict):
            raise ValueError("financial metrics must include npv")
        _validate_number("npv", result.get("npv"), signed=True)
        # worldenergydata.fdas reports +inf for an investment never recovered
        # and NaN for MIRR without both signs. Confirm each against the flows.
        result = result.copy()
        payback = result.get("payback_years")
        if isinstance(payback, (float, np.floating)) and np.isposinf(payback):
            cumulative = np.cumsum(flows)
            negative = np.flatnonzero(cumulative < 0)
            if negative.size and np.all(cumulative[negative[0]:] < 0):
                result["payback_years"] = None
        mirr = result.get("mirr_annual")
        if isinstance(mirr, (float, np.floating)) and np.isnan(mirr):
            if not (np.any(flows > 0) and np.any(flows < 0)):
                result["mirr_annual"] = None
        for name in ("irr_annual", "mirr_annual", "payback_years"):
            if result.get(name) is not None:
                _validate_number(name, result[name], signed=name != "payback_years")
        return result

    # Pre-tax metrics (only computed when fiscal adjustment is applied)
    pre_tax_npv: Optional[float] = None
    pre_tax_irr: Optional[float] = None
    pre_tax_dict: dict = {}
    if fiscal_applied:
        pre_tax_dict = checked_metrics(cashflows)
        pre_tax_npv = pre_tax_dict["npv"]
        pre_tax_irr = pre_tax_dict.get("irr_annual")

    # Post-tax metrics (or pre-tax if fiscal was not applied)
    metrics_dict = checked_metrics(post_tax_cashflows)

    metrics = EvaluationMetrics(
        npv_usd_mm=metrics_dict["npv"],
        irr=metrics_dict.get("irr_annual"),
        mirr=metrics_dict.get("mirr_annual"),
        payback_years=metrics_dict.get("payback_years"),
        discount_rate=inp.discount_rate,
        pre_tax_npv_usd_mm=pre_tax_npv,
        pre_tax_irr=pre_tax_irr,
        irr_error=metrics_dict.get("irr_error"),
        irr_other=list(metrics_dict.get("irr_other_annual") or []),
        pre_tax_irr_error=pre_tax_dict.get("irr_error"),
        pre_tax_irr_other=list(pre_tax_dict.get("irr_other_annual") or []),
    )

    # --- Result ---
    pricing = (
        "annual oil/gas price deck and net revenue interest"
        if inp.price_deck is not None else f"oil price=${inp.oil_price_usd_per_bbl}/bbl"
    )
    basis = (
        f"Screening-level evaluation for {inp.field_name}; "
        f"{inp.host_type} at {inp.water_depth_m:.0f} m; "
        f"regime={inp.fiscal_regime.value}; "
        f"{pricing}; "
        f"discount rate={inp.discount_rate * 100:.15g}%. "
        + ("Fiscal adjustment applied." if fiscal_applied else "Pre-tax only. Tax not evaluated.")
    )
    if inp.fiscal_regime == FiscalRegime.Brazil:
        if inp.brazil_participation_schedule is None:
            basis += " No Brazil participation schedule supplied."
        elif fiscal_applied:
            basis += " Illustrative concession with an annual USD participation schedule."

    return EconomicsResult(
        field_name=inp.field_name,
        fiscal_regime=inp.fiscal_regime,
        costs=costs,
        metrics=metrics,
        basis=basis,
    )


# ---------------------------------------------------------------------------
# CashFlowSchedule bridge — worldenergydata.economics.dcf integration
# ---------------------------------------------------------------------------


def build_economics_schedule(
    inp: EconomicsInput,
    capex_usd_mm: Optional[float] = None,
    opex_usd_mm_per_yr: Optional[float] = None,
    abex_usd_mm: Optional[float] = None,
    *,
    money_year: Optional[int] = None,
) -> "CashFlowSchedule":
    """Build a worldenergydata CashFlowSchedule from an EconomicsInput.

    This bridges the digitalmodel facade to the full DCF and carbon
    sensitivity functions in ``worldenergydata.economics``.

    Parameters
    ----------
    inp : EconomicsInput
        Field parameters.
    capex_usd_mm, opex_usd_mm_per_yr, abex_usd_mm : float, optional
        Pre-computed cost overrides.  When omitted, costs are estimated
        via the same adapters used in :func:`evaluate_economics`.
    money_year : int, optional
        Keyword only (#3961). Restates the 2024-basis digitalmodel screening
        CAPEX and OPEX benchmarks, and the 7 % of CAPEX ABEX fallback that
        follows the CAPEX, to this money year through
        :func:`~digitalmodel.field_development._money_year.restatement`.
        Costs passed in, set on ``inp`` or returned by a worldenergydata
        estimator (CostPredictor, DecommissioningCostEstimator) are used as
        given. ``None`` keeps the 2024 basis.

    Returns
    -------
    worldenergydata.economics.dcf.CashFlowSchedule
        Structured schedule consumable by ``calculate_npv``, ``calculate_mirr``,
        ``carbon_npv_curve``, ``breakeven_carbon_price``, etc.

    Raises
    ------
    ImportError
        If ``worldenergydata.economics.dcf`` is not available.
        Also raised when ``money_year`` is given, a cost comes from a
        2024-basis digitalmodel benchmark and the worldenergydata cost index
        is not importable, so the year cannot be applied. The schedule holds
        amounts only, so 2024 figures are never returned for another year.
    ValueError
        If ``money_year`` is outside 1970 to 2040, not an integer or, with the worldenergydata
        cost index importable, not covered by it.
    """
    _check_scenario(inp)
    for name, value in (("capex_usd_mm", capex_usd_mm),
                        ("opex_usd_mm_per_yr", opex_usd_mm_per_yr),
                        ("abex_usd_mm", abex_usd_mm)):
        if value is not None:
            _validate_number(name, value)

    from ._money_year import HELD_BASIS_YEAR as _HELD_BASIS_YEAR
    from ._money_year import restatement

    # Validate the year before any cost is estimated, even when every cost is
    # supplied and nothing is restated.
    money = restatement(money_year)
    from worldenergydata.economics.dcf import CashFlowSchedule

    def _refuse_unrestated(cost: str) -> None:
        # The schedule carries amounts only, no basis text, so a requested
        # year that cannot be applied to a 2024 benchmark is an error (#3961).
        if money.unavailable:
            raise ImportError(
                f"money_year={money_year} requested but the {cost} comes from "
                f"the {_HELD_BASIS_YEAR} digitalmodel benchmark and "
                "worldenergydata.cost.calibration.index_adjustment is not "
                "importable; install worldenergydata-cost, supply the cost, "
                "or omit money_year"
            )

    n = inp.field_life_years

    # --- Resolve costs if not provided ---
    if opex_usd_mm_per_yr is None and inp.opex_usd_per_bbl is None:
        _refuse_unrestated("OPEX")

    if capex_usd_mm is None:
        if inp.capex_usd_mm is not None:
            capex_usd_mm = inp.capex_usd_mm
        else:
            capex_usd_mm, capex_source = _resolve_capex_adapter()(inp, money_year)
            _validate_number("capex_usd_mm", capex_usd_mm)
            if capex_source.startswith("digitalmodel GoM benchmark"):
                _refuse_unrestated("CAPEX")

    if opex_usd_mm_per_yr is None:
        opex_usd_mm_per_yr = _estimate_opex_mm_per_yr(inp, money_year)
        _validate_number("opex_usd_mm_per_yr", opex_usd_mm_per_yr)

    if abex_usd_mm is None:
        if inp.abex_usd_mm is not None:
            abex_usd_mm = inp.abex_usd_mm
        else:
            abex_usd_mm, _ = _resolve_abex_adapter()(inp)
            _validate_number("abex_usd_mm", abex_usd_mm)
            if abex_usd_mm == 0:
                abex_usd_mm = capex_usd_mm * 0.07

    # --- Build per-year arrays (USD) ---
    years = list(range(n + 1))
    capex_arr = [0.0] * (n + 1)
    revenue_arr = [0.0] * (n + 1)
    opex_arr = [0.0] * (n + 1)
    carbon_arr = [0.0] * (n + 1)
    emission_arr = [0.0] * (n + 1)

    for i, frac in enumerate(_capex_fractions(n)):
        capex_arr[i] = capex_usd_mm * frac * 1_000_000.0  # to USD

    # ABEX in final year
    capex_arr[n] += abex_usd_mm * 1_000_000.0

    # Revenue, OPEX, carbon from year 1
    sales = _annual_sales(inp)
    annual_opex = opex_usd_mm_per_yr * 1_000_000.0
    emission_intensity = 0.04  # tCO2/bbl Scope 1+2

    for yr in range(1, n + 1):
        prod_factor, revenue_arr[yr] = sales[yr]
        opex_arr[yr] = annual_opex * prod_factor

        annual_bbl = inp.production_capacity_bopd * 365.0 * prod_factor
        emissions = annual_bbl * emission_intensity
        emission_arr[yr] = emissions

        carbon_price = inp.carbon_cost_usd_per_tonne or 0.0
        carbon_arr[yr] = emissions * carbon_price

    for name, amounts in (("capex", capex_arr), ("revenue", revenue_arr), ("opex", opex_arr),
                          ("carbon_cost", carbon_arr), ("emissions", emission_arr)):
        for amount in amounts:
            _validate_number(name, amount)
    return CashFlowSchedule(
        years=years,
        capex=capex_arr,
        revenue=revenue_arr,
        opex=opex_arr,
        carbon_cost=carbon_arr,
        emission_tco2_per_period=emission_arr,
    )


# ---------------------------------------------------------------------------
# Carbon sensitivity pass-through
# ---------------------------------------------------------------------------


def carbon_sensitivity(
    inp: EconomicsInput,
    discount_rate: Optional[float] = None,
    carbon_prices: Optional[list[float]] = None,
) -> "CarbonSensitivityResult":
    """Run an NPV-vs-carbon-price sweep for a field development scenario.

    Delegates to ``worldenergydata.economics.carbon.carbon_npv_curve``.

    Parameters
    ----------
    inp : EconomicsInput
        Field parameters.
    discount_rate : float, optional
        Override discount rate (defaults to ``inp.discount_rate``).
    carbon_prices : list[float], optional
        Carbon prices to sweep (USD/tonne CO2).
        Defaults to ``[0, 25, 50, 75, 100, 150, 200]``.

    Returns
    -------
    worldenergydata.economics.carbon.CarbonSensitivityResult

    Raises
    ------
    ImportError
        If ``worldenergydata.economics.carbon`` is not available.
    """
    _check_scenario(inp)
    rate = discount_rate if discount_rate is not None else inp.discount_rate
    _check_discount(rate)
    prices = ([0, 25, 50, 75, 100, 150, 200] if carbon_prices is None
              else _numeric_series("carbon_prices", carbon_prices))
    if not prices:
        raise ValueError("carbon_prices must contain at least one price")
    from worldenergydata.economics.carbon import carbon_npv_curve

    schedule = build_economics_schedule(inp)
    return carbon_npv_curve(schedule, rate, prices)


@dataclass
class DeclineSensitivityResult:
    """Decline rates (per year), NPVs (USD MM), and an optional zero crossing."""

    decline_rates: list[float]
    npv_values: list[float]
    base_npv: float
    breakeven_decline_rate: Optional[float]


def decline_sensitivity(
    inp: EconomicsInput,
    decline_type: DeclineType = DeclineType.EXPONENTIAL,
    decline_rates: Optional[list[float]] = None,
    discount_rate: Optional[float] = None,
) -> DeclineSensitivityResult:
    """Sweep decline rates through :func:`evaluate_economics` on independent copies.

    The default grid is [0.05, 0.10, 0.15, 0.20, 0.25, 0.30] per year,
    specified in issue #1777 (Requested Change). Rates must be finite and
    nonnegative; zero uses each curve's constant-production limit. Supported
    models are exponential, hyperbolic and harmonic; the existing linear
    model does not depend on decline rate. Hyperbolic shape uses inp.b_factor.

    Rates are returned sorted ascending, retaining duplicates. An explicitly
    empty grid returns empty sweep arrays and no crossing. The base NPV always
    evaluates the original scenario, including its original discount rate;
    an optional discount override applies only to sweep points. Both discount
    rates must be finite and in [0, 1], as required by EconomicsInput.

    The first zero in ascending rate order is returned: an exact zero at a
    grid point, or a linear interpolation across the first sign-changing
    bracket. No crossing yields None; no extrapolation is performed. All
    NPVs use the evaluator's USD MM units and existing fiscal/adapter rules.
    """
    _check_scenario(inp)
    if inp.production_profile is not None:
        raise ValueError("Cannot sweep decline with a fixed production_profile")
    try:
        model = DeclineType(decline_type)
    except (ValueError, TypeError) as exc:
        raise ValueError("decline_type must be exponential, hyperbolic or harmonic") from exc
    if model == DeclineType.LINEAR:
        raise ValueError("decline_type must be exponential, hyperbolic or harmonic")

    rates = _numeric_series("decline_rates", decline_rates) if decline_rates is not None else [
        0.05, 0.10, 0.15, 0.20, 0.25, 0.30,  # issue #1777 default grid
    ]
    rates.sort()

    rate = inp.discount_rate if discount_rate is None else discount_rate
    _check_discount(rate)

    base_npv = evaluate_economics(deepcopy(inp)).metrics.npv_usd_mm
    npvs: list[float] = []
    for decline_rate in rates:
        case = deepcopy(inp)
        # Assign on a copy to support the zero-rate limit without changing
        # EconomicsInput's strictly positive constructor rule for these models.
        case.decline_type = model
        case.decline_rate = decline_rate
        case.discount_rate = rate
        npvs.append(evaluate_economics(case).metrics.npv_usd_mm)

    breakeven: Optional[float] = None
    for i, npv in enumerate(npvs):
        if npv == 0:
            breakeven = rates[i]
            break
        if i and ((npvs[i - 1] < 0 < npv) or (npv < 0 < npvs[i - 1])):
            # Straight-line root: D_left - NPV_left * delta_D / delta_NPV.
            fraction = -npvs[i - 1] / (npv - npvs[i - 1])
            breakeven = rates[i - 1] + fraction * (rates[i] - rates[i - 1])
            break

    return DeclineSensitivityResult(rates, npvs, base_npv, breakeven)
