# ABOUTME: GIGO (Garbage In, Garbage Out) detector for production engineering
# ABOUTME: Compares model-predicted rate vs. test rate with physics-based diagnosis

"""
GIGO Detector
=============
Compares the model-predicted operating rate (from nodal analysis) against
the measured test rate, and diagnoses the likely physical cause of any
divergence.

This implements the core insight from WRK-164: when nodal analysis disagrees
with field measurements, the diagnosis must be physics-based (not statistical).
Four premier AI O&G service companies failed at production optimisation because
they used statistical residuals instead of physics-based divergence diagnosis.

Diagnostic logic:
- High watercut + divergence → WATERCUT_CHANGE (model used wrong WC)
- Unstable rate endpoints + divergence → STABILIZATION (well not at PSS)
- Low drawdown + divergence → RESERVOIR_DEPLETION (reservoir pressure wrong)
- Test GOR differs from the model GOR by more than 25% → GAS_BREAKOUT
  (PVT mismatch). Evaluated only when the caller supplies the model GOR;
  a zero model GOR with gas on test also counts (issue #6280).
- Positive skin + model over-predicts test → SCALE_OR_DAMAGE. Evaluated
  only when the caller supplies a skin, for example from
  ``pi_diagnostics.skin_from_pi`` (issue #6280).
- Default → UNKNOWN (investigate field conditions)

``compare`` refuses a record that fails ``validate_test_record`` and a
non-finite model rate (review findings F22 and F24, #7109). A test without
oil has no GOR. The traverse carries gas as oil rate x GOR, so such a test is
compared gas-free when it has no gas and refused when it has gas (F25).

All thresholds are screening heuristics without a published source.

Before a falling PI is read as formation damage, use
``GigoDetector.pre_stimulation_triage`` (issue #3830). It runs the ordered
checks from ``pi_diagnostics``: Pwf source, depletion, mobility,
comparability, then skin, and stops at the first cause found.
"""

from __future__ import annotations

from dataclasses import dataclass, field
from enum import Enum
import math
from typing import Optional, Protocol

from scipy.optimize import brentq

from digitalmodel.production_engineering.ipr_models import liquid_fraction_of_ipr_rate
from digitalmodel.production_engineering.pi_diagnostics import (
    PwfSource,  # noqa: F401  (re-exported for triage callers)
    ReservoirRockFluid,
    TriageCause,  # noqa: F401  (re-exported for triage callers)
    TriageResult,
    TriageThresholds,
    WellTestPoint,
    pre_stimulation_triage,
)
from digitalmodel.production_engineering.test_quality_scorer import (
    ProductionTestRecord,
    validate_test_record,
)
from digitalmodel.production_engineering.vlp_correlations import (
    FlowConditions,
    FluidProperties,
    TubingConfig,
    simplified_homogeneous_pwf,
)


# ---------------------------------------------------------------------------
# Diagnostic causes (physics-based, not statistical)
# ---------------------------------------------------------------------------

class DiagnosticCause(Enum):
    WATERCUT_CHANGE = "watercut_change"
    STABILIZATION = "stabilization_not_reached"
    RESERVOIR_DEPLETION = "reservoir_pressure_wrong"
    GAS_BREAKOUT = "gor_pvt_mismatch"
    SCALE_OR_DAMAGE = "scale_or_formation_damage"
    UNKNOWN = "unknown"


# Thresholds
_DIVERGENCE_FLAG_THRESHOLD = 0.20      # ≥20% divergence → flagged
_HIGH_WATERCUT_FOR_DIAGNOSIS = 0.60    # above this → watercut change likely
_STABILIZATION_RATE_VARIATION = 0.20   # >20% start/end difference → instability
_GOR_MISMATCH_FRACTION = 0.25          # |GOR_test/GOR_model - 1| > 25% → PVT mismatch
_DAMAGE_SKIN_THRESHOLD = 0.0           # skin > 0 → damaged (or scaled) completion


class IprModel(Protocol):
    def flow_rate(self, pwf_psi: float) -> float: ...
    def flowing_pressure(self, q_bopd: float) -> float: ...


# ---------------------------------------------------------------------------
# Result
# ---------------------------------------------------------------------------

@dataclass
class GigoResult:
    """Outcome of model vs. test rate comparison."""

    model_rate_bopd: float
    test_rate_bopd: float
    divergence_fraction: float  # |model - test| / model
    flagged: bool
    likely_causes: list[DiagnosticCause] = field(default_factory=list)
    diagnosis_summary: str = ""


# ---------------------------------------------------------------------------
# Detector
# ---------------------------------------------------------------------------

class GigoDetector:
    """
    Compares model-predicted operating rate against field test rate.

    Solve the IPR/VLP intersection at the measured flowing wellhead pressure.
    Compare total liquid unless the IPR declares rate_basis="oil".
    """

    def compare(
        self,
        test: ProductionTestRecord,
        ipr: IprModel,
        tubing: TubingConfig,
        fluid: FluidProperties,
        whp_psi: float,
        *,
        model_gor_scf_per_bbl: Optional[float] = None,
        skin: Optional[float] = None,
    ) -> GigoResult:
        """
        Compare model prediction with test measurement.

        Args:
            test:       Production test record (has measured rate and pressure)
            ipr:        Calibrated IPR model for this well
            tubing:     Tubing geometry
            fluid:      Fluid PVT properties
            whp_psi:    Wellhead pressure during test (psi)
            model_gor_scf_per_bbl: GOR the model's PVT was built with
                        (scf/STB). None skips the GAS_BREAKOUT check.
            skin:       Completion skin (dimensionless), e.g. from
                        ``pi_diagnostics.skin_from_pi``. None skips the
                        SCALE_OR_DAMAGE check.

        Returns:
            GigoResult with divergence fraction and physics-based diagnosis.

        Raises:
            ValueError: the record fails ``validate_test_record`` (F22), an
                optional input is invalid, or the IPR gives a non-finite
                model rate (F24).
        """
        validate_test_record(test)
        if model_gor_scf_per_bbl is not None and not (
            math.isfinite(model_gor_scf_per_bbl) and model_gor_scf_per_bbl >= 0.0
        ):
            raise ValueError("model_gor_scf_per_bbl must be finite and non-negative")
        if skin is not None and not math.isfinite(skin):
            raise ValueError("skin must be finite")

        # Solve q = IPR(VLP(q)) at the measured water cut and GOR.
        # The traverse carries gas as oil rate x GOR, so a test without oil
        # can only be represented when it also has no gas (GOR is then moot).
        # Measured gas with zero oil would be discarded, so it is refused.
        gor = test.gor_scf_per_bbl
        if gor is None:
            if test.gas_rate_mscfd > 0:
                raise ValueError(
                    "a test with gas but no oil cannot be compared: the traverse "
                    "carries gas as oil rate x GOR and would discard "
                    f"{test.gas_rate_mscfd!r} Mscf/d of measured gas"
                )
            gor = 0.0
        oil_basis = getattr(ipr, "rate_basis", "liquid") == "oil"
        fraction = liquid_fraction_of_ipr_rate(ipr, test.watercut)

        def residual(q: float) -> float:
            flow = FlowConditions(q / fraction, test.watercut, gor)
            pwf = simplified_homogeneous_pwf(flow, tubing, fluid, whp_psi)
            rate = ipr.flow_rate(pwf)
            if isinstance(rate, bool) or not math.isfinite(rate):
                raise ValueError(f"the IPR gave a non-finite model rate, {rate!r} at Pwf {pwf!r} psi")
            return rate - q

        # Approach zero from the flowing side, before friction becomes significant.
        low = 1e-10
        upper = residual(low) + low
        model_rate = brentq(residual, low, upper) if upper > low else 0.0
        test_rate = test.oil_rate_bopd if oil_basis else test.liquid_rate_blpd
        if model_rate <= 0:
            divergence = 1.0
        else:
            divergence = abs(model_rate - test_rate) / model_rate

        flagged = divergence >= _DIVERGENCE_FLAG_THRESHOLD

        causes: list[DiagnosticCause] = []
        summary = ""
        if flagged:
            causes = self._diagnose(
                test,
                model_rate,
                test_rate,
                model_gor_scf_per_bbl=model_gor_scf_per_bbl,
                skin=skin,
            )
            summary = self._build_summary(model_rate, test_rate, divergence, causes)

        return GigoResult(
            model_rate_bopd=model_rate,
            test_rate_bopd=test_rate,
            divergence_fraction=divergence,
            flagged=flagged,
            likely_causes=causes,
            diagnosis_summary=summary,
        )

    def _diagnose(
        self,
        test: ProductionTestRecord,
        model_rate: float,
        test_rate: float,
        *,
        model_gor_scf_per_bbl: Optional[float] = None,
        skin: Optional[float] = None,
    ) -> list[DiagnosticCause]:
        causes: list[DiagnosticCause] = []

        # High watercut → VLP and/or IPR based on wrong fluid properties
        if test.watercut >= _HIGH_WATERCUT_FOR_DIAGNOSIS:
            causes.append(DiagnosticCause.WATERCUT_CHANGE)

        # Unstable rate endpoints → test captured transient, not stabilised deliverability
        if (
            test.rate_start_bopd is not None
            and test.rate_end_bopd is not None
        ):
            avg = (test.rate_start_bopd + test.rate_end_bopd) / 2.0
            if avg > 0:
                variation = abs(test.rate_end_bopd - test.rate_start_bopd) / avg
                if variation > _STABILIZATION_RATE_VARIATION:
                    causes.append(DiagnosticCause.STABILIZATION)

        # Low drawdown → reservoir pressure input to model may be wrong
        if test.static_wellhead_pressure_psi is not None:
            drawdown = (
                test.static_wellhead_pressure_psi - test.flowing_wellhead_pressure_psi
            ) / test.static_wellhead_pressure_psi
            if drawdown < 0.03:
                causes.append(DiagnosticCause.RESERVOIR_DEPLETION)

        # Test GOR differs from the model's PVT GOR → gas breakout / PVT mismatch
        test_gor = test.gor_scf_per_bbl
        if model_gor_scf_per_bbl is not None and test_gor is not None:
            if model_gor_scf_per_bbl == 0.0:
                if test_gor > 0.0:
                    causes.append(DiagnosticCause.GAS_BREAKOUT)
            elif abs(test_gor / model_gor_scf_per_bbl - 1.0) > _GOR_MISMATCH_FRACTION:
                causes.append(DiagnosticCause.GAS_BREAKOUT)

        # Positive skin and model above test → scale or formation damage
        if (
            skin is not None
            and skin > _DAMAGE_SKIN_THRESHOLD
            and test_rate < model_rate
        ):
            causes.append(DiagnosticCause.SCALE_OR_DAMAGE)

        if not causes:
            causes.append(DiagnosticCause.UNKNOWN)

        return causes

    def _build_summary(
        self,
        model_rate: float,
        test_rate: float,
        divergence: float,
        causes: list[DiagnosticCause],
    ) -> str:
        direction = "over-predicts" if model_rate > test_rate else "under-predicts"
        cause_names = [c.value for c in causes]
        return (
            f"Model {direction} test by {divergence:.0%}. "
            f"Model: {model_rate:.0f} bbl/d, Test: {test_rate:.0f} bbl/d. "
            f"Likely causes: {', '.join(cause_names)}."
        )

    def pre_stimulation_triage(
        self,
        current: WellTestPoint,
        previous: WellTestPoint,
        rock_fluid: Optional[ReservoirRockFluid],
        thresholds: TriageThresholds,
    ) -> TriageResult:
        """Ordered checks before a PI fall is attributed to skin (#3830).

        Delegates to ``pi_diagnostics.pre_stimulation_triage``: 1 Pwf source
        and uncertainty, 2 depletion (rate against PI), 3 mobility (water cut
        and GOR), 4 test comparability, 5 skin. Stops at the first cause
        found. All seven thresholds are caller inputs with no defaults.
        """
        return pre_stimulation_triage(current, previous, rock_fluid, thresholds)
