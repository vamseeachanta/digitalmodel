"""Synthetic linear-elastic utilization pilot from PR #5585, section 3, step 10."""

from math import isfinite
from typing import Literal, Self

from pydantic import model_validator

from digitalmodel.solvers.calculix.stress_linearization import equivalent

from .catalog import DesignSection, NominalSection
from .convergence import ConvergenceResult
from .schema import Allowable, EvidenceStatus, EvidenceText, _Record

Tensor = tuple[float, float, float, float, float, float]
PILOT_SECTION = DesignSection(
    nominal=NominalSection(od_mm=100, nominal_wall_mm=5.000),
    mill_deduction_mm=0.000,
    corrosion_allowance_mm=1.000,
)


class TensorResponse(_Record):
    """Signed xx, yy, zz, xy, yz, zx at the same synthetic station and frame."""

    stress_mpa: Tensor
    source: EvidenceText
    evidence: Literal["synthetic formula"] | ConvergenceResult

    @model_validator(mode="after")
    def check_evidence(self) -> Self:
        if isinstance(self.evidence, ConvergenceResult):
            if self.evidence.status != EvidenceStatus.NUMERICALLY_CONVERGED:
                raise ValueError(f"response not converged: {self.evidence.stop_reason}")
        return self


class CurvePoint(_Record):
    load_factor: float
    stress_mpa: Tensor
    mises_mpa: float
    utilization: float
    margin_mpa: float


class SyntheticCurve(_Record):
    """One fixed section and load ray. No lookup by size or design qualification."""

    pressure: TensorResponse
    per_lambda: TensorResponse
    limit: Allowable
    kind: Literal["synthetic"] = "synthetic"
    location: Literal["synthetic section"] = "synthetic section"
    classification: Literal["not established"] = "not established"
    design_status: Literal["not established"] = "not established"
    uncertainty: Literal["not established"] = "not established"
    valid_range: Literal["0 <= lambda <= 2"] = "0 <= lambda <= 2"

    @property
    def qualification_gaps(self) -> tuple[str, ...]:
        """Capabilities outside this synthetic pilot."""
        return (
            "native multi-load responses",
            "classification review",
            "standard-size design curves",
            "finite-stiffener models",
            "arbitrary six-axis nozzle loads",
            "curved stress classification lines",
            "nonlinear code methods",
            "production size atlas",
        )

    def at(self, load_factor: float) -> CurvePoint:
        if not isfinite(load_factor) or not 0 <= load_factor <= 2:
            raise ValueError(f"extrapolation forbidden, require {self.valid_range}")
        # Combine signed components before computing the invariant.
        stress = tuple(
            p + load_factor * r
            for p, r in zip(
                self.pressure.stress_mpa, self.per_lambda.stress_mpa, strict=True
            )
        )
        mises = float(equivalent(stress)[0])
        return CurvePoint(
            load_factor=load_factor,
            stress_mpa=stress,
            mises_mpa=mises,
            utilization=mises / self.limit.mpa,
            margin_mpa=self.limit.mpa - mises,
        )


def pilot_curve() -> SyntheticCurve:
    """The two terms are prescribed by hand, with no simulated mesh history."""
    source = "PR #5585, section 3, step 10 (illustrative)"
    return SyntheticCurve(
        pressure=TensorResponse(
            stress_mpa=(20, 0, 0, 0, 0, 0), source=source, evidence="synthetic formula"
        ),
        per_lambda=TensorResponse(
            stress_mpa=(40, 0, 0, 0, 0, 0), source=source, evidence="synthetic formula"
        ),
        limit=Allowable(value=100, unit="MPa", provenance=source),
    )
