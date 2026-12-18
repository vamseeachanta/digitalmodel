"""Hand-off from the #3843 interior-drain screening to rectifier sizing.

Issue #3843 item 5. The full-precision two-sided current from
``pipeline_attenuation.drain_point_spacing`` becomes ``total_current_A`` of
``iccp_design.rectifier_sizing``; that lumped circuit is used unchanged.
Every circuit resistance, the back EMF and the voltage safety factor are
caller inputs with no defaults. The result stays screening-only: no
protection criterion, terminal drain or multiple-drain aggregation applies.
"""

import math
from dataclasses import asdict, dataclass, field

from pydantic import ValidationError

from digitalmodel.cathodic_protection.iccp_design import (
    RectifierSizingInput,
    RectifierSizingResult,
    rectifier_sizing,
)
from digitalmodel.cathodic_protection.pipeline_attenuation import (
    AttenuationValidationError,
    ScreeningResult,
    SpacingResult,
)


@dataclass(frozen=True)
class DrainRectifierResult(ScreeningResult):
    """Interior-drain spacing with the rectifier sized for its current."""

    assumptions: tuple[str, ...] = field(init=False, default=(
        "uniform coating", "constant linear leakage", "remote earth",
        "one interior drain between equal drains; terminal drains not covered",
        "lumped rectifier circuit of iccp_design.rectifier_sizing"))
    spacing: SpacingResult
    sizing_input: RectifierSizingInput
    sizing: RectifierSizingResult

    def to_dict(self) -> dict:
        """JSON-ready record of the screening context, inputs and sizing."""
        return dict(status=self.status, assumptions=list(self.assumptions),
                    equation_basis=self.equation_basis, spacing=asdict(self.spacing),
                    sizing_input=self.sizing_input.model_dump(),
                    sizing=self.sizing.model_dump())


def size_interior_drain_rectifier(
    spacing: SpacingResult, *, ground_bed_resistance_ohm: float,
    structure_coating_resistance_ohm: float, cable_resistance_ohm: float,
    back_emf_V: float, safety_factor: float,
) -> DrainRectifierResult:
    """Size the rectifier of one interior drain point from its spacing result.

    Resistances are in ohm, back EMF in V and the voltage safety factor is
    dimensionless; ``rectifier_sizing`` keeps its own bounds on each.
    """
    if not isinstance(spacing, SpacingResult):
        raise AttenuationValidationError("spacing must be a drain_point_spacing result")
    circuit = dict(ground_bed_resistance_ohm=ground_bed_resistance_ohm,
                   structure_coating_resistance_ohm=structure_coating_resistance_ohm,
                   cable_resistance_ohm=cable_resistance_ohm,
                   back_emf_V=back_emf_V, safety_factor=safety_factor)
    for name, value in circuit.items():
        if not math.isfinite(value):
            raise AttenuationValidationError(f"{name} must be finite")
    try:
        sizing_input = RectifierSizingInput(
            total_current_A=spacing.interior_drain_current_A, **circuit)
    except ValidationError as error:
        raise AttenuationValidationError(
            f"rectifier sizing input rejected: {error.errors()[0]['loc']}") from error
    return DrainRectifierResult(spacing=spacing, sizing_input=sizing_input,
                                sizing=rectifier_sizing(sizing_input))
