"""Continuous ahead capacity for one tug aligned against the resultant load."""

from dataclasses import dataclass

from digitalmodel.common.limits import within_limit

from ._validation import efficiency as check_efficiency
from ._validation import nonnegative, positive


@dataclass(frozen=True)
class BollardPullCheck:
    required_bp_n: float
    effective_pull_n: float
    margin_n: float

    @property
    def adequate(self) -> bool:
        return within_limit(self.effective_pull_n - self.margin_n, self.effective_pull_n)


def check_bollard_pull(
    *, continuous_bp_n: float, efficiency: float, required_pull_n: float
) -> BollardPullCheck:
    """DNV-ST-N001 (Dec 2023) §11.12.2.8 for one specified load case.

    Supply the continuous static rating and the fraction available under
    tow. Include all relevant resistances in the horizontal pull demand.
    """
    positive(continuous_bp_n=continuous_bp_n)
    nonnegative(required_pull_n=required_pull_n)
    efficiency = check_efficiency(efficiency)
    effective = continuous_bp_n * efficiency
    return BollardPullCheck(
        required_pull_n / efficiency, effective, effective - required_pull_n
    )
