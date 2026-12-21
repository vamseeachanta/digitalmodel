from pydantic import BaseModel, Field, model_validator
from typing import List, Optional, Dict

from digitalmodel.common.limits import within_limit


class UtilizationData(BaseModel):
    """Result of a single engineering design check."""
    name: str
    value: Optional[float] = None
    allowable: Optional[float] = None
    uc: float = Field(..., description="Utilization Ratio (value / allowable)")
    pass_fail: Optional[bool] = None
    derived_pass_fail: Optional[bool] = None
    location_arc_m: Optional[float] = None
    load_case: Optional[str] = None

    @model_validator(mode='after')
    def set_pass_fail(self) -> 'UtilizationData':
        self.derived_pass_fail = (within_limit(self.uc, 1.0))
        if self.pass_fail is None:
            self.pass_fail = self.derived_pass_fail
        return self

    @property
    def shown_pass(self) -> bool:
        """Status shown in the report.

        A check passes only when the supplied verdict and the utilisation
        agree: a utilisation above 1.0 is never shown as passed, and a
        supplied FAIL is kept.
        """
        return bool(self.pass_fail) and bool(self.derived_pass_fail)

    @property
    def has_conflict(self) -> bool:
        """Determines if the provided pass_fail contradicts the derived value."""
        if self.derived_pass_fail is None:
            return False
        return self.pass_fail != self.derived_pass_fail


class DesignCheckData(BaseModel):
    """Collection of design check results."""
    code: str = Field(..., description="Design code(s) used, e.g., API RP 2RD")
    checks: List[UtilizationData] = Field(default_factory=list)
    safety_factors: Optional[Dict[str, float]] = None
    
    @property
    def overall_pass(self) -> Optional[bool]:
        """True only if every check passes on both its verdict and its utilisation.

        No overall pass while any check has a conflict between its supplied
        verdict and its utilisation (#4960). Returns None if no checks are
        present.
        """
        if not self.checks:
            return None
        return all(check.shown_pass for check in self.checks)

    @property
    def conflict_count(self) -> int:
        """Number of checks whose supplied verdict contradicts the utilisation."""
        return sum(1 for check in self.checks if check.has_conflict)
