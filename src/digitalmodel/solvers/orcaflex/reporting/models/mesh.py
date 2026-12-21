from pydantic import BaseModel, Field
from typing import List, Optional

# Adjacent segment length ratio limit used by the extractors and the mesh chart.
MESH_ADJACENT_RATIO_LIMIT = 3.0


class SegmentData(BaseModel):
    """Information about a single mesh segment."""
    arc_length_m: float
    length_m: float


class MeshQualityData(BaseModel):
    """Quality metrics for the finite element mesh."""
    max_adjacent_ratio: float
    worst_ratio_arc_length_m: float
    verdict: str = Field(..., description="PASS, WARNING, or FAIL")
    adjacent_ratios: List[float] = Field(default_factory=list)

    @property
    def derived_verdict(self) -> str:
        """Verdict from the ratio: PASS below the limit, WARNING otherwise."""
        return "PASS" if self.max_adjacent_ratio < MESH_ADJACENT_RATIO_LIMIT else "WARNING"

    @property
    def has_conflict(self) -> bool:
        """True when a supplied PASS contradicts a ratio at or above the limit,
        or a supplied WARNING/FAIL is given for a ratio below it."""
        supplied_pass = self.verdict.strip().upper() == "PASS"
        return supplied_pass != (self.derived_verdict == "PASS")

    @property
    def shown_verdict(self) -> str:
        """Verdict shown in the report: never PASS when the ratio disagrees."""
        if self.has_conflict and self.verdict.strip().upper() == "PASS":
            return self.derived_verdict
        return self.verdict


class MeshData(BaseModel):
    """Mesh discretization summary."""
    total_segment_count: int
    segments: List[SegmentData] = Field(default_factory=list)
    quality: Optional[MeshQualityData] = None
