"""Severe non-orthogonality gate for the mesh after the x-y refinement ladder.

ABOUTME: Parses the face-orthogonality lines of a ``checkMesh`` log and fails
closed when the count of severely non-orthogonal faces exceeds a limit the
caller supplies (#2047). The gate runs after the topoSet/refineMesh ladder and
before snappyHexMesh, so a ladder that produced near-tangential hanging-node
faces stops the run before snapping and solving.

Source of the parsed lines: OpenFOAM Foundation, OpenFOAM-11,
``src/OpenFOAM/meshes/polyMesh/polyMeshCheck/polyMeshCheck.C``,
``polyMesh::checkFaceOrthogonality``:
https://github.com/OpenFOAM/OpenFOAM-11/blob/master/src/OpenFOAM/meshes/polyMesh/polyMeshCheck/polyMeshCheck.C

- ``    Mesh non-orthogonality Max: <deg> average: <deg>`` is printed when at
  least one internal face was summed.
- ``   *Number of severely non-orthogonal (> <threshold> degrees) faces: <n>.``
  is printed only when ``n > 0``. Its absence beside a ``Max`` line therefore
  means a count of zero.
- `` ***Number of non-orthogonality errors: <n>.`` is printed for faces at or
  beyond 90 degrees.

The OpenCFD v2312 log in
``docs/reports/issue-1173-kcs-paused-runs/kcs_prod_yplus-mesh-logs/log.checkMesh``
(lines 100-102) uses the same wording.

What this gate does not establish: ``checkMesh`` reports "Mesh OK" with severe
non-orthogonal faces present, because they are a warning class; this gate
covers that gap for the ladder only. It is a mesh-quality screen, not evidence
of solver convergence or physical validity, and the post-snap mesh still needs
its own ``checkMesh``. No limit is built in. The value the issue reports for
one campaign (twice the parent ladder's count) is case evidence, not a
general criterion, so ``max_severe_faces`` is a required input.
"""

from __future__ import annotations

import re
from dataclasses import dataclass
from typing import Optional

__all__ = [
    "LadderMeshGateError",
    "NonOrthogonalityRecord",
    "LadderGateResult",
    "parse_non_orthogonality",
    "evaluate_ladder_gate",
    "validate_max_severe_faces",
]

_MAX_RE = re.compile(
    r"^\s*Mesh non-orthogonality Max:\s*(?P<max>\S+)\s+average:\s*(?P<avg>\S+)\s*$",
    re.MULTILINE,
)
_SEVERE_RE = re.compile(
    r"^\s*\*Number of severely non-orthogonal \(>\s*(?P<threshold>\S+)\s+degrees\)"
    r" faces:\s*(?P<count>\S+?)\.?\s*$",
    re.MULTILINE,
)
_ERROR_RE = re.compile(
    r"^\s*\*\*\*Number of non-orthogonality errors:\s*(?P<count>\S+?)\.?\s*$",
    re.MULTILINE,
)


class LadderMeshGateError(ValueError):
    """The log cannot support a verdict, or the limit is not a valid input."""


@dataclass(frozen=True)
class NonOrthogonalityRecord:
    """Face-orthogonality figures read from one ``checkMesh`` log.

    ``severe_threshold_deg`` is ``None`` when no severe line was printed (the
    count is then zero and the threshold is not stated in the log).
    """

    max_deg: float
    average_deg: float
    severe_faces: int
    severe_threshold_deg: Optional[float]
    error_faces: int


@dataclass(frozen=True)
class LadderGateResult:
    """Verdict of the post-ladder severe-face gate."""

    record: NonOrthogonalityRecord
    max_severe_faces: int
    passed: bool

    @property
    def message(self) -> str:
        r = self.record
        threshold = (
            f"> {r.severe_threshold_deg:g} deg"
            if r.severe_threshold_deg is not None
            else "threshold not printed; count 0"
        )
        verdict = "PASS" if self.passed else "FAIL"
        return (
            f"ladder severe-face gate {verdict}: {r.severe_faces} severely "
            f"non-orthogonal faces ({threshold}) against limit "
            f"{self.max_severe_faces}; {r.error_faces} non-orthogonality "
            f"errors; max {r.max_deg:g} deg, average {r.average_deg:g} deg"
        )


def _one(pattern: re.Pattern[str], text: str, what: str) -> Optional[re.Match[str]]:
    matches = list(pattern.finditer(text))
    if len(matches) > 1:
        raise LadderMeshGateError(
            f"checkMesh log reports the {what} line {len(matches)} times; "
            "one mesh check per log is required"
        )
    return matches[0] if matches else None


def _finite_float(raw: str, what: str) -> float:
    try:
        value = float(raw)
    except ValueError as exc:
        raise LadderMeshGateError(f"{what} is not a number: {raw!r}") from exc
    if value != value or value in (float("inf"), float("-inf")):
        raise LadderMeshGateError(f"{what} is not finite: {raw!r}")
    return value


def _count(raw: str, what: str) -> int:
    if not raw.isdigit():
        raise LadderMeshGateError(f"{what} is not a non-negative integer: {raw!r}")
    return int(raw)


def parse_non_orthogonality(log_text: str) -> NonOrthogonalityRecord:
    """Read the face-orthogonality figures from a ``checkMesh`` log.

    Raises :class:`LadderMeshGateError` when the ``Max`` line is missing (the
    check did not run or the log is truncated), when a line repeats, or when a
    figure is not a finite number. A missing severe line is read as zero only
    because the ``Max`` line proves the check ran; see the module docstring.
    """
    if not isinstance(log_text, str):
        raise LadderMeshGateError("checkMesh log text must be a string")
    max_match = _one(_MAX_RE, log_text, "'Mesh non-orthogonality Max'")
    if max_match is None:
        raise LadderMeshGateError(
            "checkMesh log has no 'Mesh non-orthogonality Max' line; the "
            "face-orthogonality check did not run or the log is incomplete"
        )
    max_deg = _finite_float(max_match["max"], "maximum non-orthogonality")
    average_deg = _finite_float(max_match["avg"], "average non-orthogonality")

    severe_match = _one(_SEVERE_RE, log_text, "severely non-orthogonal")
    if severe_match is None:
        severe_faces, threshold = 0, None
    else:
        severe_faces = _count(severe_match["count"], "severe-face count")
        threshold = _finite_float(severe_match["threshold"], "severe threshold")

    error_match = _one(_ERROR_RE, log_text, "non-orthogonality errors")
    error_faces = (
        0 if error_match is None
        else _count(error_match["count"], "non-orthogonality error count")
    )
    return NonOrthogonalityRecord(
        max_deg=max_deg,
        average_deg=average_deg,
        severe_faces=severe_faces,
        severe_threshold_deg=threshold,
        error_faces=error_faces,
    )


def validate_max_severe_faces(max_severe_faces: object) -> int:
    """Return the limit as an int, refusing booleans, negatives and non-ints."""
    if isinstance(max_severe_faces, bool) or not isinstance(max_severe_faces, int):
        raise LadderMeshGateError(
            "max_severe_faces must be a non-negative integer, got "
            f"{max_severe_faces!r}"
        )
    if max_severe_faces < 0:
        raise LadderMeshGateError(
            f"max_severe_faces must be non-negative, got {max_severe_faces}"
        )
    return max_severe_faces


def evaluate_ladder_gate(log_text: str, max_severe_faces: int) -> LadderGateResult:
    """Gate the ladder mesh on its severe non-orthogonal face count.

    Passes when ``severe_faces <= max_severe_faces`` and there are no
    non-orthogonality errors (faces at or beyond 90 degrees). An unreadable
    log raises rather than passing.
    """
    limit = validate_max_severe_faces(max_severe_faces)
    record = parse_non_orthogonality(log_text)
    passed = record.severe_faces <= limit and record.error_faces == 0
    return LadderGateResult(record=record, max_severe_faces=limit, passed=passed)
