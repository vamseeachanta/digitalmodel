"""Free-surface phase-volume conservation gate for VoF solver logs (#2041).

A free-surface case with a mis-specified boundary can gain or lose water,
run to its iteration cap and still report a plausible force. The VoF alpha
equation prints the domain volume-weighted mean of the phase fraction on
every alpha solve, for example (OpenFOAM.com ``interFoam``)::

    Phase-1 volume fraction = 0.813428  Min(alpha.water) = 0  Max(alpha.water) = 1

Source locator: ``applications/solvers/multiphase/VoF/alphaEqn.H`` in the
OpenFOAM.com tree, as recorded in the #2041 correction comment. Some
distributions print the field name instead of ``Phase-1``; the label in
front of ``volume fraction`` is recorded, not interpreted.

The gate reads that quantity back from the log, keeps the last value per
``Time =`` step (the value after the final alpha corrector), and compares
the drift over an analysis window with a tolerance the caller states.

Scope and limits:

- The printed value is a volume-weighted mean over the mesh. It is a
  conserved-volume measure only on a mesh whose total volume is constant.
  The gate does not establish that property; the caller does.
- An inflow/outflow case (towing tank, wave flume) holds its water volume
  only on average; transient wave generation changes it. The tolerance and
  the analysis window are therefore inputs, with no default, because no
  single value applies across case classes.
- The gate says *that* the case gains or loses water, not *where*. A
  per-patch flux ledger (``surfaceFieldValue`` sum of ``alphaPhi`` on each
  open patch) is out of scope here.
- Min/Max alpha are recorded for the report; boundedness is not gated.

Verdicts: ``PASS`` (max drift <= tolerance), ``FAIL`` (max drift above
tolerance), ``NOT_EVALUATED`` (fewer than two steps in the window, or a
zero reference fraction). A ``NOT_EVALUATED`` result is not a pass.

The drift test is the shared ``relative_error`` operator of
:mod:`digitalmodel.infrastructure.analysis_criteria` (NIST DLMF 1.2.8, eq.
3.1.9), comparator ``<=`` (inclusive), limit ``tolerance_pct / 100``,
evaluated in exact arithmetic on the written decimals of each printed
fraction (#8981). The criterion record at the step of maximum drift is
returned as ``criterion``. A reference fraction of zero or below is still
refused before the operator is called.

CLI::

    python -m digitalmodel.solvers.openfoam.phase_volume_gate log.interFoam \\
        --tolerance-pct 0.1 [--start-time 10] [--json out.json]

Exit status: 0 for PASS, 1 for FAIL, 2 for NOT_EVALUATED or a parse error.
"""

from __future__ import annotations

import argparse
import json
import math
import re
import sys
from dataclasses import asdict, dataclass
from decimal import Decimal
from fractions import Fraction
from pathlib import Path
from typing import Sequence

from digitalmodel.infrastructure.analysis_criteria import Criterion, Quantity

_NUMBER = r"[+-]?(?:\d+(?:\.\d*)?|\.\d+)(?:[eE][+-]?\d+)?|nan|-?inf"
_TIME = re.compile(rf"^\s*Time\s*=\s*({_NUMBER})\s*s?\s*$")
_PHASE = re.compile(
    rf"^\s*(?P<label>\S+)\s+volume fraction\s*=\s*(?P<frac>{_NUMBER})"
    rf"(?:\s+Min\((?P<field>[^)]+)\)\s*=\s*(?P<min>{_NUMBER})"
    rf"\s+Max\([^)]+\)\s*=\s*(?P<max>{_NUMBER}))?"
)

PASS = "PASS"
FAIL = "FAIL"
NOT_EVALUATED = "NOT_EVALUATED"

# The volume fraction is dimensionless; the operator compares it in unit "1".
_FRACTION_UNIT = "1"
_TOLERANCE_SOURCE = "tolerance_pct stated by the caller (no default; see module docstring)"


class PhaseVolumeLogError(ValueError):
    """Raised when a log cannot be read as one continuous VoF run."""


@dataclass(frozen=True)
class PhaseVolumeSample:
    """Last phase-volume print of one solver time step."""

    time: float
    fraction: float
    alpha_min: float | None
    alpha_max: float | None


@dataclass(frozen=True)
class PhaseVolumeGateResult:
    """Outcome of the conservation gate over one analysis window."""

    status: str
    reason: str
    tolerance_pct: float
    start_time: float | None
    n_steps: int
    label: str | None
    field: str | None
    reference_time: float | None
    reference_fraction: float | None
    final_time: float | None
    final_fraction: float | None
    final_drift_pct: float | None
    max_drift_pct: float | None
    max_drift_time: float | None
    alpha_min: float | None
    alpha_max: float | None
    criterion: dict | None = None

    def to_dict(self) -> dict:
        return asdict(self)


def _finite(text: str, what: str, line_no: int) -> float:
    value = float(text)
    if not math.isfinite(value):
        raise PhaseVolumeLogError(f"line {line_no}: non-finite {what} {text!r}")
    return value


def parse_phase_volume_history(
    log_text: str,
) -> tuple[list[PhaseVolumeSample], str | None, str | None]:
    """Return per-step samples, the printed label and the alpha field name.

    Only prints that follow a ``Time =`` line are used; the last print in a
    step wins. Steps without a print are skipped. A ``Time`` that does not
    increase (for example, concatenated restart logs) raises
    :class:`PhaseVolumeLogError`, as does a non-finite printed value or a
    change of label or field part-way through the log.
    """
    samples: list[PhaseVolumeSample] = []
    label: str | None = None
    field: str | None = None
    current_time: float | None = None
    pending: PhaseVolumeSample | None = None

    for line_no, line in enumerate(log_text.splitlines(), start=1):
        m_time = _TIME.match(line)
        if m_time:
            t = _finite(m_time.group(1), "Time", line_no)
            if current_time is not None and t <= current_time:
                raise PhaseVolumeLogError(
                    f"line {line_no}: Time {t:g} does not increase after "
                    f"{current_time:g}; pass one continuous solver log"
                )
            if pending is not None:
                samples.append(pending)
            pending = None
            current_time = t
            continue
        m_phase = _PHASE.match(line)
        if not m_phase or current_time is None:
            continue
        this_label = m_phase.group("label")
        this_field = m_phase.group("field")
        if label is None:
            label = this_label
        elif this_label != label:
            raise PhaseVolumeLogError(
                f"line {line_no}: phase label changed from {label!r} to "
                f"{this_label!r}; the gate tracks one phase"
            )
        if this_field is not None:
            if field is None:
                field = this_field
            elif this_field != field:
                raise PhaseVolumeLogError(
                    f"line {line_no}: alpha field changed from {field!r} to "
                    f"{this_field!r}"
                )
        pending = PhaseVolumeSample(
            time=current_time,
            fraction=_finite(m_phase.group("frac"), "volume fraction", line_no),
            alpha_min=(
                _finite(m_phase.group("min"), "Min(alpha)", line_no)
                if m_phase.group("min") is not None
                else None
            ),
            alpha_max=(
                _finite(m_phase.group("max"), "Max(alpha)", line_no)
                if m_phase.group("max") is not None
                else None
            ),
        )
    if pending is not None:
        samples.append(pending)
    return samples, label, field


def _validate_tolerance(tolerance_pct: float) -> float:
    try:
        tol = float(tolerance_pct)
    except (TypeError, ValueError) as exc:
        raise ValueError(
            f"tolerance_pct must be a number, got {tolerance_pct!r}"
        ) from exc
    if not math.isfinite(tol) or tol <= 0.0:
        raise ValueError(f"tolerance_pct must be finite and > 0, got {tolerance_pct!r}")
    return tol


def _exact(value: float) -> Decimal:
    """The shortest decimal text of a float, as the log wrote it (0.813428, not 0.81342799...)."""
    return Decimal(repr(float(value)))


def _drift_criterion(tol: float, source: str) -> Criterion:
    """Shared relative_error criterion; the percent tolerance becomes a fraction limit."""
    limit = Quantity(Fraction(_exact(tol)) / 100, "1")
    return Criterion("relative_error", "<=", _FRACTION_UNIT, limit, source)


def evaluate_phase_volume(
    samples: Sequence[PhaseVolumeSample],
    tolerance_pct: float,
    *,
    start_time: float | None = None,
    label: str | None = None,
    field: str | None = None,
    tolerance_source: str = _TOLERANCE_SOURCE,
) -> PhaseVolumeGateResult:
    """Gate the relative drift of the phase fraction over the window.

    The reference is the first step at or after ``start_time`` (the first
    step of the log when ``start_time`` is None). Drift at each step is the
    shared ``relative_error`` ``|f - f_ref| / |f_ref|``, reported in percent;
    the gate fails when its maximum over the window exceeds ``tolerance_pct``
    (inclusive pass). ``tolerance_source`` states where the tolerance comes
    from and is kept in the criterion record.
    """
    tol = _validate_tolerance(tolerance_pct)
    if not isinstance(tolerance_source, str):
        raise ValueError(f"tolerance_source must be text, got {tolerance_source!r}")
    criterion = _drift_criterion(tol, tolerance_source.strip())
    if start_time is not None and not math.isfinite(float(start_time)):
        raise ValueError(f"start_time must be finite, got {start_time!r}")
    window = [s for s in samples if start_time is None or s.time >= start_time]

    def result(status: str, reason: str, **values) -> PhaseVolumeGateResult:
        base = dict(
            tolerance_pct=tol,
            start_time=start_time,
            n_steps=len(window),
            label=label,
            field=field,
            reference_time=None,
            reference_fraction=None,
            final_time=None,
            final_fraction=None,
            final_drift_pct=None,
            max_drift_pct=None,
            max_drift_time=None,
            alpha_min=None,
            alpha_max=None,
        )
        base.update(values)
        return PhaseVolumeGateResult(status=status, reason=reason, **base)

    if len(window) < 2:
        return result(
            NOT_EVALUATED,
            f"{len(window)} time step(s) with a phase-volume print in the "
            "window; at least 2 are needed",
        )
    ref = window[0]
    if ref.fraction <= 0.0:
        return result(
            NOT_EVALUATED,
            f"reference phase fraction is {ref.fraction:g}; relative drift "
            "is undefined",
            reference_time=ref.time,
            reference_fraction=ref.fraction,
        )

    reference = Quantity(_exact(ref.fraction), _FRACTION_UNIT)
    checks = [
        criterion.evaluate(Quantity(_exact(s.fraction), _FRACTION_UNIT), reference)
        for s in window
    ]
    i_max = max(range(len(checks)), key=lambda i: checks[i].metric)
    drifts = [float(c.metric * 100) for c in checks]
    mins = [s.alpha_min for s in window if s.alpha_min is not None]
    maxs = [s.alpha_max for s in window if s.alpha_max is not None]
    final = window[-1]
    passed = checks[i_max].status == PASS
    reason = (
        f"max phase-volume drift {drifts[i_max]:.4g} % at Time {window[i_max].time:g} "
        f"{'<=' if passed else '>'} tolerance {tol:g} %"
    )
    return result(
        PASS if passed else FAIL,
        reason,
        reference_time=ref.time,
        reference_fraction=ref.fraction,
        final_time=final.time,
        final_fraction=final.fraction,
        final_drift_pct=drifts[-1],
        max_drift_pct=drifts[i_max],
        max_drift_time=window[i_max].time,
        alpha_min=min(mins) if mins else None,
        alpha_max=max(maxs) if maxs else None,
        criterion=checks[i_max].to_record(),
    )


def check_log(
    log: Path | str,
    tolerance_pct: float,
    *,
    start_time: float | None = None,
    tolerance_source: str = _TOLERANCE_SOURCE,
) -> PhaseVolumeGateResult:
    """Parse a solver log file and evaluate the conservation gate."""
    text = Path(log).read_text(encoding="utf-8", errors="replace")
    samples, label, field = parse_phase_volume_history(text)
    return evaluate_phase_volume(
        samples,
        tolerance_pct,
        start_time=start_time,
        label=label,
        field=field,
        tolerance_source=tolerance_source,
    )


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(
        prog="python -m digitalmodel.solvers.openfoam.phase_volume_gate",
        description="Fail a VoF run whose phase volume drifts beyond a stated tolerance.",
    )
    parser.add_argument("log", type=Path, help="solver log, e.g. log.interFoam")
    parser.add_argument(
        "--tolerance-pct",
        type=float,
        required=True,
        help="allowed max relative drift of the phase fraction, percent (no default)",
    )
    parser.add_argument(
        "--start-time", type=float, default=None, help="start of the analysis window"
    )
    parser.add_argument(
        "--tolerance-source",
        default=_TOLERANCE_SOURCE,
        help="where the tolerance comes from; recorded with the criterion",
    )
    parser.add_argument(
        "--json", type=Path, default=None, help="write the result as JSON"
    )
    args = parser.parse_args(argv)
    try:
        res = check_log(
            args.log,
            args.tolerance_pct,
            start_time=args.start_time,
            tolerance_source=args.tolerance_source,
        )
    except (OSError, ValueError) as exc:
        print(f"phase-volume gate: ERROR: {exc}", file=sys.stderr)
        return 2
    if args.json is not None:
        args.json.write_text(
            json.dumps(res.to_dict(), indent=2) + "\n", encoding="utf-8"
        )
    print(f"phase-volume gate: {res.status}: {res.reason}")
    return {PASS: 0, FAIL: 1}.get(res.status, 2)


if __name__ == "__main__":  # pragma: no cover
    raise SystemExit(main())
