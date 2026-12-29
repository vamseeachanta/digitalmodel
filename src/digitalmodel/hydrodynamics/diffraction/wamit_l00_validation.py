"""Automated WAMIT validation runner for the L00 OrcaWave cases (#1701).

Submits the ten L00 ``spec.yml`` cases as one batch, compares each result
with the WAMIT reference data per DOF, applies tolerance bands and writes a
Markdown and an HTML report.

Criterion. For each quantity (added mass diagonal, damping diagonal, RAO
magnitude) the deviation is the maximum absolute difference over the
overlapping frequencies, normalised by the peak absolute reference value of
that quantity. RAO magnitudes are compared heading by heading, so each reference
heading must be in the calculated set; RAO phase is not compared. Normalising by
the peak avoids a division by near-zero reference values at the ends of the
frequency range. A DOF passes when the
deviation does not exceed the band in :class:`ToleranceBands`. The default
bands (2 % added mass, 5 % damping, 5 % RAO magnitude) are screening bands
taken from issue #1701. They are not derived from a measured uncertainty
budget, and a PASS here does not establish accuracy beyond that band.

Statuses: ``PASS``, ``FAIL``, ``NULL`` (reference and calculated values are
both zero, within ``ToleranceBands.null_abs_floor``, for the whole quantity),
``NOT_ESTABLISHED`` (reference or solver data missing, placeholder or
non-finite, or the overlap does not cover the reference frequency range, so no
comparison exists) and ``NOT_RUN`` (solver did not return results).

Coverage. A comparison is made only when at least
``ToleranceBands.min_reference_coverage`` of the reference frequencies lie in
the overlap with the calculated range and the overlap holds at least
``ToleranceBands.min_points`` reference frequencies. A zero reference with a
calculated magnitude above ``null_abs_floor`` is a FAIL.
"""
from __future__ import annotations

import html
from dataclasses import dataclass, field
from pathlib import Path
from typing import Callable, Dict, List, Optional, Sequence

import numpy as np
import yaml

from digitalmodel.hydrodynamics.diffraction.output_schemas import (
    DOF,
    DiffractionResults,
)

from digitalmodel.hydrodynamics.diffraction.output_validator import _rao_unit_factor

L00_CASE_IDS: tuple = (
    "2.1", "2.2", "2.3", "2.6", "2.7", "2.8", "2.9", "3.1", "3.2", "3.3",
)

DEFAULT_BASE_DIR = Path("docs/domains/orcawave/L00_validation_wamit")

PASS, FAIL, NULL = "PASS", "FAIL", "NULL"
NOT_ESTABLISHED, NOT_RUN = "NOT_ESTABLISHED", "NOT_RUN"

_ZERO = 1e-12

PHASE_NOTE = "RAO phase NOT_EVALUATED: only magnitudes are compared"


@dataclass(frozen=True)
class ToleranceBands:
    """Per-quantity tolerance, in percent of the peak reference value."""

    added_mass_pct: float = 2.0
    damping_pct: float = 5.0
    rao_pct: float = 5.0
    overrides: Dict[str, float] = field(default_factory=dict)
    # Absolute floor (native units of the quantity) below which a calculated
    # value is treated as zero when the reference is zero (D2-04).
    null_abs_floor: float = 1e-6
    # Fraction of reference frequencies the overlap must cover, and minimum
    # number of compared reference frequencies (D2-06).
    min_reference_coverage: float = 0.9
    min_points: int = 3

    def for_quantity(self, quantity: str, dof: str) -> float:
        key = f"{quantity}:{dof}"
        if key in self.overrides:
            return self.overrides[key]
        return {
            "added_mass": self.added_mass_pct,
            "damping": self.damping_pct,
            "rao": self.rao_pct,
        }[quantity]


@dataclass
class DofComparison:
    quantity: str  # added_mass | damping | rao
    dof: str
    status: str
    deviation_pct: Optional[float] = None
    tolerance_pct: Optional[float] = None
    n_points: int = 0
    note: str = ""


@dataclass
class CaseValidation:
    case_id: str
    status: str
    rows: List[DofComparison] = field(default_factory=list)
    note: str = ""

    @property
    def counts(self) -> Dict[str, int]:
        out: Dict[str, int] = {}
        for r in self.rows:
            out[r.status] = out.get(r.status, 0) + 1
        return out


def _columns(values) -> np.ndarray:
    values = np.asarray(values, float)
    return values[:, None] if values.ndim == 1 else values


def _peak_deviation_pct(freq_a, a, freq_b, b, *, min_coverage=0.0, min_points=1):
    """Return (deviation %, n points) of ``a`` against reference ``b``.

    Returns ``(None, n)`` when the overlap holds fewer than ``min_points``
    reference frequencies or less than ``min_coverage`` of them.
    """
    # One column per heading; a matrix diagonal has a single column.
    fa, a = np.asarray(freq_a, float), _columns(a)
    fb, b = np.asarray(freq_b, float), _columns(b)
    ia, ib = np.argsort(fa), np.argsort(fb)
    fa, a, fb, b = fa[ia], a[ia], fb[ib], b[ib]
    lo, hi = max(fa[0], fb[0]), min(fa[-1], fb[-1])
    if hi < lo:
        return None, 0
    common = fb[(fb >= lo - 1e-9) & (fb <= hi + 1e-9)]
    if common.size == 0:
        return None, 0
    if common.size < min_points or common.size < min_coverage * fb.size:
        return None, int(common.size)
    a_i = np.column_stack([np.interp(common, fa, col) for col in a.T])
    b_i = np.column_stack([np.interp(common, fb, col) for col in b.T])
    peak = float(np.max(np.abs(b)))
    if peak < _ZERO:
        return None, int(common.size)
    return float(np.max(np.abs(a_i - b_i)) / peak * 100.0), int(common.size)


def _compare_series(quantity, dof, f_calc, calc, f_ref, ref, bands):
    tol = bands.for_quantity(quantity, dof)
    ref = np.asarray(ref, float)
    if not np.all(np.isfinite(ref)) or not np.all(np.isfinite(np.asarray(calc, float))):
        return DofComparison(quantity, dof, NOT_ESTABLISHED, tolerance_pct=tol,
                             note="non-finite values in the data")
    if np.max(np.abs(ref)) < _ZERO:
        # D2-04: a zero reference does not exempt the calculated values.
        calc_peak = float(np.max(np.abs(np.asarray(calc, float)), initial=0.0))
        if calc_peak > bands.null_abs_floor:
            return DofComparison(
                quantity, dof, FAIL, tolerance_pct=tol, n_points=int(ref.size),
                note=(f"reference is zero but max |calculated| = {calc_peak:.6g} "
                      f"exceeds the null floor {bands.null_abs_floor:g}"))
        return DofComparison(quantity, dof, NULL, tolerance_pct=tol,
                             n_points=int(ref.shape[0]),
                             note="reference and calculated values are zero "
                                  "over the whole range")
    dev, n = _peak_deviation_pct(
        f_calc, calc, f_ref, ref,
        min_coverage=bands.min_reference_coverage, min_points=bands.min_points)
    if dev is None:
        n_ref = int(np.asarray(f_ref).size)
        return DofComparison(
            quantity, dof, NOT_ESTABLISHED, tolerance_pct=tol, n_points=n,
            note=(f"overlap covers {n} of {n_ref} reference frequencies; "
                  f"coverage of {bands.min_reference_coverage:.0%} and at "
                  f"least {bands.min_points} points is required"))
    return DofComparison(quantity, dof, PASS if dev <= tol else FAIL,
                         deviation_pct=dev, tolerance_pct=tol, n_points=n)


def _matrix_series(mset, i):
    freqs = [float(m.frequency) for m in mset.matrices]
    return freqs, [float(m.matrix[i, i]) for m in mset.matrices]


def _rao_series(rao_set, dof):
    """Return frequencies, headings and magnitude [frequency, heading]."""
    comp = rao_set.get_component(dof)
    mag = np.asarray(comp.magnitude, float)
    freqs = np.asarray(comp.frequencies.values, float)
    headings = np.asarray(comp.headings.values, float)
    if mag.shape != (freqs.size, headings.size):
        raise ValueError(
            f"RAO magnitude shape {mag.shape} does not match "
            f"{freqs.size} frequencies and {headings.size} headings"
        )
    if not np.all(np.isfinite(headings)):
        raise ValueError("RAO headings must be finite")
    factor = _rao_unit_factor(comp)
    if factor is None:
        raise ValueError(f"Unsupported {dof.name} RAO unit {comp.unit!r}")
    return freqs, headings, mag * factor


def _at_reference_headings(calculated, headings, reference_headings):
    """Return the calculated columns at each reference heading (modulo 360)."""
    columns = []
    for wanted in reference_headings:
        gap = np.abs((headings - wanted + 180.0) % 360.0 - 180.0)
        if not gap.size or gap.min() > 1e-6:
            raise ValueError(f"reference heading {wanted:g} deg was not calculated")
        columns.append(int(np.argmin(gap)))
    return calculated[:, columns]


def compare_results(
    case_id: str,
    calc: Optional[DiffractionResults],
    ref: Optional[DiffractionResults],
    bands: Optional[ToleranceBands] = None,
) -> CaseValidation:
    """Compare one solver result with its WAMIT reference, per DOF."""
    bands = bands or ToleranceBands()
    if calc is None:
        return CaseValidation(case_id, NOT_RUN, note="solver returned no results")
    if ref is None:
        return CaseValidation(
            case_id, NOT_ESTABLISHED,
            note="WAMIT reference data are not available for this case "
                 "(no populated reference_data.yaml)",
        )
    rows: List[DofComparison] = []
    for dof in DOF:
        name = dof.name.lower()
        i = dof.value - 1
        for quantity, attr in (("added_mass", "added_mass"), ("damping", "damping")):
            # D2-05: placeholder (zero-filled) matrices are not reference data.
            placeholder = [
                label for label, res in (("reference", ref), ("calculated", calc))
                if any(getattr(m, "source", None) == "placeholder"
                       for m in getattr(getattr(res, attr, None), "matrices", []))
            ]
            if placeholder:
                rows.append(DofComparison(
                    quantity, name, NOT_ESTABLISHED,
                    tolerance_pct=bands.for_quantity(quantity, name),
                    note=f"placeholder {quantity} matrices in {placeholder} data"))
                continue
            try:
                fc, c = _matrix_series(getattr(calc, attr), i)
                fr, r = _matrix_series(getattr(ref, attr), i)
                rows.append(_compare_series(quantity, name, fc, c, fr, r, bands))
            except Exception as exc:  # missing/ill-formed data
                rows.append(DofComparison(quantity, name, NOT_ESTABLISHED,
                                          note=f"{type(exc).__name__}: {exc}"))
        try:
            fc, hc, c = _rao_series(calc.raos, dof)
            fr, hr, r = _rao_series(ref.raos, dof)
            c = _at_reference_headings(c, hc, hr)
            rows.append(_compare_series("rao", name, fc, c, fr, r, bands))
        except Exception as exc:
            rows.append(DofComparison("rao", name, NOT_ESTABLISHED,
                                      note=f"{type(exc).__name__}: {exc}"))
    statuses = {r.status for r in rows}
    if FAIL in statuses:
        status = FAIL
    elif PASS in statuses and NOT_ESTABLISHED not in statuses:
        status = PASS
    elif PASS in statuses:
        status = NOT_ESTABLISHED
        note = f"some quantities could not be compared; {PHASE_NOTE}"
        return CaseValidation(case_id, status, rows, note)
    elif statuses == {NULL}:
        status = NULL
    else:
        status = NOT_ESTABLISHED
    return CaseValidation(case_id, status, rows, PHASE_NOTE)


# ---------------------------------------------------------------------------
# Solver submission and loading
# ---------------------------------------------------------------------------

SolveFn = Callable[[Sequence[Path], Path], Dict[str, Optional[DiffractionResults]]]
"""Takes spec paths and an output directory, returns results keyed by spec path string."""


def batch_solve(spec_paths: Sequence[Path], output_dir: Path
                ) -> Dict[str, Optional[DiffractionResults]]:
    """Default solver: submit all specs as one OrcaWave batch."""
    from digitalmodel.hydrodynamics.diffraction.orcawave_batch_runner import (
        run_orcawave_batch_from_specs,
    )

    report = run_orcawave_batch_from_specs(list(spec_paths), output_dir)
    out: Dict[str, Optional[DiffractionResults]] = {}
    for path, job in zip(spec_paths, report.job_results):
        out[str(path)] = job.diffraction_results if job.status == "success" else None
    return out


def load_reference(case_dir: Path) -> Optional[DiffractionResults]:
    """Load a populated WAMIT reference; None when absent or only a template.

    Raises ValueError when the file exists but cannot be read as a reference.
    """
    path = case_dir / "reference_data.yaml"
    if not path.exists():
        return None
    try:
        meta = yaml.safe_load(path.read_text(encoding="utf-8")) or {}
        if str(meta.get("status", "")).lower() == "template":
            return None
        from digitalmodel.hydrodynamics.diffraction.wamit_reference_loader import (
            WamitReferenceLoader,
        )

        return WamitReferenceLoader.from_yaml(path)
    except Exception as exc:
        raise ValueError(
            f"{path.name} could not be read: {type(exc).__name__}: {exc}"
        ) from exc


def run_l00_validation(
    base_dir: Path = DEFAULT_BASE_DIR,
    output_dir: Path = Path("validation_results"),
    case_ids: Sequence[str] = L00_CASE_IDS,
    bands: Optional[ToleranceBands] = None,
    solve: SolveFn = batch_solve,
    reference_loader: Callable[[Path], Optional[DiffractionResults]] = load_reference,
    dry_run: bool = False,
) -> List[CaseValidation]:
    """Submit the cases, compare with WAMIT references and write the reports."""
    base_dir, output_dir = Path(base_dir), Path(output_dir)
    specs = {c: base_dir / c / "spec.yml" for c in case_ids}
    missing = [c for c, p in specs.items() if not p.exists()]
    present = [p for c, p in specs.items() if c not in missing]
    solved: Dict[str, Optional[DiffractionResults]] = {}
    if present and not dry_run:
        output_dir.mkdir(parents=True, exist_ok=True)
        solved = solve(present, output_dir)
    out: List[CaseValidation] = []
    for c in case_ids:
        if c in missing:
            out.append(CaseValidation(c, NOT_RUN, note="spec.yml not found"))
        elif dry_run:
            out.append(CaseValidation(c, NOT_RUN, note="dry run: solver not submitted"))
        else:
            calc = solved.get(str(specs[c]))
            try:
                reference = reference_loader(base_dir / c)
            except ValueError as exc:
                status = NOT_RUN if calc is None else NOT_ESTABLISHED
                out.append(CaseValidation(c, status, note=str(exc)))
                continue
            out.append(compare_results(c, calc, reference, bands))
    output_dir.mkdir(parents=True, exist_ok=True)
    (output_dir / "validation_report.md").write_text(render_markdown(out), encoding="utf-8")
    (output_dir / "validation_report.html").write_text(render_html(out), encoding="utf-8")
    return out


# ---------------------------------------------------------------------------
# Reports
# ---------------------------------------------------------------------------

def _fmt(v: Optional[float], limit: Optional[float] = None) -> str:
    """Two places; a missing value reads 'not evaluated' (#5438).

    A deviation that would read as its tolerance at two places gains digits.
    """
    from digitalmodel.common.limits import display_round

    if v is None or not np.isfinite(v):
        return "not evaluated"
    places = 2
    if limit is not None and np.isfinite(limit):
        shown = display_round(v, 2, round(limit, 2))
        while places < 12 and round(v, places) != shown:
            places += 1
    return f"{v:.{places}f}"


def render_markdown(results: Sequence[CaseValidation]) -> str:
    lines = ["# WAMIT L00 validation report", "",
             "| Case | Status | PASS | FAIL | Other |", "|---|---|---|---|---|"]
    for r in results:
        k = r.counts
        other = sum(v for s, v in k.items() if s not in (PASS, FAIL))
        lines.append(f"| {r.case_id} | {r.status} | {k.get(PASS, 0)} | "
                     f"{k.get(FAIL, 0)} | {other} |")
    lines += ["", "Table 1. Case summary. Deviation is the maximum absolute difference "
              "as a percentage of the peak WAMIT reference value; bands are screening "
              "bands, not a measured uncertainty budget.", ""]
    for r in results:
        lines += [f"## Case {r.case_id}: {r.status}", ""]
        if r.note:
            lines += [r.note, ""]
        if r.rows:
            lines += ["| Quantity | DOF | Status | Deviation % | Tolerance % | Points |",
                      "|---|---|---|---|---|---|"]
            for d in r.rows:
                lines.append(f"| {d.quantity} | {d.dof} | {d.status} | "
                             f"{_fmt(d.deviation_pct, d.tolerance_pct)} | {_fmt(d.tolerance_pct)} | "
                             f"{d.n_points} |")
            lines += ["", f"Table. Case {r.case_id} per-DOF comparison.", ""]
    return "\n".join(lines) + "\n"


_COLORS = {PASS: "#2e7d32", FAIL: "#c62828"}


def render_html(results: Sequence[CaseValidation]) -> str:
    def badge(s: str) -> str:
        c = _COLORS.get(s, "#757575")
        return f'<b style="color:{c}">{html.escape(s)}</b>'

    parts = ["<!DOCTYPE html><html><head><meta charset='utf-8'>"
             "<title>WAMIT L00 validation report</title>"
             "<style>table{border-collapse:collapse}td,th{border:1px solid #ccc;"
             "padding:3px 6px}</style></head><body>",
             "<h1>WAMIT L00 validation report</h1>",
             "<table><tr><th>Case</th><th>Status</th><th>PASS</th><th>FAIL</th></tr>"]
    for r in results:
        k = r.counts
        parts.append(f"<tr><td>{html.escape(r.case_id)}</td><td>{badge(r.status)}</td>"
                     f"<td>{k.get(PASS, 0)}</td><td>{k.get(FAIL, 0)}</td></tr>")
    parts.append("</table><p>Table 1. Case summary. Deviation is a percentage of the "
                 "peak WAMIT reference value; bands are screening bands.</p>")
    for r in results:
        parts.append(f"<h2>Case {html.escape(r.case_id)}: {badge(r.status)}</h2>")
        if r.note:
            parts.append(f"<p>{html.escape(r.note)}</p>")
        if r.rows:
            parts.append("<table><tr><th>Quantity</th><th>DOF</th><th>Status</th>"
                         "<th>Deviation %</th><th>Tolerance %</th></tr>")
            for d in r.rows:
                parts.append(f"<tr><td>{d.quantity}</td><td>{d.dof}</td>"
                             f"<td>{badge(d.status)}</td><td>{_fmt(d.deviation_pct, d.tolerance_pct)}</td>"
                             f"<td>{_fmt(d.tolerance_pct)}</td></tr>")
            parts.append(f"</table><p>Table. Case {html.escape(r.case_id)} per-DOF "
                         "comparison.</p>")
    parts.append("</body></html>")
    return "".join(parts)


def main(argv: Optional[Sequence[str]] = None) -> int:
    import argparse

    p = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    p.add_argument("--base-dir", type=Path, default=DEFAULT_BASE_DIR)
    p.add_argument("--output-dir", type=Path, default=Path("validation_results"))
    p.add_argument("--case", action="append", help="case id (repeatable); default all L00")
    p.add_argument("--dry-run", action="store_true")
    a = p.parse_args(argv)
    res = run_l00_validation(a.base_dir, a.output_dir, a.case or L00_CASE_IDS,
                             dry_run=a.dry_run)
    for r in res:
        print(f"{r.case_id}: {r.status}")
    return 1 if any(r.status == FAIL for r in res) else 0


if __name__ == "__main__":
    raise SystemExit(main())
