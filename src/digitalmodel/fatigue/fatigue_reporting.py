"""
Fatigue Assessment Reporting
============================

Auto-generate fatigue assessment summary reports from a collection of
fatigue check results.  Outputs include:

- Markdown summary table (suitable for engineering reports)
- Dict/JSON structure (suitable for HTML dashboards)
- Cumulative damage bar-chart data
- Inspection interval recommendations

Designed to work with the outputs from :mod:`digitalmodel.fatigue.damage`
and :mod:`digitalmodel.fatigue.crack_growth`.

References
----------
- DNV-RP-C203 (October 2011), fatigue assessment. S-N values verified against the
  October 2011 tables; the 2021 edition was not checked (#1588).
- NORSOK N-004 (2013), Annex C — Fatigue analysis reporting requirements
"""

import html
import math
from pathlib import Path
from typing import TYPE_CHECKING, Dict, List, Optional, Union

from pydantic import BaseModel, Field, model_validator

from digitalmodel.common.limits import within_limit

if TYPE_CHECKING:  # avoid importing the reporting library at module load
    from digitalmodel.reporting import Provenance


# ---------------------------------------------------------------------------
# Pydantic models
# ---------------------------------------------------------------------------


class FatigueCheckLocation(BaseModel):
    """Single fatigue assessment location.

    Attributes
    ----------
    location_id : str
        Unique identifier (e.g. "Frame 12, Brace 3").
    description : str
        Description of the location.
    sn_curve : str
        S-N curve used (e.g. "DNV D in air").
    cumulative_damage : float
        Miner's rule cumulative damage D.
    design_life_years : float
        Target design life (years).
    calculated_life_years : float
        Calculated fatigue life (years). ``inf`` if no damage.
    dff : float
        Design Fatigue Factor applied (default 1.0).
    utilisation : float, optional
        D × DFF — must be ≤ 1.0 to pass. None when it was not calculated.
    stress_range_max : float
        Maximum stress range in the histogram (MPa).
    pass_fail : str
        ``"PASS"``, ``"FAIL"`` or ``"NOT_EVALUATED"``. When it is left out it
        follows from the utilisation: above 1.0 fails, and no utilisation (or
        NaN) is not evaluated. ``"PASS"`` with a utilisation above 1.0 is
        refused.
    inspection_interval : Optional[float]
        Recommended inspection interval (years), if computed.
    notes : str
        Additional notes.
    assumptions : list[str]
        Factors without a held source that the result rests on, for example
        the ``assumptions`` of an environmental correction or an SCF (#4949).
        With any assumption, a utilisation within 1.0 reads ``"NOT_EVALUATED"``
        instead of PASS and an explicit ``"PASS"`` is refused; a FAIL stays.
    """

    location_id: str
    description: str = ""
    sn_curve: str = ""
    cumulative_damage: float = 0.0
    design_life_years: float = 25.0
    calculated_life_years: float = float("inf")
    dff: float = 1.0
    utilisation: Optional[float] = None
    stress_range_max: float = 0.0
    pass_fail: str = ""
    inspection_interval: Optional[float] = None
    notes: str = ""
    assumptions: List[str] = Field(default_factory=list)

    @model_validator(mode="after")
    def _verdict_follows_utilisation(self) -> "FatigueCheckLocation":
        u = self.utilisation
        if u is not None and (u < 0.0 or math.isnan(u)):
            if u < 0.0:
                raise ValueError("utilisation must not be negative")
            u = self.utilisation = None
        if not self.pass_fail:
            self.pass_fail = (
                "NOT_EVALUATED" if u is None else "PASS" if within_limit(u, 1.0) else "FAIL"
            )
            if self.pass_fail == "PASS" and self.assumptions:  # nosec B105
                # A PASS must not rest on a factor without a source (#4949).
                self.pass_fail = "NOT_EVALUATED"
        elif self.pass_fail not in ("PASS", "FAIL", "NOT_EVALUATED"):
            raise ValueError("pass_fail must be PASS, FAIL or NOT_EVALUATED")
        elif self.pass_fail == "PASS" and u is not None and not within_limit(u, 1.0):  # nosec B105
            raise ValueError(f"pass_fail is PASS but the utilisation is {u:g}")
        elif self.pass_fail == "PASS" and self.assumptions:  # nosec B105
            raise ValueError(
                "pass_fail is PASS but the result rests on an assumption without a "
                f"source: {'; '.join(self.assumptions)}"
            )
        return self


def _ratio_text(value: Optional[float], digits: int) -> str:
    """A missing utilisation reads "not evaluated"; one beyond 1 that would
    round to 1.0000 keeps the digits that show it is beyond (#5438)."""
    from digitalmodel.reporting.display import format_ratio

    return format_ratio(value, digits)


def _utilisation_text(loc: "FatigueCheckLocation", digits: int) -> str:
    return _ratio_text(loc.utilisation, digits)


def _max_utilisation(report: "FatigueReport") -> Optional[float]:
    """Unrounded worst utilisation of the report's locations, if any."""
    return max(
        (loc.utilisation for loc in report.locations if loc.utilisation is not None),
        default=None,
    )


def _damage_text(loc: "FatigueCheckLocation") -> str:
    """A not-evaluated location's default damage of 0 reads "not evaluated"."""
    if loc.pass_fail == "NOT_EVALUATED" and loc.cumulative_damage == 0.0:
        return "not evaluated"
    return f"{loc.cumulative_damage:.4f}"


def _life_text(loc: "FatigueCheckLocation", infinite: str, cap: float) -> str:
    """A not-evaluated location without a life reads "not evaluated", not ∞."""
    life = loc.calculated_life_years
    if math.isnan(life) or (loc.pass_fail == "NOT_EVALUATED" and life == float("inf")):
        return "not evaluated"
    return infinite if life >= cap else f"{life:.1f}"


_DEFAULT_STANDARD = (
    "DNV-RP-C203 (2011), S-N library values verified against the October 2011 edition; "
    "the 2021 edition was not checked"
)


class FatigueReport(BaseModel):
    """Complete fatigue assessment report.

    Attributes
    ----------
    project : str
    structure : str
    analyst : str
    date : str
    standard : str
    locations : list[FatigueCheckLocation]
    summary : dict
    """

    project: str = ""
    structure: str = ""
    analyst: str = ""
    date: str = ""
    standard: str = _DEFAULT_STANDARD
    locations: List[FatigueCheckLocation] = Field(default_factory=list)
    summary: dict = Field(default_factory=dict)


# ---------------------------------------------------------------------------
# Report generation
# ---------------------------------------------------------------------------


def generate_report(
    locations: List[FatigueCheckLocation],
    project: str = "",
    structure: str = "",
    analyst: str = "",
    date: str = "",
    standard: str = _DEFAULT_STANDARD,
) -> FatigueReport:
    """Create a FatigueReport from a list of check locations.

    Parameters
    ----------
    locations : list[FatigueCheckLocation]
    project, structure, analyst, date, standard : str
        Header metadata.

    Returns
    -------
    FatigueReport
        ``summary["overall_status"]`` is ``"NOT_EVALUATED"`` when
        *locations* is empty, or when no location fails and at least one was
        not evaluated. ``summary["max_utilisation"]`` covers the locations
        that have a utilisation and is None when there is none.
    """
    n_pass = sum(1 for loc in locations if loc.pass_fail == "PASS")  # nosec B105 # Fatigue acceptance status, not a credential.
    n_fail = sum(1 for loc in locations if loc.pass_fail == "FAIL")  # nosec B105 # Fatigue acceptance status, not a credential.
    n_open = len(locations) - n_pass - n_fail
    max_util = max(
        (loc.utilisation for loc in locations if loc.utilisation is not None),
        default=None,
    )
    min_life = min(
        (loc.calculated_life_years for loc in locations),
        default=float("inf"),
    )

    summary = {
        "total_locations": len(locations),
        "pass_count": n_pass,
        "fail_count": n_fail,
        "not_evaluated_count": n_open,
        "max_utilisation": None if max_util is None else round(max_util, 4),
        "min_calculated_life_years": (
            round(min_life, 2) if min_life != float("inf") else "inf"
        ),
        "overall_status": (
            "FAIL" if n_fail else "NOT_EVALUATED" if n_open or not locations else "PASS"
        ),
    }

    return FatigueReport(
        project=project,
        structure=structure,
        analyst=analyst,
        date=date,
        standard=standard,
        locations=locations,
        summary=summary,
    )


def report_to_markdown(report: FatigueReport) -> str:
    """Render a FatigueReport as a Markdown string.

    Parameters
    ----------
    report : FatigueReport

    Returns
    -------
    str
        Markdown-formatted report.
    """
    lines = []
    lines.append("# Fatigue Assessment Report")
    lines.append("")
    if report.project:
        lines.append(f"**Project:** {report.project}  ")
    if report.structure:
        lines.append(f"**Structure:** {report.structure}  ")
    if report.analyst:
        lines.append(f"**Analyst:** {report.analyst}  ")
    if report.date:
        lines.append(f"**Date:** {report.date}  ")
    lines.append(f"**Standard:** {report.standard}  ")
    lines.append("")

    # Summary
    s = report.summary
    lines.append("## Summary")
    lines.append("")
    lines.append(f"- Total locations checked: **{s.get('total_locations', 0)}**")
    lines.append(f"- Passed: **{s.get('pass_count', 0)}**")
    lines.append(f"- Failed: **{s.get('fail_count', 0)}**")
    if s.get("not_evaluated_count"):
        lines.append(f"- Not evaluated: **{s['not_evaluated_count']}**")
    max_util = _max_utilisation(report) if report.locations else s.get("max_utilisation")
    lines.append(f"- Maximum utilisation: **{_ratio_text(max_util, 4)}**")
    min_life = s.get("min_calculated_life_years", "inf")
    if min_life == "inf" and s.get("not_evaluated_count"):
        lines.append("- Minimum calculated life: **not evaluated**")
    else:
        lines.append(f"- Minimum calculated life: **{min_life} years**")
    lines.append(f"- Overall status: **{s.get('overall_status', 'NOT_EVALUATED')}**")
    lines.append("")

    # Detail table
    lines.append("## Location Details")
    lines.append("")
    lines.append(
        "| Location | S-N Curve | Damage D | DFF | Utilisation | "
        "Life (yr) | Status |"
    )
    lines.append(
        "|----------|-----------|----------|-----|-------------|"
        "-----------|--------|"
    )

    for loc in report.locations:
        life_str = _life_text(loc, "∞", 1e6)
        lines.append(
            f"| {loc.location_id} | {loc.sn_curve} | "
            f"{_damage_text(loc)} | {loc.dff:.1f} | "
            f"{_utilisation_text(loc, 4)} | {life_str} | "
            f"**{loc.pass_fail}** |"
        )

    lines.append("")

    assumed = [loc for loc in report.locations if loc.assumptions]
    if assumed:
        lines.append("## Assumptions")
        lines.append("")
        lines.append(
            "These factors have no held source. A location that rests on one is "
            "not reported as PASS."
        )
        lines.append("")
        for loc in assumed:
            lines.extend(f"- {loc.location_id}: {text}" for text in loc.assumptions)
        lines.append("")

    # Notes for failed locations
    failed = [loc for loc in report.locations if loc.pass_fail == "FAIL"]  # nosec B105 # Fatigue acceptance status, not a credential.
    if failed:
        lines.append("## Failed Locations — Actions Required")
        lines.append("")
        for loc in failed:
            lines.append(f"- **{loc.location_id}**: Utilisation {_utilisation_text(loc, 4)}")
            if loc.notes:
                lines.append(f"  - {loc.notes}")
            if loc.inspection_interval is not None:
                lines.append(
                    f"  - Recommended inspection interval: "
                    f"{loc.inspection_interval:.1f} years"
                )
        lines.append("")

    return "\n".join(lines)


def report_to_dict(report: FatigueReport) -> dict:
    """Convert report to a plain dict suitable for JSON serialisation.

    Parameters
    ----------
    report : FatigueReport

    Returns
    -------
    dict
    """
    return report.model_dump()


def damage_barchart_data(report: FatigueReport) -> Dict[str, list]:
    """Extract data for a cumulative damage bar chart.

    Parameters
    ----------
    report : FatigueReport

    Returns
    -------
    dict
        Keys: ``"labels"`` (list[str]), ``"damages"`` (list[float]),
        ``"utilisations"`` (list[float | None]), ``"colors"`` (list[str]:
        green passes, red fails, grey was not evaluated).
    """
    labels = []
    damages = []
    utilisations = []
    colors = []

    for loc in report.locations:
        labels.append(loc.location_id)
        damages.append(loc.cumulative_damage)
        utilisations.append(loc.utilisation)
        colors.append({"PASS": "green", "FAIL": "red"}.get(loc.pass_fail, "grey"))  # nosec B105 # Fatigue acceptance status, not a credential.

    return {
        "labels": labels,
        "damages": damages,
        "utilisations": utilisations,
        "colors": colors,
    }


def inspection_recommendations(
    locations: List[FatigueCheckLocation],
    base_interval_years: float = 5.0,
) -> List[Dict[str, Union[str, float, None]]]:
    """Generate inspection interval recommendations.

    Simple risk-based approach: high-utilisation locations get shorter
    inspection intervals.

    Parameters
    ----------
    locations : list[FatigueCheckLocation]
    base_interval_years : float
        Base inspection interval for utilisation ≈ 0.5 (years).

    Returns
    -------
    list[dict]
        Each dict: ``location_id``, ``utilisation``, ``interval_years``,
        ``priority``. A location without a utilisation has no interval and
        the priority ``"NOT_EVALUATED"``; these come first.
    """
    recs = []
    open_recs = []
    for loc in locations:
        if loc.utilisation is None:
            open_recs.append(
                {
                    "location_id": loc.location_id,
                    "utilisation": None,
                    "interval_years": None,
                    "priority": "NOT_EVALUATED",
                }
            )
            continue
        u = max(loc.utilisation, 0.001)
        if u >= 1.0:
            interval = base_interval_years * 0.25
            priority = "CRITICAL"
        elif u >= 0.8:
            interval = base_interval_years * 0.5
            priority = "HIGH"
        elif u >= 0.5:
            interval = base_interval_years
            priority = "MEDIUM"
        else:
            interval = base_interval_years * 2.0
            priority = "LOW"

        recs.append(
            {
                "location_id": loc.location_id,
                "utilisation": round(u, 4),
                "interval_years": round(interval, 1),
                "priority": priority,
            }
        )

    return open_recs + sorted(recs, key=lambda r: r["utilisation"], reverse=True)


# ---------------------------------------------------------------------------
# HTML report on the shared backbone (report-as-backbone, #1018/#1019/#1020)
# ---------------------------------------------------------------------------
#
# Tracer-bullet migration of a non-diffraction reporter onto the shared
# ``digitalmodel.reporting`` block library. Every section is a *view* over the
# ``FatigueReport`` single-source-of-truth (read here, never copied/pasted), and
# provenance is mandatory (a required argument; ``assemble_report`` also fails
# closed). The existing markdown/dict/chart helpers are unchanged.


def _sec_fatigue_summary(report: "FatigueReport", **_) -> str:
    s = report.summary
    meta_rows = "".join(
        f"<tr><td>{html.escape(k)}</td><td>{html.escape(str(v))}</td></tr>"
        for k, v in (
            ("Project", report.project),
            ("Structure", report.structure),
            ("Analyst", report.analyst),
            ("Date", report.date),
            ("Standard", report.standard),
        )
        if v
    )
    summary_rows = "".join(
        f"<tr><td>{html.escape(str(k))}</td><td>{html.escape(_summary_text(report, k, v))}</td></tr>"
        for k, v in s.items()
    )
    return (
        '<div class="section" id="summary"><h2>Summary</h2>'
        f"<table><tbody>{meta_rows}</tbody></table>"
        f"<table><tbody>{summary_rows}</tbody></table></div>"
    )


def _sec_fatigue_locations(report: "FatigueReport", **_) -> str:
    rows = []
    for loc in report.locations:
        life = _life_text(loc, "inf", float("inf"))
        rows.append(
            "<tr>"
            f"<td>{html.escape(loc.location_id)}</td>"
            f"<td>{html.escape(loc.sn_curve)}</td>"
            f"<td>{_utilisation_text(loc, 3)}</td>"
            f"<td>{html.escape(life)}</td>"
            f"<td>{html.escape(loc.pass_fail)}</td>"
            "</tr>"
        )
    body = "".join(rows) or '<tr><td colspan="5"><em>No locations.</em></td></tr>'
    return (
        '<div class="section" id="locations"><h2>Fatigue check locations</h2>'
        "<table><thead><tr><th>Location</th><th>S-N curve</th>"
        "<th>Utilisation</th><th>Calc. life (yr)</th><th>Result</th></tr></thead>"
        f"<tbody>{body}</tbody></table></div>"
    )


def _summary_text(report: "FatigueReport", key: str, value: object) -> str:
    """Summary cell: None reads "not evaluated"; the worst utilisation is shown
    unrounded enough not to read 1.0 beside a FAIL (#5438)."""
    if key == "max_utilisation":
        return _ratio_text(_max_utilisation(report) if report.locations else value, 4)
    if key == "min_calculated_life_years" and value == "inf" and report.summary.get(
        "not_evaluated_count"
    ):
        return "not evaluated"
    return "not evaluated" if value is None else str(value)


def _na(value: object) -> str:
    return "not evaluated" if value is None else str(value)


def _sec_fatigue_inspection(report: "FatigueReport", **_) -> str:
    recs = inspection_recommendations(report.locations)
    rows = "".join(
        "<tr>"
        f"<td>{html.escape(str(r['location_id']))}</td>"
        f"<td>{html.escape(_na(r['utilisation']))}</td>"
        f"<td>{html.escape(_na(r['interval_years']))}</td>"
        f"<td>{html.escape(str(r['priority']))}</td>"
        "</tr>"
        for r in recs
    )
    body = rows or '<tr><td colspan="4"><em>No locations.</em></td></tr>'
    return (
        '<div class="section" id="inspection"><h2>Inspection recommendations</h2>'
        "<table><thead><tr><th>Location</th><th>Utilisation</th>"
        "<th>Interval (yr)</th><th>Priority</th></tr></thead>"
        f"<tbody>{body}</tbody></table></div>"
    )


def report_to_html(
    report: "FatigueReport",
    *,
    provenance: "Provenance",
    output_path: Optional[Union[str, Path]] = None,
) -> Union[str, Path]:
    """Render a FatigueReport as a provenance-gated HTML report (#1020).

    Assembles from the shared ``digitalmodel.reporting`` block library; each
    section is a view over ``report`` (the SSOT). ``provenance`` is mandatory --
    declare sources, code_edition and validated_path (plus units_system when
    known). The caller supplies this metadata; missing fields fail closed.
    Returns the HTML string, or
    writes to ``output_path`` and returns it.
    """
    from digitalmodel.reporting import ReportSection, SectionMode, assemble_report

    sections = [
        ReportSection("summary", "Summary", SectionMode.ALWAYS, _sec_fatigue_summary),
        ReportSection(
            "locations", "Locations", SectionMode.ALWAYS, _sec_fatigue_locations
        ),
        ReportSection(
            "inspection", "Inspection", SectionMode.ALWAYS, _sec_fatigue_inspection
        ),
    ]
    title = f"Fatigue assessment - {report.structure or report.project or 'report'}"
    return assemble_report(
        title,
        provenance=provenance,
        sections=sections,
        data=report,
        output_path=output_path,
    )
