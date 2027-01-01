# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""FFS HTML report generator.

Produces a self-contained single-file HTML report suitable for printing to PDF.
The report includes:

  1. Executive Summary — component ID, verdict (colour-coded), key metrics.
  2. Component Data Sheet — geometry and design parameters.
  3. Level 1 Assessment — t_mm vs t_min table.
  4. Level 2 Assessment — RSF, Folias factor, area-averaged thickness.
  5. Remaining Life — simple linear projection.
  6. Methodology & References — API 579 clause references.
  7. Appendix — raw grid data table (first 20 rows × 10 cols).
  Optional: composite repair recommendation for REPAIR verdicts.
  Footer: any applicability flags raised by the strength methods (#1094).

Plotly CDN is referenced for interactive charts (if Plotly heatmap data is
supplied via the optional ``plotly_heatmap_json`` parameter).  The report
remains fully self-contained (with static tables) when Plotly is not available.

No external file writes are performed — the caller receives an HTML string
and may write it wherever appropriate.
"""

from __future__ import annotations

import html
import math
from datetime import datetime
from typing import Any, Mapping, Optional

import numpy as np
import pandas as pd

from digitalmodel.asset_integrity.applicability import Applicability
from digitalmodel.common.limits import LIMIT_REL_TOL, within_limit
from digitalmodel.common import validate
from .ffs_decision import ASSET_CLASSES, Verdict, _allowable_text, action_for
from .ffs_router import _validate_grid, _with_nan

_VERDICT_COLORS = {
    "ACCEPT": "#2e7d32",  # green
    "MONITOR": "#f57c00",  # amber
    "RE_RATE": "#e65100",  # deep orange
    "DERATE": "#e65100",  # shared-vocabulary name for RE_RATE (#2205)
    "REPAIR": "#c62828",  # red
    "REPLACE": "#4a148c",  # purple
    "ESCALATE": "#e53e3e",  # red — outside method applicability (#1094)
    "FAIL_LEVEL_1": "#c62828",
    "FAIL_LEVEL_2": "#c62828",
}
_DEFAULT_COLOR = "#757575"

#: Default footer methodology for the API 579-1 Part 4/5 report (#2331).
API_579_FOOTER = "API 579-1/ASME FFS-1 2021 Edition criteria are applied."


def _fixed_beside(value: float, digits: int, limit: float, failing: bool) -> str:
    """``value`` to ``digits`` decimals; beside a fail it gains digits until it no
    longer reads as ``limit`` (#5438). A NaN reads "Not evaluated"."""
    if value is None or not math.isfinite(value):
        return "Not evaluated"
    text = f"{value:.{digits}f}"
    if not failing or value == limit or float(text) != round(limit, digits):
        return text
    for n in range(digits + 1, 13):
        text = f"{value:.{n}f}"
        if float(text) != limit:
            return text
    return repr(float(value))


def _inch_text(value: float) -> str:
    """A wall to four decimals in inches; an unmeasured wall reads "Not evaluated"."""
    return f"{value:.4f} inch" if math.isfinite(value) else "Not evaluated"


def _rsf_text(rsf: float, rsf_a: float) -> str:
    """RSF to four decimals; a failing RSF never reads as its RSFa (#5438)."""
    failing = math.isfinite(rsf_a) and not within_limit(rsf_a, rsf)
    return _fixed_beside(rsf, 4, rsf_a, failing)


def _mawp_text(value: float) -> str:
    """Keep whole psi only for a whole limit within calculation roundoff."""
    whole = round(value)
    return str(whole) if math.isclose(whole, value) else str(value)


def _projection_text(value: float, digits: int) -> str:
    """Use three significant digits if fixed decimals lose more than 0.5%."""
    text = f"{value:.{digits}f}"
    if value != 0 and math.isfinite(value) and not math.isclose(float(text), value, rel_tol=0.005):
        return np.format_float_positional(value, precision=3, fractional=False, trim="-")
    return text


def _life_text(life: Optional[float], rate: Optional[float], *, summary: bool = False) -> str:
    """Infinity describes a projection only with an explicit zero-rate basis."""
    if life is not None and math.isfinite(life) and life >= 0:
        return f"{_projection_text(life, 1)} yr" if summary else f"{_projection_text(life, 2)} years"
    if life == math.inf and rate == 0.0:
        return ("&#x221e; (no corrosion)" if summary
                else "Unlimited (no further corrosion assumed)")
    return "Not evaluated"


_CSS = (
    "<style>"
    "body{font-family:Arial,sans-serif;font-size:10pt;margin:20px;color:#212121}"
    "h1{font-size:16pt;border-bottom:2px solid #1565c0;padding-bottom:4px}"
    "h2{font-size:13pt;border-bottom:1px solid #90caf9;padding-bottom:2px;margin-top:18px}"
    "h3{font-size:11pt;margin-bottom:4px}"
    "table{border-collapse:collapse;width:100%;margin-bottom:12px}"
    "th{background-color:#1565c0;color:white;padding:5px 8px;text-align:left;font-size:9pt}"
    "td{padding:4px 8px;border:1px solid #bdbdbd;font-size:9pt;font-family:monospace}"
    "tr:nth-child(even){background-color:#f5f5f5}"
    ".verdict-badge{display:inline-block;padding:6px 16px;border-radius:4px;"
    "color:white;font-weight:bold;font-size:14pt;letter-spacing:1px}"
    ".section{page-break-inside:avoid}"
    ".disclaimer{color:#616161;font-size:8pt;font-style:italic;margin-top:12px}"
    "@media print{.no-print{display:none}}"
    "</style>"
)


def _check_action(decision: Mapping[str, Any]) -> None:
    """Reject an ``action`` that is not the class wording of ``verdict``."""
    action = decision.get("action")
    if action is None:
        return
    verdict = decision.get("verdict")
    try:
        shared = Verdict(verdict)
    except ValueError:
        raise ValueError(
            f"Decision verdict {verdict!r} is not a recognised verdict; the "
            f"supplied action {action!r} cannot be validated."
        ) from None
    asset_class = decision.get("asset_class")
    if asset_class:
        expected = {action_for(shared, asset_class)}
    else:
        expected = {policy.actions[shared] for policy in ASSET_CLASSES.values()}
        expected.add(str(verdict))
    if str(action) not in expected:
        raise ValueError(
            f"Decision action {action!r} conflicts with verdict {verdict!r}; "
            f"expected one of {sorted(expected)}."
        )


def _combined_applicability(
    supplied: Optional[Applicability], embedded: Any,
) -> Optional[Applicability]:
    """Union of the supplied record and the one embedded in the decision.

    A raised record stays raised even without flags or notes: ``ok`` is the
    conjunction of the inputs and every flag is kept whether or not it has a
    note (#3279 A24).
    """
    records = [supplied]
    if isinstance(embedded, Applicability):
        records.append(embedded)
    elif isinstance(embedded, Mapping):
        records.append(Applicability(
            ok=embedded.get("ok") is True,
            flags=list(embedded.get("flags", []) or []),
            notes=list(embedded.get("notes", []) or []),
        ))
    present = [r for r in records if r is not None]
    if not present:
        return None
    flags: list = []
    notes: list = []
    for record in present:
        record_flags = list(record.flags)
        if record.ok is not True and not record_flags:
            record_flags = ["applicability.not_ok"]
        record_notes = list(record.notes)
        for index, flag in enumerate(record_flags):
            if flag in flags:
                continue
            flags.append(flag)
            notes.append(str(record_notes[index]) if index < len(record_notes)
                         else f"{flag} raised (no note supplied).")
    return Applicability(ok=not flags, flags=flags, notes=notes)


def _component_geometry(od, wt, id_, t_min, pressure, smys):
    """Return the report's sizes as floats, refusing any outside its domain.

    A zero or missing-looking ID is never replaced: ``None`` derives
    ``OD - 2 * wall``; any other value must be a real ID (#3279 A25). Sums on
    a limit are compared with ``math.isclose`` (rel_tol=1e-9) first, so an ID
    built as ``OD - 2 * wall`` counts as fitting exactly.
    """
    od = validate.positive("nominal_od_in", od)
    wt = validate.positive("nominal_wt_in", wt)
    if 2.0 * wt > od or math.isclose(2.0 * wt, od, rel_tol=1e-9):
        raise ValueError(
            f"nominal_wt_in must be less than half of nominal_od_in {od!r}, got {wt!r}"
        )
    if id_ is None:
        id_ = od - 2.0 * wt
    else:
        id_ = validate.positive("nominal_id_in", id_)
        outer = id_ + 2.0 * wt
        if outer > od and not math.isclose(outer, od, rel_tol=1e-9):
            raise ValueError(
                f"nominal_id_in + 2 * nominal_wt_in must not exceed nominal_od_in "
                f"{od!r}, got nominal_id_in {id_!r} with wall {wt!r}"
            )
    t_min = validate.non_negative("t_min_in", t_min)
    pressure = validate.non_negative("design_pressure_psi", pressure)
    if smys is not None:
        smys = validate.positive("smys_psi", smys)
    return od, wt, id_, t_min, pressure, smys


class FFSReport:
    """Generate an HTML FFS assessment report."""

    @staticmethod
    def generate_campaign_html(campaign: Mapping[str, Any]) -> str:
        """Render the field list, ranked as-found plan and conditional repairs."""
        def table(headers, rows):
            headings = "".join(f'<th scope="col">{name}</th>' for name in headers)
            body = []
            for row in rows:
                cells = "".join(
                    f'<td data-label="{label}">{html.escape(str(value))}</td>'
                    for label, value in zip(headers, row, strict=True)
                )
                body.append(f"<tr>{cells}</tr>")
            return (f'<div class="register"><table><thead><tr>{headings}</tr></thead>'
                    f'<tbody>{"".join(body)}</tbody></table></div>')

        name = html.escape(str(campaign["campaign_id"]))
        parts = [
            '<!DOCTYPE html><html lang="en"><head><meta charset="UTF-8">',
            '<meta name="viewport" content="width=device-width, initial-scale=1">',
            f"<title>FFS inspection campaign — {name}</title>{_CSS}",
            "<style>body{max-width:82rem;margin:1.5rem auto;padding:0 1rem;line-height:1.4}"
            ".register{overflow-x:auto}.register td:first-child{font-weight:bold}"
            "@media screen and (max-width:48rem){.register thead{position:absolute;clip-path:inset(100%)}"
            ".register tr{display:block;margin-bottom:1rem}.register td{display:grid;"
            "grid-template-columns:44% 56%;overflow-wrap:anywhere}.register td:before{"
            "content:attr(data-label);font-family:Arial,sans-serif;font-weight:bold}}"
            "</style></head><body>",
            f"<h1>FFS inspection campaign — {name}</h1>",
        ]
        if campaign.get("synthetic_data", False):
            parts.append("<p>All components and readings are synthetic and illustrate the workflow only.</p>")
        parts.extend([
            "<h2>Field measurement sufficiency</h2>",
            "<p>GML indicates general metal loss and LML indicates local metal loss. "
            "Resolve TAKE_MORE on site. Send ESCALATE to engineering. "
            "A passing strength screen alone cannot close either action.</p>",
        ])
        field = []
        for item in campaign["sufficiency"]:
            actions = []
            for action in item["actions"]:
                count = f" (×{action['count']})" if action["count"] else ""
                label = action["action"].replace("_", " ").capitalize()
                actions.append(f"{label}{count} — {action['location']}")
            field.append((
                item["component_id"], item["assessment_type"], item["metrics"]["n_readings"],
                item["status"], item["verdict"], " • ".join(actions) or "None",
            ))
        parts.append(table(("Component", "Loss", "Readings", "Field status", "Verdict",
                            "Action and location"), field))
        parts.extend([
            "<h2>RBI rank register and next inspection</h2>",
            "<p>Qualitative API RP 580 screening ranks probability of failure (PoF) × "
            "consequence of failure (CoF), then shortest remaining life. "
            "The RBI estimate is the shortest of half-life, the campaign cap and the risk-band cap. "
            "<strong>Zero means act now.</strong> Resolve outstanding field and "
            "engineering actions before using any positive estimate. "
            "The Action column flags work due now independently of risk rank.</p>",
        ])
        rows = []
        for row in campaign["rbi_rank_register"]:
            inputs = row["inputs"]
            life = inputs["remaining_life_yr"]
            estimate = validate.non_negative(
                "recommended_interval_yr", row["recommended_interval_yr"])
            interval = validate.non_negative(
                "next_inspection_interval_yr", row["next_inspection_interval_yr"])
            rows.append((
                row["rank"], row["component_id"],
                "Act now" if interval == 0 else "Planned",
                row["pof_category"], row["cof_class"],
                row["risk_score"], row["risk_band"], f"{inputs['current_mm']:.3f}",
                f"{inputs['required_mm']:.3f}", f"{inputs['rsf']:.4f}",
                "Zero rate" if life is None else f"{life:g}",
                f"{estimate:g}", f"{interval:g}",
                row["next_inspection_basis"],
            ))
        parts.append(table((
            "Rank", "Component", "Action", "PoF", "CoF", "Score", "Band", "Min (mm)", "Required (mm)",
            "RSF", "Life (yr)", "RBI estimate (yr)", "Next inspection (yr)", "Basis",
        ), rows))
        repairs = campaign["repair_recommendations"]
        if repairs:
            parts.append("<h2>Repair candidates</h2><p>Intervals below apply only after "
                         "an engineered repair. They cannot extend the as-found intervals above. "
                         "Candidate letters are local screening labels.</p>")
            for key, recommendation in repairs.items():
                parts.append(FFSReport._section_repair_recommendation(recommendation, key))
        parts.append('<p class="disclaimer">Screening only. The risk bands, caps and repair '
                     'filters are practice assumptions. Engineering review is required '
                     'before any operating decision.</p></body></html>')
        return "\n".join(parts) + "\n"

    @staticmethod
    def generate_screening_html(component_id, title, decision, sections, limitations):
        """Render mechanism-specific screening without inferred metal-loss metrics."""
        from .screening_report import generate_screening_html

        return generate_screening_html(component_id, title, decision, sections, limitations)

    @staticmethod
    def generate_html(
        grid_df: pd.DataFrame,
        decision: dict,
        component_id: str,
        nominal_od_in: float,
        nominal_wt_in: float,
        t_min_in: float,
        design_code: str,
        design_pressure_psi: float,
        *,
        assessment_date: Optional[str] = None,
        nominal_id_in: Optional[float] = None,
        smys_psi: Optional[float] = None,
        corrosion_rate_in_per_yr: Optional[float] = None,
        plotly_heatmap_json: Optional[str] = None,
        sufficiency: Optional[object] = None,
        repair_recommendation: Optional[Mapping[str, Any]] = None,
        applicability: Optional[Applicability] = None,
    ) -> str:
        """Render the full FFS assessment as a self-contained HTML string.

        Args:
            grid_df: Parsed wall-thickness grid (inches).
            decision: Result dict from :meth:`FFSDecision.decide`.  The
                coordinator adds ``required_actions`` and ``routing_basis``;
                when present they are shown directly under the summary.
            component_id: Asset / tag identifier.
            nominal_od_in: Nominal outside diameter (inches).
            nominal_wt_in: Nominal wall thickness (inches).
            t_min_in: Code-required minimum wall thickness (inches).
            design_code: Design code used for t_min (e.g. 'B31.8').
            design_pressure_psi: Internal design pressure (psi).
            assessment_date: ISO date string; defaults to today.
            nominal_id_in: Nominal inside diameter (inches); derived if None.
            smys_psi: SMYS for component material (psi); optional metadata.
            corrosion_rate_in_per_yr: Future corrosion rate; optional metadata.
            plotly_heatmap_json: Pre-serialised Plotly figure JSON for
                interactive heatmap embedding; omitted when None.
            repair_recommendation: optional composite-repair screening payload
                for REPAIR verdicts.
            applicability: validity record from the strength methods; raised
                flags are listed in the report footer (#1094).  Flags embedded
                in ``decision["applicability"]`` are always included, and any
                raised flag withholds the Level 2 ACCEPT badge (#3279 A24).

        Returns:
            Complete HTML document as a string.

        Raises:
            ValueError: if ``decision["action"]`` is not the asset-class
                wording of ``decision["verdict"]`` (#3279 A23).
            TypeError, ValueError: if a component size is not in its domain
                (#3279 A25): OD and wall finite and positive with
                ``2 * wall < OD``; ``nominal_id_in``, when given, finite and
                positive with ``ID + 2 * wall <= OD``; ``t_min_in`` and
                ``design_pressure_psi`` finite and nonnegative; ``smys_psi``,
                when given, finite and positive. A zero ID is refused, not
                replaced by ``OD - 2 * wall``.
        """
        today = assessment_date or datetime.utcnow().strftime("%Y-%m-%d")
        (nominal_od_in, nominal_wt_in, nominal_id, t_min_in, design_pressure_psi,
         smys_psi) = _component_geometry(
            nominal_od_in, nominal_wt_in, nominal_id_in, t_min_in,
            design_pressure_psi, smys_psi,
        )

        # A missing verdict reads "not evaluated", never "UNKNOWN" (#5438).
        verdict = decision.get("verdict") or "NOT_EVALUATED"
        # asset-class wording for the report (#2205); falls back to the verdict.
        # A supplied action must be the wording of the verdict, never a relabel.
        _check_action(decision)
        verdict_label = str(decision.get("action") or verdict)
        if verdict_label == "NOT_EVALUATED":
            verdict_label = "NOT EVALUATED"
        applicability = _combined_applicability(applicability, decision.get("applicability"))
        rsf = decision.get("rsf", float("nan"))
        rsf_a = decision.get("rsf_a", float("nan"))
        rsf = float("nan") if rsf is None else validate.real("rsf", rsf)
        rsf_a = float("nan") if rsf_a is None else validate.real("rsf_a", rsf_a)
        if not math.isnan(rsf):
            validate.in_range("rsf", rsf, 0, 1)
        if not math.isnan(rsf_a):
            validate.in_range("rsf_a", rsf_a, 0, 1, low_inclusive=False)
        rerated = decision.get("rerated_mawp_psi")
        if rerated is not None and verdict in ("RE_RATE", "DERATE"):
            rerated = validate.non_negative("rerated_mawp_psi", rerated)
        remaining_life = decision.get("remaining_life_yr", float("nan"))
        if remaining_life is not None:
            remaining_life = validate.real("remaining_life_yr", remaining_life)
        if corrosion_rate_in_per_yr is not None:
            corrosion_rate_in_per_yr = validate.real(
                "corrosion_rate_in_per_yr", corrosion_rate_in_per_yr
            )
        if "corrosion_rate_in_per_yr" in decision:
            basis_rate = decision["corrosion_rate_in_per_yr"]
            if basis_rate is not None:
                basis_rate = validate.real("corrosion_rate_in_per_yr", basis_rate)
            if (corrosion_rate_in_per_yr is not None
                    and corrosion_rate_in_per_yr != basis_rate
                    and not (basis_rate is not None
                             and math.isnan(corrosion_rate_in_per_yr)
                             and math.isnan(basis_rate))):
                raise ValueError("Report corrosion rate conflicts with the decision basis")
            corrosion_rate_in_per_yr = basis_rate
        criterion = str(decision.get("governing_criterion") or "").strip()
        if verdict == "REPAIR" and repair_recommendation:
            repair_summary = str(repair_recommendation.get("summary", "")).strip()
            if repair_summary:
                criterion = (
                    f"{criterion}; {repair_summary}" if criterion else repair_summary
                )

        # Derive t_mm / t_am from grid.  t_am is the true area-average over all
        # valid cells (mean-of-column-means is biased under unequal NaNs, #1094).
        # A grid without any measured cell is reported as unevaluated: an explicit
        # route can still return ESCALATE, so no wall number is invented for it.
        grid_df = _with_nan(grid_df)
        if _validate_grid(grid_df, require_measured=False):
            readings = grid_df.to_numpy(dtype=float, na_value=np.nan)
            t_mm = float(np.nanmin(readings))
            t_am = float(np.nanmean(readings))
        else:
            t_mm = t_am = float("nan")

        # A favourable verdict cannot stand beside a raised validity record;
        # decide() never pairs them, so the badge is withheld (#3279 A24).
        if (verdict in (Verdict.ACCEPT.value, Verdict.MONITOR.value)
                and applicability is not None and not applicability.ok):
            criterion = (
                f"Decision verdict {verdict_label} withheld: applicability "
                f"flag(s) [{', '.join(applicability.flags)}] raised; a fitness "
                "verdict is not established; engineering review required."
                + (f" {criterion}" if criterion else "")
            )
            verdict = "NOT_EVALUATED"
            verdict_label = "NOT EVALUATED"

        verdict_color = _VERDICT_COLORS.get(verdict, _DEFAULT_COLOR)

        sections = [
            FFSReport._html_head(component_id, today),
            FFSReport._section_executive_summary(
                component_id,
                today,
                verdict,
                verdict_color,
                criterion,
                remaining_life,
                design_code,
                rsf,
                rsf_a,
                rerated_mawp_psi=rerated,
                verdict_label=verdict_label,
                corrosion_rate_in_per_yr=corrosion_rate_in_per_yr,
            ),
            FFSReport._section_component_data(
                component_id,
                today,
                nominal_od_in,
                nominal_id,
                nominal_wt_in,
                design_pressure_psi,
                design_code,
                smys_psi,
                corrosion_rate_in_per_yr,
            ),
            FFSReport._section_level1(
                t_mm, t_min_in, design_code,
                level1_verdict=decision.get("level1_verdict"),
            ),
            FFSReport._section_level2(
                rsf, rsf_a, t_am, t_mm, decision, applicability=applicability,
            ),
            FFSReport._section_remaining_life(
                t_mm, t_min_in, remaining_life, corrosion_rate_in_per_yr
            ),
            FFSReport._section_methodology(design_code),
            FFSReport._section_appendix(grid_df),
            FFSReport._html_foot(applicability),
        ]

        if sufficiency is not None:
            # Field measurement-sufficiency guidance, prominent near the top.
            sections.insert(2, FFSReport._section_sufficiency(sufficiency))

        if verdict == "REPAIR" and repair_recommendation is not None:
            sections.insert(
                2, FFSReport._section_repair_recommendation(repair_recommendation)
            )

        if plotly_heatmap_json:
            # Insert after executive summary
            heatmap_section = FFSReport._section_heatmap(plotly_heatmap_json)
            sections.insert(2, heatmap_section)

        # Last insert, so the open actions sit directly under the summary.
        required_actions = decision.get("required_actions")
        routing_basis = decision.get("routing_basis")
        if required_actions or routing_basis:
            sections.insert(
                2, FFSReport._section_actions(required_actions, routing_basis)
            )

        return "\n".join(sections)

    @staticmethod
    def _section_actions(
        required_actions: Optional[list],
        routing_basis: Optional[Mapping[str, Any]],
    ) -> str:
        """Render open actions and the API 579-1 Part chosen, with its reason."""
        parts = ["<div class='section' id='required-actions'>"]
        if required_actions:
            items = "".join(
                f"<li><strong>{html.escape(str(a['description']))}</strong></li>"
                for a in required_actions
            )
            parts.append(f"<h2>Required Actions</h2><ul>{items}</ul>")
        if routing_basis:
            part = routing_basis.get("part")
            text = f"{part}: {routing_basis['reason']}" if part else routing_basis["reason"]
            if routing_basis.get("reference"):
                text += f" Reference: {routing_basis['reference']}."
            parts.append(f"<h3>Assessment routing</h3><p>{html.escape(text)}</p>")
        parts.append("</div>")
        return "\n".join(parts)

    @staticmethod
    def _section_sufficiency(result: object) -> str:
        """Render the field measurement-sufficiency guidance section.

        Accepts any object exposing ``status``, ``confidence``, ``reasons``
        (list[str]) and ``actions`` (list with ``action``/``location``/
        ``rationale``/``count`` attributes) — i.e. a ``SufficiencyResult``.
        """
        status = html.escape(str(getattr(result, "status", "UNKNOWN")))
        confidence = html.escape(str(getattr(result, "confidence", "")))
        colors = {
            "SUFFICIENT": "#38a169",
            "TAKE_MORE": "#dd6b20",
            "ESCALATE": "#e53e3e",
        }
        color = colors.get(status, _DEFAULT_COLOR)
        reasons = getattr(result, "reasons", []) or []
        actions = getattr(result, "actions", []) or []

        reason_items = "".join(f"<li>{html.escape(str(r))}</li>" for r in reasons)
        action_rows = ""
        for a in actions:
            act = html.escape(str(getattr(a, "action", "")))
            loc = html.escape(str(getattr(a, "location", "")))
            why = html.escape(str(getattr(a, "rationale", "")))
            cnt = getattr(a, "count", None)
            cnt_str = "" if cnt is None else f" (x{int(cnt)})"
            action_rows += (
                f"<tr><td><strong>{act}{cnt_str}</strong></td>"
                f"<td>{loc}</td><td>{why}</td></tr>"
            )
        action_table = (
            "<table><thead><tr><th>Action</th><th>Where</th><th>Why</th></tr>"
            f"</thead><tbody>{action_rows}</tbody></table>"
            if action_rows
            else "<p>No further field action required.</p>"
        )

        return (
            "<div class='section'>\n"
            "<h2>Field Measurement Sufficiency</h2>\n"
            f"<p><span style='display:inline-block;padding:4px 12px;border-radius:6px;"
            f"color:#fff;font-weight:700;background:{color}'>{status}</span>"
            f" &nbsp; confidence: {confidence}</p>\n"
            f"<ul>{reason_items}</ul>\n"
            f"{action_table}\n"
            "<p><em>Field screening only — does not replace a detailed Level 2/3 "
            "assessment.</em></p>\n"
            "</div>"
        )

    @staticmethod
    def _section_repair_recommendation(
        recommendation: Mapping[str, Any], component_id: str = "",
    ) -> str:
        """Render composite-repair class screening for REPAIR verdict reports."""
        prefix = f"{html.escape(component_id)} — " if component_id else ""
        candidates = recommendation.get("candidate_classes", []) or []
        candidate_text = ", ".join(str(c) for c in candidates) or "none"
        excluded = recommendation.get("excluded", {}) or {}
        basis = recommendation.get("standards_basis", []) or []
        interval = recommendation.get("reinspection_interval_yr")
        if interval is not None:
            interval = validate.positive("reinspection_interval_yr", interval)
        interval_row = (
            "<tr><td>Re-inspection interval</td>"
            f"<td>{interval} yr</td></tr>\n"
            if interval is not None
            else ""
        )
        excluded_rows = "".join(
            "<tr>"
            f"<td>{html.escape(str(cls))}</td>"
            f"<td>{html.escape(str(reason))}</td>"
            "</tr>"
            for cls, reason in excluded.items()
        )
        basis_items = "".join(f"<li>{html.escape(str(item))}</li>" for item in basis)
        summary = html.escape(str(recommendation.get("summary", "")))
        iso_type = html.escape(str(recommendation.get("iso_defect_type", "")))
        return (
            "<div class='section'>\n"
            f"<h2>{prefix}Composite Repair Recommendation</h2>\n"
            f"<p><strong>{summary}</strong></p>\n"
            "<table>\n"
            "<tr><th>Parameter</th><th>Value</th></tr>\n"
            f"<tr><td>ISO 24817 defect type</td><td>{iso_type}</td></tr>\n"
            f"<tr><td>Candidate repair class(es)</td><td>"
            f"{html.escape(candidate_text)}</td></tr>\n"
            f"{interval_row}"
            "</table>\n"
            "<h3>Excluded classes</h3>\n"
            "<table><tr><th>Class</th><th>Reason</th></tr>"
            f"{excluded_rows}</table>\n"
            f"<h3>Basis</h3><ul>{basis_items}</ul>\n"
            "<p class='disclaimer'>Screening only; quantitative laminate design, "
            "installation procedure, and competent-person review remain required.</p>\n"
            "</div>"
        )

    # ------------------------------------------------------------------
    # Section builders
    # ------------------------------------------------------------------

    @staticmethod
    def _html_head(component_id: str, date: str) -> str:
        title = html.escape(f"FFS Assessment Report — {component_id} — {date}")
        return (
            f"<!DOCTYPE html>\n<html lang='en'>\n<head>\n"
            f"<meta charset='UTF-8'>\n"
            f"<meta name='viewport' content='width=device-width, initial-scale=1.0'>\n"
            f"<title>{title}</title>\n"
            f"{_CSS}\n"
            f"</head>\n<body>\n"
            f"<h1>Fitness-for-Service Assessment Report</h1>\n"
            f"<p><strong>Component:</strong> {html.escape(component_id)} &nbsp;|&nbsp; "
            f"<strong>Date:</strong> {html.escape(date)}</p>\n"
        )

    @staticmethod
    def _html_foot(
        applicability: Optional[Applicability] = None,
        methodology: str = API_579_FOOTER,
    ) -> str:
        """Close the report with the flags raised and the method actually applied.

        ``methodology`` states the criteria the report applied.  A report built
        from B31G/DNV or a membrane screen names that basis instead of the
        API 579-1 default (#2331); an empty statement is rejected.
        """
        if not isinstance(methodology, str) or not methodology.strip():
            raise ValueError("methodology must name the criteria the report applied")
        flags = ""
        if applicability is not None and not applicability.ok:
            items = "".join(
                f"<li><code>{html.escape(str(f))}</code> &mdash; "
                f"{html.escape(str(n))}</li>"
                for f, n in zip(applicability.flags, applicability.notes)
            )
            flags = (
                "<div class='section' id='applicability-flags'>"
                "<h3>Applicability flags raised</h3>"
                "<p>The defect lies outside the calibrated range of the "
                "strength method(s) below; the numeric results are reported "
                "for reference only and no acceptance is issued.</p>"
                f"<ul>{items}</ul></div>\n"
            )
        return (
            f"{flags}"
            "<div class='disclaimer'>"
            "This report is generated by the digitalmodel FFS assessment module. "
            "All results are based on the data and assumptions provided. "
            "Engineering judgement is required to interpret results near acceptance limits. "
            "This report does not constitute a certified engineering assessment. "
            f"{html.escape(methodology.strip())}"
            "</div>\n</body>\n</html>"
        )

    @staticmethod
    def _section_executive_summary(
        component_id: str,
        date: str,
        verdict: str,
        verdict_color: str,
        criterion: str,
        remaining_life: float,
        design_code: str,
        rsf: float,
        rsf_a: float,
        rerated_mawp_psi: float | None = None,
        verdict_label: str | None = None,
        corrosion_rate_in_per_yr: Optional[float] = None,
    ) -> str:
        label = verdict_label or verdict
        rl_str = _life_text(remaining_life, corrosion_rate_in_per_yr, summary=True)
        rsf_str = _rsf_text(rsf, rsf_a)
        rsfa_str = _allowable_text(rsf_a) if math.isfinite(rsf_a) else "Not evaluated"
        # A decision without a governing criterion reads "Not evaluated",
        # never an empty cell (#5438).
        criterion_str = (
            html.escape(criterion.strip())
            if criterion and criterion.strip()
            else "Not evaluated"
        )
        return (
            "<div class='section'>\n"
            "<h2>1. Executive Summary</h2>\n"
            f"<p><span class='verdict-badge' style='background-color:{verdict_color}'>"
            f"{html.escape(label)}</span></p>\n"
            "<table>\n"
            "<tr><th>Parameter</th><th>Value</th></tr>\n"
            f"<tr><td>Component ID</td><td>{html.escape(component_id)}</td></tr>\n"
            f"<tr><td>Assessment Date</td><td>{html.escape(date)}</td></tr>\n"
            f"<tr><td>Design Code</td><td>{html.escape(design_code)}</td></tr>\n"
            f"<tr><td>Governing Standard</td><td>API 579-1/ASME FFS-1 2021 Edition</td></tr>\n"
            f"<tr><td>Assessment Verdict</td><td><strong>{html.escape(label)}</strong></td></tr>\n"
            f"<tr><td>Remaining Strength Factor (RSF)</td><td>{rsf_str}</td></tr>\n"
            f"<tr><td>Allowable RSF (RSFa)</td><td>{rsfa_str}</td></tr>\n"
            f"<tr><td>Estimated Remaining Life</td><td>{rl_str}</td></tr>\n"
            + (
                f"<tr><td>Re-rated MAWP (MAWP_r = MAWP &times; RSF/RSFa, "
                f"&sect;2.4.2.2)</td><td>{_mawp_text(rerated_mawp_psi)} psi</td></tr>\n"
                if verdict in ("RE_RATE", "DERATE") and rerated_mawp_psi is not None
                else ""
            )
            + f"<tr><td>Governing Criterion</td><td>{criterion_str}</td></tr>\n"
            "</table>\n"
            "</div>\n"
        )

    @staticmethod
    def _section_component_data(
        component_id: str,
        date: str,
        od: float,
        id_: float,
        wt: float,
        pressure: float,
        code: str,
        smys: Optional[float],
        corr_rate: Optional[float],
    ) -> str:
        smys_str = f"{smys:,} psi" if smys is not None else "Not specified"
        rate_str = (
            f"{_projection_text(corr_rate, 4)} in/yr" if corr_rate is not None else "Not specified"
        )
        return (
            "<div class='section'>\n"
            "<h2>2. Component Data Sheet</h2>\n"
            "<table>\n"
            "<tr><th>Property</th><th>Value</th><th>Unit</th></tr>\n"
            f"<tr><td>Component ID</td><td>{html.escape(component_id)}</td><td>—</td></tr>\n"
            f"<tr><td>Nominal Outside Diameter</td><td>{od:.4f}</td><td>inch</td></tr>\n"
            f"<tr><td>Nominal Inside Diameter</td><td>{id_:.4f}</td><td>inch</td></tr>\n"
            f"<tr><td>Nominal Wall Thickness</td><td>{wt:.4f}</td><td>inch</td></tr>\n"
            f"<tr><td>Design Pressure</td><td>{pressure:,.1f}</td><td>psi</td></tr>\n"
            f"<tr><td>Design Code</td><td>{html.escape(code)}</td><td>—</td></tr>\n"
            f"<tr><td>SMYS</td><td>{smys_str}</td><td>—</td></tr>\n"
            f"<tr><td>Corrosion Rate</td><td>{rate_str}</td><td>—</td></tr>\n"
            f"<tr><td>Assessment Date</td><td>{html.escape(date)}</td><td>—</td></tr>\n"
            "</table>\n"
            "</div>\n"
        )

    @staticmethod
    def _section_level1(
        t_mm: float, t_min: float, code: str, *, level1_verdict: Optional[str] = None,
    ) -> str:
        """Show nonnegative, finite walls in inches for a named design code.

        A NaN measured wall denotes an unmeasured grid and cannot give a
        margin or a pass. The optional verdict accepts Level 1 decision labels
        and the short report label FAIL.
        """
        t_min = validate.non_negative("t_min", t_min)
        t_mm = validate.real("t_mm", t_mm)
        if not math.isnan(t_mm):
            t_mm = validate.non_negative("t_mm", t_mm)
        if not isinstance(code, str) or not code.strip():
            raise ValueError("code must be a nonempty design code")
        if level1_verdict is not None and (
            not isinstance(level1_verdict, str)
            or level1_verdict not in ("ACCEPT", "FAIL", "FAIL_LEVEL_1", "REJECT", "NOT_EVALUATED")
        ):
            raise ValueError(f"Invalid level1_verdict: {level1_verdict!r}")

        at_limit = math.isclose(t_mm, t_min, rel_tol=LIMIT_REL_TOL, abs_tol=0.0)
        margin = 0.0 if at_limit else t_mm - t_min
        wall_fails = not within_limit(t_min, t_mm)
        t_mm_str = _fixed_beside(t_mm, 4, t_min, wall_fails)
        margin_str = _projection_text(margin, 4) if math.isfinite(margin) else "Not evaluated"
        # The decision's Level 1 verdict (FCA, pitting ligament screen) governs
        # when supplied; the raw wall comparison cannot override it, and an
        # absent verdict is not evaluated, never an ACCEPT (#3279 A24).
        if level1_verdict is None or not math.isfinite(t_mm):
            verdict, color = "NOT EVALUATED", _DEFAULT_COLOR
        else:
            passed = not wall_fails and level1_verdict == "ACCEPT"
            verdict = "ACCEPT" if passed else "FAIL"
            color = _VERDICT_COLORS.get("ACCEPT" if passed else "REPAIR", _DEFAULT_COLOR)
        return (
            "<div class='section'>\n"
            "<h2>3. Level 1 Assessment (API 579 Part 4/5 §4.3 / §5.3)</h2>\n"
            "<table>\n"
            "<tr><th>Parameter</th><th>Value (inch)</th><th>Status</th></tr>\n"
            f"<tr><td>Minimum Measured Thickness (t_mm)</td><td>{t_mm_str}</td><td>—</td></tr>\n"
            f"<tr><td>Required Minimum Thickness (t_min) [{html.escape(code)}]</td>"
            f"<td>{t_min:.4f}</td><td>—</td></tr>\n"
            f"<tr><td>Margin (t_mm &#8722; t_min)</td><td>{margin_str}</td>"
            f"<td style='color:{color}'><strong>{html.escape(verdict)}</strong></td></tr>\n"
            "</table>\n"
            "</div>\n"
        )

    @staticmethod
    def _section_level2(
        rsf: float,
        rsf_a: float,
        t_am: float,
        t_mm: float,
        decision: dict,
        *,
        applicability: Optional[Applicability] = None,
    ) -> str:
        rsf_str = _rsf_text(rsf, rsf_a)
        rsfa_str = _allowable_text(rsf_a) if math.isfinite(rsf_a) else "Not evaluated"
        verdict = (("ACCEPT" if within_limit(rsf_a, rsf) else "FAIL")
                   if math.isfinite(rsf) and math.isfinite(rsf_a) else "NOT_EVALUATED")
        # An ACCEPT badge needs a qualified method and an accepting Level 2
        # verdict; a raised flag or other Level 2 outcome withholds it (#3279 A24).
        if verdict == "ACCEPT" and (
                (applicability is not None and not applicability.ok)
                or decision.get("level2_verdict") != "ACCEPT"):
            verdict = "NOT_EVALUATED"
        color = _DEFAULT_COLOR if verdict == "NOT_EVALUATED" else _VERDICT_COLORS.get(
            "ACCEPT" if verdict == "ACCEPT" else "REPAIR", _DEFAULT_COLOR
        )
        folias = decision.get("folias_factor")
        if folias is not None:
            folias = validate.real("folias_factor", folias)
            if math.isfinite(folias):
                validate.in_range("folias_factor", folias, 1.0, math.sqrt(1 + 0.48 * 20**2))
        folias_str = (f"{folias:.4f}" if folias is not None and math.isfinite(folias)
                      else "Not evaluated")
        l2_verdict = str(decision.get("level2_verdict") or "Not evaluated")
        return (
            "<div class='section'>\n"
            "<h2>4. Level 2 Assessment (API 579 Part 4/5 §4.4 / §5.4)</h2>\n"
            "<table>\n"
            "<tr><th>Parameter</th><th>Value</th><th>Status</th></tr>\n"
            f"<tr><td>Area-Averaged Thickness (t_am)</td><td>{_inch_text(t_am)}</td><td>—</td></tr>\n"
            f"<tr><td>Minimum Measured Thickness (t_mm)</td><td>{_inch_text(t_mm)}</td><td>—</td></tr>\n"
            f"<tr><td>Folias Bulging Factor (M_t)</td><td>{folias_str}</td><td>—</td></tr>\n"
            f"<tr><td>Remaining Strength Factor (RSF)</td><td>{rsf_str}</td>"
            f"<td style='color:{color}'><strong>{html.escape(verdict)}</strong></td></tr>\n"
            f"<tr><td>Allowable RSF (RSFa)</td><td>{rsfa_str}</td><td>—</td></tr>\n"
            f"<tr><td>Level 2 Verdict</td>"
            f"<td colspan='2'><strong>{html.escape(l2_verdict)}</strong></td></tr>\n"
            "</table>\n"
            "<p class='disclaimer'>Level 2 screening models refer to API 579-1/ASME FFS-1 "
            "(2021) Part 4 §4.4.3 (GML) and Part 5 §5.4.3 (LML). Clause correspondence "
            "is assumed. RSFa is the supplied assessment criterion.</p>\n"
            "</div>\n"
        )

    @staticmethod
    def _section_remaining_life(
        t_mm: float,
        t_min: float,
        remaining_life: float,
        corr_rate: Optional[float],
    ) -> str:
        rl_str = _life_text(remaining_life, corr_rate)
        t_mm_str = _fixed_beside(t_mm, 4, t_min, not within_limit(t_min, t_mm))
        t_mm_str += " inch" if math.isfinite(t_mm) else ""
        rate_str = f"{_projection_text(corr_rate, 4)} in/yr" if corr_rate is not None else "Not provided"
        return (
            "<div class='section'>\n"
            "<h2>5. Remaining Life Projection</h2>\n"
            "<table>\n"
            "<tr><th>Parameter</th><th>Value</th></tr>\n"
            f"<tr><td>Current Minimum Thickness (t_mm)</td><td>{t_mm_str}</td></tr>\n"
            f"<tr><td>Acceptance Threshold (t_min)</td><td>{t_min:.4f} inch</td></tr>\n"
            f"<tr><td>Corrosion Rate</td><td>{rate_str}</td></tr>\n"
            f"<tr><td>Estimated Remaining Life</td><td><strong>{rl_str}</strong></td></tr>\n"
            "</table>\n"
            "<p class='disclaimer'>Remaining life = (t_mm &#8722; t_min) / corrosion_rate.  "
            "Based on linear extrapolation only.  Accelerating corrosion or "
            "pitting may reduce actual service life.  Consult API 570/510 for "
            "inspection interval planning.</p>\n"
            "</div>\n"
        )

    @staticmethod
    def _section_methodology(design_code: str) -> str:
        rows = [
            ("API 579-1/ASME FFS-1", "2021 3rd Ed.", "Part 4 GML; Part 5 LML; Fig 2.1"),
            (html.escape(design_code), "Current", "t_min calculation"),
        ]
        eq_rows = [
            (
                "t_min B31.8",
                "t=P&#183;D/(2&#183;SMYS&#183;F&#183;E&#183;T)",
                "B31.8 §841.1.1",
            ),
            ("t_min B31.4", "t=P&#183;D/(2&#183;SMYS&#183;F&#183;E)", "B31.4 §403.2.1"),
            (
                "t_min ASME VIII",
                "t=P&#183;R/(S&#183;E&#8722;0.6P)",
                "BPVC VIII UG-27(c)(1)",
            ),
            (
                "Folias M_t",
                "1 for &#955; &le; 0.354, otherwise &#8730;(1+0.48 min(&#955;, 20)&#178;), "
                "&#955;=1.285L_a/&#8730;(D t_min), D=OD&#8722;2 t_min",
                "Level2Engine simplified screen",
            ),
            ("RSF LML", "R_t/(1&#8722;(1&#8722;R_t)/M_t)", "API 579 §5.4.3 (assumed)"),
        ]
        std_table = (
            "<table><tr><th>Standard</th><th>Edition</th><th>Application</th></tr>"
            + "".join(
                f"<tr><td>{a}</td><td>{b}</td><td>{c}</td></tr>" for a, b, c in rows
            )
            + "</table>"
        )
        eq_table = (
            "<table><tr><th>Parameter</th><th>Equation</th><th>Reference</th></tr>"
            + "".join(
                f"<tr><td>{a}</td><td>{b}</td><td>{c}</td></tr>" for a, b, c in eq_rows
            )
            + "</table>"
        )
        limits = (
            "<ul><li>Calculations in US Customary units (inches, psi).</li>"
            "<li>Remaining life: linear extrapolation only.</li>"
            "<li>Part 6 pitting and Part 7 HIC out of scope.</li>"
            "<li>Results near limits require certified engineering review.</li></ul>"
        )
        return (
            "<div class='section'>\n<h2>6. Methodology &amp; References</h2>\n"
            f"<h3>Standards</h3>{std_table}"
            f"<h3>Key Equations</h3>{eq_table}"
            f"<h3>Assumptions &amp; Limitations</h3>{limits}\n</div>\n"
        )

    @staticmethod
    def _section_heatmap(plotly_json: str) -> str:
        return (
            "<div class='section'>\n"
            "<h2>Inspection Data — Wall Thickness Heatmap</h2>\n"
            "<div id='ffs-heatmap'></div>\n"
            "<script src='https://cdn.plot.ly/plotly-2.27.0.min.js'></script>\n"
            f"<script>Plotly.newPlot('ffs-heatmap', {plotly_json});</script>\n"
            "</div>\n"
        )

    @staticmethod
    def _section_appendix(grid_df: pd.DataFrame) -> str:
        # Show up to 20 rows x 10 cols to keep the report manageable
        display_df = grid_df.iloc[:20, :10].round(4)
        nr, nc = display_df.shape
        tr, tc = grid_df.shape
        hdr = (
            "<tr><th>Row\\Col</th>"
            + "".join(f"<th>{c}</th>" for c in display_df.columns)
            + "</tr>"
        )
        rows = "".join(
            f"<tr><td>{idx}</td>"
            + "".join("<td>Not measured</td>" if pd.isna(v) else f"<td>{v:.4f}</td>"
                      for v in row.values)
            + "</tr>"
            for idx, row in display_df.iterrows()
        )
        note = (
            f"<p class='disclaimer'>Showing {nr} of {tr} rows, {nc} of {tc} cols.</p>"
            if tr > nr or tc > nc
            else ""
        )
        return (
            "<div class='section'>\n<h2>Appendix — Grid Data (inches)</h2>\n"
            f"<table>{hdr}{rows}</table>{note}\n</div>\n"
        )
