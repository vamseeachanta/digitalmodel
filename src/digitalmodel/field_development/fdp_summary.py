# ABOUTME: Renders a screening-level FDP summary (Markdown) from workflow results.
# ABOUTME: Issue #1741/#1746 — final step of the integrated FDP screening workflow.
"""Field development plan (FDP) summary renderer.

Turns a :class:`FieldDevelopmentResult` or :class:`ConceptComparison`
into a Markdown document. The text states that results are screening
level and names the basis of each number; it does not add information
beyond what the workflow computed.
"""

from __future__ import annotations

from typing import Optional, Union

from digitalmodel.field_development.workflow import (
    ConceptComparison,
    FieldDevelopmentResult,
)


def _fmt(value: Optional[float], spec: str = ",.1f") -> str:
    return "n/a" if value is None else format(value, spec)


def _pct(value: Optional[float]) -> str:
    return "n/a" if value is None else f"{value * 100:.1f}%"


def _irr_cell(m) -> str:
    """IRR with its failure reason, or with the other zero-NPV rates (#5235)."""
    if m.irr is None:
        return f"n/a ({m.irr_error})" if m.irr_error else "n/a"
    if m.irr_other:
        others = ", ".join(_pct(r) for r in m.irr_other)
        return f"{_pct(m.irr)} (other rates with zero NPV: {others})"
    return _pct(m.irr)


def _metrics_rows(res: FieldDevelopmentResult) -> list[str]:
    m, c = res.economics.metrics, res.economics.costs
    return [
        f"| CAPEX (USD MM) | {_fmt(c.capex_usd_mm)} |",
        f"| OPEX (USD MM/yr) | {_fmt(c.opex_usd_mm_per_yr)} |",
        f"| ABEX (USD MM) | {_fmt(c.abex_usd_mm)} |",
        f"| NPV at {m.discount_rate * 100:.1f}% (USD MM) | {_fmt(m.npv_usd_mm)} |",
        f"| IRR | {_irr_cell(m)} |",
        f"| MIRR | {_pct(m.mirr)} |",
        f"| Payback (years) | {_fmt(m.payback_years)} |",
    ]


def render_fdp_summary(
    result: Union[FieldDevelopmentResult, ConceptComparison],
    title: Optional[str] = None,
) -> str:
    """Render a Markdown FDP summary.

    For a single result the concept ranking and the economics of the
    evaluated host are given. For a comparison, one economics table row
    per host is given and the highest-NPV host is identified.
    """
    if isinstance(result, ConceptComparison):
        if not result.results:
            raise ValueError("ConceptComparison has no results")
        primary = result.results[0]
        comparison: Optional[ConceptComparison] = result
    else:
        primary = result
        comparison = None

    field = primary.economics.field_name
    lines = [
        f"# {title or 'Field Development Plan Summary'}: {field}",
        "",
        "Screening-level result. Costs are parametric estimates; they do not "
        "replace a concept study.",
        "",
        "## Concept selection",
        "",
        primary.concept.summary,
        "",
        "| Rank | Host | Score | CAPEX range (USD bn) |",
        "|---|---|---|---|",
    ]
    for i, opt in enumerate(primary.concept.ranked_options, 1):
        lo, hi = opt.capex_estimate_usd_bn
        lines.append(f"| {i} | {opt.host_type.value} | {opt.score:.1f} | {lo:.1f}-{hi:.1f} |")
    lines += ["", "Table 1: Ranked host concepts.", "", "## Economics", ""]

    if comparison is None:
        host = primary.evaluated_host or primary.concept.selected_host.value
        lines += [
            f"Evaluated host: {host}. Fiscal regime: {primary.economics.fiscal_regime.value}.",
            "",
            "| Item | Value |",
            "|---|---|",
            *_metrics_rows(primary),
            "",
            "Table 2: Cost and financial metrics.",
        ]
    else:
        rates = {r.economics.metrics.discount_rate for r in comparison.results}
        one_rate = len(rates) == 1
        if one_rate:
            lines += [
                f"| Host | CAPEX (USD MM) | NPV at {rates.pop() * 100:.1f}% (USD MM) "
                "| IRR | Payback (years) |",
                "|---|---|---|---|---|",
            ]
        else:
            lines += [
                "| Host | Discount rate | CAPEX (USD MM) | NPV (USD MM) | IRR | Payback (years) |",
                "|---|---|---|---|---|---|",
            ]
        for r in comparison.results:
            m, c = r.economics.metrics, r.economics.costs
            rate = "" if one_rate else f" {m.discount_rate * 100:.1f}% |"
            lines.append(
                f"| {r.evaluated_host} |{rate} {_fmt(c.capex_usd_mm)} | {_fmt(m.npv_usd_mm)} "
                f"| {_irr_cell(m)} | {_fmt(m.payback_years)} |"
            )
        best = comparison.best
        lines += [
            "",
            "Table 2: Economics by host concept.",
            "",
            f"Highest NPV: {best.evaluated_host} "
            f"({_fmt(best.economics.metrics.npv_usd_mm)} USD MM).",
        ]

    lines += ["", "## Basis", ""]
    if comparison is None:
        costs = primary.economics.costs
        lines += [
            f"- CAPEX source: {costs.capex_source}",
            f"- ABEX source: {costs.abex_source}",
            f"- Economics basis: {primary.economics.basis}",
        ]
    else:
        # Each host has its own basis and cost sources; the first host's
        # alone would mislabel the other rows (#7104).
        for r in comparison.results:
            costs = r.economics.costs
            lines += [
                f"- CAPEX source ({r.evaluated_host}): {costs.capex_source}",
                f"- ABEX source ({r.evaluated_host}): {costs.abex_source}",
                f"- Economics basis ({r.evaluated_host}): {r.economics.basis}",
            ]
    lines.append("")
    return "\n".join(lines)
