"""Adapt Python installation calculations to the existing reporting dispatch."""
import math
import warnings
from collections.abc import Mapping, Sequence
from dataclasses import asdict, dataclass, is_dataclass, replace
from datetime import datetime
from enum import Enum
from html import escape
from pathlib import Path
from typing import TYPE_CHECKING

from digitalmodel.common.validate import non_negative_values, positive

from digitalmodel.marine_ops.installation.jumper_lift import compute_crane_dynamic_utilisation
from digitalmodel.solvers.orcaflex.reporting import OrcaFlexAnalysisReport, generate_orcaflex_report

if TYPE_CHECKING:
    from .jumper_installation import PipelineOutput


def _normalize(value):
    if is_dataclass(value):
        value = asdict(value)
    if isinstance(value, Enum):
        return value.value
    if isinstance(value, dict):
        return {key: _normalize(item) for key, item in value.items()}
    if isinstance(value, (list, tuple)):
        return [_normalize(item) for item in value]
    return value


_COLOURS = ("#2c5282", "#dd6b20", "#38a169", "#d69e2e", "#805ad5", "#e53e3e", "#319795")


def _labels(name: str, labels: Sequence[object]) -> list[str]:
    if not labels:
        raise ValueError(f"{name} must not be empty")
    for label in labels:
        if not isinstance(label, str):
            raise TypeError(f"{name} must be text, got {label!r}")
    return [escape(label) for label in labels]


def weight_pie_svg(items: Mapping[str, float]) -> str:
    """Return a ``<figure>`` with an inline SVG pie of dry lift weights [kg].

    Accepts a non-empty mapping of text labels to finite, non-negative masses
    (``non_negative_values``) whose sum is positive. Each slice is a ``path``
    (a ``circle`` when one slice holds the whole total) whose ``data-value``
    is the mass as given, so the slices sum to the input total.
    """
    labels = _labels("weight labels", list(items))
    masses = non_negative_values("weight masses [kg]", list(items.values()))
    total = positive("total weight [kg]", math.fsum(masses))
    cx = cy = 110.0
    radius = 100.0
    shapes, legend, start = [], [], 0.0
    for index, (label, mass) in enumerate(zip(labels, masses.tolist())):
        colour = _COLOURS[index % len(_COLOURS)]
        attrs = f'fill="{colour}" data-label="{label}" data-value="{mass!r}"'
        sweep = 2.0 * math.pi * mass / total
        if math.isclose(mass, total, rel_tol=1e-9):
            shapes.append(f'<circle cx="{cx}" cy="{cy}" r="{radius}" {attrs}><title>{label}</title></circle>')
        else:
            x0, y0 = cx + radius * math.sin(start), cy - radius * math.cos(start)
            end = start + sweep
            x1, y1 = cx + radius * math.sin(end), cy - radius * math.cos(end)
            large = 1 if sweep > math.pi else 0
            path = (f"M {cx} {cy} Z" if mass == 0.0 else
                    f"M {cx} {cy} L {x0:.3f} {y0:.3f} A {radius} {radius} 0 {large} 1 {x1:.3f} {y1:.3f} Z")
            shapes.append(f'<path d="{path}" {attrs}><title>{label}</title></path>')
        start += sweep
        y = 20 + 18 * index
        legend.append(f'<rect x="240" y="{y - 10}" width="12" height="12" fill="{colour}"/>'
                      f'<text x="258" y="{y}" font-size="12">{label}: {mass:.3f} kg</text>')
    height = max(230, 30 + 18 * len(labels))
    return (f'<figure id="jumper-weight-svg"><svg role="img" width="520" height="{height}" '
            f'viewBox="0 0 520 {height}">{"".join(shapes)}{"".join(legend)}</svg>'
            f"<figcaption>Dry lift weight breakdown [kg]; slices sum to the grand total "
            f"{total:.3f} kg.</figcaption></figure>")


def section_bar_svg(sections: Sequence[Mapping[str, object]]) -> str:
    """Return a ``<figure>`` with an inline SVG bar chart of section lengths [m].

    Accepts a non-empty sequence of dicts with a text ``name`` and a finite,
    non-negative ``length_m`` (``non_negative_values``), at least one of them
    positive. Bar heights are proportional to length; each ``rect`` carries
    the length as given in ``data-value``.
    """
    labels = _labels("section names", [section["name"] for section in sections])
    lengths = non_negative_values("section lengths [m]", [section["length_m"] for section in sections])
    longest = positive("longest section [m]", float(lengths.max()))
    left, top, plot_h, step = 50.0, 10.0, 200.0, 24.0
    width = left + step * len(labels) + 10.0
    bars = []
    for index, (label, length) in enumerate(zip(labels, lengths.tolist())):
        height = plot_h * length / longest
        x = left + step * index
        bars.append(
            f'<rect x="{x + 2:.1f}" y="{top + plot_h - height!r}" width="{step - 4:.1f}" height="{height!r}" '
            f'fill="#2c5282" data-label="{label}" data-value="{length!r}"><title>{label}: {length:.3f} m</title></rect>'
            f'<text x="{x + step / 2:.1f}" y="{top + plot_h + 8:.1f}" font-size="9" text-anchor="end" '
            f'transform="rotate(-60 {x + step / 2:.1f} {top + plot_h + 8:.1f})">{label}</text>'
        )
    axis = (f'<line x1="{left}" y1="{top}" x2="{left}" y2="{top + plot_h}" stroke="#000"/>'
            f'<line x1="{left}" y1="{top + plot_h}" x2="{width - 10}" y2="{top + plot_h}" stroke="#000"/>'
            f'<text x="{left - 4}" y="{top + 4}" font-size="10" text-anchor="end">{longest:.3f}</text>'
            f'<text x="{left - 4}" y="{top + plot_h}" font-size="10" text-anchor="end">0</text>'
            f'<text x="12" y="{top + plot_h / 2}" font-size="10" transform="rotate(-90 12 {top + plot_h / 2})" '
            f'text-anchor="middle">Length [m]</text>')
    return (f'<figure id="jumper-lengths-svg"><svg role="img" width="{width:.0f}" height="330" '
            f'viewBox="0 0 {width:.0f} 330">{axis}{"".join(bars)}</svg>'
            f"<figcaption>Section lengths [m] including connectors; {len(labels)} bars summing to "
            f"{math.fsum(lengths):.3f} m.</figcaption></figure>")


def build_installation_report(output: "PipelineOutput") -> OrcaFlexAnalysisReport:
    """Copy only the calculation contract; source narratives are not metadata."""
    results = output.jumper_analysis
    payload = {key: _normalize(results[key]) for key in (
        "config", "pipe_properties", "buoyancy_module", "strake_module", "pipe_geometry",
        "orcaflex_sections", "weight_check", "weight_uninsulated", "cog_uninsulated",
        "cog_insulated", "cranes",
    )}
    weight = payload["weight_check"]
    lift_te = weight["grand_total_kg"] / 1000.0
    for name, crane in results["cranes"].items():
        # Dynamic factor on the load, not on the crane SWL (#5226). It is the factor of the
        # job, as in the Go/No-Go evaluation: the crane table holds the workbook's 1.3.
        crane = replace(crane, ddf=results["config"].ddf)
        payload["cranes"][name].update(
            ddf=crane.ddf, lift_te=lift_te,
            dynamic_utilisation=compute_crane_dynamic_utilisation(crane, lift_te),
        )
    payload["weight_items"] = {
        **weight["kit_weights_kg"], "Buoyancy modules": weight["total_buoy_kg"],
        "Strakes": weight["total_strake_kg"], "Clamps": weight["total_clamp_kg"],
    }
    payload["svg_figures"] = {
        "weight": weight_pie_svg(payload["weight_items"]),
        "lengths": section_bar_svg(payload["orcaflex_sections"]),
    }
    payload["criteria"] = _normalize(output.go_no_go.criteria) if output.go_no_go else []
    payload["decision"] = output.go_no_go.overall_state.value if output.go_no_go else "not evaluated"
    return OrcaFlexAnalysisReport(
        project_name="Jumper installation calculations", structure_id=output.config_name,
        structure_type="jumper", date=datetime.fromisoformat(output.timestamp),
        jumper_installation=payload,
    )


def write_installation_report(output: "PipelineOutput", output_dir: str) -> Path:
    """Write one offline HTML file; PDF is opt-in, see ``write_installation_report_pdf``."""
    return generate_orcaflex_report(
        build_installation_report(output), Path(output_dir) / "jumper_installation.html",
        include_plotlyjs="inline",
    )


@dataclass(frozen=True)
class InstallationReportFiles:
    """The HTML report, the PDF beside it (None when skipped) and any warnings."""

    html: Path
    pdf: Path | None
    warnings: tuple[str, ...] = ()


def write_installation_report_pdf(output: "PipelineOutput", output_dir: str) -> InstallationReportFiles:
    """Write the HTML report, then a PDF of it with WeasyPrint when installed.

    HTML first; WeasyPrint is the optional ``pdf`` extra (team decision of
    14 Nov 2026 on #479) and is imported only here. When it is missing the
    HTML is kept, no PDF is written and the result carries a warning. WeasyPrint
    does not run JavaScript, so Plotly charts appear only in the HTML file.
    """
    html = write_installation_report(output, output_dir)
    try:
        from weasyprint import HTML
    except ImportError:
        message = (
            "PDF skipped: the WeasyPrint backend is not installed "
            "(pip install 'digitalmodel[pdf]'); the HTML report was written"
        )
        warnings.warn(message, UserWarning, stacklevel=2)
        return InstallationReportFiles(html=html, pdf=None, warnings=(message,))
    pdf = html.with_suffix(".pdf")
    HTML(filename=str(html)).write_pdf(str(pdf))
    return InstallationReportFiles(html=html, pdf=pdf)
