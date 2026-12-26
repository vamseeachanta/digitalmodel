"""Adapt Python installation calculations to the existing reporting dispatch."""
import warnings
from dataclasses import asdict, dataclass, is_dataclass, replace
from datetime import datetime
from enum import Enum
from pathlib import Path
from typing import TYPE_CHECKING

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
