"""Workflow W5 step 3: one report for ABS panel buckling and bulkhead scantlings.

Joins :func:`.abs_buckling_workflow.render_report` (ABS 2024 3-2-A4/9.1) and the
:mod:`.abs_scantlings` checks (ABS 2014 3-2-9/5.1, 5.3) under one verdict, and
builds the synthetic sample report kept at
docs/domains/structural/structural_analysis/w5-abs-sample-report.md (no client data).
"""

from digitalmodel.common.limits import display_round

from .abs_buckling_workflow import NOTICE, PanelCheck, abs_panel_check, render_report
from .abs_scantlings import ScantlingCheck, abs_bulkhead_scantlings
from .models import STEEL_GRADE_A
from .panel_buckling import StiffenedPanelGeometry, StiffenerGeometry

SAMPLE_TITLE = "W5 sample: synthetic bulkhead panel, ABS buckling and scantlings"
# Tee 180x9 web, 80x12 flange at 720 mm on 10 mm plate, 3000 mm span.
SAMPLE_PANEL = StiffenedPanelGeometry(3000, 10, StiffenerGeometry(180, 9, 80, 12, 720))
SAMPLE_LOADS = {"compression_mpa": 100, "shear_mpa": 50, "stress_ratio": 0.5}
# 261 cm3: gross tee with 720x10 plating, flange side, worked by hand.
SAMPLE_BULKHEAD = {
    "actual_thickness_mm": 10, "actual_modulus_cm3": 261, "spacing_mm": 720,
    "span_mm": 3000, "plate_head_m": 9, "stiffener_distance_m": 9,
    "yield_mpa": 235, "tensile_mpa": 400, "end_attachment": "clips",
}


def render_w5_report(
    check: PanelCheck, scantlings: tuple[ScantlingCheck, ...], *, title: str
) -> str:
    """Markdown report: overall verdict first, then buckling, then scantlings.

    Domain: ``check`` a PanelCheck, ``scantlings`` a non-empty tuple of
    ScantlingCheck (as returned by abs_bulkhead_scantlings); anything else is
    refused with TypeError or ValueError.
    """
    if not isinstance(check, PanelCheck):
        raise TypeError(f"check must be a PanelCheck, got {type(check).__name__}")
    if not isinstance(scantlings, tuple) or not scantlings or not all(
        isinstance(s, ScantlingCheck) for s in scantlings
    ):
        raise ValueError("scantlings must be a non-empty tuple of ScantlingCheck")
    passes = check.passes and all(s.passes for s in scantlings)
    buckling = render_report(check, title=title).split("\n")
    body = buckling[2:-3]  # drop the title, the notice and their blank lines
    lines = [
        f"# {title}",
        "",
        f"**{'PASS' if passes else 'FAIL'}**: buckling (section 1) and scantlings "
        "(section 2) together.",
        "",
        "## 1. Buckling, ABS 2024 3-2-A4/9.1",
        "",
        *body,
        "",
        "## 2. Bulkhead scantlings, ABS 2014 3-2-9",
        "",
        "| Item | Clause | Actual | Required | Unit | Ratio | Result |",
        "|---|---|---|---|---|---|---|",
    ]
    for s in scantlings:
        ratio = display_round(s.required / s.actual, 3, 1.0)
        d = 3 if s.unit == "mm" else 1  # thickness to three decimals (house style)
        lines.append(
            f"| {s.item} | {s.clause} | {s.actual:.{d}f} | {s.required:.{d}f} | {s.unit} | "
            f"{ratio} | {'PASS' if s.passes else 'FAIL'} |"
        )
    lines += [
        "",
        "Table 2. Scantlings; ratio is required / actual, passing at 1.0 or less.",
        "",
        NOTICE,
        "",
    ]
    return "\n".join(lines)


def sample_report() -> str:
    """The synthetic W5 sample report (Grade A steel, inputs above)."""
    check = abs_panel_check(
        SAMPLE_PANEL, STEEL_GRADE_A, as_built_flange_thickness=12, **SAMPLE_LOADS
    )
    return render_w5_report(check, abs_bulkhead_scantlings(**SAMPLE_BULKHEAD),
                            title=SAMPLE_TITLE)
