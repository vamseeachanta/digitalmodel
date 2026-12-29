# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

# ABOUTME: Thin engine router exposing the Phase-1 FFS coordinator (assess_component)
# ABOUTME: under the engine basename "ffs" (workspace-hub#3285). kind: in_memory.
"""Engine route for the canonical FFS metal-loss coordinator.

This adapter gives ``asset_integrity/assessment/ffs_coordinator.assess_component``
an engine basename (``ffs``) so it is callable both from the durable CLI path
(``uv run python -m digitalmodel <input.yml>``) and from the deterministic
``digitalmodel.workflow_api.run_workflow("ffs-metal-loss", ...)`` entrypoint.

No assessment physics lives here -- every number comes from the validated
Phase-1 chain. The router only normalises the cfg inputs into a
:class:`FFSComponent` + grid, runs ``assess_component``, and parks the indexed
17-key ``FFSAssessmentResult.to_dict()`` (the #1066 indexed result surface) on
``cfg["ffs"]`` so the registry ``result: {kind: in_memory, key: ffs}`` descriptor
can locate it.

When the ``ffs_assessment`` block sets ``output_dir`` (a non-empty path string),
the router also writes ``ffs-metal-loss-report.html`` there with
:meth:`FFSReport.generate_html` and puts its path on ``cfg["ffs_report_path"]``
(#2180). ``report_date`` is then required as an ISO ``YYYY-MM-DD`` string, so
the report never reads the clock and two runs give the same bytes. The report
shows the gross measured wall, so ``output_dir`` is refused when
``component.fca_in`` is not 0 (the verdicts then rest on the net wall).
"""

from __future__ import annotations

import datetime
from typing import Any

import numpy as np

from digitalmodel.asset_integrity.assessment import (
    FFSComponent,
    assess_component,
)
from digitalmodel.asset_integrity.assessment.ffs_coordinator import _to_grid_df
from digitalmodel.asset_integrity.assessment.ffs_report import FFSReport
from digitalmodel.asset_integrity.assessment.ffs_router import _check_cell_types
from digitalmodel.asset_integrity.assessment.screening_report import store_report
from digitalmodel.common import validate

REPORT_FILENAME = "ffs-metal-loss-report.html"


class FFSWorkflow:
    """Engine adapter for the Phase-1 FFS coordinator (basename ``ffs``)."""

    def router(self, cfg: dict[str, Any]) -> dict[str, Any]:
        ffs_cfg = cfg.get("ffs_assessment")
        if not ffs_cfg:
            raise KeyError(
                "ffs workflow requires an 'ffs_assessment' block with "
                "'component' and 'grid' keys"
            )

        output_dir = _output_dir(ffs_cfg.get("output_dir"))
        report_date = ffs_cfg.get("report_date")
        if output_dir is not None or report_date is not None:
            report_date = _report_date(report_date)

        component = FFSComponent(**ffs_cfg["component"])
        if output_dir is not None:
            _require_zero_fca(component.fca_in)
        grid = _to_grid(ffs_cfg["grid"])
        input_units = ffs_cfg.get("input_units", "in")
        result = assess_component(
            component,
            grid,
            input_units=input_units,
            force_type=ffs_cfg.get("force_type"),
            row_spacing_in=ffs_cfg.get("row_spacing_in"),
            repair_context=ffs_cfg.get("repair_context"),
        )

        # in-memory locator target: cfg[basename] == cfg["ffs"] (the 17-key
        # indexed FFSAssessmentResult.to_dict() indexed shape, #1066).
        cfg[cfg["basename"]] = result.to_dict()
        if output_dir is not None:
            html = _render_report(component, grid, input_units, result, report_date)
            stored = store_report(
                {"report_html": html},
                {"output_dir": output_dir},
                REPORT_FILENAME,
                cfg.get("_config_dir_path"),
            )
            cfg["ffs_report_path"] = stored["report_path"]
        return cfg


def _output_dir(value: Any) -> str | None:
    """Accept a non-empty path string; ``None`` means no report is written."""
    if value is None:
        return None
    if not isinstance(value, str) or not value.strip():
        raise ValueError(
            f"ffs_assessment.output_dir must be a non-empty path string, got {value!r}"
        )
    return value


def _require_zero_fca(value: Any) -> None:
    """Refuse the report when a future corrosion allowance is set.

    ``assess_component`` deducts ``fca_in`` before the Level 1 wall screen and
    the Level 2 RSF, but :meth:`FFSReport.generate_html` recomputes t_mm, t_am
    and the Level 1 margin from the gross grid and never shows the FCA. Its
    rows would then disagree with the verdicts beside them, so the report is
    written only for ``fca_in == 0``. Accepted domain: a finite real scalar
    >= 0 (``validate.non_negative``); only 0 lets the report be written.
    """
    fca = validate.non_negative("ffs_assessment.component.fca_in", value)
    if fca != 0.0:
        raise ValueError(
            "ffs_assessment.output_dir cannot be used with component.fca_in "
            f"= {fca!r}: the HTML report shows the gross wall, not the net "
            "wall the verdicts rest on; set fca_in to 0 or drop output_dir"
        )


def _report_date(value: Any) -> str:
    """Accept only an ISO ``YYYY-MM-DD`` string naming a real calendar date.

    A YAML date written without quotes loads as ``datetime.date``; it is refused
    so the report date is always the exact text of the input file.
    """
    if isinstance(value, str) and len(value) == 10:
        try:
            if datetime.date.fromisoformat(value).isoformat() == value:
                return value
        except ValueError:
            pass
    raise ValueError(
        "ffs_assessment.report_date must be a quoted ISO date string "
        f"'YYYY-MM-DD' when output_dir is set, got {value!r}"
    )


def _render_report(component, grid, input_units, result, report_date) -> str:
    """Render the metal-loss result with the existing FFS HTML report."""
    return FFSReport.generate_html(
        _to_grid_df(grid, input_units),
        result.decision,
        component.component_id,
        component.nominal_od_in,
        component.nominal_wt_in,
        result.t_min_in,
        component.design_code,
        component.design_pressure_psi,
        assessment_date=report_date,
        smys_psi=component.smys_psi,
        corrosion_rate_in_per_yr=component.corrosion_rate_in_per_yr,
        sufficiency=result.sufficiency,
        repair_recommendation=result.repair_recommendation,
        applicability=result.applicability,
    )


def _to_grid(grid: Any):
    """Normalise the cfg-supplied grid to a form ``assess_component`` accepts.

    A YAML fixture supplies the measurement lattice as a list-of-lists; convert
    that to a 2-D float ``np.ndarray``. A string is treated as a CSV path and
    passed through unchanged (``assess_component`` handles DataFrame/ndarray/CSV).
    """
    if isinstance(grid, (list, tuple)):
        _check_cell_types(grid)
        return np.asarray(grid, dtype=float)
    return grid
