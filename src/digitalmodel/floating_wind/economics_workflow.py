"""UV-workflow router for floating-wind LCOE/TOTEX (issue #1226).

Closing slice of the economics epic (#1220): make the LCOE engine dispatchable
from a committed ``input.yml`` via the digitalmodel engine::

    uv run python -m digitalmodel examples/workflows/floating-wind-economics/input.yml

(basename ``floating_wind_economics``). The router builds a project economics
case from the config, computes LCOE, optionally runs a cost-driver sweep (#1223)
and a reliability scenario (#1222), writes a JSON summary and -- when asked -- a
one-page LCOE/TOTEX data sheet (#1226 report). Licence-free; no OrcaFlex.

Config shape (under the ``floating_wind_economics`` key)::

    floating_wind_economics:
      project:            # ProjectEconomics fields (turbine, capex, financial, ...)
        ...
      reliability:        # optional — failure-rate reduction scenario
        failure_rate_reduction: 0.5
      sensitivities:      # optional — list of {name, changes:[{path, scale|value}]}
        - name: design_life_30yr
          changes: [{path: financial.design_life_years, value: 30}]
    output:
      summary_json: path/to/summary.json     # optional
      data_sheet_html: path/to/datasheet.html # optional

For back-compat the project fields may sit directly under
``floating_wind_economics`` (no ``project`` wrapper) -- the packaged base case
(#1221) is exactly that shape. The engine merges that base case beside a user's
``project`` block, so ``ProjectEconomics`` field names are accepted next to
``project`` (the ``project`` block wins).

Refusals (#7105, module report revision K): a key under
``floating_wind_economics`` that is neither a ``ProjectEconomics`` field nor
``project``, ``reliability``, ``sensitivities`` or ``result`` raises
``ValueError`` (F25: a misspelt ``reliablity`` ran the case without the
scenario). A ``reliability`` block that is given is validated even when empty,
and ``sensitivities`` must be a list (F26).
"""

from __future__ import annotations

import json
from collections.abc import Mapping
from pathlib import Path
from typing import Any

from digitalmodel.floating_wind.economics import (
    LCOEResult,
    ProjectEconomics,
    compute_lcoe,
)
from digitalmodel.floating_wind.reliability import (
    ReliabilityScenario,
    lcoe_with_reliability,
)
from digitalmodel.floating_wind.sweep import DriverScenario, run_sweep

__all__ = ["FloatingWindEconomicsWorkflow"]

#: Workflow blocks accepted under ``floating_wind_economics`` beside the
#: ``ProjectEconomics`` fields; ``result`` is the router's own output.
WORKFLOW_KEYS = frozenset({"project", "reliability", "sensitivities", "result"})


def _check_keys(spec: dict) -> None:
    """Refuse a key that no part of the workflow reads (F25)."""
    unknown = sorted(set(spec) - WORKFLOW_KEYS - set(ProjectEconomics.model_fields))
    if unknown:
        raise ValueError(
            f"floating_wind_economics: unknown key(s) {unknown}; expected ProjectEconomics "
            f"fields or {sorted(WORKFLOW_KEYS)}"
        )


class FloatingWindEconomicsWorkflow:
    """Run a floating-wind LCOE/TOTEX case from a cfg dict."""

    def router(self, cfg: dict) -> dict:
        """Run a flat or wrapped project in a mutable configuration dictionary.

        The project, optional reliability mapping and sensitivity list use
        their model bounds on finite real scalars (including NumPy numbers).
        A previous result is replaced on each run.
        """
        spec = cfg.get("floating_wind_economics") or {}
        _check_keys(spec)
        if "project" in spec:
            project = spec["project"]
        else:
            project = {key: value for key, value in spec.items() if key not in WORKFLOW_KEYS}
        econ = ProjectEconomics.from_mapping(project)
        result = compute_lcoe(econ)

        summary: dict[str, Any] = {
            "farm_capacity_mw": econ.farm_capacity_mw,
            "lcoe": self._lcoe_summary(result),
        }

        if "reliability" in spec:
            rel = spec["reliability"]
            if not isinstance(rel, Mapping):
                raise ValueError("floating_wind_economics: reliability must be a mapping")
            scenario = ReliabilityScenario(**rel)
            summary["reliability"] = {
                "failure_rate_reduction": scenario.failure_rate_reduction,
                "lcoe": self._lcoe_summary(lcoe_with_reliability(econ, scenario)),
            }

        sweep_rows = []
        sens = spec.get("sensitivities", [])
        if not isinstance(sens, list):
            raise ValueError(
                f"floating_wind_economics: sensitivities must be a list of scenarios, "
                f"got {type(sens).__name__}"
            )
        if sens:
            scenarios = [DriverScenario(**s) for s in sens]
            sweep_rows = run_sweep(econ, scenarios)
            summary["sensitivities"] = [
                {
                    "name": row.name,
                    "lcoe_usd_per_mwh": round(row.lcoe_usd_per_mwh, 3),
                    "delta_vs_base": round(row.delta_vs_base, 3),
                    "pct_vs_base": round(row.pct_vs_base, 3),
                }
                for row in sweep_rows
            ]

        output = cfg.get("output") or {}
        summary_path = self._write_summary(output.get("summary_json"), summary)
        if summary_path is not None:
            summary["summary_json"] = str(summary_path)
        sheet_path = self._write_data_sheet(
            output.get("data_sheet_html"), econ, result, sweep_rows
        )
        if sheet_path is not None:
            summary["data_sheet_html"] = str(sheet_path)

        cfg["floating_wind_economics"] = {**spec, "result": summary}
        return cfg

    # -- helpers ------------------------------------------------------------

    def _lcoe_summary(self, result: LCOEResult) -> dict[str, Any]:
        return {
            "lcoe_usd_per_mwh": round(result.lcoe_usd_per_mwh, 3),
            "capex_per_mwh": round(result.capex_per_mwh, 3),
            "opex_per_mwh": round(result.opex_per_mwh, 3),
            "decomex_per_mwh": round(result.decomex_per_mwh, 3),
            "totex_discounted_usd": round(result.totex_discounted_usd, 1),
            "capex_usd": round(result.capex_usd, 1),
        }

    def _write_summary(self, path: str | None, summary: dict) -> Path | None:
        if not path:
            return None
        out = Path(path)
        out.parent.mkdir(parents=True, exist_ok=True)
        out.write_text(json.dumps(summary, indent=2))
        return out

    def _write_data_sheet(
        self,
        path: str | None,
        econ: ProjectEconomics,
        result: LCOEResult,
        sweep_rows: list,
    ) -> Path | None:
        if not path:
            return None
        # Import lazily so the LCOE path never requires the reporting backbone.
        from digitalmodel.floating_wind.economics_report import (
            write_lcoe_data_sheet,
        )

        return write_lcoe_data_sheet(econ, result, path, sweep_rows=sweep_rows)
