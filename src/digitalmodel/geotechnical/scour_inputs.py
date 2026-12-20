"""Scour inputs that no reported quantity uses (#5415).

Called by the engine route after ``ScourWorkflow.router``; cfg_workflows.py and
scour.py are pinned by the scour implementation-map family and left unchanged.
"""

from __future__ import annotations

from typing import Any

from digitalmodel.common.workflow_inputs import inputs_not_used

# pipeline_scour_depth validates the burial ratio but applies no burial model:
# no qualified pipeline depth or wave/burial model is held, so the scour depth
# is NOT_EVALUATED and no reported quantity depends on it.
_PIPELINE_NOT_USED = {
    "burial_ratio": (
        "validated only: no qualified burial model is held, so no reported "
        "quantity depends on it"
    ),
}


def scour_inputs_not_used(workflow_cfg: dict[str, Any]) -> list[dict[str, str]]:
    """Entries ``{"input", "reason"}`` for supplied scour inputs no result uses."""
    return inputs_not_used("scour.pipeline", workflow_cfg.get("pipeline"), _PIPELINE_NOT_USED)
