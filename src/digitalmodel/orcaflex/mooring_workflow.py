# ABOUTME: Engine router for the ABS DEC dynamic mooring MBL safety-factor pilot under a
# ABOUTME: NEW basename "mooring_mbl" (workspace-hub#3285). Does NOT touch reserved "mooring".
"""Engine route for the mooring MBL safety-factor calc-citation pilot (#2685).

The ``orcaflex/mooring_design.py`` ``MooringLineDesign.check_mbl_with_safety_factor``
pilot uses ABS April 2022 Section 3/7.7, Table 3 dynamic DEC factors.
Input tension must be the dynamic maximum; damaged means one broken line at
new equilibrium. ``engine.py``'s existing
``mooring`` basename is RESERVED for the separate ``subsea/mooring_analysis/``
subsystem (it raises a redirect ``NotImplementedError``), so this pilot gets a NEW
non-colliding basename ``mooring_mbl`` -- the reserved ``mooring`` arm is left
untouched.

``kind: in_memory`` -- the result (per-segment utilisation + ABS citation
sidecar) is parked on ``cfg["mooring_mbl"]``. Citations are serialised to plain
dicts so the in-memory payload is JSON-clean for the determinism hash, and the
digitalmodel runner lifts them into ``provenance.standard_revisions``.
"""

from __future__ import annotations

from dataclasses import asdict, is_dataclass
from pathlib import Path
from typing import Any, Optional

from digitalmodel.common.validate import non_negative
from digitalmodel.common.workflow_inputs import refuse_unknown_keys
from digitalmodel.orcaflex.mooring_design import MooringLineDesign, MooringLineSegment


class MooringMBLWorkflow:
    """Engine adapter for the mooring MBL pilot (NEW basename ``mooring_mbl``)."""

    def router(self, cfg: dict[str, Any]) -> dict[str, Any]:
        """Read a mooring design mapping with finite nonnegative dynamic tension in kN."""
        mbl_cfg = cfg.get("mooring_mbl_design")
        if not mbl_cfg:
            raise KeyError(
                "mooring_mbl workflow requires a 'mooring_mbl_design' block with "
                "'design' and 'max_tension_kn' keys"
            )

        _refuse_unknown("mooring_mbl_design", mbl_cfg, _BLOCK_KEYS)
        design_cfg = mbl_cfg.get("design", {})
        _refuse_unknown("mooring_mbl_design.design", design_cfg,
                        set(MooringLineDesign.model_fields))
        for i, segment in enumerate(design_cfg.get("segments", [])):
            _refuse_unknown(f"mooring_mbl_design.design.segments[{i}]", segment,
                            set(MooringLineSegment.model_fields))
        design = MooringLineDesign(**design_cfg)
        out = design.check_mbl_with_safety_factor(
            non_negative("max_tension_kn", mbl_cfg["max_tension_kn"]),
            condition=mbl_cfg.get("condition", "intact"),
            repo_root=_resolve_repo_root(mbl_cfg.get("repo_root")),
        )

        # Serialise Citation sidecars to plain dicts -> JSON-clean in_memory payload.
        out = dict(out)
        out["citations"] = [_citation_to_dict(c) for c in out.get("citations", [])]
        out["inputs_not_used"] = _inputs_not_used(design_cfg)

        cfg[cfg["basename"]] = out
        return cfg


_BLOCK_KEYS = {"condition", "max_tension_kn", "repo_root", "design"}
# The MBL check compares max_tension_kn with each segment material's MBL. Line
# geometry, pretension and the offset limit take no part in it (#5415).
_GEOMETRY_NOT_USED = ("water_depth", "fairlead_depth", "target_pretension", "max_offset_pct")
_NOT_USED_REASON = (
    "not used by the MBL check, which compares max_tension_kn with each "
    "segment material's MBL"
)


def _refuse_unknown(where: str, block: Any, allowed: set[str]) -> None:
    """Refuse a misspelled or unknown key instead of ignoring it (#5415)."""
    refuse_unknown_keys(where, block, allowed)


def _inputs_not_used(design_cfg: dict[str, Any]) -> list[dict[str, str]]:
    """Name each supplied design input that the MBL check does not read."""
    names = [name for name in _GEOMETRY_NOT_USED if name in design_cfg]
    names += [
        f"segments[{i}].length"
        for i, segment in enumerate(design_cfg.get("segments", []))
        if isinstance(segment, dict) and "length" in segment
    ]
    return [{"input": f"design.{name}", "reason": _NOT_USED_REASON} for name in names]


def _digitalmodel_repo_root() -> Path:
    # mooring_workflow.py -> orcaflex -> digitalmodel -> src -> <repo root>
    return Path(__file__).resolve().parents[3]


def _resolve_repo_root(repo_root: Any) -> Optional[Path]:
    """Resolve the cfg ``repo_root`` (the wiki-base dir for citation resolution).

    A relative value is resolved against the digitalmodel repo root so a committed
    fixture stays portable across machines AND across the #3307 embed path (which
    rebases ``_config_dir_path`` to a throwaway tempdir -- so the wiki base must NOT
    be resolved relative to the config dir). ``None`` => the resolver's own
    precedence chain (LLM_WIKI_PATH / parent-walk / standalone) applies.
    """
    if not repo_root:
        return None
    path = Path(repo_root)
    if not path.is_absolute():
        path = _digitalmodel_repo_root() / path
    return path


def _citation_to_dict(citation: Any) -> dict[str, Optional[str]]:
    """Normalise a Citation (frozen dataclass) or dict to a plain dict."""
    if isinstance(citation, dict):
        src = citation
    elif is_dataclass(citation):
        src = asdict(citation)
    else:  # pragma: no cover - defensive
        src = {
            k: getattr(citation, k, None)
            for k in ("code_id", "publisher", "revision", "section", "wiki_path", "note")
        }
    return {
        "code_id": src.get("code_id"),
        "publisher": src.get("publisher"),
        "revision": src.get("revision"),
        "section": src.get("section"),
        "wiki_path": src.get("wiki_path"),
        "note": src.get("note", ""),
    }
