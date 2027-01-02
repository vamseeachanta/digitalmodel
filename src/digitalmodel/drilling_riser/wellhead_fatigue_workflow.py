"""Engine route for wellhead and conductor fatigue (#813).

``python -m digitalmodel <input.yml>`` with ``basename: wellhead_fatigue``
reads the ``wellhead_fatigue`` block, passes it to
:func:`digitalmodel.drilling_riser.wellhead_fatigue.wellhead_conductor_fatigue`
and writes the result to ``cfg["wellhead_fatigue"]["result"]``.

The base configuration leaves every engineering input null, so an input that
omits one is refused rather than filled from a default. Only ``environment``
(``seawater_cp``) and ``design_fatigue_factor`` (1.0) have stated defaults.
``scf_source`` is required text that records where the SCF comes from; the
function does not read it.
"""
from __future__ import annotations

import math
from typing import Any

from digitalmodel.common.workflow_inputs import refuse_unknown_keys
from digitalmodel.drilling_riser.wellhead_fatigue import (
    SectionFatigue,
    wellhead_conductor_fatigue,
)

_REQUIRED = (
    "shear_ranges_n", "cycles_per_year", "stand_off_m", "soil_modulus_n_per_m2",
    "outer_diameter_m", "wall_thickness_m", "youngs_modulus_pa", "scf", "sn_class",
)
_OPTIONAL = ("environment", "design_fatigue_factor", "thickness_exponent")
_KEYS = (*_REQUIRED, *_OPTIONAL, "scf_source")
STANDARD = "DNV-RP-C203 (2011)"


def _section(s: SectionFatigue) -> dict[str, Any]:
    return {
        "depth_m": s.depth_m,
        "lever_arm_m": s.lever_arm_m,
        "max_stress_range_mpa": float(s.stress_ranges_mpa.max()),
        "annual_damage": s.annual_damage,
        "life_years": s.life_years if math.isfinite(s.life_years) else None,
    }


def router(cfg: dict) -> dict:
    """Run the wellhead fatigue block of ``cfg`` and store its result."""
    block = cfg.get("wellhead_fatigue")
    if not isinstance(block, dict):
        raise ValueError("wellhead_fatigue: a mapping of inputs is required")
    refuse_unknown_keys("wellhead_fatigue", block, _KEYS)
    missing = [key for key in _REQUIRED if block.get(key) is None]
    if missing:
        raise ValueError(f"wellhead_fatigue: required input(s) missing: {missing}")
    source = block.get("scf_source")
    if not isinstance(source, str) or not source.strip():
        raise ValueError("wellhead_fatigue: scf_source must be non-empty text naming the SCF source")
    kwargs = {key: block[key] for key in _REQUIRED}
    for key in _OPTIONAL:
        if block.get(key) is not None:
            kwargs[key] = block[key]
    r = wellhead_conductor_fatigue(**kwargs)
    block["result"] = {
        "standard": STANDARD,
        "sn_class": r.sn_class,
        "environment": r.environment,
        "scf": r.scf,
        "scf_source": source,
        "design_fatigue_factor": r.design_fatigue_factor,
        "thickness_exponent": r.thickness_exponent,
        "thickness_factor": r.thickness_factor,
        "datum": _section(r.datum),
        "critical_section": _section(r.critical),
        "life_years_note": "null means no damage (infinite life)",
    }
    return cfg
