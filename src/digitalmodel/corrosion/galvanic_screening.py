"""Preliminary galvanic screening for dissimilar metals.

The gold-relative anodic-index heuristic traces to MIL-F-14072D Table VI.
MIL-STD-889D assesses anodic corrosion rates. This voltage screen cannot
establish compliance or predict penetration. Indices are engineering groups,
not measured potentials for a particular joint.

For passive stainless, use the largest separation across the screening
ranges below. Other pairs use the absolute difference of nominal indices.
The allowable difference depends on the service environment.

======================  ==================  =======================
Environment class       Allowable ``dV``    Typical description
======================  ==================  =======================
``harsh_marine``        0.15 V              marine / outdoor, high
                                            humidity, salt spray
``normal_industrial``   0.25 V              normal outdoor/indoor
                                            storage, temperate
``controlled_indoor``   0.50 V              temperature & humidity
                                            controlled enclosures
======================  ==================  =======================

Couples over the allowable difference need protection: electrical isolation,
coating (coat the **cathode** — coating only the anode concentrates attack at
coating defects), or cathodic protection. The metal with the **larger** anodic
index is the anodic (sacrificial) member of the couple.

A small anode facing a large cathode can suffer concentrated attack.
Proportional scaling requires cathodic control, similar cathodic current
density and adequate electrolyte conductivity.

Sources
-------
- MIL-F-14072D Table VI (historical index basis), DLA record 36032
  (MIL-STD-889D), and the Tiger Fasteners anodic-index comparison.
- Dexter, Table 1, flowing seawater series, for copper versus passive
  stainless. The grouped ranges and environmental limits are screening
  assumptions. Verify the alloy condition and electrolyte for design.
"""

from __future__ import annotations

from dataclasses import dataclass, field
from typing import Dict, List, Mapping, Optional

import pandas as pd

from digitalmodel.common.validate import non_negative

# Screening indices relative to gold. For passive 304 and 316 use a common
# envelope, assuming -0.10 to 0 V vs SCE and copper -0.36 to -0.28 V.
# Anchor the two midpoints to copper's existing index: 0.35 - (0.32 - 0.05).
_PASSIVE = ("stainless_316_passive", "stainless_304_passive")
_HALF_RANGE_V = {"copper": 0.04, **dict.fromkeys(_PASSIVE, 0.05)}
ANODIC_INDEX_V: Dict[str, float] = {
    "gold": 0.00,
    "silver": 0.15,
    "nickel": 0.30,               # nickel, solid or plated
    "monel_nickel_copper": 0.30,  # monel / high nickel-copper alloys
    "copper": 0.35,               # copper, solid or plated; high Cu-Ni alloys
    "cupronickel": 0.35,          # copper-nickel alloys (grouped with copper)
    "brass": 0.40,                # brasses (brass-and-bronze group)
    "bronze": 0.45,               # high brasses and bronzes group
    "stainless_316_passive": 0.08,
    "stainless_304_passive": 0.08,
    "carbon_steel": 0.85,         # plain carbon and low-alloy steels
    "cast_iron": 0.85,            # iron, wrought/gray/malleable (same group)
    "aluminum_alloy": 0.90,       # wrought Al other than 2000-series; Si-type castings
    "cadmium_plated": 0.95,       # cadmium, plated and chromated
    "zinc": 1.25,                 # zinc wrought / die-cast / plated
    "magnesium": 1.75,            # magnesium and Mg-base alloys
}

#: Environment class -> allowable anodic-index difference (V).
#: Published rule-of-thumb thresholds (see module docstring).
ENVIRONMENTS: Dict[str, float] = {
    "harsh_marine": 0.15,
    "normal_industrial": 0.25,
    "controlled_indoor": 0.50,
}

#: A couple this far (V) over the allowable is still called MARGINAL rather
#: than PROTECT — "borderline, manageable with area-ratio / coating control".
MARGINAL_BAND_V = 0.05

_VERDICT_ORDER = {"OK": 0, "MARGINAL": 1, "PROTECT": 2}

_AREA_RATIO_NOTE = (
    "Avoid a small anode with a large cathode. Penetration may scale with the "
    "cathode/anode area ratio under cathodic control with uniform cathodic "
    "current density and adequate electrolyte conductivity."
)


@dataclass(frozen=True)
class GalvanicScreenResult:
    """Outcome of screening one dissimilar-metal couple in one environment."""

    metal_a: str
    metal_b: str
    environment: str
    delta_v: float                 #: screening separation (V)
    allowable_delta_v: float       #: environment allowable (V)
    verdict: str                   #: OK | MARGINAL | PROTECT
    anodic: Optional[str]          #: sacrificial member (None if same index)
    cathodic: Optional[str]        #: protected member (None if same index)
    notes: List[str] = field(default_factory=list)


def _lookup(metal: str) -> float:
    try:
        return ANODIC_INDEX_V[metal]
    except KeyError:
        known = ", ".join(sorted(ANODIC_INDEX_V))
        raise KeyError(f"Unknown metal {metal!r}. Known metals: {known}") from None


def _allowable(environment: str, environments: Mapping[str, float]) -> float:
    try:
        return environments[environment]
    except KeyError:
        known = ", ".join(sorted(environments))
        raise KeyError(
            f"Unknown environment {environment!r}. Known environments: {known}"
        ) from None


def verdict_for_delta(
    delta_v: float,
    allowable_delta_v: float,
    marginal_band_v: float = MARGINAL_BAND_V,
) -> str:
    """Map an anodic-index difference to OK / MARGINAL / PROTECT."""
    try:
        delta_v = non_negative("delta_v", delta_v)
        allowable_delta_v = non_negative("allowable_delta_v", allowable_delta_v)
        marginal_band_v = non_negative("marginal_band_v", marginal_band_v)
    except TypeError as exc:
        raise ValueError(str(exc)) from exc
    if delta_v <= allowable_delta_v + 1e-12:
        return "OK"
    if delta_v <= allowable_delta_v + marginal_band_v + 1e-12:
        return "MARGINAL"
    return "PROTECT"


def screen_couple(
    metal_a: str,
    metal_b: str,
    environment: str = "harsh_marine",
    *,
    environments: Mapping[str, float] = ENVIRONMENTS,
    marginal_band_v: float = MARGINAL_BAND_V,
) -> GalvanicScreenResult:
    """Screen a dissimilar-metal couple with the anodic-index method.

    Parameters
    ----------
    metal_a, metal_b : str
        Keys of :data:`ANODIC_INDEX_V`.
    environment : str
        Key of ``environments`` (default classes in :data:`ENVIRONMENTS`).
    environments : mapping, optional
        Override the environment->allowable-dV table (parameterizable
        thresholds; defaults are the published 0.15/0.25/0.50 V rule).
    marginal_band_v : float, optional
        Width of the MARGINAL band above the allowable (default 0.05 V).

    Returns
    -------
    GalvanicScreenResult
        Verdict is symmetric in (metal_a, metal_b).
    """
    idx_a, idx_b = _lookup(metal_a), _lookup(metal_b)
    allow = _allowable(environment, environments)
    delta_v = abs(idx_a - idx_b)
    ranged = metal_a != metal_b and (metal_a in _PASSIVE or metal_b in _PASSIVE)
    if ranged:
        delta_v += _HALF_RANGE_V.get(metal_a, 0) + _HALF_RANGE_V.get(metal_b, 0)
    try:
        verdict = verdict_for_delta(delta_v, allow, marginal_band_v)
    except ValueError as exc:
        raise ValueError(f"{environment}: {exc}") from exc

    if idx_a != idx_b:
        # larger anodic index = more active = anodic (sacrificial) member
        anodic, cathodic = (
            (metal_a, metal_b) if idx_a > idx_b else (metal_b, metal_a)
        )
    else:
        anodic = cathodic = None

    notes = ["Preliminary screening based on MIL-F-14072D Table VI. "
             "MIL-STD-889D compatibility requires corrosion-rate evidence."]
    if ranged:
        notes.append("Maximum screening separation using the assumed flowing-seawater "
                     "envelope for passive stainless. Verify service potentials.")
    if anodic is not None:
        notes.append(
            f"{anodic} is the anodic (sacrificial) member; {cathodic} is "
            "cathodic (protected)."
        )
        notes.append(_AREA_RATIO_NOTE)
    if verdict == "PROTECT":
        notes.append(
            "Protect: electrically isolate the joint, coat the cathode (not "
            "only the anode), or apply cathodic protection."
        )
    elif verdict == "MARGINAL":
        notes.append(
            f"Marginal, {delta_v - float(allow):g} V over the allowable "
            f"within the {float(marginal_band_v):g} V band. Review protection."
        )

    return GalvanicScreenResult(
        metal_a=metal_a,
        metal_b=metal_b,
        environment=environment,
        delta_v=round(delta_v, 6),
        allowable_delta_v=allow,
        verdict=verdict,
        anodic=anodic,
        cathodic=cathodic,
        notes=notes,
    )


def compatibility_matrix(
    environment: str = "harsh_marine",
    *,
    metals: Optional[List[str]] = None,
    environments: Mapping[str, float] = ENVIRONMENTS,
    marginal_band_v: float = MARGINAL_BAND_V,
) -> pd.DataFrame:
    """Square verdict matrix (OK/MARGINAL/PROTECT) over ``metals``.

    Rows and columns are metal names (default: all of
    :data:`ANODIC_INDEX_V`, in table order); the matrix is symmetric with an
    all-OK diagonal.
    """
    names = list(metals) if metals is not None else list(ANODIC_INDEX_V)
    data = {
        col: [
            screen_couple(
                row, col, environment,
                environments=environments, marginal_band_v=marginal_band_v,
            ).verdict
            for row in names
        ]
        for col in names
    }
    return pd.DataFrame(data, index=names, columns=names)


def verdict_rank(verdict: str) -> int:
    """Severity rank: OK=0 < MARGINAL=1 < PROTECT=2 (for ordering checks)."""
    return _VERDICT_ORDER[verdict]
