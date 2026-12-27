"""RAO phase / heading conventions (digitalmodel #1358).

There is no phase-convention normalisation anywhere in the RAO parsers today —
``aqwa_lis_parser`` and ``orcaflex_yml_parser`` both store phase **raw** (deg).
Phase signs and heading conventions can differ by source.

Canonical internal convention:

- Wave elevation:  ``eta = a * cos(omega*t + phi)``  (cosine, phase in rad).
- RAO transfer:    ``x = a * |H| * cos(omega*t + phi + arg H)`` where
  ``arg H`` is a **phase lead** of the response over the incident wave.
- Heading:         *going-to*, degrees from +x.

OrcaFlex vessel types declare the phase sign (leads or lags), the phase units
(degrees or radians) and the wave point the phase is relative to; all three are
converted, and unsupported references are refused. AQWA phases are assumed to be lags.

IMPORTANT: the AQWA sign is an explicit, documented assumption pending
validation against a matched-vessel dataset (no such fixture exists in-repo).
It is centralised here so a single constant flips it if a validation says so.
"""

from __future__ import annotations

from enum import Enum

import numpy as np

from digitalmodel.common.validate import finite_values


class RAOSource(Enum):
    """Origin of an RAO dataset — selects the phase-normalisation rule."""

    ORCAFLEX = "orcaflex"   # requires the three RAOPhase* settings
    AQWA = "aqwa"           # phase lag -> negated to canonical lead
    CANONICAL = "canonical"  # already in internal convention (e.g. analytic)


# Per-source multiplier applied to the RAO phase to reach the canonical lead.
# Centralised so a validated correction is a one-line change.
_PHASE_SIGN = {
    RAOSource.AQWA: -1.0,
    RAOSource.CANONICAL: +1.0,
}


_ORCAFLEX_REFERENCE_SHIFT_DEG = {"crest": 0.0, "trough": 180.0}


def normalize_phase_deg(
    phase_deg: np.ndarray, source: RAOSource, *, phase_convention: str | None = None,
    phase_units: str | None = None, phase_reference: str | None = None,
) -> np.ndarray:
    """Return RAO phase (deg) in the canonical lead convention.

    Parameters
    ----------
    phase_deg:
        Raw RAO phase array as parsed. Degrees, except for an OrcaFlex source
        whose ``phase_units`` is ``radians``.
    source:
        Which solver produced it (selects the sign rule).
    phase_convention, phase_units, phase_reference:
        Required for OrcaFlex, which sets all three independently on the
        vessel type: ``RAOPhaseConvention`` (``leads`` or ``lags``),
        ``RAOPhaseUnitsConvention`` (``degrees`` or ``radians``) and
        ``RAOPhaseRelativeToConvention``. The reference may be ``crest`` or
        ``trough``; a trough passes the phase origin half a period from a
        crest, so a trough-referenced lead is the crest-referenced lead less
        180 deg, i.e. lead_crest = lead_trough + 180 deg (mod 360). The
        zero up- and down-crossing references are refused because the Orcina
        conventions page does not define their sign, and any other value or
        a missing setting raises ValueError.
    """
    if source == RAOSource.ORCAFLEX:
        settings = (("RAOPhaseConvention", phase_convention, ("leads", "lags")),
                    ("RAOPhaseUnitsConvention", phase_units, ("degrees", "radians")),
                    ("RAOPhaseRelativeToConvention", phase_reference,
                     tuple(_ORCAFLEX_REFERENCE_SHIFT_DEG)))
        for key, value, allowed in settings:
            if not isinstance(value, str) or value not in allowed:
                raise ValueError(
                    f"OrcaFlex {key} must be one of {', '.join(allowed)}; got {value!r}")
        phase = finite_values("RAO phase", phase_deg)
        if phase_units == "radians":
            phase = np.rad2deg(phase)
        lead = phase if phase_convention == "leads" else -phase
        return lead + _ORCAFLEX_REFERENCE_SHIFT_DEG[phase_reference]
    return _PHASE_SIGN[source] * np.asarray(phase_deg, dtype=float)


def heading_going_to_deg(heading_deg: float, coming_from: bool) -> float:
    """Convert a heading to the internal *going-to* convention (deg).

    Parameters
    ----------
    heading_deg:
        Heading in the source convention.
    coming_from:
        True if the source measures the direction the wave comes *from*
        (add 180 deg to get going-to); False if already going-to.
    """
    h = heading_deg + (180.0 if coming_from else 0.0)
    return float(h % 360.0)
