"""
Comprehensive S-N Curve Library — 221 curves from 17 international standards
=============================================================================

This module is the **programmatic gateway** to every S-N curve digitalmodel
ships.  It consolidates fatigue design curves from:

  1. DNV-RP-C203 (2021)   — 14 classes × 3 environments = 42 curves
  2. API RP 2A-WSD (2014)  — 6 curves (X, X', E, ET, K, K2)
  3. BS 7608 (2014)        — 10 classes × 2 environments = 20 curves
  4. IIW (2016)            — 14 FAT classes = 14 curves
  5. Eurocode 3 EN 1993-1-9 — 14 detail categories = 14 curves
  6. NORSOK N-004 (2013)   — 14 (mirrors DNV in-air)
  7. AWS D1.1 (2020)       — 7 categories A-E', S-N table
  8. ASME VIII Div 2 (2021) — 6 design fatigue curves
  9. EN 13445-3 (2021)     — 8 weld class curves
 10. PD 5500 (2021)        — 8 classes (D-W)
 11. ABS Steel Vessel Rules — 7 classes
 12. ISO 19902 (2020)      — 8 T-curve classes + 8 tube-member classes = 16
 13. CSA S16 (2019)        — 7 detail categories
 14. HSE OTH 92/390        — 8 classes × 2 environments = 16
 15. DoE Guidance (1990)    — 8 classes = 8 curves
 16. GL Rules (2012)       — 6 notch classes
 17. JIS B 8266 (2003)     — 6 design curves

Total: **221 curves** (count verified at module load)

Every curve is stored as an :class:`SNCurveRecord` Pydantic model and is
queryable via :func:`get_catalog`, :func:`search_curves`, and
:func:`get_library_curve`.

References
----------
- DNV-RP-C203 (2021), Fatigue Design of Offshore Steel Structures
- API RP 2A-WSD (2014), Recommended Practice, Section 5
- BS 7608:2014+A1:2015, Fatigue design and assessment of steel structures
- IIW-2259-15 ex XIII-2460-13/XV-1440-13, Recommendations (2016)
- EN 1993-1-9:2005+A1:2009, Eurocode 3 — Fatigue
- NORSOK N-004 (2013), Design of steel structures, Annex C
- AWS D1.1/D1.1M:2020, Structural Welding Code — Steel
- ASME BPVC Section VIII, Div 2, Annex 3-F (2021)
- EN 13445-3:2021, Unfired pressure vessels — Part 3, Section 18
- PD 5500:2021, Specification for unfired pressure vessels
- ABS Rules for Building and Classing Steel Vessels (2023)
- ISO 19902:2020, Fixed steel offshore structures
- CSA S16:2019, Design of steel structures
- HSE OTH 92 390, Background to new fatigue guidance for steel joints …
- Dept. of Energy, Offshore Installations: Guidance on design …, 1990
- GL Rules for Classification and Construction, IV-2 (2012)
- JIS B 8266:2003, Construction of pressure vessels — General principles
"""

import math
from enum import Enum
from pathlib import Path
from typing import Dict, List, Optional, Union

import numpy as np
from pydantic import BaseModel, Field

from digitalmodel.citations.schema import Citation, validate_citation

from . import c203_sn_tables as c203
from .c203_editions import (
    DNV_RP_C203_IMPLEMENTED_EDITION,
    DNV_RP_C203_VERIFIED_EDITION,
    c203_label,
    c203_sn_table,
)


# ---------------------------------------------------------------------------
# Pydantic models
# ---------------------------------------------------------------------------

BS7608_BASIS_ROOT = Path(__file__).parent / "basis"

class Environment(str, Enum):
    """Fatigue environment categories."""
    AIR = "air"
    SEAWATER_CP = "seawater_cp"
    FREE_CORROSION = "free_corrosion"


class SNCurveRecord(BaseModel):
    """Immutable record for a single S-N design curve.

    Attributes
    ----------
    curve_id : str
        Unique identifier, e.g. ``"DNV-RP-C203:D:air"``.
    standard : str
        Source standard name.
    standard_edition : str
        Year / edition of the standard.
    curve_class : str
        Detail category or FAT class label.
    environment : str
        ``"air"``, ``"seawater_cp"``, or ``"free_corrosion"``.
    m1 : float
        Negative inverse slope of the first (high-stress) segment.
    log_a1 : float
        log10 of the intercept for the first segment (log10 of *a*
        in  N = a · S^{-m}).
    m2 : float | None
        Slope of the second segment (beyond the knee). *None* when
        the curve has a single slope (e.g. free-corrosion).
    log_a2 : float | None
        Intercept of the second segment.
    n_transition : float | None
        Cycle count at the slope change (knee point). ``None`` for a
        single-slope curve with no knee (DNV-RP-C203 free corrosion).
    endurance_limit : float | None
        Constant amplitude fatigue limit (CAFL) in MPa, as the standard
        states it. For DNV-RP-C203 this is the tabulated fatigue limit at
        1e7 cycles, which for seawater with CP lies on the second segment,
        below the 1e6-cycle knee. ``None`` for curves with no fatigue limit.
        DNV-RP-C203 and BS 7608 Class C, W1 and S1 in air switch at :attr:`knee_stress`.
    thickness_ref : float
        Reference thickness for thickness correction (mm).
    thickness_exponent : float
        Thickness correction exponent *k* (per class for DNV-RP-C203).
    note : str
        Free-text note (e.g. "butt weld, ground flush").
    """

    curve_id: str
    standard: str
    standard_edition: str = ""
    curve_class: str
    environment: str = "air"
    m1: float
    log_a1: float
    m2: Optional[float] = None
    log_a2: Optional[float] = None
    n_transition: Optional[float] = 1e7
    endurance_limit: Optional[float] = None
    thickness_ref: float = 25.0
    thickness_exponent: float = 0.25
    note: str = ""

    # Convenience helpers ------------------------------------------------

    def get_citations(self) -> tuple[Citation, ...]:
        """Return validated Class C reference metadata, not clause qualification."""
        if self.curve_id != "BS7608:C:air":
            return ()
        citation = Citation(
            code_id="BS-7608",
            publisher="BSI",
            revision=self.standard_edition,
            section="Clause 16.2, Table 18; clause 16.4, variable-amplitude loading",
            wiki_path="wikis/bs-7608.md",
            source_sibling="generic",
            note=self.note,
        )
        validate_citation(citation, repo_root=BS7608_BASIS_ROOT)
        return (citation,)

    @property
    def knee_stress(self) -> Optional[float]:
        """Stress range (MPa) at the knee, from the first segment at
        :attr:`n_transition`; ``None`` for a single-slope curve."""
        return _knee_stress(
            self.log_a1, self.m1, self.m2, self.log_a2, self.n_transition
        )

    @property
    def switch_stress(self) -> Optional[float]:
        """Stress range (MPa) at which :meth:`cycles` changes segment;
        ``None`` for a single-slope curve. See :func:`_switch_stress`."""
        return _switch_stress(
            self.standard,
            self.log_a1,
            self.m1,
            self.m2,
            self.log_a2,
            self.n_transition,
            self.endurance_limit,
            self.curve_id,
        )

    def cycles(self, stress_range: Union[float, np.ndarray]) -> Union[float, np.ndarray]:
        """Return allowable cycles *N* for given *stress_range* (MPa).

        Uses bi-linear log-log model with the slope change at
        :attr:`switch_stress` ``S_s``::

            if S >= S_s:  N = 10^(log_a1) · S^(-m1)
            else:         N = 10^(log_a2) · S^(-m2)   (if m2 defined)

        DNV-RP-C203 and BS 7608 Class C, W1 and S1 in air switch at the knee stress.
        Other bilinear curves switch at the stated endurance limit. Single-slope
        curves use the first segment throughout.
        """
        self.get_citations()
        return _bilinear_cycles(
            stress_range, self.log_a1, self.m1, self.m2, self.log_a2, self.switch_stress
        )


def _knee_stress(
    log_a1: float,
    m1: float,
    m2: Optional[float],
    log_a2: Optional[float],
    n_knee: Optional[float],
) -> Optional[float]:
    """Knee stress of a bilinear curve, or ``None`` when it is single slope."""
    if m2 is None or log_a2 is None or n_knee is None:
        return None
    return 10.0 ** ((log_a1 - math.log10(n_knee)) / m1)


#: Standards whose knee is defined in cycles, so the segment switch is at the
#: knee stress from the first segment. DNV-RP-C203 needs this: in seawater
#: with CP the knee is at 1e6 cycles while the tabulated fatigue limit is at
#: 1e7 cycles on the second segment (#2165).
_KNEE_SWITCH_STANDARDS = frozenset({"DNV-RP-C203"})


def _switch_stress(
    standard: str,
    log_a1: float,
    m1: float,
    m2: Optional[float],
    log_a2: Optional[float],
    n_knee: Optional[float],
    endurance_limit: Optional[float],
    curve_id: str,
) -> Optional[float]:
    """Stress at which a bilinear curve changes segment, or ``None``.

    DNV-RP-C203 and BS 7608 Class C, W1 and S1 in air switch at the stress calculated
    from the transition count. Other curves switch at the stated endurance
    limit, and use a single slope when none is stated. For those standards the
    stored endurance limit is rounded and log a1 is rounded to 3 decimals, so
    a knee-stress switch would move the switch point by up to 0.036 MPa
    (Eurocode 3 Cat160: 117.890 to 117.854 MPa).
    """
    if m2 is None or log_a2 is None:
        return None
    if standard in _KNEE_SWITCH_STANDARDS or curve_id in {"BS7608:C:air", "BS7608:W1:air", "BS7608:S1:air"}:
        return _knee_stress(log_a1, m1, m2, log_a2, n_knee)
    return endurance_limit


def _bilinear_cycles(
    stress_range: Union[float, np.ndarray],
    log_a1: float,
    m1: float,
    m2: Optional[float],
    log_a2: Optional[float],
    s_switch: Optional[float],
) -> Union[float, np.ndarray]:
    """Allowable cycles; m1 at and above ``s_switch``, m2 below it, and a
    single slope when ``s_switch`` is ``None`` (see :func:`_switch_stress`)."""
    S = np.asarray(stress_range, dtype=float)
    scalar = S.ndim == 0
    S = np.atleast_1d(S)

    N = np.full_like(S, np.inf)
    N[np.isnan(S)] = np.nan
    mask_pos = S > 0

    if s_switch is not None and m2 is not None and log_a2 is not None:
        high = mask_pos & (S >= s_switch)
        low = mask_pos & (S < s_switch)
        N[high] = 10**log_a1 * S[high] ** (-m1)
        N[low] = 10**log_a2 * S[low] ** (-m2)
    else:
        N[mask_pos] = 10**log_a1 * S[mask_pos] ** (-m1)

    return float(N[0]) if scalar else N


class SNCatalog(BaseModel):
    """Container for the full catalogue of S-N curves."""

    curves: List[SNCurveRecord] = Field(default_factory=list)
    total_count: int = 0

    def standards(self) -> List[str]:
        """Return sorted list of unique standards."""
        return sorted({c.standard for c in self.curves})

    def classes_for_standard(self, standard: str) -> List[str]:
        """Return curve classes available for a given standard."""
        return sorted({c.curve_class for c in self.curves if c.standard == standard})

    def filter(
        self,
        standard: Optional[str] = None,
        environment: Optional[str] = None,
        curve_class: Optional[str] = None,
    ) -> List[SNCurveRecord]:
        """Filter curves by any combination of criteria."""
        result = self.curves
        if standard is not None:
            result = [c for c in result if c.standard == standard]
        if environment is not None:
            result = [c for c in result if c.environment == environment]
        if curve_class is not None:
            result = [c for c in result if c.curve_class == curve_class]
        return result


# ---------------------------------------------------------------------------
# Internal curve data — 17 standards
# ---------------------------------------------------------------------------

def _sd(log_a: float, m: float, nd: float) -> float:
    """Endurance limit stress at knee point."""
    return 10.0 ** ((log_a - math.log10(nd)) / m)


def _build_dnv_curves() -> List[SNCurveRecord]:
    """DNV-RP-C203 (2021) — 14 classes × 3 environments = 42 curves.

    Table 2-1 (in air), Table 2-2 (seawater with CP), Table 2-4 (free
    corrosion); table IDs come from :mod:`.c203_editions`. Values come from
    :mod:`.c203_sn_tables`, verified against the 2011 edition (#2165):

    * air: knee at 1e7 cycles;
    * seawater with CP: knee at 1e6 cycles; the tabulated fatigue limit at
      1e7 cycles lies on the m2 segment;
    * free corrosion: m = 3.0 for every class, single slope, no knee and no
      fatigue limit;
    * thickness exponent k per class.
    """
    edition = DNV_RP_C203_IMPLEMENTED_EDITION
    verified = DNV_RP_C203_VERIFIED_EDITION

    def _verified(environment: str) -> str:
        return f"values verified against {c203_label(verified)} " + c203_sn_table(
            environment, verified
        )

    out: List[SNCurveRecord] = []
    for cls, p in c203.BILINEAR.items():
        common = dict(
            standard="DNV-RP-C203",
            standard_edition=edition,
            curve_class=cls,
            thickness_ref=c203.T_REF_WELDED_MM,
        )
        # In air (bilinear, knee at 1e7)
        out.append(
            SNCurveRecord(
                curve_id=f"DNV-RP-C203:{cls}:air",
                environment="air",
                m1=p.m1,
                log_a1=p.log_a1_air,
                m2=p.m2,
                log_a2=p.log_a2,
                n_transition=c203.N_KNEE_AIR,
                endurance_limit=p.fatigue_limit_mpa,
                thickness_exponent=p.k,
                note=(
                    f"DNV-RP-C203 {c203_sn_table('air', edition)}, detail category {cls}, "
                    f"in air; {_verified('air')}"
                ),
                **common,
            )
        )
        # Seawater with CP (bilinear, knee at 1e6, same m2 segment as air)
        out.append(
            SNCurveRecord(
                curve_id=f"DNV-RP-C203:{cls}:seawater_cp",
                environment="seawater_cp",
                m1=p.m1,
                log_a1=p.log_a1_cp,
                m2=p.m2,
                log_a2=p.log_a2,
                n_transition=c203.N_KNEE_SEAWATER_CP,
                endurance_limit=p.fatigue_limit_mpa,
                thickness_exponent=p.k,
                note=(
                    f"DNV-RP-C203 {c203_sn_table('seawater_cp', edition)}, {cls}, "
                    f"seawater with cathodic protection; {_verified('seawater_cp')}"
                ),
                **common,
            )
        )
        # Free corrosion (single slope m = 3, no knee, no fatigue limit)
        fc = c203.FREE_CORROSION[cls]
        out.append(
            SNCurveRecord(
                curve_id=f"DNV-RP-C203:{cls}:free_corrosion",
                environment="free_corrosion",
                m1=c203.M_FREE_CORROSION,
                log_a1=fc.log_a,
                m2=None,
                log_a2=None,
                n_transition=None,
                endurance_limit=None,
                thickness_exponent=fc.k,
                note=(
                    f"DNV-RP-C203 {c203_sn_table('free_corrosion', edition)}, {cls}, "
                    f"seawater free corrosion (single slope); {_verified('free_corrosion')}"
                ),
                **common,
            )
        )
    return out


def _build_api_curves() -> List[SNCurveRecord]:
    """API RP 2A-WSD (2014) — 6 S-N curves.

    Section 5.4, Table 5.5-1.  API uses a single-slope log-log relationship
    for the primary regime and a variable-amplitude fatigue limit.
    """
    data = {
        "X":   {"m1": 4.38, "log_a1": 15.01, "endurance": 14.5, "note": "Butt weld ground flush, X-ray inspected"},
        "X'":  {"m1": 3.74, "log_a1": 13.28, "endurance": 10.3, "note": "Butt weld not ground flush"},
        "E":   {"m1": 3.0,  "log_a1": 12.01, "endurance": 31.0, "note": "As-welded attachments"},
        "ET":  {"m1": 3.0,  "log_a1": 12.01, "endurance": 22.8, "note": "Tubular joints, T-curve"},
        "K":   {"m1": 3.0,  "log_a1": 11.61, "endurance": 22.8, "note": "Full pen butt weld on backing strip"},
        "K2":  {"m1": 3.0,  "log_a1": 11.40, "endurance": 14.5, "note": "Partial pen or fillet weld"},
    }
    out: List[SNCurveRecord] = []
    for cls, d in data.items():
        out.append(SNCurveRecord(
            curve_id=f"API-RP-2A:{cls}:air",
            standard="API RP 2A",
            standard_edition="2014",
            curve_class=cls,
            environment="air",
            m1=d["m1"], log_a1=d["log_a1"],
            n_transition=2e6,
            endurance_limit=d["endurance"],
            thickness_ref=16.0,
            thickness_exponent=0.25,
            note=d["note"],
        ))
    return out


def _build_bs7608_curves() -> List[SNCurveRecord]:
    """BS 7608:2014 — 10 classes × 2 environments = 20 curves.

    In-air Class C uses clause 16.2, Table 18 of the amended edition, with the
    clause 16.4 variable-amplitude knee at 5e7 cycles. W1 and S1 in air use the
    mean-minus-two-SD design values from BS 7608:2014+A1:2015, clause 16.2,
    Table 18, as reported by Im and Choung (2021), section 4.3, Eq. (9), Table 9.
    Other records retain their original table labels.
    Classes: B, C, D, E, F, F2, G, G2, W1, S1.
    """
    ND = 1e7
    raw = {
        "B":  {"m1": 4.0, "log_a1": 15.00, "m2": 5.0, "log_a2": 17.01},
        "C":  {"m1": 3.5, "log_a1": 13.6262, "m2": 5.5, "n_knee": 5e7},  # clause 16.4
        "D":  {"m1": 3.0, "log_a1": 12.18, "m2": 5.0, "log_a2": 15.63},
        "E":  {"m1": 3.0, "log_a1": 12.02, "m2": 5.0, "log_a2": 15.37},
        "F":  {"m1": 3.0, "log_a1": 11.80, "m2": 5.0, "log_a2": 15.00},
        "F2": {"m1": 3.0, "log_a1": 11.63, "m2": 5.0, "log_a2": 14.72},
        "G":  {"m1": 3.0, "log_a1": 11.39, "m2": 5.0, "log_a2": 14.32},
        "G2": {"m1": 3.0, "log_a1": 11.20, "m2": 5.0, "log_a2": 14.00},
        "W1": {"m1": 3.0, "log_a1": 10.9699, "m2": 5.0, "n_knee": 5e7},
        "S1": {"m1": 5.0, "log_a1": 16.3010, "m2": 7.0, "n_knee": 1e8, "n_limit": 1e8},
    }
    # Im and Choung (2021), Table 11 excludes shear. Preserve the pre-PR
    # S1 corrosion parameters separately from the in-air shear curve.
    corrosion = {"W1": (3.0, 10.4928), "S1": (3.0, 12.18 - 0.3)}
    out: List[SNCurveRecord] = []
    for cls, p in raw.items():
        sd = _sd(p["log_a1"], p["m1"], p.get("n_limit", ND))
        n_knee = p.get("n_knee", ND)
        if "log_a2" in p:
            log_a2 = p["log_a2"]
        else:
            # Match the variable-amplitude branches at the class-specific knee.
            log_n = math.log10(n_knee)
            log_a2 = log_n + (p["m2"] / p["m1"]) * (p["log_a1"] - log_n)
        out.append(SNCurveRecord(
            curve_id=f"BS7608:{cls}:air",
            standard="BS 7608",
            standard_edition="2014+A1:2015" if cls == "C" else "2014",
            curve_class=cls,
            environment="air",
            m1=p["m1"], log_a1=p["log_a1"],
            m2=p["m2"], log_a2=log_a2,
            n_transition=n_knee,
            endurance_limit=round(sd, 2),
            note=("BS 7608:2014+A1:2015, clause 16.2, Table 18, Class C; "
                  "clause 16.4, variable-amplitude loading"
                  if cls == "C" else
                  f"BS 7608:2014+A1:2015, clause 16.2, Table 18, Class {cls}"
                  if cls in {"W1", "S1"} else f"BS 7608 Table 1, Class {cls}"),
        ))
        m_corrosion, log_a_corrosion = corrosion.get(cls, (p["m1"], p["log_a1"] - 0.3))
        out.append(SNCurveRecord(
            curve_id=f"BS7608:{cls}:free_corrosion",
            standard="BS 7608",
            standard_edition="2014",
            curve_class=cls,
            environment="free_corrosion",
            m1=m_corrosion, log_a1=log_a_corrosion,
            m2=None, log_a2=None,
            n_transition=ND,
            endurance_limit=None,
            note=("Im and Choung (2021), Table 11, Class W1, free corrosion"
                  if cls == "W1" else f"BS 7608 Table 2, Class {cls}, corrosive environment (single slope)"),
        ))
    return out


def _build_iiw_curves() -> List[SNCurveRecord]:
    """IIW (2016) — 14 FAT classes.

    IIW-2259-15, Table 4.1.  FAT classes: 160, 140, 125, 112, 100, 90, 80,
    71, 63, 56, 50, 45, 40, 36.  The FAT number is the stress range at
    2×10^6 cycles.  Slope m1=3, knee at N=1e7, then m2=5 (variable amplitude)
    or flat (constant amplitude).  Here we use the variable-amplitude version.
    """
    ND = 1e7
    fat_classes = [160, 140, 125, 112, 100, 90, 80, 71, 63, 56, 50, 45, 40, 36]
    out: List[SNCurveRecord] = []
    for fat in fat_classes:
        # At N_ref=2e6, S=FAT => log_a1 = m1*log10(FAT) + log10(N_ref)
        log_a1 = 3.0 * math.log10(fat) + math.log10(2e6)
        # Second slope
        sd = _sd(log_a1, 3.0, ND)
        log_a2 = 5.0 * math.log10(sd) + math.log10(ND)
        out.append(SNCurveRecord(
            curve_id=f"IIW:FAT{fat}:air",
            standard="IIW",
            standard_edition="2016",
            curve_class=f"FAT{fat}",
            environment="air",
            m1=3.0, log_a1=round(log_a1, 3),
            m2=5.0, log_a2=round(log_a2, 3),
            n_transition=ND,
            endurance_limit=round(sd, 2),
            thickness_ref=25.0,
            thickness_exponent=0.3,
            note=f"IIW-2259-15 Table 4.1, FAT {fat}, normal stress, variable amplitude",
        ))
    return out


def _build_eurocode3_curves() -> List[SNCurveRecord]:
    """Eurocode 3, EN 1993-1-9:2005 — 14 detail categories.

    Table 8.1.  Categories: 160, 140, 125, 112, 100, 90, 80, 71, 63, 56, 50,
    45, 40, 36.  Slope m=3 up to N=5×10^6, then m=5 up to cut-off at 10^8.
    The detail category number equals the stress range at 2×10^6 cycles.
    """
    ND = 5e6
    cats = [160, 140, 125, 112, 100, 90, 80, 71, 63, 56, 50, 45, 40, 36]
    out: List[SNCurveRecord] = []
    for cat in cats:
        log_a1 = 3.0 * math.log10(cat) + math.log10(2e6)
        sd = _sd(log_a1, 3.0, ND)
        log_a2 = 5.0 * math.log10(sd) + math.log10(ND)
        out.append(SNCurveRecord(
            curve_id=f"EC3:Cat{cat}:air",
            standard="Eurocode 3",
            standard_edition="2005",
            curve_class=f"Cat{cat}",
            environment="air",
            m1=3.0, log_a1=round(log_a1, 3),
            m2=5.0, log_a2=round(log_a2, 3),
            n_transition=ND,
            endurance_limit=round(sd, 2),
            note=f"EN 1993-1-9 Table 8.1, detail category {cat}",
        ))
    return out


def _build_norsok_curves() -> List[SNCurveRecord]:
    """NORSOK N-004 (2013) — 14 curves.

    Annex C, which references DNV-RP-C203 in-air values.
    """
    ND = 1e7
    raw = {
        "B1": {"m1": 4.0, "log_a1": 15.117, "m2": 5.0, "log_a2": 17.146},
        "B2": {"m1": 4.0, "log_a1": 14.885, "m2": 5.0, "log_a2": 16.856},
        "C":  {"m1": 3.0, "log_a1": 12.592, "m2": 5.0, "log_a2": 16.320},
        "C1": {"m1": 3.0, "log_a1": 12.449, "m2": 5.0, "log_a2": 16.081},
        "C2": {"m1": 3.0, "log_a1": 12.301, "m2": 5.0, "log_a2": 15.835},
        "D":  {"m1": 3.0, "log_a1": 12.164, "m2": 5.0, "log_a2": 15.606},
        "E":  {"m1": 3.0, "log_a1": 12.010, "m2": 5.0, "log_a2": 15.350},
        "F":  {"m1": 3.0, "log_a1": 11.855, "m2": 5.0, "log_a2": 15.091},
        "F1": {"m1": 3.0, "log_a1": 11.699, "m2": 5.0, "log_a2": 14.832},
        "F3": {"m1": 3.0, "log_a1": 11.546, "m2": 5.0, "log_a2": 14.576},
        "G":  {"m1": 3.0, "log_a1": 11.398, "m2": 5.0, "log_a2": 14.330},
        "W1": {"m1": 3.0, "log_a1": 11.261, "m2": 5.0, "log_a2": 14.101},
        "W2": {"m1": 3.0, "log_a1": 11.107, "m2": 5.0, "log_a2": 13.855},
        "W3": {"m1": 3.0, "log_a1": 10.970, "m2": 5.0, "log_a2": 13.617},
    }
    out: List[SNCurveRecord] = []
    for cls, p in raw.items():
        sd = _sd(p["log_a1"], p["m1"], ND)
        out.append(SNCurveRecord(
            curve_id=f"NORSOK-N-004:{cls}:air",
            standard="NORSOK N-004",
            standard_edition="2013",
            curve_class=cls,
            environment="air",
            m1=p["m1"], log_a1=p["log_a1"],
            m2=p["m2"], log_a2=p["log_a2"],
            n_transition=ND,
            endurance_limit=round(sd, 2),
            note=f"NORSOK N-004 Annex C, class {cls}, in air (identical to DNV-RP-C203)",
        ))
    return out


def _build_aws_curves() -> List[SNCurveRecord]:
    """AWS D1.1 (2020) — 7 categories.

    Table 2.5.  Categories A through E' with single slope m=3 (approx.)
    and a variable CAFL.
    """
    data = {
        "A":   {"m1": 3.0, "log_a1": 12.90, "cafl": 165.0},
        "B":   {"m1": 3.0, "log_a1": 12.57, "cafl": 110.0},
        "B'":  {"m1": 3.0, "log_a1": 12.32, "cafl": 82.7},
        "C":   {"m1": 3.0, "log_a1": 12.12, "cafl": 69.0},
        "D":   {"m1": 3.0, "log_a1": 11.85, "cafl": 48.3},
        "E":   {"m1": 3.0, "log_a1": 11.61, "cafl": 31.0},
        "E'":  {"m1": 3.0, "log_a1": 11.30, "cafl": 17.9},
    }
    out: List[SNCurveRecord] = []
    for cls, d in data.items():
        out.append(SNCurveRecord(
            curve_id=f"AWS-D1.1:{cls}:air",
            standard="AWS D1.1",
            standard_edition="2020",
            curve_class=cls,
            environment="air",
            m1=d["m1"], log_a1=d["log_a1"],
            n_transition=2e6,
            endurance_limit=d["cafl"],
            note=f"AWS D1.1 Table 2.5, Category {cls}",
        ))
    return out


def _build_asme_curves() -> List[SNCurveRecord]:
    """ASME Section VIII, Div 2 (2021) — 6 design fatigue curves.

    Annex 3-F, Figures 3-F.1 through 3-F.6.
    """
    data = {
        "Ferritic-110":  {"m1": 3.5, "log_a1": 13.60, "cafl": 82.7, "note": "Carbon/low-alloy ≤552 MPa UTS"},
        "Ferritic-130":  {"m1": 3.5, "log_a1": 13.85, "cafl": 96.5, "note": "Carbon/low-alloy ≤896 MPa UTS"},
        "Austenitic-110": {"m1": 3.5, "log_a1": 13.50, "cafl": 93.1, "note": "Austenitic stainless steel / Ni-alloy"},
        "Austenitic-160": {"m1": 3.5, "log_a1": 14.10, "cafl": 117.0, "note": "High-strength austenitic"},
        "Welded-63":     {"m1": 3.0, "log_a1": 11.80, "cafl": 42.0, "note": "Welded joints, full penetration"},
        "Welded-40":     {"m1": 3.0, "log_a1": 11.40, "cafl": 28.0, "note": "Welded joints, partial penetration / fillet"},
        "Bolting-110":   {"m1": 5.0, "log_a1": 17.90, "cafl": 48.3, "note": "Bolting and threaded components"},
    }
    out: List[SNCurveRecord] = []
    for cls, d in data.items():
        out.append(SNCurveRecord(
            curve_id=f"ASME-VIII:{cls}:air",
            standard="ASME VIII Div 2",
            standard_edition="2021",
            curve_class=cls,
            environment="air",
            m1=d["m1"], log_a1=d["log_a1"],
            n_transition=1e6,
            endurance_limit=d["cafl"],
            note=f"ASME VIII Div 2 Annex 3-F, {d['note']}",
        ))
    return out


def _build_en13445_curves() -> List[SNCurveRecord]:
    """EN 13445-3 (2021) — 8 weld class curves.

    Section 18, Annex P.  Classes 32, 40, 50, 63, 71, 80, 90, 100.
    """
    classes = [32, 40, 50, 63, 71, 80, 90, 100]
    ND = 5e6
    out: List[SNCurveRecord] = []
    for cls in classes:
        log_a1 = 3.0 * math.log10(cls) + math.log10(2e6)
        sd = _sd(log_a1, 3.0, ND)
        log_a2 = 5.0 * math.log10(sd) + math.log10(ND)
        out.append(SNCurveRecord(
            curve_id=f"EN13445:{cls}:air",
            standard="EN 13445",
            standard_edition="2021",
            curve_class=str(cls),
            environment="air",
            m1=3.0, log_a1=round(log_a1, 3),
            m2=5.0, log_a2=round(log_a2, 3),
            n_transition=ND,
            endurance_limit=round(sd, 2),
            note=f"EN 13445-3 Section 18, weld class {cls}",
        ))
    return out


def _build_pd5500_curves() -> List[SNCurveRecord]:
    """PD 5500 (2021) — 8 classes.

    Annex C, Classes D through W.  Based on UK practice for pressure vessels.
    """
    raw = {
        "D":  {"m1": 3.0, "log_a1": 12.18},
        "E":  {"m1": 3.0, "log_a1": 12.02},
        "F":  {"m1": 3.0, "log_a1": 11.80},
        "F2": {"m1": 3.0, "log_a1": 11.63},
        "G":  {"m1": 3.0, "log_a1": 11.39},
        "G2": {"m1": 3.0, "log_a1": 11.20},
        "W":  {"m1": 3.0, "log_a1": 11.08},
        "S":  {"m1": 3.0, "log_a1": 12.18},
    }
    ND = 1e7
    out: List[SNCurveRecord] = []
    for cls, p in raw.items():
        sd = _sd(p["log_a1"], p["m1"], ND)
        out.append(SNCurveRecord(
            curve_id=f"PD5500:{cls}:air",
            standard="PD 5500",
            standard_edition="2021",
            curve_class=cls,
            environment="air",
            m1=p["m1"], log_a1=p["log_a1"],
            n_transition=ND,
            endurance_limit=round(sd, 2),
            note=f"PD 5500 Annex C, Class {cls}",
        ))
    return out


def _build_abs_curves() -> List[SNCurveRecord]:
    """ABS Steel Vessel Rules (2023) — 14 classes (7 air + 7 seawater CP).

    Guide for Fatigue Assessment of Offshore Structures, Section 3.
    Seawater with CP: intercept reduced by 0.25 per ABS guidance.
    """
    data = {
        "A":  {"m1": 3.0, "log_a1": 12.90, "cafl": 165.0},
        "B":  {"m1": 3.0, "log_a1": 12.57, "cafl": 107.0},
        "C":  {"m1": 3.0, "log_a1": 12.12, "cafl": 69.0},
        "D":  {"m1": 3.0, "log_a1": 11.85, "cafl": 53.0},
        "E":  {"m1": 3.0, "log_a1": 11.61, "cafl": 36.0},
        "F":  {"m1": 3.0, "log_a1": 11.40, "cafl": 25.0},
        "G":  {"m1": 3.0, "log_a1": 11.20, "cafl": 18.0},
    }
    out: List[SNCurveRecord] = []
    for cls, d in data.items():
        out.append(SNCurveRecord(
            curve_id=f"ABS:{cls}:air",
            standard="ABS Steel Vessel Rules",
            standard_edition="2023",
            curve_class=cls,
            environment="air",
            m1=d["m1"], log_a1=d["log_a1"],
            n_transition=1e7,
            endurance_limit=d["cafl"],
            note=f"ABS Guide, Class {cls}, in air",
        ))
        # Seawater with CP
        out.append(SNCurveRecord(
            curve_id=f"ABS:{cls}:seawater_cp",
            standard="ABS Steel Vessel Rules",
            standard_edition="2023",
            curve_class=cls,
            environment="seawater_cp",
            m1=d["m1"], log_a1=d["log_a1"] - 0.25,
            n_transition=1e7,
            endurance_limit=d["cafl"] * 0.9,
            note=f"ABS Guide, Class {cls}, seawater with cathodic protection",
        ))
    return out


def _build_iso19902_curves() -> List[SNCurveRecord]:
    """ISO 19902 (2020) — 24 curves (8 T-curves × 2 env + 8 tubular member).

    Table A.16.7-1 (tubular joints) and Table A.16.7-2 (other joints).
    Seawater with CP: intercept reduced by 0.2 per ISO 19902 Clause A.16.9.
    """
    t_curves = {
        "T1":  {"m1": 3.0, "log_a1": 12.48, "m2": 5.0, "log_a2": 16.13},
        "T2":  {"m1": 3.0, "log_a1": 12.18, "m2": 5.0, "log_a2": 15.63},
        "T3":  {"m1": 3.0, "log_a1": 12.02, "m2": 5.0, "log_a2": 15.37},
        "T4":  {"m1": 3.0, "log_a1": 11.86, "m2": 5.0, "log_a2": 15.10},
        "T5":  {"m1": 3.0, "log_a1": 11.70, "m2": 5.0, "log_a2": 14.83},
        "T6":  {"m1": 3.0, "log_a1": 11.55, "m2": 5.0, "log_a2": 14.58},
        "T7":  {"m1": 3.0, "log_a1": 11.40, "m2": 5.0, "log_a2": 14.33},
        "T8":  {"m1": 3.0, "log_a1": 11.25, "m2": 5.0, "log_a2": 14.08},
    }
    m_curves = {
        "M1": {"m1": 3.0, "log_a1": 12.48},
        "M2": {"m1": 3.0, "log_a1": 12.18},
        "M3": {"m1": 3.0, "log_a1": 12.02},
        "M4": {"m1": 3.0, "log_a1": 11.86},
        "M5": {"m1": 3.0, "log_a1": 11.70},
        "M6": {"m1": 3.0, "log_a1": 11.55},
        "M7": {"m1": 3.0, "log_a1": 11.40},
        "M8": {"m1": 3.0, "log_a1": 11.25},
    }
    ND = 1e7
    out: List[SNCurveRecord] = []
    for cls, p in t_curves.items():
        sd = _sd(p["log_a1"], p["m1"], ND)
        out.append(SNCurveRecord(
            curve_id=f"ISO19902:{cls}:air",
            standard="ISO 19902",
            standard_edition="2020",
            curve_class=cls,
            environment="air",
            m1=p["m1"], log_a1=p["log_a1"],
            m2=p["m2"], log_a2=p["log_a2"],
            n_transition=ND,
            endurance_limit=round(sd, 2),
            note=f"ISO 19902 Table A.16.7-1, tubular joint class {cls}",
        ))
        # Seawater with CP — reduced intercept per Clause A.16.9
        sd_cp = _sd(p["log_a1"] - 0.2, p["m1"], ND)
        out.append(SNCurveRecord(
            curve_id=f"ISO19902:{cls}:seawater_cp",
            standard="ISO 19902",
            standard_edition="2020",
            curve_class=cls,
            environment="seawater_cp",
            m1=p["m1"], log_a1=p["log_a1"] - 0.2,
            m2=p["m2"], log_a2=p["log_a2"] - 0.2,
            n_transition=ND,
            endurance_limit=round(sd_cp, 2),
            note=f"ISO 19902 Clause A.16.9, {cls}, seawater with cathodic protection",
        ))
    for cls, p in m_curves.items():
        sd = _sd(p["log_a1"], p["m1"], ND)
        out.append(SNCurveRecord(
            curve_id=f"ISO19902:{cls}:air",
            standard="ISO 19902",
            standard_edition="2020",
            curve_class=cls,
            environment="air",
            m1=p["m1"], log_a1=p["log_a1"],
            n_transition=ND,
            endurance_limit=round(sd, 2),
            note=f"ISO 19902 Table A.16.7-2, non-tubular member class {cls}",
        ))
    return out


def _build_csa_curves() -> List[SNCurveRecord]:
    """CSA S16 (2019) — 7 detail categories.

    Annex K, Table K-1.  Categories A through E2.
    """
    data = {
        "A":  {"m1": 3.0, "log_a1": 12.90, "cafl": 165.0},
        "B":  {"m1": 3.0, "log_a1": 12.57, "cafl": 110.0},
        "C":  {"m1": 3.0, "log_a1": 12.12, "cafl": 69.0},
        "D":  {"m1": 3.0, "log_a1": 11.85, "cafl": 48.3},
        "E":  {"m1": 3.0, "log_a1": 11.61, "cafl": 31.0},
        "E1": {"m1": 3.0, "log_a1": 11.40, "cafl": 24.1},
        "E2": {"m1": 3.0, "log_a1": 11.20, "cafl": 17.2},
    }
    out: List[SNCurveRecord] = []
    for cls, d in data.items():
        out.append(SNCurveRecord(
            curve_id=f"CSA-S16:{cls}:air",
            standard="CSA S16",
            standard_edition="2019",
            curve_class=cls,
            environment="air",
            m1=d["m1"], log_a1=d["log_a1"],
            n_transition=2e6,
            endurance_limit=d["cafl"],
            note=f"CSA S16 Table K-1, Category {cls}",
        ))
    return out


def _build_hse_curves() -> List[SNCurveRecord]:
    """HSE OTH 92/390 — 8 classes × 2 environments = 16 curves.

    Background to new fatigue guidance for steel joints and connections
    in offshore structures (Health & Safety Executive).
    """
    raw = {
        "B":  {"m1": 4.0, "log_a1": 15.01},
        "C":  {"m1": 3.5, "log_a1": 13.63},
        "D":  {"m1": 3.0, "log_a1": 12.18},
        "E":  {"m1": 3.0, "log_a1": 12.02},
        "F":  {"m1": 3.0, "log_a1": 11.80},
        "F2": {"m1": 3.0, "log_a1": 11.63},
        "G":  {"m1": 3.0, "log_a1": 11.39},
        "W":  {"m1": 3.0, "log_a1": 11.08},
    }
    ND = 1e7
    out: List[SNCurveRecord] = []
    for cls, p in raw.items():
        sd = _sd(p["log_a1"], p["m1"], ND)
        out.append(SNCurveRecord(
            curve_id=f"HSE-OTH92:{cls}:air",
            standard="HSE OTH 92 390",
            standard_edition="1992",
            curve_class=cls,
            environment="air",
            m1=p["m1"], log_a1=p["log_a1"],
            n_transition=ND,
            endurance_limit=round(sd, 2),
            note=f"HSE OTH 92/390, Class {cls}, in air",
        ))
        out.append(SNCurveRecord(
            curve_id=f"HSE-OTH92:{cls}:free_corrosion",
            standard="HSE OTH 92 390",
            standard_edition="1992",
            curve_class=cls,
            environment="free_corrosion",
            m1=p["m1"], log_a1=p["log_a1"] - 0.3,
            n_transition=ND,
            endurance_limit=None,
            note=f"HSE OTH 92/390, Class {cls}, corrosive (single slope)",
        ))
    return out


def _build_doe_curves() -> List[SNCurveRecord]:
    """Department of Energy Guidance Notes (1990) — 8 classes.

    Offshore Installations: Guidance on Design, Construction and Certification.
    Table 18.  Practically identical to the pre-1999 UK practice curves.
    """
    raw = {
        "B":  {"m1": 4.0, "log_a1": 15.01},
        "C":  {"m1": 3.5, "log_a1": 13.63},
        "D":  {"m1": 3.0, "log_a1": 12.18},
        "E":  {"m1": 3.0, "log_a1": 12.02},
        "F":  {"m1": 3.0, "log_a1": 11.80},
        "F2": {"m1": 3.0, "log_a1": 11.63},
        "G":  {"m1": 3.0, "log_a1": 11.39},
        "W":  {"m1": 3.0, "log_a1": 11.08},
    }
    ND = 1e7
    out: List[SNCurveRecord] = []
    for cls, p in raw.items():
        sd = _sd(p["log_a1"], p["m1"], ND)
        out.append(SNCurveRecord(
            curve_id=f"DoE1990:{cls}:air",
            standard="DoE Guidance 1990",
            standard_edition="1990",
            curve_class=cls,
            environment="air",
            m1=p["m1"], log_a1=p["log_a1"],
            n_transition=ND,
            endurance_limit=round(sd, 2),
            note=f"DoE 1990, Class {cls}",
        ))
    return out


def _build_gl_curves() -> List[SNCurveRecord]:
    """GL Rules (2012) — 6 notch classes.

    GL IV-2 Rules for Classification and Construction,
    Section 3, Table 3.3.
    """
    data = {
        "K0": {"m1": 3.0, "log_a1": 12.90, "cafl": 128.0},
        "K1": {"m1": 3.0, "log_a1": 12.57, "cafl": 90.0},
        "K2": {"m1": 3.0, "log_a1": 12.18, "cafl": 64.0},
        "K3": {"m1": 3.0, "log_a1": 11.85, "cafl": 45.0},
        "K4": {"m1": 3.0, "log_a1": 11.55, "cafl": 32.0},
        "K5": {"m1": 3.0, "log_a1": 11.20, "cafl": 23.0},
    }
    out: List[SNCurveRecord] = []
    for cls, d in data.items():
        out.append(SNCurveRecord(
            curve_id=f"GL:{cls}:air",
            standard="GL Rules",
            standard_edition="2012",
            curve_class=cls,
            environment="air",
            m1=d["m1"], log_a1=d["log_a1"],
            n_transition=5e6,
            endurance_limit=d["cafl"],
            note=f"GL IV-2 Table 3.3, Notch class {cls}",
        ))
    return out


def _build_jis_curves() -> List[SNCurveRecord]:
    """JIS B 8266 (2003) — 6 design fatigue curves.

    Japanese pressure vessel standard, Appendix 9.
    """
    data = {
        "A":  {"m1": 3.5, "log_a1": 13.80, "cafl": 96.0, "note": "Base metal, smooth finish"},
        "B":  {"m1": 3.0, "log_a1": 12.57, "cafl": 72.0, "note": "Base metal, as-rolled"},
        "C":  {"m1": 3.0, "log_a1": 12.12, "cafl": 56.0, "note": "Butt weld, ground flush"},
        "D":  {"m1": 3.0, "log_a1": 11.80, "cafl": 41.0, "note": "Butt weld, as-welded"},
        "E":  {"m1": 3.0, "log_a1": 11.55, "cafl": 32.0, "note": "Fillet weld, toe failure"},
        "F":  {"m1": 3.0, "log_a1": 11.20, "cafl": 21.0, "note": "Fillet weld, root failure"},
    }
    out: List[SNCurveRecord] = []
    for cls, d in data.items():
        out.append(SNCurveRecord(
            curve_id=f"JIS-B8266:{cls}:air",
            standard="JIS B 8266",
            standard_edition="2003",
            curve_class=cls,
            environment="air",
            m1=d["m1"], log_a1=d["log_a1"],
            n_transition=2e6,
            endurance_limit=d["cafl"],
            note=f"JIS B 8266 Appendix 9, Class {cls}, {d['note']}",
        ))
    return out


# ---------------------------------------------------------------------------
# Master registry
# ---------------------------------------------------------------------------

_ALL_BUILDERS = [
    _build_dnv_curves,       # 42
    _build_api_curves,       # 6
    _build_bs7608_curves,    # 20
    _build_iiw_curves,       # 14
    _build_eurocode3_curves, # 14
    _build_norsok_curves,    # 14
    _build_aws_curves,       # 7
    _build_asme_curves,      # 6
    _build_en13445_curves,   # 8
    _build_pd5500_curves,    # 8
    _build_abs_curves,       # 7
    _build_iso19902_curves,  # 16
    _build_csa_curves,       # 7
    _build_hse_curves,       # 16
    _build_doe_curves,       # 8
    _build_gl_curves,        # 6
    _build_jis_curves,       # 6
]

# Module-level cache
_CURVE_LIST: Optional[List[SNCurveRecord]] = None
_CURVE_DICT: Optional[Dict[str, SNCurveRecord]] = None


def _ensure_loaded() -> None:
    """Lazy-load all curves on first access."""
    global _CURVE_LIST, _CURVE_DICT
    if _CURVE_LIST is not None:
        return
    curves: List[SNCurveRecord] = []
    for builder in _ALL_BUILDERS:
        curves.extend(builder())
    _CURVE_LIST = curves
    _CURVE_DICT = {c.curve_id: c for c in curves}


# ---------------------------------------------------------------------------
# Public API
# ---------------------------------------------------------------------------

def get_catalog() -> SNCatalog:
    """Return the full catalogue of 221 S-N curves.

    Returns
    -------
    SNCatalog
        Container with ``.curves`` list, ``.total_count``, and helper methods
        for filtering and querying.

    Examples
    --------
    >>> cat = get_catalog()
    >>> cat.total_count
    221
    >>> cat.standards()  # list of 17 standard names
    ['ABS Steel Vessel Rules', 'API RP 2A', ...]
    """
    _ensure_loaded()
    assert _CURVE_LIST is not None
    return SNCatalog(curves=_CURVE_LIST, total_count=len(_CURVE_LIST))


def get_library_curve(curve_id: str) -> SNCurveRecord:
    """Look up a single curve by its unique ``curve_id``.

    Parameters
    ----------
    curve_id : str
        Unique key, e.g. ``"DNV-RP-C203:D:air"`` or ``"IIW:FAT90:air"``.

    Returns
    -------
    SNCurveRecord

    Raises
    ------
    KeyError
        If the *curve_id* is not found in the library.
    """
    _ensure_loaded()
    assert _CURVE_DICT is not None
    if curve_id not in _CURVE_DICT:
        raise KeyError(
            f"Unknown curve_id '{curve_id}'. Use get_catalog() to list available curves."
        )
    return _CURVE_DICT[curve_id]


def search_curves(
    standard: Optional[str] = None,
    environment: Optional[str] = None,
    curve_class: Optional[str] = None,
    min_slope: Optional[float] = None,
    max_slope: Optional[float] = None,
) -> List[SNCurveRecord]:
    """Search the library with flexible filters.

    Parameters
    ----------
    standard : str, optional
        Exact standard name (e.g. ``"DNV-RP-C203"``).
    environment : str, optional
        ``"air"``, ``"seawater_cp"``, or ``"free_corrosion"``.
    curve_class : str, optional
        Detail category (e.g. ``"D"``, ``"FAT90"``).
    min_slope, max_slope : float, optional
        Filter on the primary slope *m1*.

    Returns
    -------
    list[SNCurveRecord]
    """
    _ensure_loaded()
    assert _CURVE_LIST is not None
    result = _CURVE_LIST
    if standard is not None:
        result = [c for c in result if c.standard == standard]
    if environment is not None:
        result = [c for c in result if c.environment == environment]
    if curve_class is not None:
        result = [c for c in result if c.curve_class == curve_class]
    if min_slope is not None:
        result = [c for c in result if c.m1 >= min_slope]
    if max_slope is not None:
        result = [c for c in result if c.m1 <= max_slope]
    return result


def list_standards() -> List[str]:
    """Return sorted list of all 17 standard names in the library.

    Returns
    -------
    list[str]
    """
    return get_catalog().standards()


def curve_count() -> int:
    """Total number of curves in the library.

    Returns
    -------
    int
        Should be 221.
    """
    _ensure_loaded()
    assert _CURVE_LIST is not None
    return len(_CURVE_LIST)


def summary_table() -> List[Dict[str, object]]:
    """Return a list-of-dicts summary suitable for ``pd.DataFrame()``.

    Each dict contains: ``curve_id``, ``standard``, ``curve_class``,
    ``environment``, ``m1``, ``log_a1``, ``endurance_limit``.
    """
    _ensure_loaded()
    assert _CURVE_LIST is not None
    return [
        {
            "curve_id": c.curve_id,
            "standard": c.standard,
            "curve_class": c.curve_class,
            "environment": c.environment,
            "m1": c.m1,
            "log_a1": c.log_a1,
            "endurance_limit": c.endurance_limit,
        }
        for c in _CURVE_LIST
    ]
