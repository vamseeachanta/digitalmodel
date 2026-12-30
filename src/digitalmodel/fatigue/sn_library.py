"""
Comprehensive S-N Curve Library — 224 curves from 17 international standards
=============================================================================

This module is the **programmatic gateway** to every S-N curve digitalmodel
ships.  It consolidates fatigue design curves from:

  1. DNV-RP-C203 (2011)   — 14 classes × 3 environments = 42 curves
                            (values checked against 2011; later editions not checked)
  2. API RP 2A-WSD         — 9 curves (WJ, X and X' from the 21st edition; X, X', E,
                            ET, K, K2 labelled 2014 and unconfirmed, see _build_api_curves)
  3. BS 7608 (2014)        — 10 classes × 2 environments = 20 curves
  4. IIW (2016)            — 14 FAT classes = 14 curves
  5. Eurocode 3 EN 1993-1-9 — 14 detail categories = 14 curves
  6. NORSOK N-004 (2013)   — 14 (mirrors DNV in-air)
  7. AWS D1.1 (2020)       — 7 categories A-E', S-N table
  8. ASME VIII Div 2 (2021) — 7 rows, unconfirmed; they refuse to run (#5621)
  9. EN 13445-3 (2021)     — 8 weld class curves
 10. PD 5500 (2021)        — 8 classes (D-W)
 11. ABS Offshore Fatigue Guide (2020) — 7 classes × 2 environments
 12. ISO 19902 (2020)      — 8 T-curve classes + 8 tube-member classes = 16
 13. CSA S16 (2019)        — 7 detail categories
 14. HSE OTH 92/390        — 8 classes × 2 environments = 16
 15. DoE Guidance (1990)    — 8 classes = 8 curves
 16. GL Rules (2012)       — 6 notch classes
 17. JIS B 8266 (2003)     — 6 design curves

Total: **224 curves** (count verified at module load)

Every curve is stored as an :class:`SNCurveRecord` Pydantic model and is
queryable via :func:`get_catalog`, :func:`search_curves`, and
:func:`get_library_curve`.

References
----------
- DNV-RP-C203 (October 2011), Fatigue Design of Offshore Steel Structures;
  the S-N values were checked against this edition only (#2165, #1588)
- API RP 2A-WSD, 21st edition (2000) with Supplements; 22nd edition (2014)
- BS 7608:2014+A1:2015, Fatigue design and assessment of steel structures
- IIW-2259-15 ex XIII-2460-13/XV-1440-13, Recommendations (2016)
- EN 1993-1-9:2005+A1:2009, Eurocode 3 — Fatigue
- NORSOK N-004 (2013), Design of steel structures, Annex C
- AWS D1.1/D1.1M:2020, Structural Welding Code — Steel
- ASME BPVC Section VIII, Div 2, Annex 3-F (2021)
- EN 13445-3:2021, Unfired pressure vessels — Part 3, Section 18
- PD 5500:2021, Specification for unfired pressure vessels
- ABS Guide for Fatigue Assessment of Offshore Structures (June 2020), Section 3
- ISO 19902:2020, Fixed steel offshore structures
- CSA S16:2019, Design of steel structures
- HSE OTH 92 390, Background to new fatigue guidance for steel joints …
- Dept. of Energy, Offshore Installations: Guidance on design …, 1990
- GL Rules for Classification and Construction, IV-2 (2012)
- JIS B 8266:2003, Construction of pressure vessels — General principles
"""

import math
import numbers
from enum import Enum
from pathlib import Path
from types import MappingProxyType
from typing import Dict, List, Mapping, Optional, Union

import numpy as np
from pydantic import BaseModel, Field, ValidationInfo, field_validator, model_validator

from digitalmodel.citations.schema import Citation, validate_citation
from digitalmodel.common import validate

from . import c203_sn_tables as c203
from .c203_editions import (
    DNV_RP_C203_IMPLEMENTED_EDITION,
    DNV_RP_C203_RESULT_EDITION,
    DNV_RP_C203_VERIFIED_EDITION,
    c203_label,
    c203_sn_table,
)


# ---------------------------------------------------------------------------
# Pydantic models
# ---------------------------------------------------------------------------

BS7608_BASIS_ROOT = Path(__file__).parent / "basis"


_LOG10_3 = math.log10(3.0)


class UnconfirmedSNCurveError(ValueError):
    """Raised when a catalogue curve whose constants are not confirmed by a
    held, cited source is asked for a value (#4265). The message names the
    missing source and, where one exists, the confirmed replacement curve."""

class Environment(str, Enum):
    """Fatigue environment categories."""
    AIR = "air"
    SEAWATER_CP = "seawater_cp"
    FREE_CORROSION = "free_corrosion"


class _CurveParameters(BaseModel):
    """Both curve models use the same real, finite parameters.

    Slopes, knee counts, stress limits and reference thickness are positive.
    Log intercepts and the thickness exponent may be zero or negative.
    Only single-slope curves omit both second-segment coefficients.
    A cut-off in MPa is required for Eurocode 3 and optional elsewhere.
    """

    curve_id: str
    standard: str
    m1: float = Field(gt=0, allow_inf_nan=False)
    log_a1: float = Field(allow_inf_nan=False)
    m2: Optional[float] = Field(default=None, gt=0, allow_inf_nan=False)
    log_a2: Optional[float] = Field(default=None, allow_inf_nan=False)
    cutoff_mpa: Optional[float] = Field(default=None, gt=0, allow_inf_nan=False)
    endurance_limit: Optional[float] = Field(default=None, gt=0, allow_inf_nan=False)
    thickness_ref: float = 25.0
    thickness_exponent: float = 0.25

    @field_validator(
        "m1", "log_a1", "m2", "log_a2", "n_transition", "knee_point",
        "cutoff_mpa", "endurance_limit", "thickness_ref", "thickness_exponent",
        mode="before", check_fields=False,
    )
    @classmethod
    def _validate_number(cls, value, info: ValidationInfo):
        """Check before float coercion. Field types decide which allow None."""
        if value is None:
            return None
        name = info.field_name
        if name in {"log_a1", "log_a2", "thickness_exponent"}:
            return validate.finite(name, value)
        return validate.positive(name, value)

    @model_validator(mode="after")
    def _validate_segments(self):
        """Require a complete second line or a single slope."""
        if (self.m2 is None) != (self.log_a2 is None):
            raise ValueError("m2 and log_a2 must be supplied together")
        return self


class SNCurveRecord(_CurveParameters):
    """Record for a single S-N design curve. Supply m2 and log_a2 together.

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
        DNV-RP-C203 and every BS 7608 class in air switch at :attr:`knee_stress`.
    thickness_ref : float
        Reference thickness for thickness correction (mm).
    thickness_exponent : float
        Thickness correction exponent *k* (per class for DNV-RP-C203).
    note : str
        Free-text note (e.g. "butt weld, ground flush").
    source : str
        Publication and table or clause the constants come from. Filled from
        :data:`_STANDARD_SOURCES` when a builder gives none.
    unconfirmed : str | None
        When set, the constants are not confirmed by a held, cited source;
        :meth:`cycles` and :func:`get_library_curve` raise
        :class:`UnconfirmedSNCurveError` with this text.
    """

    standard_edition: str = ""
    curve_class: str
    environment: str = "air"
    n_transition: Optional[float] = Field(default=1e7, gt=0, allow_inf_nan=False)
    note: str = ""
    source: str = ""
    unconfirmed: Optional[str] = None

    def require_confirmed(self) -> None:
        """Raise :class:`UnconfirmedSNCurveError` for an unconfirmed curve.

        Refuses on this record's own ``unconfirmed`` text, and also when the
        ``curve_id`` is a withdrawn library curve, so a copy that lost the
        text on export still refuses (#5886 review).
        """
        require_confirmed_curve(self.curve_id, self.unconfirmed)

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
        return _switch_stress(self, self.n_transition)

    def cycles(self, stress_range: Union[float, np.ndarray]) -> Union[float, np.ndarray]:
        """Return allowable cycles *N* for given *stress_range* (MPa).

        Uses bi-linear log-log model with the slope change at
        :attr:`switch_stress` ``S_s``::

            if S >= S_s:  N = 10^(log_a1) · S^(-m1)
            else:         N = 10^(log_a2) · S^(-m2)   (if m2 defined)

        DNV-RP-C203 and every BS 7608 class in air switch at the knee stress.
        Other bilinear curves switch at the stated endurance limit. Single-slope
        curves use the first segment throughout. Supply finite, nonnegative
        stresses after any thickness correction. The cut-off is positive
        when supplied and required for Eurocode 3.

        Raises :class:`UnconfirmedSNCurveError` for an unconfirmed curve, and
        ValueError or TypeError for negative, nonfinite or non-numeric stress.
        """
        self.require_confirmed()
        return _bilinear_cycles(self, stress_range, self.n_transition)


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

#: Individual curves whose knee is defined in cycles (no stated fatigue limit
#: on the second segment, or one that is not the switch point).
_KNEE_SWITCH_CURVES = frozenset(
    {f"BS7608:{cls}:air" for cls in ("B", "C", "D", "E", "F", "F2", "G", "G2", "W1", "S1")}
    | {"API-RP-2A:WJ:air"}
)


def _switch_stress(curve: _CurveParameters, n_knee: Optional[float]) -> Optional[float]:
    """Return None only for a single slope.

    DNV-RP-C203, BS 7608 in air and API RP 2A WJ in air use a positive
    knee count. Other bilinear curves need a positive endurance limit in MPa.
    """
    # Copies made with model_copy(update=...) bypass Pydantic validation.
    curve._validate_segments()
    if curve.m2 is None:
        return None
    if curve.standard in _KNEE_SWITCH_STANDARDS or curve.curve_id in _KNEE_SWITCH_CURVES:
        return _knee_stress(curve.log_a1, curve.m1, curve.m2, curve.log_a2,
                            validate.positive("knee count", n_knee))
    return validate.positive(f"{curve.curve_id} endurance_limit (switch stress)", curve.endurance_limit)


def _bilinear_cycles(
    curve: _CurveParameters,
    stress_range: Union[float, np.ndarray],
    n_knee: Optional[float],
) -> Union[float, np.ndarray]:
    """Allowable cycles for a validated curve and nonnegative finite stresses.

    The knee count is positive when supplied and required for a cycle-defined
    switch. A supplied cut-off must be a positive finite stress in MPa.
    ``stress_range`` (MPa) must be a real number or an array of them: Python
    or NumPy int/float, including an object-dtype array or pandas Series whose
    elements are all such numbers and Python ints beyond int64. Zero or
    stress below the cut-off gives ``inf``. Negative or nonfinite stress
    raises ValueError. None, booleans, text,
    dates, timedeltas (including np.timedelta64 and NaT) and other types
    raise TypeError or ValueError (#6489). A Python int beyond float range raises
    OverflowError.
    """
    # Assignment and model_copy(update=...) bypass field validation. Use
    # the same checked, normalized values for the switch and both branches.
    curve = type(curve).model_validate(vars(curve))
    s_switch = _switch_stress(curve, n_knee)
    if curve.standard == "Eurocode 3" and curve.cutoff_mpa is None:
        raise ValueError("Eurocode 3 requires cutoff_mpa")

    # Preserve the public TypeError and OverflowError for object columns.
    raw = np.asarray(stress_range)
    if raw.dtype.kind == "O" and all(
        isinstance(x, numbers.Real)
        # np.timedelta64 subclasses np.signedinteger, so it passes
        # numbers.Real; astype(float) would read 100 s as 100 MPa and NaT
        # as -9.2e18 (N = inf).
        and not isinstance(x, (bool, np.bool_, np.timedelta64))
        for x in raw.flat
    ):
        try:
            raw = raw.astype(float)
        except OverflowError:
            raise OverflowError(
                "stress_range is too large to convert to float"
            ) from None
    if raw.dtype.kind not in "iuf":
        raise TypeError(
            f"stress_range must be real numbers in MPa, got {type(stress_range).__name__}"
            f" (dtype {raw.dtype})"
        )
    if np.isnan(raw).any():
        raise ValueError("stress_range must not contain NaN")
    S = validate.non_negative_values("stress_range", stress_range)
    scalar = S.ndim == 0
    S = np.atleast_1d(S)

    N = np.full_like(S, np.inf)
    active = S > 0 if curve.cutoff_mpa is None else S >= curve.cutoff_mpa
    high = active
    if s_switch is not None:
        high = active & (S >= s_switch)
        low = active & (S < s_switch)
        N[low] = 10**curve.log_a2 * S[low] ** (-curve.m2)
    N[high] = 10**curve.log_a1 * S[high] ** (-curve.m1)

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
        standard = _standard_name(standard)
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
            standard = _standard_name(standard)
            result = [c for c in result if c.standard == standard]
        if environment is not None:
            result = [c for c in result if c.environment == environment]
        if curve_class is not None:
            result = [c for c in result if c.curve_class == curve_class]
        return result


# ---------------------------------------------------------------------------
# Internal curve data — 17 standards
# ---------------------------------------------------------------------------

#: Public ``standard`` name of the ABS records. They come from the offshore
#: fatigue guide, not the Steel Vessel Rules (#9130 review r2).
_ABS_STANDARD = "ABS Offshore Fatigue Guide"

#: Former standard names still accepted by the filters.
_STANDARD_ALIASES: Mapping[str, str] = MappingProxyType(
    {"ABS Steel Vessel Rules": _ABS_STANDARD}
)


def _standard_name(standard: str) -> str:
    """Current name for *standard*, mapping a former name."""
    return _STANDARD_ALIASES.get(standard, standard) if isinstance(standard, str) else standard


def _sd(log_a: float, m: float, nd: float) -> float:
    """Endurance limit stress at knee point."""
    return 10.0 ** ((log_a - math.log10(nd)) / m)


def _build_dnv_curves() -> List[SNCurveRecord]:
    """DNV-RP-C203 (2011) — 14 classes × 3 environments = 42 curves.

    Table 2-1 (in air), Table 2-2 (seawater with CP), Table 2-3 (free
    corrosion) of the 2011 edition; table IDs come from :mod:`.c203_editions`.
    Values come from :mod:`.c203_sn_tables`, verified against the 2011 edition
    (#2165). The records name that edition (#1588); the 2021 edition was not
    checked.

    * air: knee at 1e7 cycles;
    * seawater with CP: knee at 1e6 cycles; the tabulated fatigue limit at
      1e7 cycles lies on the m2 segment;
    * free corrosion: m = 3.0 for every class, single slope, no knee and no
      fatigue limit;
    * thickness exponent k per class.
    """
    edition = DNV_RP_C203_RESULT_EDITION
    verified = DNV_RP_C203_VERIFIED_EDITION
    later = DNV_RP_C203_IMPLEMENTED_EDITION

    def _verified(environment: str, cls: str) -> str:
        text = (
            f"values verified against {c203_label(verified)} "
            f"{c203_sn_table(environment, verified)}; the {later} edition was not checked"
        )
        for r in c203.later_edition_reported(cls, environment):
            text += (
                f"; a public source reports {r.field} = {r.value:.2f} in the "
                f"{r.edition} edition ({r.status}, not confirmed; {r.source})"
            )
        return text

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
                    f"in air; {_verified('air', cls)}"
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
                    f"seawater with cathodic protection; {_verified('seawater_cp', cls)}"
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
                    f"seawater free corrosion (single slope); {_verified('free_corrosion', cls)}"
                ),
                **common,
            )
        )
    return out


#: API RP 2A-WSD, 21st edition (December 2000) with Errata and Supplements
#: 1 to 3, as read in llm-wiki PR #1066 ("Fatigue S-N Curves and Code-to-Code
#: Variation"), clause 5.5.1, Table 5.5.1-1, p. 58; thickness 5.5.2.
_API_WSD21_SOURCE = (
    "API RP 2A-WSD, 21st edition with Supplements 1 to 3, clause 5.5.1, "
    "Table 5.5.1-1 (curve WJ, tubular joints, hot spot stress); "
    "clause 5.5.2 (reference thickness 16 mm, exponent 0.25)"
)

#: Why the 2014-labelled API curves refuse to run (#4265).
_API_2014_UNCONFIRMED = (
    "API RP 2A-WSD (2014, 22nd edition) Table 5.5-1 is the only stated source "
    "for these constants and it is not held in readable form, so they cannot "
    "be confirmed. For welded tubular joints use 'API-RP-2A:WJ:air' "
    "(21st edition with Supplements 1 to 3, Table 5.5.1-1)."
)

#: The X and X' rows held log a 15.01 and 13.28 and "endurance" 14.5 and
#: 10.3. 14.5 ksi is the X reference stress (100 MPa at 2e6 cycles); the X'
#: reference is 11.4 ksi (79 MPa), so 10.3 is kept as historical data only
#: and its origin is not established. The 21st-edition curves run under their
#: own ids, so an exported old row refuses (#6021).
_API_X_WITHDRAWN = (
    "The constants were wrong (log a 15.01 / 13.28; 'endurance' 14.5 / 10.3 "
    "ksi: 14.5 ksi is the X reference stress at 2e6 cycles, the X' reference "
    "is 11.4 ksi (79 MPa), and the origin of 10.3 is not established), and "
    "the 2014 edition has no X or X' curve. "
    "Use API-RP-2A:X-21st:air or API-RP-2A:X'-21st:air (21st edition, "
    "#6021). " + _API_2014_UNCONFIRMED
)

#: Public tabulations of the 21st-edition X and X' curves (#6021). ABS gives
#: A, m, the endurance stresses, the thickness rule and the use conditions;
#: Arianta et al. give the rounded reference points (100 / 79 MPa at 2e6
#: cycles, 14.5 / 11.4 ksi) but not A.
_API_X_SOURCE = (
    "API RP 2A-WSD, 21st edition (December 2000), as tabulated in ABS Guide "
    "for the Fatigue Assessment of Offshore Structures (2003, consolidated "
    "March 2018), Section 3, 5.3.2, 5.3.3, Table 5 and Eq. 3.2 (A, m, "
    "endurance stresses, branch thickness rule, conditions of use); "
    "reference points 100 MPa (X) and 79 MPa (X') at 2e6 cycles from "
    "Arianta et al., Journal of Sustainable Construction 1(1) 2021, Table 1 "
    "(which does not list A)"
)

#: The 2014-labelled E, ET, K and K2 rows: the label is contradicted (#6021).
_API_2014_LABEL_SOURCE = (
    "API RP 2A-WSD (2014), Section 5.4, Table 5.5-1 (as labelled; not held in "
    "readable form). The label is contradicted: in the 22nd edition fatigue "
    "is Section 8 and its curves are WJ and CJ (BSEE 2014 workshop). E, ET "
    "and K2 match AWS D1.1:2015 tubular category names (BSEE project 792, "
    "Fig. 8.5, which lists E, ET, K1 and K2); no standalone K is "
    "established. The constants remain unverified (#6021)"
)

#: 21st-edition X and X' (#6021): A, m, thickness reference (mm).
_API_X_CURVES = {
    "X": (1.15e15, 4.38, 25.0, "100 MPa at 2e6 cycles; endurance 35 MPa at 2e8",
          "welds with profile control and successful magnetic particle "
          "inspection of 100 percent of the weld (ABS 5.3.3); thickness is "
          "the branch thickness, reference 25 mm; without the thickness "
          "adjustment only if the profile is ground to a radius of at least "
          "half the branch thickness"),
    "X'": (2.50e13, 3.74, 16.0, "79 MPa at 2e6 cycles; endurance 23 MPa at 2e8",
           "welds without profile control that conform to a basic standard "
           "flat profile (AWS D1.1, ABS 5.3.2); thickness is the branch "
           "thickness, reference 16 mm"),
}


def _build_api_curves() -> List[SNCurveRecord]:
    """API RP 2A-WSD — 9 S-N curves.

    ``WJ`` (tubular joints, hot spot stress) is from the 21st edition with
    Supplements 1 to 3, clause 5.5.1, Table 5.5.1-1: log a = 12.48, m = 3 to
    1e7 cycles, then log a = 16.13, m = 5; no fatigue limit is stated.

    ``API-RP-2A:X-21st:air`` and ``API-RP-2A:X'-21st:air`` are the 21st-edition curves
    N = A S^-m (:data:`_API_X_CURVES`, #6021). Their endurance limits assume
    effective CP (none in the splash zone or free corrosion; 1e7 and 2e7
    cycles in atmospheric regular cyclic loading); the records apply none.

    The other six were labelled 2014 edition, Table 5.5-1, which is not held
    in readable form. ``ET`` was labelled "Tubular joints" with log a = 12.01,
    m = 3, which is not the WJ curve. These six are kept for traceability and
    refuse to run (:class:`UnconfirmedSNCurveError`, #4265); X and X' name
    their 21st-edition replacements.
    """
    data = {
        "X":   {"m1": 4.38, "log_a1": 15.01, "endurance": 14.5, "note": "Butt weld ground flush, X-ray inspected"},
        "X'":  {"m1": 3.74, "log_a1": 13.28, "endurance": 10.3, "note": "Butt weld not ground flush"},
        "E":   {"m1": 3.0,  "log_a1": 12.01, "endurance": 31.0, "note": "As-welded attachments"},
        "ET":  {"m1": 3.0,  "log_a1": 12.01, "endurance": 22.8, "note": "Labelled tubular joints, T-curve; not API curve WJ"},
        "K":   {"m1": 3.0,  "log_a1": 11.61, "endurance": 22.8, "note": "Full pen butt weld on backing strip"},
        "K2":  {"m1": 3.0,  "log_a1": 11.40, "endurance": 14.5, "note": "Partial pen or fillet weld"},
    }
    out: List[SNCurveRecord] = [
        SNCurveRecord(
            curve_id="API-RP-2A:WJ:air",
            standard="API RP 2A",
            standard_edition="21st edition with Supplements 1 to 3",
            curve_class="WJ",
            environment="air",
            m1=3.0, log_a1=12.48,
            m2=5.0, log_a2=16.13,
            n_transition=1e7,
            endurance_limit=None,
            thickness_ref=16.0,
            thickness_exponent=0.25,
            note="Tubular joints, hot spot stress range; in air or seawater with CP "
                 "on the m = 5 segment (clause 5.5.1)",
            source=_API_WSD21_SOURCE,
        )
    ]
    for cls, (a, m, t_ref, points, use) in _API_X_CURVES.items():
        out.append(SNCurveRecord(
            curve_id=f"API-RP-2A:{cls}-21st:air",
            standard="API RP 2A",
            standard_edition="21st edition (December 2000)",
            curve_class=f"{cls}-21st",
            environment="air",
            m1=m, log_a1=math.log10(a),
            n_transition=None,
            endurance_limit=None,
            thickness_ref=t_ref,
            thickness_exponent=0.25,
            note=(f"Tubular joints, hot spot stress range, {use}; {points} "
                  "cycles assuming effective cathodic protection; no cut-off "
                  "applied (single slope)"),
            source=_API_X_SOURCE,
        ))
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
            source=(_API_2014_LABEL_SOURCE if cls not in _API_X_CURVES else
                    "API RP 2A-WSD (2014), Section 5.4, Table 5.5-1 (as labelled; "
                    "wrong: X and X' are 21st-edition curves, #6021)"),
            unconfirmed=(_API_X_WITHDRAWN if cls in _API_X_CURVES
                         else _API_2014_UNCONFIRMED),
        ))
    return out


def _build_bs7608_curves() -> List[SNCurveRecord]:
    """BS 7608:2014 — 10 classes × 2 environments = 20 curves.

    In-air Class C uses clause 16.2, Table 18 of the amended edition. W1 and
    S1 in air use the mean-minus-two-SD design values from BS 7608:2014+A1:2015,
    clause 16.2, Table 18, as reported by Im and Choung (2021), section 4.3,
    Eq. (9), Table 9. Other records retain their original table labels.

    Variable-amplitude slope change (BS 7608:2014, clause 16.4 and Table 18,
    Sov column; #5230): every class from B to W1 keeps slope m beyond 1e7
    cycles and changes to m + 2 at Nov = 5e7 cycles; S1 changes at 1e8. The
    second intercept follows from continuity at Nov. Before #5230, classes B
    and D to G2 changed to m = 5 at 1e7 cycles, which overstated life below
    Sov (2.92 times for D to G2).
    Classes: B, C, D, E, F, F2, G, G2, W1, S1.
    """
    ND = 1e7
    N_OV = 5e7  # clause 16.4: Nov for classes B to W1
    raw = {
        "B":  {"m1": 4.0, "log_a1": 15.00},
        "C":  {"m1": 3.5, "log_a1": 13.6262},
        "D":  {"m1": 3.0, "log_a1": 12.18},
        "E":  {"m1": 3.0, "log_a1": 12.0153},
        "F":  {"m1": 3.0, "log_a1": 11.80},
        "F2": {"m1": 3.0, "log_a1": 11.63},
        "G":  {"m1": 3.0, "log_a1": 11.39},
        "G2": {"m1": 3.0, "log_a1": 11.20},
        "W1": {"m1": 3.0, "log_a1": 10.9699},
        "S1": {"m1": 5.0, "log_a1": 16.3010, "n_knee": 1e8, "n_limit": 1e8},
    }
    # Free corrosion: BS 7608:2014 clause 16.3.4 and Table 20 divide the
    # Table 18 design life by 3 (log10 3 = 0.4771), single slope (#4265;
    # llm-wiki PR #1066; class D checked: Table 20 gives 5.07e11). W1 is Im
    # and Choung (2021), Table 11, which agrees (10.9699 - 0.4771).
    # Class B (plain steel) is first downgraded to class C (16.3.4; Table 20
    # gives C2 = 1.41e13, m = 3.5 for B), so B takes the class C curve (#5230).
    # S1 (shear): the former 11.88, m = 3 was derived from class D, not from
    # the S1 air curve, and Table 11 excludes shear; it refuses to run.
    corrosion = {
        "B": (3.5, 13.6262 - _LOG10_3),
        "W1": (3.0, 10.4928),
        "S1": (3.0, 11.88),
    }
    s1_unconfirmed = (
        "BS 7608:2014 Table 20 free-corrosion constants for class S1 are not "
        "held in a cited source; the former values (log a = 11.88, m = 3) were "
        "derived from class D. Use an S1 curve only with the Table 20 row."
    )
    # The public API exposes the note without the catalogue source.
    class_e_source = (
        "BS 7608 Class E in air. The design intercept comes from Im and Choung "
        "(2021), Table 9. BS 7608:2014+A1:2015, clause 16.2, Table 18 (locator assumed)."
    )
    out: List[SNCurveRecord] = []
    for cls, p in raw.items():
        sd = _sd(p["log_a1"], p["m1"], p.get("n_limit", ND))
        n_knee = p.get("n_knee", N_OV)
        m2 = p["m1"] + 2.0  # clause 16.4: inverse slope m + 2 below Sov
        # Match the variable-amplitude branches at the class-specific knee.
        log_n = math.log10(n_knee)
        log_a2 = log_n + (m2 / p["m1"]) * (p["log_a1"] - log_n)
        out.append(SNCurveRecord(
            source=(
                "BS 7608:2014+A1:2015, clause 16.2, Table 18 (design curve); clause 16.4"
                if cls == "C" else
                class_e_source if cls == "E" else
                "BS 7608:2014+A1:2015, clause 16.2, Table 18; Im and Choung (2021), Table 9"
                if cls in {"W1", "S1"} else
                "BS 7608:2014, clause 16.2, Table 18 (design curve, first segment; "
                "tests/fatigue/test_bs7608_sn_values.py); clause 16.4 and Table 18 "
                "Sov column (slope m + 2 below 5e7 cycles)"
            ),
            curve_id=f"BS7608:{cls}:air",
            standard="BS 7608",
            standard_edition="2014+A1:2015" if cls in {"C", "E"} else "2014",
            curve_class=cls,
            environment="air",
            m1=p["m1"], log_a1=p["log_a1"],
            m2=m2, log_a2=log_a2,
            n_transition=n_knee,
            endurance_limit=round(sd, 2),
            note=("BS 7608:2014+A1:2015, clause 16.2, Table 18, Class C; "
                  "clause 16.4, variable-amplitude loading"
                  if cls == "C" else
                  class_e_source if cls == "E" else
                  f"BS 7608:2014+A1:2015, clause 16.2, Table 18, Class {cls}"
                  if cls in {"W1", "S1"} else f"BS 7608:2014, clause 16.2, Table 18, Class {cls}"),
        ))
        m_corrosion, log_a_corrosion = corrosion.get(
            cls, (p["m1"], p["log_a1"] - _LOG10_3)
        )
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
                  if cls == "W1" else
                  "BS 7608 Class B, free corrosion: plain steel downgraded to class C "
                  "(single slope)"
                  if cls == "B" else f"BS 7608 Class {cls}, free corrosion (single slope)"),
            source=(
                "BS 7608:2014, clause 16.3.4 and Table 20 (free corrosion: Table 18 "
                "design life divided by 3); Im and Choung (2021), Table 11, class W1"
                if cls == "W1" else
                "BS 7608:2014, clause 16.3.4 and Table 20 (free corrosion: class B "
                "downgraded to class C, Table 18 design life divided by 3)"
                if cls == "B" else
                "BS 7608:2014, clause 16.3.4 and Table 20 (free corrosion: Table 18 "
                "design life divided by 3)"
            ),
            unconfirmed=s1_unconfirmed if cls == "S1" else None,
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
            cutoff_mpa=cat * (2e6 / ND)**(1/3) * (ND / 1e8)**(1/5),
            note=(f"EN 1993-1-9 clause 7.1 (fatigue strength curve, cut-off at 1e8 cycles), "
                  f"detail category {cat}; detail classification in Tables 8.1 to 8.10"),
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
        "W2": {"m1": 3.0, "log_a1": 11.107, "m2": 5.0, "log_a2": 13.845},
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

    Table 4.5.  Categories A through E' with single slope m=3 (approx.)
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
            note=(f"AWS D1.1 Table 4.5, Category {cls}. Verification of the "
                  "approximate coefficients against the 2020 edition is not established."),
        ))
    return out


#: Why the ASME VIII-2 library curves refuse to run (#5621).
_ASME_UNCONFIRMED = (
    "ASME VIII-2 Annex 3-F is not held in readable form, so these constants "
    "cannot be confirmed. They do not agree with themselves: the stated knee "
    "is 1e6 cycles, but the first segment reaches the stated fatigue limit "
    "only between about 4.06 million cycles (Austenitic-110) and 3.02 billion "
    "cycles (Bolting-110). The Annex 3-F smooth-bar curves are in "
    "stress amplitude, while cycles() takes stress range (a factor 2 on "
    "stress), and they are not single power laws; no fit error is recorded. "
    "The class names Welded-63 and Welded-40 are not confirmed as Annex 3-F "
    "curves, and public papers describe the Div 2 welded-joint method as one "
    "structural-stress master curve, Delta S = C N^h, with no knee and no "
    "fatigue limit, which two classes with a 1e6 knee and fatigue limits "
    "cannot be (#6021). Use a curve record checked against the held edition "
    "(#5621)."
)


def _build_asme_curves() -> List[SNCurveRecord]:
    """ASME Section VIII, Div 2 (2021) — 7 curves, all unconfirmed.

    Labelled Annex 3-F, Figures 3-F.1 through 3-F.6, but the table holds seven
    rows and none is checked against the source. They are kept for
    traceability and refuse to run (:class:`UnconfirmedSNCurveError`, #5621).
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
            unconfirmed=_ASME_UNCONFIRMED,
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
    """ABS Guide for Fatigue Assessment of Offshore Structures (June 2020),
    Section 3, Tables 1 and 2, MPa. For confirmed non-tubular details,
    3.1.4, Eq. (3.1) gives a 22 mm reference and exponent 0.25.
    Apply the thickness factor to the supplied stress once, before lookup.

    B, E and F come from Tables 1 (air) and 2 (seawater with CP). E and F use
    the same two branches as the structural fatigue calculator. For B only
    the primary branch is established here. No longer-life continuation is
    credited.

    A, C, D and G are legacy library values of unknown provenance. They are
    not the June 2020 Table 1 values (that table has no Class A, and its
    Class C has slope 3.5), so they stay withdrawn and are kept for
    inspection only. The guide is their intended replacement reference, not
    their source (#9130 review r2).
    """
    guide = "ABS Guide for Fatigue Assessment of Offshore Structures, June 2020, Section 3"
    # Class: slope, air A, protected A, second-branch C, protected knee.
    branches = {
        "B": (4, 1.01e15, 4.04e14, None, None),
        "E": (3, 1.04e12, 4.16e11, 2.30e15, 1.01e6),
        "F": (3, 6.30e11, 2.52e11, 9.97e14, 1.01e6),
    }
    legacy = {"A": (12.90, 165), "C": (12.12, 69), "D": (11.85, 53), "G": (11.20, 18)}
    out = []
    for cls in "ABCDEFG":
        for environment in ("air", "seawater_cp"):
            cp = environment == "seawater_cp"
            note = f"ABS Guide, Class {cls}, {environment}"
            reason = None
            if cls in branches:
                m1, air, protected, second, cp_knee = branches[cls]
                log_a1 = math.log10(protected if cp else air)
                log_a2 = math.log10(second) if second else None
                knee = (cp_knee if cp else 1e7) if second else None
                if second:
                    # Use the intersection of the rounded branches.
                    switch = 10 ** ((log_a2 - log_a1) / (5 - m1))
                else:
                    switch = None
                    note += ". Primary branch only. Long-life continuation not established."
                edition = "June 2020"
                source = f"{guide}, 3.1.4 Eq. (3.1), Table {2 if cp else 1}"
            else:
                intercept, limit = legacy[cls]
                m1, log_a1, log_a2 = 3, intercept - (0.25 if cp else 0), None
                knee, switch = 1e7, limit * (0.9 if cp else 1)
                note = (f"Legacy library values for ABS Class {cls}, {environment}; "
                        "provenance unverified")
                reason = ("Legacy values of unverified provenance, not found in the "
                          f"{guide} tables. Withdrawn.")
                edition = "unverified (legacy)"
                source = (f"Unverified legacy values; not taken from {guide}, Table "
                          f"{2 if cp else 1}. Intended replacement reference: that table.")
            out.append(SNCurveRecord(
                curve_id=f"ABS:{cls}:{environment}",
                standard=_ABS_STANDARD,
                standard_edition=edition,
                source=source,
                curve_class=cls, environment=environment,
                m1=m1, log_a1=log_a1, m2=5 if log_a2 is not None else None,
                log_a2=log_a2, n_transition=knee, endurance_limit=switch,
                thickness_ref=22.0 if cls in branches else 25.0,
                note=note, unconfirmed=reason,
            ))
    return out


def _build_iso19902_curves() -> List[SNCurveRecord]:
    """ISO 19902 (2020) — 24 curves (8 T-curves × 2 env + 8 tubular member).

    Table A.16.7-1 (tubular joints) and Table A.16.7-2 (other joints).
    Seawater with CP: intercept reduced by 0.2 per ISO 19902 Clause A.16.9.

    Knee of the seawater-with-CP curves (#4949): both intercepts are reduced by
    0.2 while the knee stays at 1e7 cycles, so the two segments do not meet
    there. For T1, segment 1 gives 57.54 MPa at 1e7 cycles and segment 2 gives
    1.349e7 cycles at that stress: life jumps by x1.349 across the switch (x1.349
    to x1.370 over T1 to T8); the segments meet at 66.83 MPa, 6.38e6 cycles. The
    2020 edition named here is not held (only the 2007 first edition is listed
    as held, and its fatigue clause text is not in the repository), so the
    constants are not changed; each record's note states the jump.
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
        s_switch = round(sd_cp, 2)
        jump = 10 ** (
            (p["log_a2"] - 0.2 - p["m2"] * math.log10(s_switch))
            - (p["log_a1"] - 0.2 - p["m1"] * math.log10(s_switch))
        )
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
            unconfirmed="ISO 19902 CP branches at the knee are not established (#4949)",
            note=(
                f"ISO 19902 Clause A.16.9, {cls}, seawater with cathodic protection; "
                f"segments do not meet at the 1e7 knee: life x{jump:.3f} just below "
                f"{s_switch:.2f} MPa (#4949); ISO 19902:2020 not held, curve not changed"
            ),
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
    _build_api_curves,       # 7
    _build_bs7608_curves,    # 20
    _build_iiw_curves,       # 14
    _build_eurocode3_curves, # 14
    _build_norsok_curves,    # 14
    _build_aws_curves,       # 7
    _build_asme_curves,      # 7 (unconfirmed)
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
#: Withdrawn curve id -> refusal text, read-only and built at load time from
#: the builders' output. It is held apart from the records, so editing a
#: returned record cannot lift a withdrawal (#5898 review).
_WITHDRAWN: Mapping[str, str] = MappingProxyType({})


#: Publication and locator per standard, as stated by each builder above,
#: for records whose builder gives no per-record :attr:`SNCurveRecord.source`.
#: These are the references the constants claim, not a re-verification.
_STANDARD_SOURCES: Dict[str, str] = {
    "DNV-RP-C203": "DNV-RP-C203, October 2011, Tables 2-1, 2-2 and 2-3 (c203_sn_tables)",
    "API RP 2A": "API RP 2A-WSD, Table 5.5-1",
    "BS 7608": "BS 7608:2014, clause 16.2, Table 18",
    "IIW": "IIW-2259-15 (2016), Table 4.1",
    "Eurocode 3": "EN 1993-1-9:2005, clause 7.1 (curves and cut-off); Tables 8.1 to 8.10 (detail categories)",
    "NORSOK N-004": "NORSOK N-004 (2013), Annex C",
    "AWS D1.1": "AWS D1.1 (2020), clause 4.14.1, Table 4.5, p. 42 (locator only)",
    "ASME VIII Div 2": "ASME Section VIII, Division 2 (2021), Annex 3-F, Figures 3-F.1 to 3-F.6",
    "EN 13445": "EN 13445-3 (2021), Section 18, Annex P",
    "PD 5500": "PD 5500 (2021), Annex C",
    _ABS_STANDARD: "ABS Guide for Fatigue Assessment of Offshore Structures, Section 3",
    "ISO 19902": "ISO 19902 (2020), Tables A.16.7-1 and A.16.7-2; clause A.16.9",
    "CSA S16": "CSA S16 (2019), Annex K, Table K-1",
    "HSE OTH 92 390": (
        "HSE OTH 92/390, Background to new fatigue guidance for steel joints "
        "and connections in offshore structures (table locator not recorded)"
    ),
    "DoE Guidance 1990": "Department of Energy Guidance Notes (1990), Table 18",
    "GL Rules": "GL IV-2 Rules for Classification and Construction, Section 3, Table 3.3",
    "JIS B 8266": "JIS B 8266 (2003), Appendix 9",
}

#: Standards whose table or clause locator is not recorded in the repository.
#: The guard test pins this set so it can only shrink.
SOURCE_LOCATOR_NOT_RECORDED = frozenset({"HSE OTH 92 390"})


def _ensure_loaded() -> None:
    """Lazy-load all curves on first access."""
    global _CURVE_LIST, _CURVE_DICT, _WITHDRAWN
    if _CURVE_LIST is not None:
        return
    curves: List[SNCurveRecord] = []
    for builder in _ALL_BUILDERS:
        curves.extend(builder())
    for c in curves:
        if not c.source:
            c.source = _STANDARD_SOURCES[c.standard]
    _WITHDRAWN = MappingProxyType(
        {c.curve_id: str(c.unconfirmed) for c in curves if c.unconfirmed}
    )
    _CURVE_LIST = curves
    _CURVE_DICT = {c.curve_id: c for c in curves}


def _detached(curves: List[SNCurveRecord]) -> List[SNCurveRecord]:
    """Copies of cached records for a caller.

    The cache is never handed out, so a caller who edits a returned record
    (clears ``unconfirmed``, renames ``curve_id``, changes a constant) cannot
    change what another caller reads from the library (#5898 review r3).
    """
    return [c.model_copy(deep=True) for c in curves]


# ---------------------------------------------------------------------------
# Public API
# ---------------------------------------------------------------------------

def get_catalog() -> SNCatalog:
    """Return the full catalogue of 224 S-N curves.

    Returns
    -------
    SNCatalog
        Container with ``.curves`` list, ``.total_count``, and helper methods
        for filtering and querying.

    Examples
    --------
    >>> cat = get_catalog()
    >>> cat.total_count
    224
    >>> cat.standards()  # list of 17 standard names
    ['ABS Offshore Fatigue Guide', 'API RP 2A', ...]
    """
    _ensure_loaded()
    assert _CURVE_LIST is not None
    return SNCatalog(curves=_detached(_CURVE_LIST), total_count=len(_CURVE_LIST))


def require_confirmed_curve(curve_id: str, unconfirmed: Optional[str] = None) -> None:
    """Raise :class:`UnconfirmedSNCurveError` unless a curve may be used.

    Refuses when *unconfirmed* is set, or when *curve_id* names a withdrawn
    library curve. The id check holds on every calculation path, because a
    row exported through :func:`summary_table`, ``model_dump()`` or
    :class:`~digitalmodel.fatigue.sn_library_api.SNCurve` can lose the
    ``unconfirmed`` field. A curve checked against a held source runs when
    it is given its own ``curve_id`` (#5886 review, #5621). The id check
    reads the read-only :data:`_WITHDRAWN` mapping, not the stored records,
    so editing a record returned by :func:`search_curves` cannot lift it
    (#5898 review).
    """
    if unconfirmed:
        raise UnconfirmedSNCurveError(f"{curve_id}: {unconfirmed}")
    _ensure_loaded()
    reason = _WITHDRAWN.get(curve_id)
    if reason is not None:
        raise UnconfirmedSNCurveError(
            f"{curve_id}: withdrawn library curve id; give a curve checked "
            f"against a held source its own curve_id. {reason}"
        )


def get_library_curve(curve_id: str) -> SNCurveRecord:
    """Look up a single curve by its unique ``curve_id``.

    Parameters
    ----------
    curve_id : str
        Unique key, e.g. ``"DNV-RP-C203:D:air"`` or ``"IIW:FAT90:air"``.

    Returns
    -------
    SNCurveRecord
        A copy; editing it leaves the library unchanged.

    Raises
    ------
    KeyError
        If the *curve_id* is not found in the library.
    UnconfirmedSNCurveError
        If the curve's constants are not confirmed by a held, cited source.
        The record stays listed in :func:`get_catalog` for traceability.
    """
    _ensure_loaded()
    assert _CURVE_DICT is not None
    if curve_id not in _CURVE_DICT:
        raise KeyError(
            f"Unknown curve_id '{curve_id}'. Use get_catalog() to list available curves."
        )
    record = _CURVE_DICT[curve_id]
    # Check the requested id as well as the record, so a returned record
    # whose curve_id or unconfirmed field was edited still refuses.
    require_confirmed_curve(curve_id)
    record.require_confirmed()
    return record.model_copy(deep=True)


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
        Copies; editing one leaves the library unchanged.
    """
    _ensure_loaded()
    assert _CURVE_LIST is not None
    result: List[SNCurveRecord] = _CURVE_LIST
    if standard is not None:
        standard = _standard_name(standard)
        result = [c for c in result if c.standard == standard]
    if environment is not None:
        result = [c for c in result if c.environment == environment]
    if curve_class is not None:
        result = [c for c in result if c.curve_class == curve_class]
    if min_slope is not None:
        result = [c for c in result if c.m1 >= min_slope]
    if max_slope is not None:
        result = [c for c in result if c.m1 <= max_slope]
    return _detached(result)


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
        Should be 224.
    """
    _ensure_loaded()
    assert _CURVE_LIST is not None
    return len(_CURVE_LIST)


def summary_table() -> List[Dict[str, object]]:
    """Return a list-of-dicts summary suitable for ``pd.DataFrame()``.

    Each dict contains: ``curve_id``, ``standard``, ``curve_class``,
    ``environment``, ``m1``, ``log_a1``, ``endurance_limit`` and
    ``unconfirmed`` (the refusal text of a withdrawn curve, else ``None``).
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
            "unconfirmed": c.unconfirmed,
        }
        for c in _CURVE_LIST
    ]
