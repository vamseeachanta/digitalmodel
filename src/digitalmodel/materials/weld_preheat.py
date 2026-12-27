"""Weld carbon equivalents and minimum preheat by the CET method (screening).

Engine of the Deckhand MCP tool ``weld_preheat``
(vamseeachanta/aceengineer-website#546).

Carbon equivalents (composition in weight %)
--------------------------------------------
- CE(IIW) = C + Mn/6 + (Cr + Mo + V)/5 + (Ni + Cu)/15 (International Institute
  of Welding, Doc. IX-535-67, document number assumed: not confirmed from a
  published source).
- Pcm = C + Si/30 + (Mn + Cu + Cr)/20 + Ni/60 + Mo/15 + V/10 + 5 B
  (Ito and Bessyo, 1968; IIW Doc. IX-576-68, document number assumed). ``B`` is optional; without it the 5 B term is omitted
  and a note says so.
- CET = C + (Mn + Mo)/10 + (Cr + Cu)/20 + Ni/40 (EN 1011-2:2001, Annex C,
  method B).

Minimum preheat, EN 1011-2:2001 Annex C method B (CET method)
-------------------------------------------------------------
    Tp = 697 CET + 160 tanh(d/35) + 62 HD^0.35 + (53 CET - 32) Q - 328   [degC]

with ``d`` the plate thickness (mm), ``HD`` the diffusible hydrogen of the weld
metal (ml/100 g) and ``Q`` the heat input (kJ/mm). The user supplies Q (arc
energy times the process thermal efficiency) and HD as numbers; the hydrogen
scale letters and the thermal efficiency factors of the standard are not held
here.

Validity range of the method, as published: CET 0.20 to 0.50 %, d 10 to 90 mm,
HD 1 to 20 ml/100 g, Q 0.5 to 4.0 kJ/mm; composition C 0.05 to 0.32, Si up to
0.8, Mn 0.5 to 1.9, Cr up to 1.5, Cu up to 0.7, Ni up to 2.5, Mo up to 0.75,
V up to 0.18, Nb up to 0.06, Ti up to 0.12, B up to 0.005 (weight %). Outside
the range the formula is still evaluated and a warning is given; nothing is
clipped. A range end is inside the range: the comparisons use
:func:`digitalmodel.common.limits.within_limit`, so a CET whose exact value is
0.20 but computes to 0.19999999999999998 is inside, and a CE(IIW) whose exact
value is 0.45 is not above the flag.

Accepted input domain
---------------------
- ``composition``: a mapping whose keys are the required elements and, at
  most, the optional ones; each value a real finite scalar in [0, 100) weight %
  (Python or NumPy integer or float, ``Fraction``, ``Decimal``), checked with
  :func:`digitalmodel.common.validate.in_range`.
- ``plate_thickness_mm``, ``heat_input_kj_per_mm`` and
  ``diffusible_hydrogen_ml_per_100g``: real, finite and positive, checked with
  :func:`digitalmodel.common.validate.positive`.
- Refused for every input: booleans (Python and NumPy), None, NaN, infinities,
  masked values, ``timedelta``/``datetime`` and their NumPy forms, complex
  numbers and text (``TypeError`` for a non-real type, ``ValueError`` for a
  real value outside the domain).

Source status: the formula and the ranges were read from secondary public pages
that reproduce EN 1011-2 method B (a steelmaker's welding calculator help page
and a piping reference page), corroborated by ISO/TR 17844:2004, which lists CE
as method A and CET as method B of EN 1011-2. The standard's own equation number
is not established here; a user should check the values against the edition of
EN 1011-2 they hold.

Not established by this module: the maximum interpass temperature (it depends on
the material and the procedure qualification, not on this formula), method A
(CE-based graphs), AWS D1.1 Annex H and ISO/TR 17671-2 alternatives.

The ``CE(IIW) > 0.45`` flag is the screening threshold of the tool
specification (aceengineer-website#546), not a code limit.
"""

from __future__ import annotations

import math
from dataclasses import dataclass, field
from typing import Mapping

from digitalmodel.common import validate
from digitalmodel.common.limits import within_limit

__all__ = [
    "WeldPreheatResult",
    "carbon_equivalent_iiw",
    "carbon_equivalent_cet",
    "pcm",
    "weld_preheat",
    "CET_METHOD_RANGES",
    "CET_COMPOSITION_LIMITS",
    "CE_IIW_SCREENING_FLAG",
]

#: Elements every call must give (weight %); no element defaults to zero.
REQUIRED_ELEMENTS = ("C", "Mn", "Cr", "Mo", "V", "Ni", "Cu", "Si")
#: Elements that may be given; only B enters a formula (Pcm). All three are
#: checked against the CET composition limits when given.
OPTIONAL_ELEMENTS = ("B", "Nb", "Ti")

#: (low, high) validity ranges of the CET preheat formula.
CET_METHOD_RANGES = {
    "cet": (0.20, 0.50),
    "plate_thickness_mm": (10.0, 90.0),
    "diffusible_hydrogen_ml_per_100g": (1.0, 20.0),
    "heat_input_kj_per_mm": (0.5, 4.0),
}

#: (low, high) composition limits of the CET method, weight %.
CET_COMPOSITION_LIMITS = {
    "C": (0.05, 0.32),
    "Si": (0.0, 0.8),
    "Mn": (0.5, 1.9),
    "Cr": (0.0, 1.5),
    "Cu": (0.0, 0.7),
    "Ni": (0.0, 2.5),
    "Mo": (0.0, 0.75),
    "V": (0.0, 0.18),
    "Nb": (0.0, 0.06),
    "Ti": (0.0, 0.12),
    "B": (0.0, 0.005),
}

#: Screening flag of the tool specification, not a code limit.
CE_IIW_SCREENING_FLAG = 0.45

REFERENCES = (
    "EN 1011-2:2001 Welding - Recommendations for welding of metallic materials - "
    "Part 2: Arc welding of ferritic steels, Annex C, method B (CET); values read "
    "from secondary public sources, equation number not established.",
    "ISO/TR 17844:2004 Welding - Comparison of standardised methods for the avoidance "
    "of cold cracks (CE as method A, CET as method B of EN 1011-2).",
    "International Institute of Welding, Doc. IX-535-67 (CE(IIW)) (document number assumed).",
    "Ito, Y. and Bessyo, K. (1968). Weldability formula of high strength steels "
    "related to heat-affected zone cracking. IIW Doc. IX-576-68 (Pcm) (document number assumed).",
)


@dataclass(frozen=True)
class WeldPreheatResult:
    """Carbon equivalents and the CET-method minimum preheat."""

    ce_iiw: float
    pcm: float
    cet: float
    min_preheat_c: float
    terms_c: dict[str, float]
    governing_parameter: str
    plate_thickness_mm: float
    heat_input_kj_per_mm: float
    diffusible_hydrogen_ml_per_100g: float
    within_validity: bool
    interpass_range: str
    warnings: tuple[str, ...] = field(default_factory=tuple)
    notes: tuple[str, ...] = field(default_factory=tuple)
    method: str = "EN 1011-2:2001 Annex C method B (CET)"
    references: tuple[str, ...] = REFERENCES


def _composition(composition: Mapping[str, float]) -> dict[str, float]:
    if not isinstance(composition, Mapping):
        raise ValueError("composition must be a mapping of element to weight %")
    unknown = set(composition) - set(REQUIRED_ELEMENTS) - set(OPTIONAL_ELEMENTS)
    if unknown:
        raise ValueError(f"unknown elements: {sorted(unknown)}")
    missing = [e for e in REQUIRED_ELEMENTS if e not in composition]
    if missing:
        raise ValueError(f"composition is missing {missing} (give 0 for an element that is absent)")
    out = {}
    for element, value in composition.items():
        out[element] = validate.in_range(
            f"composition[{element!r}] (weight %)", value, 0.0, 100.0, high_inclusive=False
        )
    return out


def carbon_equivalent_iiw(composition: Mapping[str, float]) -> float:
    """CE(IIW) = C + Mn/6 + (Cr + Mo + V)/5 + (Ni + Cu)/15, weight %."""
    c = _composition(composition)
    return c["C"] + c["Mn"] / 6.0 + (c["Cr"] + c["Mo"] + c["V"]) / 5.0 + (c["Ni"] + c["Cu"]) / 15.0


def pcm(composition: Mapping[str, float]) -> float:
    """Pcm = C + Si/30 + (Mn + Cu + Cr)/20 + Ni/60 + Mo/15 + V/10 + 5 B, weight %."""
    c = _composition(composition)
    return (
        c["C"] + c["Si"] / 30.0 + (c["Mn"] + c["Cu"] + c["Cr"]) / 20.0
        + c["Ni"] / 60.0 + c["Mo"] / 15.0 + c["V"] / 10.0 + 5.0 * c.get("B", 0.0)
    )


def carbon_equivalent_cet(composition: Mapping[str, float]) -> float:
    """CET = C + (Mn + Mo)/10 + (Cr + Cu)/20 + Ni/40, weight %."""
    c = _composition(composition)
    return c["C"] + (c["Mn"] + c["Mo"]) / 10.0 + (c["Cr"] + c["Cu"]) / 20.0 + c["Ni"] / 40.0


def weld_preheat(
    composition: Mapping[str, float],
    plate_thickness_mm: float,
    heat_input_kj_per_mm: float,
    diffusible_hydrogen_ml_per_100g: float,
    method: str = "en1011-2-cet",
) -> WeldPreheatResult:
    """Carbon equivalents and the minimum preheat by EN 1011-2 method B (CET).

    Parameters
    ----------
    composition:
        Weight % of C, Mn, Cr, Mo, V, Ni, Cu and Si (all required; 0 for an
        absent element), optionally B, Nb and Ti.
    plate_thickness_mm:
        Plate thickness ``d`` of the method, mm.
    heat_input_kj_per_mm:
        Heat input ``Q`` (arc energy times thermal efficiency), kJ/mm.
    diffusible_hydrogen_ml_per_100g:
        Diffusible hydrogen ``HD`` of the weld metal, ml/100 g.
    method:
        ``"en1011-2-cet"``, the only method held.

    Returns
    -------
    WeldPreheatResult with ``min_preheat_c`` in degC. A negative or low value
    is returned as computed; the method's reading of such values is left to the
    user's copy of the standard.
    """
    if method != "en1011-2-cet":
        raise ValueError("method must be 'en1011-2-cet' (other methods are not established here)")
    comp = _composition(composition)
    d = validate.positive("plate_thickness_mm", plate_thickness_mm)
    q = validate.positive("heat_input_kj_per_mm", heat_input_kj_per_mm)
    hd = validate.positive("diffusible_hydrogen_ml_per_100g", diffusible_hydrogen_ml_per_100g)

    ce = carbon_equivalent_iiw(comp)
    p = pcm(comp)
    cet = carbon_equivalent_cet(comp)

    terms = {
        "cet": 697.0 * cet,
        "thickness": 160.0 * math.tanh(d / 35.0),
        "hydrogen": 62.0 * hd ** 0.35,
        "heat_input": (53.0 * cet - 32.0) * q,
    }
    tp = sum(terms.values()) - 328.0
    # The term that raises Tp most among the three that a user can change.
    governing = max(("cet", "thickness", "hydrogen"), key=lambda k: terms[k])

    warnings: list[str] = []
    in_range = True
    for name, v in (("cet", cet), ("plate_thickness_mm", d),
                    ("diffusible_hydrogen_ml_per_100g", hd), ("heat_input_kj_per_mm", q)):
        lo, hi = CET_METHOD_RANGES[name]
        if not (within_limit(lo, v) and within_limit(v, hi)):
            in_range = False
            warnings.append(f"{name} = {v:g} is outside the method range {lo:g} to {hi:g}")
    for element, (lo, hi) in CET_COMPOSITION_LIMITS.items():
        if element in comp and not (within_limit(lo, comp[element]) and within_limit(comp[element], hi)):
            in_range = False
            warnings.append(f"{element} = {comp[element]:g} % is outside the CET composition range {lo:g} to {hi:g} %")
    if not within_limit(ce, CE_IIW_SCREENING_FLAG):
        warnings.append(
            f"CE(IIW) = {ce:.3f} exceeds the screening flag {CE_IIW_SCREENING_FLAG:.2f} "
            "of the tool specification (not a code limit)"
        )
    notes: list[str] = []
    if "B" not in comp:
        notes.append("B not given: the 5 B term of Pcm is omitted")
    unchecked = [e for e in OPTIONAL_ELEMENTS if e not in comp]
    if unchecked:
        notes.append(f"{', '.join(unchecked)} not given: not checked against the CET composition range")

    return WeldPreheatResult(
        ce_iiw=ce,
        pcm=p,
        cet=cet,
        min_preheat_c=tp,
        terms_c=terms,
        governing_parameter=governing,
        plate_thickness_mm=d,
        heat_input_kj_per_mm=q,
        diffusible_hydrogen_ml_per_100g=hd,
        within_validity=in_range,
        interpass_range=(
            f"minimum {math.ceil(tp)} degC (the preheat); the maximum interpass temperature "
            "is not established: it depends on the material and the qualified procedure"
        ),
        warnings=tuple(warnings),
        notes=tuple(notes),
    )
