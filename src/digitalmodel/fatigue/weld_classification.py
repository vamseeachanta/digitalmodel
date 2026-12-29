"""
Weld Detail Classification
===========================

Given a textual description of a weld geometry, return the appropriate
fatigue detail class (S-N curve) per:

- DNV-RP-C203 (2021), Appendix A (Tables A-1 to A-10)
- AWS D1.1 (2020), Table 4.5
- BS 7608:2014, Table 2

The classification is rule-based with keyword matching and provides
both the class and a confidence indicator.

References
----------
- DNV-RP-C203 (2021), Appendix A (Tables A-1 to A-10) — detail classification;
  Table 2-3 — tubular joints (T-curve)
- AWS D1.1/D1.1M:2020, Table 4.5
- BS 7608:2014+A1:2015, Table 2
"""

import re
from typing import Dict, List, Optional

from pydantic import BaseModel, Field, field_validator

from digitalmodel.common import validate

from .c203_editions import DNV_RP_C203_DETAIL_CLASSIFICATION, c203_sn_table
from .c203_sn_tables import BILINEAR

_APPENDIX_A = DNV_RP_C203_DETAIL_CLASSIFICATION
_TUBULAR_T_CURVE = f"{c203_sn_table('tubular_joint')} (T-curve)"


# ---------------------------------------------------------------------------
# Pydantic models
# ---------------------------------------------------------------------------

class WeldDetail(BaseModel):
    """Description of a weld detail for classification.

    Attributes
    ----------
    description : str
        Free-text description of the weld geometry.
    joint_type : str
        One of: ``"butt"``, ``"fillet"``, ``"cruciform"``, ``"tubular"``,
        ``"attachment"``, ``"stiffener"``, ``"cope_hole"``.
        Default ``""`` (auto-detect from description).
    ground_flush : bool
        Whether the weld cap is ground flush. Default False.
    full_penetration : bool
        Whether it's a full penetration weld. Default True.
    inspected : bool
        Whether the weld has been NDE inspected. Default False.
    transverse_load : bool
        Whether the weld is loaded transversely. Default True.
    attachment_length_mm : float, optional
        Positive finite length L of a longitudinal attachment (gusset) along the stress
        direction. Sets the C203 class when ``transverse_load`` is False.
    """
    description: str = ""
    joint_type: str = ""
    ground_flush: bool = False
    full_penetration: bool = True
    inspected: bool = False
    transverse_load: bool = True
    attachment_length_mm: Optional[float] = Field(
        default=None, gt=0, allow_inf_nan=False
    )

    @field_validator("attachment_length_mm", mode="before")
    @classmethod
    def check_length(cls, value: object) -> Optional[float]:
        """Accept an omitted length or a positive finite real length in mm."""
        return None if value is None else validate.positive("attachment_length_mm", value)


class ClassificationResult(BaseModel):
    """Result of weld detail classification.

    Attributes
    ----------
    dnv_class : str
        DNV-RP-C203 detail category (e.g. "D", "F", "W3").
    aws_category : str
        AWS D1.1 category (e.g. "C", "D", "E").
    bs_class : str
        BS 7608 class (e.g. "D", "F", "W1").
    confidence : str
        ``"high"``, ``"medium"``, or ``"low"`` — reliability of the
        automated classification.
    dnv_table : str
        Reference to the DNV table used.
    notes : str
        Additional guidance or caveats.
    """
    dnv_class: str
    aws_category: str = ""
    bs_class: str = ""
    confidence: str = "medium"
    dnv_table: str = ""
    notes: str = ""


# ---------------------------------------------------------------------------
# Classification rules — DNV-RP-C203 Appendix A (Tables A-1 to A-10).
# Cut edges cite the verified 2011 details. Other plated rules cite the
# appendix. Tubular joints cite the T-curve table of the implemented edition.
# ---------------------------------------------------------------------------

_NON_LOAD_CARRYING_NOTE = "Non-load-carrying attachment fillet weld"
_BACKING_KEYWORDS = ("backing strip", "backing bar", "permanent backing")

# Words that show the detail is not plain base material.
_JOINT_WORDS = (
    "weld", "fillet", "butt", "joint", "bracket", "attachment", "stiffener",
    "gusset", "cruciform", "hole", "scallop", "tube", "tubular", "backing",
)
_NO_WELD = re.compile(r"\b(?:no|without)\s+weld(?:s|ing|ed)?\b|\bunwelded\b")
_NO_BACKING = re.compile(
    r"\b(?:no|without)\s+(?:a\s+)?(?:permanent\s+)?backing(?:\s+(?:strip|bar))?\b"
)


def _has(text: str, keyword: str) -> bool:
    """True when *keyword* starts a word in lower-case *text*."""
    return re.search(rf"(?<![a-z0-9-]){re.escape(keyword)}", text) is not None


def _is_base_material(d: "WeldDetail") -> bool:
    """Only a WeldDetail with no specified joint can describe plain stock."""
    if d.joint_type.strip():
        return False
    text = _NO_WELD.sub(" ", d.description.lower())
    return not any(word in text for word in _JOINT_WORDS)


def _is_plated_joint(d: "WeldDetail") -> bool:
    text = d.description.lower()
    return d.joint_type.lower() == "cruciform" or not any(
        _has(text, word) for word in ("tubular", "tube", "chs", "circular hollow")
    )


# Keywords are lower case. "requires_keyword" rules never match on joint type
# alone; an "overrides" rule wins whenever one of its keywords is present.
_RULES: List[dict] = [
    # Base material
    {
        "keywords": [
            "base metal", "base material", "parent metal", "parent material",
            "rolled", "plain plate", "no weld", "without weld", "unwelded",
        ],
        "joint_types": [""],
        "requires_keyword": True,
        "conditions": _is_base_material,
        "dnv": "B1", "aws": "A", "bs": "B",
        "table": _APPENDIX_A, "note": "Base material, no welds",
    },
    # Butt welds, ground flush, inspected
    {
        "keywords": ["butt weld", "butt joint", "full penetration butt"],
        "joint_types": ["butt"],
        "conditions": lambda d: d.ground_flush and d.inspected and d.full_penetration,
        "dnv": "C", "aws": "B", "bs": "C",
        "table": _APPENDIX_A, "note": "Butt weld, ground flush, NDE inspected",
    },
    # Butt welds, ground flush, not inspected
    {
        "keywords": ["butt weld", "butt joint"],
        "joint_types": ["butt"],
        "conditions": lambda d: d.ground_flush and not d.inspected and d.full_penetration,
        "dnv": "C1", "aws": "B'", "bs": "C",
        "table": _APPENDIX_A, "note": "Butt weld, ground flush, not NDE inspected",
    },
    # Butt welds, as-welded (not ground)
    {
        "keywords": ["butt weld", "butt joint"],
        "joint_types": ["butt"],
        "conditions": lambda d: not d.ground_flush and d.full_penetration,
        "dnv": "D", "aws": "C", "bs": "D",
        "table": _APPENDIX_A, "note": "Butt weld, as-welded, full penetration",
    },
    # Butt welds, partial penetration
    {
        "keywords": ["butt weld", "butt joint"],
        "joint_types": ["butt"],
        "conditions": lambda d: not d.full_penetration,
        "dnv": "W3", "aws": "E'", "bs": "W1",
        "table": _APPENDIX_A, "note": "Butt weld, partial penetration, root failure",
    },
    # Transverse butt weld with backing strip
    {
        "keywords": _BACKING_KEYWORDS,
        "joint_types": ["butt"],
        "requires_keyword": True,
        "overrides": True,
        "conditions": lambda d: True,
        "dnv": "F", "aws": "D", "bs": "F",
        "table": _APPENDIX_A, "note": "Butt weld on permanent backing strip",
    },
    # Welded attachments — non-load-carrying fillet weld
    {
        "keywords": [
            "attachment", "stiffener", "non-load carrying", "non-load-carrying",
            "bracket", "gusset",
        ],
        "joint_types": ["attachment", "stiffener", "fillet"],
        "conditions": lambda d: not d.transverse_load,
        "dnv": "E", "aws": "C", "bs": "E",
        "table": _APPENDIX_A, "note": _NON_LOAD_CARRYING_NOTE,
    },
    # Welded attachments — load-carrying fillet weld
    {
        "keywords": [
            "attachment", "stiffener", "load carrying", "load-carrying",
            "bracket", "gusset",
        ],
        "joint_types": ["attachment", "stiffener", "fillet"],
        "conditions": lambda d: d.transverse_load,
        "dnv": "F1", "aws": "D", "bs": "F2",
        "table": _APPENDIX_A, "note": "Load-carrying attachment fillet weld",
    },
    # Fillet welds
    {
        "keywords": ["fillet weld", "fillet", "lap joint"],
        "joint_types": ["fillet"],
        "conditions": lambda d: d.full_penetration,
        "dnv": "F", "aws": "D", "bs": "F",
        "table": _APPENDIX_A, "note": "Fillet weld, toe failure",
    },
    {
        "keywords": ["partial penetration"],
        "joint_types": ["fillet"],
        "conditions": lambda d: not d.full_penetration,
        "dnv": "W3", "aws": "E'", "bs": "W1",
        "table": _APPENDIX_A, "note": "Partial penetration, weld root failure",
    },
    # Cruciform joints
    {
        "keywords": ["cruciform", "cross joint", "t-joint", "tee joint"],
        "joint_types": ["cruciform"],
        "conditions": lambda d: d.full_penetration and _is_plated_joint(d),
        "dnv": "F", "aws": "D", "bs": "F",
        "table": _APPENDIX_A, "note": "Cruciform joint, full penetration",
    },
    {
        "keywords": ["cruciform", "cross joint", "t-joint", "tee joint"],
        "joint_types": ["cruciform"],
        "conditions": lambda d: not d.full_penetration and _is_plated_joint(d),
        "dnv": "W3", "aws": "E'", "bs": "W1",
        "table": _APPENDIX_A, "note": "Cruciform joint, partial penetration",
    },
    # Cope holes
    {
        "keywords": ["cope hole", "scallop", "access hole", "mouse hole"],
        "joint_types": ["cope_hole"],
        "conditions": lambda d: True,
        "dnv": "E", "aws": "D", "bs": "E",
        "table": _APPENDIX_A, "note": "Cope hole / weld access hole",
    },
    # Tubular joints (T-curve)
    {
        "keywords": ["tubular", "tube", "chs", "circular hollow"],
        "joint_types": ["tubular"],
        "conditions": lambda d: True,
        "dnv": "T", "aws": "ET", "bs": "S1",
        "table": _TUBULAR_T_CURVE, "note": "Tubular joint — use T-curve (hotspot stress method)",
    },
]


def c203_class_for_gusset_length(length_mm: float) -> str:
    """C203 Appendix A class of a longitudinal fillet-welded attachment.

    L must be a positive finite real scalar in mm.
    Class by attachment length L: E (L <= 50), F (50 < L <= 120),
    F1 (120 < L <= 300), G (L > 300).
    """
    length_mm = validate.positive("length_mm", length_mm)
    if length_mm <= 50.0:
        return "E"
    if length_mm <= 120.0:
        return "F"
    if length_mm <= 300.0:
        return "F1"
    return "G"


def _apply_attachment_length(
    result: ClassificationResult, length_mm: Optional[float]
) -> ClassificationResult:
    """Set the class of a longitudinal attachment from its length."""
    if length_mm is None:
        return result.model_copy(
            update={
                "confidence": "low",
                "notes": result.notes
                + "; attachment length not given: class E holds only for "
                "L <= 50 mm (C203 App. A: F to 120 mm, F1 to 300 mm, G above)",
            }
        )
    dnv = c203_class_for_gusset_length(length_mm)
    update = {
        "dnv_class": dnv,
        "notes": f"{result.notes}, L = {length_mm:g} mm -> {dnv}",
    }
    if dnv != result.dnv_class:
        # The AWS and BS classes of the rule apply to the short attachment only.
        update.update(aws_category="", bs_class="")
        update["notes"] += "; AWS and BS classes not established for this length"
    return result.model_copy(update=update)


def classify_weld_detail(detail: WeldDetail) -> ClassificationResult:
    """Classify a weld detail and return the appropriate S-N curve class.

    Keywords in the description and the joint type select the rules whose
    geometry conditions hold. The rule with the most evidence wins; on a tie
    the class with the lower S-N curve is returned. A permanent backing strip
    in the description always governs. "Partial penetration" overrides
    ``full_penetration``. For partial penetration, a root assessment takes
    precedence over attachment keywords (DNV-RP-C203 2011, Table A-8,
    detail 2). AWS and BS root classes are unconfirmed and left empty.
    Assess the toe separately. A partial-penetration attachment cannot be
    classified from attachment keywords alone and raises ``ValueError``
    for manual review.

    A specified joint takes precedence over stock preparation. For unwelded
    cut edges use DNV-RP-C203 (2011), Table A-1, details 3 and 4. Check the
    stated assumptions about finish and other standards before using the class.
    Only complete, recognized stock descriptions qualify. A bare machine cut
    or sheared edge assumes a sound finish. Unrecognized qualifiers, including
    defects and ambiguous descriptions of drag marks, require manual review.

    Without any keyword or joint-type match the result is class D with
    ``confidence="low"`` and an empty ``dnv_table``: a placeholder that needs
    manual review, not a conservative bound.

    Parameters
    ----------
    detail : WeldDetail
        A weld description with optional joint hint, Boolean geometry flags
        and an optional positive finite real attachment length in mm.

    Returns
    -------
    ClassificationResult

    Examples
    --------
    >>> detail = WeldDetail(
    ...     description="Butt weld, ground flush",
    ...     joint_type="butt",
    ...     ground_flush=True,
    ...     inspected=True,
    ... )
    >>> result = classify_weld_detail(detail)
    >>> result.dnv_class
    'C'
    """
    if not isinstance(detail, WeldDetail):
        raise TypeError("detail must be a WeldDetail")
    # Recheck mutable fields, including the optional length, before any early return.
    detail = WeldDetail.model_validate(vars(detail), strict=True)
    description = " ".join(detail.description.lower().split())
    desc_lower = _NO_BACKING.sub(" ", description)
    desc_lower = re.sub(r"\b(?:no|without)\s+(?:machine\s+)?(?:gas[- ]cut|sheared) edges?\b",
                        " ", desc_lower)
    desc_lower = re.sub(r"\bpartial[-\s]+pen", "partial pen", desc_lower)
    jt = detail.joint_type.strip().lower()
    if _is_base_material(detail) and re.search(r"\b(?:gas[- ]cut|sheared) edges?\b", desc_lower):
        # Match the entire stock description. An unmatched qualifier can
        # contradict the finish, even when the process itself is known.
        edge = description.removeprefix("rolled plate with ").rstrip(".")
        edge = re.sub(r",\s*| with ", " ", edge)
        if re.fullmatch(
            r"(?:(?:manual(?:ly)?|hand)[- ]gas[- ]cut edges?"
            r"|machine[- ]gas[- ]cut edges? shallow(?: and)? regular drag[- ]?lines?)"
            r" dressed(?: smooth)?", edge,
        ):
            return ClassificationResult(
                dnv_class="C", dnv_table="DNV-RP-C203 (2011), Table A-1, detail 4",
                notes="Dressing assumed to remove edge discontinuities. AWS and BS not established.",
            )
        if re.fullmatch(
            r"(?:machine[- ]gas[- ]cut|sheared) edges?(?: (?:no|without) drag[- ]?lines?)?",
            edge,
        ):
            return ClassificationResult(
                dnv_class="B2", aws_category="A", bs_class="B",
                dnv_table="DNV-RP-C203 (2011), Table A-1, detail 3",
                notes="No drag lines or visible edge discontinuities assumed. AWS A and BS B assumed.",
            )
        return ClassificationResult(
            dnv_class="D", confidence="low",
            notes="Cutting process or edge finish unresolved. Manual review required.",
        )
    if _has(desc_lower, "partial pen") and detail.full_penetration:
        detail = detail.model_copy(update={"full_penetration": False})

    # Identify the assessment location independently of word order and inflection.
    if not detail.full_penetration and not any(_has(desc_lower, kw) for kw in _BACKING_KEYWORDS):
        if (
            re.search(r"\broot\b", desc_lower)
            and not re.search(r"\btoes?\b", desc_lower)
            and re.search(r"\b(?:crack|fail|fatigue|assess|check)", desc_lower)
        ):
            return ClassificationResult(
                dnv_class="W3",
                dnv_table="DNV-RP-C203 (2011), Table A-8, detail 2",
                notes="Partial penetration, weld root check. AWS and BS classes not established.",
            )

    best_match = None
    best_rank = None
    best_score = 0
    for rule in _RULES:
        hits = sum(_has(desc_lower, kw) for kw in rule["keywords"])
        joint_match = bool(jt) and jt in rule["joint_types"]
        if not hits and (rule.get("requires_keyword") or not joint_match):
            continue
        if not rule["conditions"](detail):
            continue
        score = 2 * hits + (3 if joint_match else 0) + 1
        # The T-curve has the class D coefficients.
        curve = BILINEAR["D" if rule["dnv"] == "T" else rule["dnv"]]
        rank = (bool(rule.get("overrides")), score, -curve.log_a1_air)
        if best_rank is None or rank > best_rank:
            best_match, best_rank, best_score = rule, rank, score

    if best_match is None:
        return ClassificationResult(
            dnv_class="D",
            aws_category="C",
            bs_class="D",
            confidence="low",
            dnv_table="",
            notes="Could not classify — defaulting to DNV Class D. Manual review required.",
        )

    if not detail.full_penetration and "attachment" in best_match["joint_types"]:
        raise ValueError("Manual review required. Assess weld root and toe separately.")

    confidence = "high" if best_score >= 5 else "medium" if best_score >= 2 else "low"

    result = ClassificationResult(
        dnv_class=best_match["dnv"],
        aws_category=best_match["aws"],
        bs_class=best_match["bs"],
        confidence=confidence,
        dnv_table=best_match["table"],
        notes=best_match["note"],
    )
    if best_match["note"] == _NON_LOAD_CARRYING_NOTE:
        return _apply_attachment_length(result, detail.attachment_length_mm)
    return result


# ---------------------------------------------------------------------------
# Convenience: list all detail categories
# ---------------------------------------------------------------------------

def list_dnv_detail_categories() -> Dict[str, str]:
    """Return all DNV-RP-C203 detail categories with descriptions.

    Returns
    -------
    dict
        Mapping of class name to description.
    """
    return {
        "B1": "Rolled/extruded base material with no flame-cut edges",
        "B2": "Machine gas-cut or sheared edges without drag lines",
        "C":  "Ground flush inspected butt weld or qualifying dressed gas-cut edge",
        "C1": "Full penetration butt weld, ground flush, not inspected",
        "C2": "Full penetration butt weld, as-welded on backing",
        "D":  "As-welded butt weld, full penetration",
        "E":  "Non-load-carrying fillet weld attachment / cope hole",
        "F":  "Fillet weld toe failure / cruciform with full pen",
        "F1": "Load-carrying attachment fillet weld",
        "F3": "Partial pen butt weld or fillet weld with high SCF",
        "G":  "Fillet weld in shear / weld termination",
        "W1": "Cruciform partial pen, root failure",
        "W2": "Fillet weld root failure, load-carrying",
        "W3": "Fillet weld root failure, low quality",
        "T":  "Tubular joint (hotspot stress method)",
    }
