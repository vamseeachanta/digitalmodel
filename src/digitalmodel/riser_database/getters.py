"""Citation-emitting getters for riser design factors (#1245 / #1199a).

Pattern copied from the DNV-OS-E301 mooring pilot (``citations/registry.py``):
scalar standards-derived design factors live here as code constants; each
getter builds a :class:`Citation` from a template, validates it fail-closed,
and returns a :class:`CitedValue`. Licensed table CONTENT never lives in this
public repo — only these well-known scalar factors plus clause identifiers,
with values resolving against the private wiki.

Provenance discipline (plan D6): a getter only cites the standard the code
actually sources the value from. #1245 shipped the two DNV factors (dff, scf);
#1246 adds the two API RP 16Q (1st Ed. 1993) §3.3.2 tension factors — f_wt (1.05)
and f_bt (0.96) — resolved against the now-pinned engineering-standards
``api-rp-16q`` page. The top-tension safety factor (1.25) has NO corresponding
API RP 16Q provision identified, so it carries no getter and stays a project
default in ``drilling_riser.stackup``; the Barlow wall-thickness safety factor
likewise carries no standards citation (generic formula, project default).

Failure modes (plan D3):

* Direct getter calls are ALWAYS fail-closed — a missing/mismatched wiki page
  raises :class:`CitationResolutionError` carrying the ``code_id``.
* The consumer helper :func:`riser_citations` degrades standalone
  (``pip install digitalmodel`` with no wiki): one-shot ``RuntimeWarning``,
  returns ``{}`` — mirroring ``mooring_resilience.screening``.
"""

from __future__ import annotations

import math
import re
import warnings
from dataclasses import dataclass
from pathlib import Path
from typing import Final, Optional

import yaml

from digitalmodel.citations import resolver
from digitalmodel.common import validate as _v
from digitalmodel.citations.schema import (
    Citation,
    CitationResolutionError,
    CitedValue,
    validate_citation,
)

_DNV_OS_F201_CITATION_TEMPLATE: Final = {
    "code_id": "dnv-os-f201",
    "publisher": "DNV",
    "revision": "2010",
    "wiki_path": "wikis/engineering-standards/wiki/standards/dnv-os-f201.md",
}

#: DNV-RP-C203, 2021 edition: the edition whose S-N tables
#: digitalmodel.fatigue implements (fatigue.c203_editions).
_DNV_RP_C203_CITATION_TEMPLATE: Final = {
    "code_id": "dnv-rp-c203",
    "publisher": "DNV",
    "revision": "2021",
    "wiki_path": "wikis/engineering-standards/wiki/standards/dnv-rp-c203.md",
}

#: API RP 16Q, 1st Edition 1993 (2001 reaffirmation assumed). The revision string pairs
#: with the 1993-numbered clause locators (§3.3.2); the wiki page's revision_note
#: records the 2nd-edition (2017) drift.
_API_RP_16Q_CITATION_TEMPLATE: Final = {
    "code_id": "api-rp-16q",
    "publisher": "API",
    "revision": "1993",
    "wiki_path": "wikis/engineering-standards/wiki/standards/api-rp-16q.md",
}

#: API STD 2RD, 2nd Edition 2013 (formerly API RP 2RD; API reclassified it as
#: STD 2RD). Home of the von Mises equivalent-stress design factor.
_API_STD_2RD_CITATION_TEMPLATE: Final = {
    "code_id": "api-std-2rd",
    "publisher": "API",
    "revision": "2e-2013",
    "wiki_path": "wikis/engineering-standards/wiki/standards/api-std-2rd.md",
}

#: AMJIG drilling riser integrity management guideline, Rev 2 (2000).
_AMJIG_CITATION_TEMPLATE: Final = {
    "code_id": "amjig-2000",
    "publisher": "AMJIG",
    "revision": "Rev 2 (2000)",
    "wiki_path": "wikis/engineering-standards/wiki/standards/amjig-2000.md",
}

_AMJIG_CRITERIA_BLOCK = "amjig_envelope_criteria_v1"
#: Horizontal space only after the info string, so a blank-line (empty) fence
#: cannot run on into the next fence's body (#6723 S18).
_YAML_FENCE_RE = re.compile(r"```yaml[ \t]*\n(.*?)\n```", re.DOTALL)
#: Accepted domain of each AMJIG criteria field (#6723 S19): a real finite
#: YAML number, low bound exclusive, high bound inclusive.
_AMJIG_FIELD_RANGES: Final = {
    "von_mises_design_factor": (0.0, 1.0),
    "flexjoint_angle_mean_deg": (0.0, 90.0),
    "flexjoint_angle_max_deg": (0.0, 90.0),
}


class _UniqueKeySafeLoader(yaml.SafeLoader):
    """``SafeLoader`` that refuses a repeated mapping key in a criteria fence."""


def _unique_key_mapping(loader: _UniqueKeySafeLoader, node: yaml.MappingNode) -> dict:
    seen: list = []
    for key_node, _value in node.value:
        key = loader.construct_object(key_node)
        if key in seen:
            raise yaml.constructor.ConstructorError(
                None, None, f"repeated key {key!r}", key_node.start_mark
            )
        seen.append(key)
    return loader.construct_mapping(node)


_UniqueKeySafeLoader.add_constructor(
    yaml.resolver.BaseResolver.DEFAULT_MAPPING_TAG, _unique_key_mapping
)

#: Plain decimal number text (#6723 S19): optional sign, an integer part with no
#: leading zero, an optional ``.`` fraction and an optional exponent. YAML 1.1
#: also reads ``1:30`` (base 60, 90), ``010`` (octal, 8), ``0x1``, ``0b1`` and
#: ``4_5`` as numbers; those forms are not this.
_PLAIN_DECIMAL = re.compile(r"[+-]?(?:(?:0|[1-9]\d*)(?:\.\d*)?|\.\d+)(?:[eE][+-]?\d+)?")


def _plain_decimal_number(loader: _UniqueKeySafeLoader, node: yaml.ScalarNode):
    """An int or float node in plain decimal form, else its source text (a ``str``).

    The text is then refused by ``validate.in_range`` as ``value_invalid``.
    """
    if not _PLAIN_DECIMAL.fullmatch(node.value):
        return loader.construct_scalar(node)
    if node.tag == "tag:yaml.org,2002:int":
        return loader.construct_yaml_int(node)
    return loader.construct_yaml_float(node)


for _tag in ("tag:yaml.org,2002:int", "tag:yaml.org,2002:float"):
    _UniqueKeySafeLoader.add_constructor(_tag, _plain_decimal_number)

#: Matches riser_fatigue/touchdown.py TouchdownFatigueInput.dff — the live
#: riser literal these getters must stay in parity with (#1246 wires the calc).
RISER_DFF_DEFAULT: Final[float] = 10.0
#: Matches riser_fatigue touchdown.py scf default and workflow.py wave scf
#: default: 1.0 = no stress concentration applied (neutral default).
RISER_SCF_DEFAULT: Final[float] = 1.0
#: Matches drilling_riser/stackup.py F_WT_DEFAULT — submerged-weight tolerance
#: factor, API RP 16Q (1st Ed. 1993) §3.3.2 minimum value (#6724: checked
#: against the 1993 edition).
RISER_F_WT_DEFAULT: Final[float] = 1.05
#: Matches drilling_riser/stackup.py F_BT_DEFAULT — buoyancy loss and tolerance
#: factor, API RP 16Q (1st Ed. 1993) §3.3.2 maximum value (#6724: checked
#: against the 1993 edition).
RISER_F_BT_DEFAULT: Final[float] = 0.96
#: Von Mises equivalent-stress design factor (API STD 2RD): allowable = DF*SMYS.
#: The well-known 2/3 operating design case; matches the public default in
#: orcaflex/code_check_engine.py APIRP2RDInput.design_factor. Envelope: #1281a.
#: #6724: the 2013 clause and value are ASSUMED (no copy checked); API RP 16Q
#: (1993) Table 3.1 gives the same 0.67 for drilling, Method B.
RISER_VON_MISES_DESIGN_FACTOR: Final[float] = 0.67
#: Drilling operating flex-joint angle limits, API RP 16Q (1st Ed. 1993)
#: §3.3.2 and Table 3.1: mean 2.0 deg / max 4.0 deg, drilling mode (#1281a;
#: #6724: checked against the 1993 edition).
RISER_FLEXJOINT_ANGLE_MEAN_DEG: Final[float] = 2.0
RISER_FLEXJOINT_ANGLE_MAX_DEG: Final[float] = 4.0


@dataclass(frozen=True)
class AmjigEnvelopeCriteria:
    criteria_set: str
    category: str
    von_mises_design_factor: CitedValue
    flexjoint_angle_mean_deg: CitedValue
    flexjoint_angle_max_deg: CitedValue


#: DNV-OS-F201 design fatigue factor by safety class (Sec.5, design fatigue
#: factors): Low 3.0, Normal 6.0, High 10.0. RISER_DFF_DEFAULT is the High value.
RISER_DFF_BY_SAFETY_CLASS: Final[dict[str, float]] = {
    "low": 3.0,
    "normal": 6.0,
    "high": RISER_DFF_DEFAULT,
}
_SAFETY_CLASS_ALIASES: Final[dict[str, str]] = {"medium": "normal"}


def get_riser_dff(
    *,
    override: Optional[float] = None,
    safety_class: Optional[str] = None,
    repo_root: Optional[Path] = None,
) -> CitedValue:
    """Riser design fatigue factor (DNV-OS-F201): allowable damage = 1/DFF.

    The DFF depends on the safety class: Low 3.0, Normal 6.0, High 10.0. With
    no ``safety_class`` the High-class value 10.0 is returned and the citation
    note says so (#2742 item 3). ``override`` wins when provided
    (user-override-wins defense); it must be a positive finite number. The
    override is the returned ``value``; the citation note records the class value.
    """
    if safety_class is None:
        key = "high"
        basis = "High safety class (no safety_class given)"
    else:
        key = str(safety_class).strip().lower()
        key = _SAFETY_CLASS_ALIASES.get(key, key)
        if key not in RISER_DFF_BY_SAFETY_CLASS:
            raise ValueError(
                f"safety_class {safety_class!r} is not one of "
                f"{sorted(RISER_DFF_BY_SAFETY_CLASS)} (DNV-OS-F201)")
        basis = f"{key.capitalize()} safety class"
    class_value = RISER_DFF_BY_SAFETY_CLASS[key]
    value = class_value
    note = (
        "Design fatigue factor for riser fatigue verdicts (allowable damage = 1/DFF); "
        f"{basis}: DFF {class_value} (Low 3.0, Normal 6.0, High 10.0)"
    )
    if override is not None:
        if isinstance(override, bool):
            raise ValueError("dff override must be a positive finite number")
        value = float(override)
        if not math.isfinite(value) or value <= 0.0:
            raise ValueError("dff override must be a positive finite number")
        note = f"user override; standard value {class_value} ({basis})"
    citation = Citation(
        section="Sec.5 (design fatigue factors)",
        note=note,
        **_DNV_OS_F201_CITATION_TEMPLATE,
    )
    validate_citation(citation, repo_root=repo_root)
    return CitedValue(value=value, citation=citation, units="dimensionless")


def get_riser_scf(
    *, override: Optional[float] = None, repo_root: Optional[Path] = None
) -> CitedValue:
    """Riser SCF default (DNV-RP-C203 methodology); 1.0 = no concentration.

    The standard sources the METHODOLOGY (SCF on nominal stress ranges before
    S-N lookup); 1.0 matches the live riser_fatigue defaults, not a C203 value.
    Sec.3 is the SCF section in the official October 2011 edition; the 2021
    numbering is assumed (#3272). ``override``: positive finite real scalar.
    """
    value = RISER_SCF_DEFAULT
    note = (
        "Methodology source: SCF applied to nominal stress ranges; "
        "1.0 = no stress concentration (neutral default)"
    )
    if override is not None:
        value = _v.positive("scf override", override)
        note = f"user override; standard value {RISER_SCF_DEFAULT}"
    citation = Citation(
        section="Sec.3 (stress concentration factors; 2021 numbering assumed)",
        note=note,
        **_DNV_RP_C203_CITATION_TEMPLATE,
    )
    validate_citation(citation, repo_root=repo_root)
    return CitedValue(value=value, citation=citation, units="dimensionless")


def get_tension_weight_factor(
    *, override: Optional[float] = None, repo_root: Optional[Path] = None
) -> CitedValue:
    """Submerged-weight tolerance factor f_wt (API RP 16Q, 1st Ed. 1993 §3.3.2).

    Scales the submerged-weight term of the minimum slip-ring tension
    (``drilling_riser.stackup.minimum_slip_ring_tension``, and its default
    ``F_WT_DEFAULT``). ``override`` wins when provided (user-override-wins
    defense); the note then records both the override and the standard value.
    ``override``: positive finite real scalar (#6723).
    """
    value = RISER_F_WT_DEFAULT
    note = "Submerged-weight tolerance factor (f_wt) for minimum slip-ring tension"
    if override is not None:
        value = _v.positive("f_wt override", override)
        note = f"user override; standard value {RISER_F_WT_DEFAULT}"
    citation = Citation(
        section="Sec.3.3.2 (minimum slip-ring tension factors)",
        note=note,
        **_API_RP_16Q_CITATION_TEMPLATE,
    )
    validate_citation(citation, repo_root=repo_root)
    return CitedValue(value=value, citation=citation, units="dimensionless")


def get_buoyancy_tension_factor(
    *, override: Optional[float] = None, repo_root: Optional[Path] = None
) -> CitedValue:
    """Buoyancy loss and tolerance factor f_bt (API RP 16Q, 1st Ed. 1993 §3.3.2).

    Scales the buoyancy-uplift term of the minimum slip-ring tension (and its
    default ``F_BT_DEFAULT``). Distinct from the tensioner-system reduction
    factor Rf that 16Q §3.3.2 applies to the top-tension chain — that is a
    rig-specific input handled in
    ``drilling_riser.assembly.tensioner_system_factor``. ``override`` wins when
    provided; it is a loss factor, so a real scalar in (0, 1] (#6723).
    """
    value = RISER_F_BT_DEFAULT
    note = "Buoyancy loss and tolerance factor (f_bt) for minimum slip-ring tension"
    if override is not None:
        value = _v.in_range("f_bt override", override, 0.0, 1.0, low_inclusive=False)
        note = f"user override; standard value {RISER_F_BT_DEFAULT}"
    citation = Citation(
        section="Sec.3.3.2 (minimum slip-ring tension factors)",
        note=note,
        **_API_RP_16Q_CITATION_TEMPLATE,
    )
    validate_citation(citation, repo_root=repo_root)
    return CitedValue(value=value, citation=citation, units="dimensionless")


def get_von_mises_design_factor(
    *, override: Optional[float] = None, repo_root: Optional[Path] = None
) -> CitedValue:
    """Von Mises equivalent-stress design factor (API STD 2RD): allow = DF·SMYS.

    The well-known operating design case (2/3). Consumed by the operating-
    envelope engine (``drilling_riser.envelope``) and matches the public default
    in ``orcaflex.code_check_engine.APIRP2RDInput.design_factor``. The STD 2RD
    clause and value are assumed, not checked against the 2013 edition.
    ``override`` wins when provided; it is a real scalar in (0, 1] (#6723).
    """
    value = RISER_VON_MISES_DESIGN_FACTOR
    note = "Von Mises equivalent-stress design factor (allowable = DF x SMYS)"
    if override is not None:
        value = _v.in_range(
            "design factor override", override, 0.0, 1.0, low_inclusive=False)
        note = f"user override; standard value {RISER_VON_MISES_DESIGN_FACTOR}"
    citation = Citation(
        section="Sec.5 (dynamic riser design criteria; clause and value assumed)",
        note=note,
        **_API_STD_2RD_CITATION_TEMPLATE,
    )
    validate_citation(citation, repo_root=repo_root)
    return CitedValue(value=value, citation=citation, units="dimensionless")


def get_flexjoint_angle_limit(
    kind: str = "max",
    *,
    override: Optional[float] = None,
    repo_root: Optional[Path] = None,
) -> CitedValue:
    """Drilling operating flex-joint angle limit (API RP 16Q), degrees.

    ``kind`` selects the ``"mean"`` (2.0 deg) or ``"max"`` (4.0 deg) operating
    limit of API RP 16Q (1993) §3.3.2, Table 3.1, drilling mode. ``override``
    wins when provided; it is in degrees, a real scalar in (0, 90] (#6723); no
    radians inference is made. Raises ``ValueError`` for an unknown ``kind``.
    """
    if kind not in ("mean", "max"):
        raise ValueError(f"kind must be 'mean' or 'max', got {kind!r}")
    standard = (
        RISER_FLEXJOINT_ANGLE_MEAN_DEG
        if kind == "mean"
        else RISER_FLEXJOINT_ANGLE_MAX_DEG
    )
    value = standard
    note = f"Drilling operating flex-joint {kind} angle limit"
    if override is not None:
        value = _v.in_range("angle override", override, 0.0, 90.0, low_inclusive=False)
        note = f"user override; standard value {standard}"
    citation = Citation(
        section="Sec.3.3.2, Table 3.1 (drilling flex/ball joint angle)",
        note=note,
        **_API_RP_16Q_CITATION_TEMPLATE,
    )
    validate_citation(citation, repo_root=repo_root)
    return CitedValue(value=value, citation=citation, units="degrees")


def _citation_page(citation: Citation, *, repo_root: Optional[Path]) -> Path:
    if repo_root is None:
        from digitalmodel.citations.resolver import resolve_wiki_path

        return resolve_wiki_path(citation.wiki_path)
    base = Path(repo_root)
    for candidate in (
        base / citation.wiki_path,
        base / ("know" + "ledge") / citation.wiki_path,
    ):
        if candidate.is_file():
            return candidate
    return base / citation.wiki_path


def _amjig_criteria_payload(citation: Citation, *, repo_root: Optional[Path]) -> dict:
    """The one criteria mapping on the page (#6723 S18).

    Fences that parse to anything but a mapping (empty, list, text) cannot hold
    the block and are skipped. A malformed fence, a repeated key, a block that
    is not a mapping and a block given twice are refused.
    """
    path = _citation_page(citation, repo_root=repo_root)
    text = path.read_text(encoding="utf-8")
    found: list = []
    for match in _YAML_FENCE_RE.finditer(text):
        try:
            parser = _UniqueKeySafeLoader(match.group(1))
            try:
                block = parser.get_single_data()
            finally:
                parser.dispose()
        except yaml.YAMLError as exc:
            raise CitationResolutionError(
                code_id=citation.code_id,
                wiki_path=citation.wiki_path,
                reason=f"criteria_yaml_malformed:{type(exc).__name__}",
            ) from exc
        if isinstance(block, dict) and _AMJIG_CRITERIA_BLOCK in block:
            found.append(block[_AMJIG_CRITERIA_BLOCK])
    if not found:
        reason = f"criteria_block_missing:{_AMJIG_CRITERIA_BLOCK}"
    elif len(found) > 1:
        reason = f"criteria_block_duplicate:{_AMJIG_CRITERIA_BLOCK}"
    elif not isinstance(found[0], dict):
        reason = f"criteria_block_invalid:{_AMJIG_CRITERIA_BLOCK}"
    else:
        return found[0]
    raise CitationResolutionError(
        code_id=citation.code_id, wiki_path=citation.wiki_path, reason=reason
    )


def get_amjig_envelope_criteria(
    mode: str,
    *,
    repo_root: Optional[Path] = None,
) -> AmjigEnvelopeCriteria:
    """AMJIG envelope criteria for one operating mode, resolved wiki-side.

    The numeric ceilings are licensed AMJIG content, so this getter validates
    the private page and reads the machine-readable block at calc time. No
    AMJIG ceiling value is stored in this public repo.

    Each mode row states its ``category`` as non-blank text, a
    ``von_mises_design_factor`` in (0, 1] and flex-joint mean and max angles in
    (0, 90] degrees, each a real finite YAML number written as a plain
    decimal (#6723 S19, S20). Text, booleans, dates, null, NaN, infinities and
    the YAML 1.1 forms ``1:30``, ``010``, ``0x1``, ``0b1`` and ``4_5`` are
    refused with ``value_invalid``.
    """
    mode_key = getattr(mode, "value", str(mode))
    citation = Citation(
        section="drilling-riser envelope criteria by operating category",
        note=f"AMJIG criteria-set values for mode {mode_key}",
        **_AMJIG_CITATION_TEMPLATE,
    )
    validate_citation(citation, repo_root=repo_root)
    payload = _amjig_criteria_payload(citation, repo_root=repo_root)
    by_mode = payload.get("criteria_by_mode")
    if not isinstance(by_mode, dict) or mode_key not in by_mode:
        raise CitationResolutionError(
            code_id=citation.code_id,
            wiki_path=citation.wiki_path,
            reason=f"mode_missing:{mode_key}",
        )
    row = by_mode[mode_key]
    if not isinstance(row, dict):
        raise CitationResolutionError(
            code_id=citation.code_id,
            wiki_path=citation.wiki_path,
            reason=f"mode_payload_invalid:{mode_key}",
        )

    def cited(field: str, units: str) -> CitedValue:
        if field not in row:
            raise CitationResolutionError(
                code_id=citation.code_id,
                wiki_path=citation.wiki_path,
                reason=f"field_missing:{mode_key}:{field}",
            )
        low, high = _AMJIG_FIELD_RANGES[field]
        try:
            value = _v.in_range(field, row[field], low, high, low_inclusive=False)
        except (TypeError, ValueError) as exc:
            raise CitationResolutionError(
                code_id=citation.code_id,
                wiki_path=citation.wiki_path,
                reason=f"value_invalid:{mode_key}:{field}",
            ) from exc
        return CitedValue(value=value, citation=citation, units=units)

    von_mises = cited("von_mises_design_factor", "dimensionless")
    angle_mean = cited("flexjoint_angle_mean_deg", "degrees")
    angle_max = cited("flexjoint_angle_max_deg", "degrees")
    # #6723 S20: the category is stated text; it never falls back to the mode key.
    category = row.get("category")
    if not isinstance(category, str) or not category.strip():
        raise CitationResolutionError(
            code_id=citation.code_id,
            wiki_path=citation.wiki_path,
            reason=f"category_invalid:{mode_key}",
        )
    return AmjigEnvelopeCriteria(
        criteria_set="16q-amjig",
        category=category,
        von_mises_design_factor=von_mises,
        flexjoint_angle_mean_deg=angle_mean,
        flexjoint_angle_max_deg=angle_max,
    )


_CITATION_WARNED = False


def riser_citations(repo_root: Optional[Path] = None) -> dict:
    """Return ``{"dff", "scf", "f_wt", "f_bt", "von_mises_df"}`` CitedValues for
    the riser design factors.

    An explicit root or configured wiki is validated fail-closed: invalid
    configuration and missing or mismatched pages raise. Only exhausted wiki
    discovery (``resolver_unconfigured:``) permits standalone mode, which emits
    a one-shot ``RuntimeWarning`` and returns ``{}``. The parameterized
    flex-joint angle operating limit is resolved via
    ``get_flexjoint_angle_limit``, not bundled here.
    """
    global _CITATION_WARNED
    try:
        return {
            "dff": get_riser_dff(repo_root=repo_root),
            "scf": get_riser_scf(repo_root=repo_root),
            "f_wt": get_tension_weight_factor(repo_root=repo_root),
            "f_bt": get_buoyancy_tension_factor(repo_root=repo_root),
            "von_mises_df": get_von_mises_design_factor(repo_root=repo_root),
        }
    except CitationResolutionError as exc:
        # Only exhausted discovery permits standalone operation. Configured
        # roots and page validation failures retain the fail-closed contract.
        if (
            repo_root is not None
            or exc.code_id != "<resolver>"
            or not exc.reason.startswith(resolver.RESOLVER_UNCONFIGURED_PREFIX)
        ):
            raise
        if not _CITATION_WARNED:
            warnings.warn(
                "Riser design-factor citations unavailable (standalone mode): "
                f"{exc}. Configure LLM_WIKI_PATH to enable calc citations.",
                RuntimeWarning,
                stacklevel=2,
            )
            _CITATION_WARNED = True
        return {}
