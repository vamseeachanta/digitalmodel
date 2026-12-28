# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""Cathodic-protection consumers of the standard report engine (#2212 part 2).

ABOUTME: Two ``@report_adapter`` registrations turn engine-adapter results
(``cathodic_protection.anode_design``) or a ``CPAssessmentReport``
(``cathodic_protection.assessment``) into a :class:`ReportSpec`; the engine
renders HTML/PDF. No HTML is written here.

``anode_design`` reads the routed cfg produced by
:func:`~digitalmodel.cathodic_protection.engine_adapter.run_cathodic_protection`
(``cfg["inputs"]`` for the input echo, ``cfg["results"]`` for the numbers,
``cfg["report"]["document"]`` for document control) and lays out, per route:

* DNV-RP-B401 offshore: Design basis, Current demand (table + ``I(t)`` line
  figure), Anode requirements (table + count bar figure), Adequacy (status +
  fresh/depleted ``R``/``I`` table), References.
* DNV-RP-F103 bracelet: Design basis, Coating breakdown and current demand,
  Anode requirements (count/spacing/protected length + bar figure), Adequacy
  (route status + spacing <= 2 x protected length status), References.
* ABS ships / offshore: the tables the legacy route exposes, plus the status.

Every Adequacy section opens with the route's use status
(``results["status"]["use_status"]``, owner decision 2026-09-27, epic #2206)
and the route's StatusBlock detail repeats it, so each HTML/PDF deliverable
states whether it may go to a client and on what condition.

``assessment`` takes a :class:`CPAssessmentReport` (plus optional CIS survey
points/analysis and a :class:`DepletionProfile`) and lays out compliance,
potential-vs-distance, remaining-mass-vs-years and recommendations.

Determinism: nothing here reads the clock; the provenance digests are sha256
of the input file (when routed from a file) and of the results mapping.
"""

from __future__ import annotations

import hashlib
import json
import math
import re
from dataclasses import asdict
from pathlib import Path
from typing import Any, Literal, Mapping, Sequence, cast

import yaml  # type: ignore[import-untyped]

from digitalmodel.cathodic_protection import _kernels as kernel
from digitalmodel.cathodic_protection._edition import ASSUMED_LOCATOR, normalize_edition
from digitalmodel.cathodic_protection.anode_depletion import DepletionProfile
from digitalmodel.cathodic_protection.b401_tables import (
    B401_WIKI_PATH,
    B401_WIKI_PATH_2017,
    B401_WIKI_PATH_2021,
    edition_source,
    table_label,
)
from digitalmodel.cathodic_protection.cp_reporting import (
    ComplianceStatus,
    CPAssessmentReport,
)
from digitalmodel.cathodic_protection.cp_survey import CISAnalysisResult, CISSurveyPoint
from digitalmodel.cathodic_protection.engine_adapter import (
    KEY_ABS_OFFSHORE,
    KEY_ABS_SHIPS,
    KEY_ABS_SHIPS_LEGACY,
    KEY_B401,
    KEY_F103,
    KEY_F103_2010,
    KEY_F103_ANODE_BANK,
    STATUS_PASS,
    USE_STATUS_CLIENT_EOR,
    USE_STATUS_CITED_PENDING_REVIEW,
    USE_STATUS_ENGINEERING_VALIDATION,
    USE_STATUS_EXPERIMENTAL,
    USE_STATUS_LEGACY_UNCITED,
)
from digitalmodel.cathodic_protection.f103_tables import (
    BANK_METALLIC_DROP_REFERENCE,
    F103_WIKI_PATH,
    F103_WIKI_PATH_2019,
    edition_source as f103_edition_source,
    ISOLATED_BANK_LENGTH_REFERENCE,
    METALLIC_DROP_LENGTH_REFERENCE,
)
from digitalmodel.cathodic_protection.report_elevation import (
    design_blocks,
    geometry_caveats,
    monitoring_conclusion,
    percentage_text,
)
from digitalmodel.cathodic_protection.report_recommendations import (
    _count as _anode_count,
    arrangement_options,
    conclusions_block,
    failed_keys,
    recommendation_block,
    recommendation_caveats,
)
from digitalmodel.cathodic_protection.report_verification import (
    aggregate_table, measured_options, published_basis_matches, published_recommendations, published_status, verification_summary,
)
from digitalmodel.citations.schema import Citation
from digitalmodel.common import validate
from digitalmodel.reporting._metadata import package_code_edition
from digitalmodel.reporting.adapters import report_adapter
from digitalmodel.reporting.figures import figure_from_columns
from digitalmodel.reporting.provenance import Provenance
from digitalmodel.reporting.spec import (
    Block,
    DocumentMeta,
    FigureBlock,
    ReportSpec,
    Section,
    StandardLabel,
    StatusBlock,
    TableBlock,
    TextBlock,
)

#: Used when the input carries no ``report.document``; passes ``DOC_NUMBER_RE``.
#: The revision is ``"00"`` (the pattern needs two digits) and the input echo
#: says the number is a placeholder.
PLACEHOLDER_DOCUMENT_NUMBER = "X0000-CP-000-00"
PLACEHOLDER_REVISION = "00"

#: Figure ids (unique per report; asserted by the tests).
FIG_DEMAND_VS_TIME = "fig-cp-demand-vs-time"
FIG_ANODE_COUNTS = "fig-cp-anode-counts"
FIG_POTENTIAL_VS_DISTANCE = "fig-cp-potential-vs-distance"
FIG_BANK_POTENTIAL_ENVELOPE = "fig-cp-bank-potential-envelope"
FIG_REMAINING_MASS = "fig-cp-remaining-mass"

#: Number of time samples for the ``I(t)`` curve (0 .. design life inclusive).
DEMAND_CURVE_SAMPLES = 11

_WIKI_BY_CODE: dict[str, str] = {
    "abs-gn-ships": (
        "wikis/engineering-standards/wiki/standards/"
        "abs-gn-ships-cathodic-protection-2017.md"
    ),
    "dnv-rp-b401": B401_WIKI_PATH,
    "dnv-rp-f103": F103_WIKI_PATH,
}
_WIKI_BY_REVISION: dict[tuple[str, str], str] = {
    ("dnv-rp-b401", "2017-06"): B401_WIKI_PATH_2017,
    ("dnv-rp-b401", "2021-05"): B401_WIKI_PATH_2021,
    ("dnv-rp-f103", "2019-09"): F103_WIKI_PATH_2019,
}
_PUBLISHER_BY_CODE: dict[str, str] = {
    "abs-gn-ships": "ABS",
    "dnv-rp-b401": "DNV",
    "dnv-rp-f103": "DNV",
}
_STANDARD_RE = re.compile(r"^(?P<code>.+?)\s*\((?P<edition>[^()]+)\)\s*$")

#: Report-facing labels for the legacy ABS routes (no cited tables).
_ABS_STANDARDS: dict[str, tuple[str, str]] = {
    KEY_ABS_SHIPS: ("ABS GN Cathodic Protection of Ships", "December 2017"),
    KEY_ABS_SHIPS_LEGACY: ("ABS GN Cathodic Protection of Ships", "December 2017"),
    KEY_ABS_OFFSHORE: (
        "ABS GN Cathodic Protection of Offshore Structures",
        "December 2018",
    ),
}
_ABS_PROVENANCE = "legacy solver; table values not cited"

Row = list[Any]


# ---------------------------------------------------------------------------
# Shared helpers
# ---------------------------------------------------------------------------


def _mapping(node: Any) -> Mapping[str, Any]:
    return node if isinstance(node, Mapping) else {}


def _sha256(payload: bytes) -> str:
    return "sha256:" + hashlib.sha256(payload).hexdigest()


def _results_digest(results: Mapping[str, Any]) -> str:
    return _sha256(json.dumps(results, sort_keys=True, default=str).encode("utf-8"))


def _same_value(expected: Any, used: Any, where: str, *, subset: bool) -> None:
    """Raise unless ``used`` holds ``expected`` (type-strict; NaN equals NaN).

    With ``subset`` a mapping in ``used`` may carry extra keys (module defaults
    the engine merged in); lists and mappings inside lists must match exactly.
    """
    if isinstance(expected, Mapping):
        if not isinstance(used, Mapping):
            raise ValueError(f"{where} is a mapping in the input file but not in cfg['inputs']")
        extra = set(used) - set(expected)
        if extra and not subset:
            raise ValueError(f"{where} has keys absent from the input file: {sorted(map(str, extra))}")
        for key, value in expected.items():
            if key not in used:
                raise ValueError(f"{where}.{key} is in the input file but not in cfg['inputs']")
            _same_value(value, used[key], f"{where}.{key}", subset=subset)
        return
    if isinstance(expected, list):
        if not isinstance(used, list) or len(used) != len(expected):
            raise ValueError(f"{where} differs between the input file and cfg['inputs']")
        for index, (item, other) in enumerate(zip(expected, used)):
            _same_value(item, other, f"{where}[{index}]", subset=False)
        return
    both_nan = (type(expected) is float and type(used) is float
                and math.isnan(expected) and math.isnan(used))
    if not both_nan and (type(expected) is not type(used) or expected != used):
        raise ValueError(f"{where} differs between the input file and cfg['inputs']")


def _require_inputs_in_file(data: bytes, inputs: Any, identifier: str) -> None:
    """Refuse a file digest whose bytes do not hold the ``inputs`` reported (#2120).

    The bytes are the ones hashed, so the parsed values and the digest describe
    one read. Every value the file sets under ``inputs`` must equal the value in
    ``cfg['inputs']``; keys only in ``cfg['inputs']`` (merged defaults) are allowed.
    """
    from assetutilities.common.yml_utilities import WorkingWithYAML

    try:
        parsed = WorkingWithYAML().process_placeholders(yaml.safe_load(data))
    except (yaml.YAMLError, UnicodeDecodeError) as exc:
        raise ValueError(f"routed input file {identifier} cannot be parsed: {exc}") from exc
    expected = parsed.get("inputs") if isinstance(parsed, Mapping) else None
    if not isinstance(expected, Mapping):
        raise ValueError(f"routed input file {identifier} has no inputs mapping")
    _same_value(expected, inputs, "inputs", subset=True)


def _provenance(
    cfg: Mapping[str, Any],
    results: Mapping[str, Any],
    what: str,
    *,
    bind_inputs: bool,
) -> Provenance:
    """Input YAML (relative to the config dir, sha256) plus the results digest.

    The input file is read once. With ``bind_inputs`` (the reports that show
    ``cfg['inputs']``) its digest is recorded only when those bytes hold the
    reported ``cfg['inputs']`` (see :func:`_require_inputs_in_file`). Reports
    that never show ``cfg['inputs']`` (the assessment report) pass ``False``:
    the file is then recorded as read, with no input binding (#7380 follow-up).

    Accepted domain: ``cfg`` and ``results`` are mappings; ``what`` is a
    string; ``bind_inputs`` is exactly ``True`` or ``False`` (no default, so a
    new adapter must choose; ``np.bool_``, 0/1 and None are refused).
    """
    if type(bind_inputs) is not bool:
        raise TypeError(f"bind_inputs must be True or False, got {bind_inputs!r}")
    prov = Provenance(
        code_edition=package_code_edition(),
        units_system="SI",
        validated_path="screening",
    )
    raw_path = cfg.get("_config_file_path")
    if raw_path:
        path = Path(str(raw_path))
        if path.is_file():
            base = Path(str(cfg.get("_config_dir_path") or path.parent))
            try:
                identifier = path.resolve().relative_to(base.resolve()).as_posix()
            except ValueError:
                identifier = path.name
            data = path.read_bytes()
            if bind_inputs:
                _require_inputs_in_file(data, cfg.get("inputs"), identifier)
            prov.add(
                "file",
                identifier,
                digest=_sha256(data),
                description=(
                    "routed input YAML (cathodic_protection)" if bind_inputs
                    else "routed input YAML (cathodic_protection); not bound to "
                    "the reported block"
                ),
            )
    prov.add(
        "results",
        f"cfg[{what}]",
        digest=_results_digest(results),
        description="engine-adapter results mapping this report is a view over",
    )
    return prov


def _document(
    cfg: Mapping[str, Any], default_title: str
) -> tuple[DocumentMeta, str | None]:
    """``report.document`` from the input, else a placeholder (and a note)."""
    supplied = _mapping(_mapping(cfg.get("report")).get("document"))
    if supplied:
        return DocumentMeta.model_validate(dict(supplied)), None
    note = (
        f"placeholder {PLACEHOLDER_DOCUMENT_NUMBER} rev {PLACEHOLDER_REVISION}: "
        "no report.document in the input"
    )
    return (
        DocumentMeta(
            number=PLACEHOLDER_DOCUMENT_NUMBER,
            revision=PLACEHOLDER_REVISION,
            title=default_title,
            project="unassigned",
            client="unassigned",
        ),
        note,
    )


def _parse_label(label: str) -> tuple[str, str, str] | None:
    """``"code_id revision section"`` (``b401_tables.citation_label``) split."""
    parts = label.split(" ", 2)
    if len(parts) != 3 or not all(p.strip() for p in parts):
        return None
    return parts[0].strip().lower(), parts[1].strip(), parts[2].strip()


def _citations_from_labels(labels: Sequence[Any], note: str) -> list[Citation]:
    """Citation records for the labels whose code has a known wiki page."""
    records: list[Citation] = []
    seen: set[str] = set()
    for raw in labels:
        if isinstance(raw, Citation):
            candidate = raw
        else:
            parsed = _parse_label(str(raw))
            if parsed is None or parsed[0] not in _WIKI_BY_CODE:
                continue
            code, revision, section = parsed
            if code == "dnv-rp-b401" and revision == "2021":
                revision = edition_source(revision).revision
            candidate = Citation(
                code_id=code,
                publisher=_PUBLISHER_BY_CODE[code],
                revision=revision,
                section=section,
                wiki_path=_WIKI_BY_REVISION.get((code, revision), _WIKI_BY_CODE[code]),
                note=note,
            )
        key = f"{candidate.code_id} {candidate.revision} {candidate.section}"
        if key not in seen:
            seen.add(key)
            records.append(candidate)
    return records


def _standards(results: Mapping[str, Any], calc_type: str) -> list[StandardLabel]:
    """Route standard/edition/provenance, plus any other code cited."""
    labels: list[StandardLabel] = []
    standard = str(results.get("standard") or "").strip()
    if standard:
        match = _STANDARD_RE.match(standard)
        code = match.group("code") if match else standard
        edition = (
            match.group("edition") if match else str(results.get("edition") or "n/a")
        )
        labels.append(
            StandardLabel(
                code_id=code,
                edition=str(edition),
                provenance=str(results.get("provenance") or "not stated"),
            )
        )
    elif calc_type in _ABS_STANDARDS:
        code, edition = _ABS_STANDARDS[calc_type]
        labels.append(
            StandardLabel(code_id=code, edition=edition, provenance=_ABS_PROVENANCE)
        )
    # "DNVGL-RP-F103" (2019) and "DNVGL-RP-B401" (2017) are cited as
    # "dnv-rp-..."; fold the prefix so the route standard is not listed twice.
    main = {re.sub(r"^dnvgl-", "dnv-", lbl.code_id.lower()) for lbl in labels}
    extra: dict[str, str] = {}
    for raw in results.get("citations") or []:
        parsed = _parse_label(str(raw))
        if parsed and parsed[0] in _WIKI_BY_CODE and parsed[0] not in main:
            extra.setdefault(parsed[0], parsed[1])
    for code, revision in sorted(extra.items()):
        labels.append(
            StandardLabel(
                code_id=code.upper(),
                edition=revision,
                provenance=f"tables cited through the {calc_type} route",
            )
        )
    return labels


def _kv_table(title: str, rows: Sequence[Row], source: str | None = None) -> TableBlock:
    return TableBlock(
        title=title,
        columns=["Item", "Value", "Unit"],
        rows=[list(r) for r in rows],
        source=source,
    )


#: Report wording per ``results["status"]["use_status"]`` token.
_USE_STATUS_TEXT: dict[str, str] = {
    USE_STATUS_CLIENT_EOR: (
        "Use status: approved for client use subject to an engineer-of-record "
        "check of this deliverable."
    ),
    USE_STATUS_CITED_PENDING_REVIEW: (
        "Use status: cited-pending-review; standards tables are cited, but the coating "
        "deterioration interpretation and ABS-specific wiki target require engineering review."
    ),
    USE_STATUS_EXPERIMENTAL: (
        "Use status: experimental-known-understatement; not for design use. "
        "Understates mean demand by about a third and final demand by about half "
        "per the 2026-09-27 benchmark (#2259, #1852)."
    ),
    USE_STATUS_LEGACY_UNCITED: (
        "Use status: legacy solver with uncited tables; not for client use "
        "without an independent check."
    ),
    USE_STATUS_ENGINEERING_VALIDATION: (
        "Use status: engineering validation required; not for client use pending "
        "an independent engineering validation."
    ),
}
_USE_STATUS_MISSING = (
    "Use status: not recorded; not for client use without an independent check."
)


def _use_status_text(status: Mapping[str, Any]) -> str:
    token = str(status.get("use_status") or "")
    return _USE_STATUS_TEXT.get(token, _USE_STATUS_MISSING)


def _use_status_block(status: Mapping[str, Any]) -> TextBlock:
    return TextBlock(markdown=_use_status_text(status))


def _status_block(status: Mapping[str, Any], label: str) -> StatusBlock:
    result: Literal["PASS", "FAIL"] = (
        "PASS" if str(status.get("result", "")).upper() == STATUS_PASS else "FAIL"
    )
    governing = str(status.get("governing_case") or "").strip() or None
    if result == "FAIL" and not governing:
        governing = "not stated"
    reason = str(status.get("reason") or "").strip()
    return StatusBlock(
        label=label,
        status=result,
        governing_case=governing,
        detail="; ".join(part for part in (reason, _use_status_text(status)) if part),
    )


def _checks_table(status: Mapping[str, Any]) -> TableBlock:
    rows: list[Row] = []
    for name, ok in sorted(_mapping(status.get("checks")).items()):
        if ok is not None and not isinstance(ok, bool):
            raise ValueError(f"{name} check must be boolean")
        verdict = "not run" if ok is None else ("PASS" if ok is True else "FAIL")
        rows.append([name.replace("_", " "), verdict])
    if not rows:
        rows.append(["(no checks recorded)", "not evaluated"])
    return TableBlock(title="Adequacy checks", columns=["Check", "Result"], rows=rows)


def _counts_figure(
    names: Sequence[str], counts: Sequence[Any], title: str
) -> FigureBlock:
    return FigureBlock(
        title=title,
        caption="Required anode count per sizing case; the largest governs.",
        figure_id=FIG_ANODE_COUNTS,
        plotly=figure_from_columns(
            "bar",
            list(names),
            {"Anodes": [int(c) for c in counts]},
            title=title,
            x_label="sizing case",
            y_label="anodes",
        ),
    )


def _input_source_records(results: Mapping[str, Any]) -> list[Mapping[str, Any]]:
    """Published input sources recorded by the engine (densities, areas, allowances)."""
    sources = results.get("input_sources")
    return [
        record
        for record in (sources if isinstance(sources, list) else [])
        if isinstance(record, Mapping) and {"title", "locator", "url", "read_on"} <= set(record)
    ]


COATING_IN_PUBLISHED_DENSITY = "included in published density"
"""References value for the coating breakdown of a published-density zone: the
published effective density already includes coating, so no factor is applied."""


def _coating_citations(
    zone: Any, breakdown: Mapping[str, Any], published: set[Any]
) -> list[Any]:
    if zone in published:
        return [COATING_IN_PUBLISHED_DENSITY]
    return list(_mapping(breakdown.get(zone)).get("citations") or [])


def _published_density_zones(results: Mapping[str, Any]) -> set[Any]:
    """Zones whose design current density is a published input, not a table value."""
    return {
        record.get("zone")
        for record in _input_source_records(results)
        if "zone" in record and record.get("quantity") != "area"
    }


def _input_source_usage(results: Mapping[str, Any]) -> list[tuple[str, list[Any]]]:
    """One References row per published input source (#4349)."""
    usage: list[tuple[str, list[Any]]] = []
    for record in _input_source_records(results):
        source = f"{record['title']}, {record['locator']} ({record['url']}, read {record['read_on']})"
        if "current_A_each" in record:
            family = f" ({record['anode_family']})" if "anode_family" in record else ""
            item = f"Connected allowances{family}: {record['count']} x {record['current_A_each']} A"
        elif record.get("quantity") == "area":
            item = f"{record.get('zone', '-')}: published area"
        else:
            item = f"{record.get('zone', '-')}: published design current density"
        usage.append((item, [source]))
    return usage


def _references_section(
    results: Mapping[str, Any], usage: Sequence[tuple[str, Sequence[Any]]]
) -> Section:
    rows: list[Row] = []
    for item, labels in usage:
        text = ", ".join(sorted({str(x) for x in labels})) or "none"
        rows.append([item, text])
    blocks: list[Block] = []
    if results.get("citations"):
        blocks.append(
            TextBlock(
                markdown=(
                    "Every tabulated constant carries the standard, revision and "
                    "table it was read from; the *References cited* table at the "
                    "end of this report lists the resolved citation records."
                )
            )
        )
    else:
        blocks.append(
            TextBlock(
                markdown=(
                    "This route runs the legacy solver, which carries no cited "
                    "table records; the standard label above is the report-facing "
                    "identification only."
                )
            )
        )
    if rows:
        blocks.append(
            TableBlock(
                title="Where each cited table was used",
                columns=["Item", "Citations"],
                rows=rows,
            )
        )
    return Section(key="references", title="References", blocks=blocks)


# ---------------------------------------------------------------------------
# DNV-RP-B401 offshore structure
# ---------------------------------------------------------------------------


def _b401_sections(
    inputs: Mapping[str, Any], results: Mapping[str, Any]
) -> list[Section]:
    """Lay out B401 engine results for the specified edition.

    The single-family demand curve uses positive life and zone areas, a
    coating fraction in [0, 1] and nonnegative rates, densities and currents.
    Sizing counts are nonnegative integers.
    """
    if results.get("mode") == "b401_components":
        from digitalmodel.cathodic_protection.b401_component_report import (
            build_b401_component_sections,
        )

        return build_b401_component_sections(inputs, results)
    if results.get("riser_base_assessment"):
        from digitalmodel.cathodic_protection.b401_structures_phases_report import (
            build_b401_structures_phases_sections,
        )

        return cast(
            list[Section], build_b401_structures_phases_sections(inputs, results)
        )
    if results.get("anode_families"):
        from digitalmodel.cathodic_protection.b401_family_report import (
            build_b401_family_sections,
        )

        return cast(list[Section], build_b401_family_sections(inputs, results))
    areas = _mapping(results.get("surface_areas_m2"))
    breakdown = _mapping(results.get("coating_breakdown"))
    densities = _mapping(results.get("current_densities_A_m2"))
    demand = _mapping(results.get("current_demand_A"))
    req = _mapping(results.get("anode_requirements"))
    ver = _mapping(results.get("current_output_verification"))
    status = _mapping(results.get("status"))
    design_life = validate.positive("design_life_years", results.get("design_life_years"))
    edition = normalize_edition(str(results.get("edition")))
    # The 2021 mass and output locators follow b401_structures_phases_schema.RULES.
    # Omit the unchecked demand locator even though reference_data records one.
    chapter = 4 if edition == "2021" else 7
    assumption = f" {ASSUMED_LOCATOR}" if edition == "2021" else ""
    demand_clause = "" if edition == "2021" else " Sec. 7.4"
    coating_table = table_label(edition, 4)
    resistance_table = table_label(edition, 7)
    zones = [z for z in areas if z != "total_m2"]
    environment = _mapping(inputs.get("environment"))
    anode = _mapping(inputs.get("anode"))

    # Design basis --------------------------------------------------------
    design_rows: list[Row] = [
        ["Standard", results.get("standard", ""), "-"],
        ["Edition provenance", results.get("provenance", ""), "-"],
        ["Design life", design_life, "yr"],
        ["Seawater temperature", environment.get("seawater_temperature_C", 10.0), "degC"],
        [
            "Seawater resistivity",
            environment.get("seawater_resistivity_ohm_m", ""),
            "ohm.m",
        ],
        ["Total surface area", areas.get("total_m2", ""), "m2"],
        ["Anode material", req.get("anode_material", anode.get("material", "")), "-"],
        ["Anode type", req.get("anode_type", anode.get("type", "")), "-"],
        ["Anode net mass", req.get("individual_mass_kg", ""), "kg"],
        ["Anode length", anode.get("length_m", ""), "m"],
        [
            "Anode equivalent radius (fresh)",
            ver.get("equivalent_radius_initial_m", ""),
            "m",
        ],
        ["Utilisation factor", req.get("utilization_factor", ""), "-"],
        ["Utilisation factor source", req.get("utilization_factor_source", ""), "-"],
        [
            "Electrochemical capacity",
            req.get("electrochemical_capacity_Ah_kg", ""),
            "Ah/kg",
        ],
    ]
    has_area_basis = any("area_basis" in _mapping(demand.get(z)) for z in zones)
    zone_rows: list[Row] = []
    for z in zones:
        fc = _mapping(breakdown.get(z))
        dz = _mapping(densities.get(z))
        zone_rows.append(
            [
                z,
                dz.get("exposure_zone", dz.get("base_zone", "")),
                areas.get(z, ""),
                *(
                    [_mapping(demand.get(z)).get("area_basis", "steel_surface")]
                    if has_area_basis
                    else []
                ),
                fc.get("coating_category", ""),
                dz.get("depth_band", ""),
                dz.get("climate", ""),
                fc.get("a", ""),
                fc.get("b_per_yr", ""),
            ]
        )
    design_basis = Section(
        key="design-basis",
        title="Design basis",
        subtitle="Input echo: structure zones, environment and anode data",
        blocks=[
            _kv_table("Design data", design_rows, source="cfg[inputs], cfg[results]"),
            TableBlock(
                title=f"Zones and coating breakdown constants ({coating_table})",
                columns=["Zone", "Exposure", "Area"]
                + (["Area basis"] if has_area_basis else [])
                + ["Coating", "Depth band", "Climate", "a", "b"],
                units=["-", "-", "m2"]
                + (["-"] if has_area_basis else [])
                + ["category", "m", "-", "-", "1/yr"],
                rows=zone_rows,
                source="cfg[results][coating_breakdown], cfg[results][current_densities_A_m2]",
            ),
        ],
    )

    # Current demand ------------------------------------------------------
    demand_rows: list[Row] = []
    for z in zones:
        d = _mapping(demand.get(z))
        demand_rows.append(
            [
                z,
                d.get("area_m2", ""),
                *([d.get("area_basis", "steel_surface")] if has_area_basis else []),
                d.get("i_initial_A_m2", ""),
                d.get("i_mean_A_m2", ""),
                d.get("i_final_A_m2", ""),
                d.get("f_ci", ""),
                d.get("f_cm", ""),
                d.get("f_cf", ""),
                d.get("I_initial_A", ""),
                d.get("I_mean_A", ""),
                d.get("I_final_A", ""),
            ]
        )
    connected = validate.non_negative("connected_current_allowance_A", results.get("connected_current_allowance_A", 0))
    if connected:
        demand_rows.append(["Connected allowances", "", *([""] if has_area_basis else []),
                            *([""] * 6), connected, connected, connected])
    demand_rows.append(
        [
            "Total",
            areas.get("total_m2", ""),
            *([""] if has_area_basis else []),
            "",
            "",
            "",
            "",
            "",
            "",
            *(round(validate.non_negative(key, demand.get(key)), 4)
              for key in ("total_initial_A", "total_mean_A", "total_final_A")),
        ]
    )
    steps = max(DEMAND_CURVE_SAMPLES - 1, 1)
    t_years = [round(design_life * k / steps, 6) for k in range(steps + 1)]
    series: dict[str, list[float]] = {}
    for z in zones:
        fc = _mapping(breakdown.get(z))
        a = validate.in_range("a", fc.get("a", 1.0), 0, 1)
        b = validate.non_negative("b_per_yr", fc.get("b_per_yr", 0.0))
        area = validate.positive("area_m2", areas[z])
        i_mean = validate.non_negative("i_mean_A_m2", _mapping(densities.get(z)).get("i_mean_A_m2"))
        series[z] = [
            round(
                kernel.current_demand(
                    area, i_mean, kernel.coating_breakdown_linear(a, b, t)
                ),
                6,
            )
            for t in t_years
        ]
    if connected:
        series["Connected allowances"] = [connected] * len(t_years)
    current_demand = Section(
        key="current-demand",
        title="Current demand",
        subtitle=f"DNV-RP-B401{demand_clause}: I = A x i x f_c per zone and design phase",
        blocks=[
            TableBlock(
                title="Current density, coating breakdown and demand by zone",
                columns=[
                    "Zone",
                    "Area",
                    *(["Area basis"] if has_area_basis else []),
                    "i initial",
                    "i mean",
                    "i final",
                    "f_ci",
                    "f_cm",
                    "f_cf",
                    "I initial",
                    "I mean",
                    "I final",
                ],
                units=["-", "m2"]
                + (["-"] if has_area_basis else [])
                + ["A/m2", "A/m2", "A/m2", "-", "-", "-", "A", "A", "A"],
                rows=demand_rows,
                source="cfg[results][current_demand_A]",
            ),
            FigureBlock(
                title="Maintenance current demand over the design life",
                caption=(
                    f"I(t) = A x i_mean x min(1, a + b t) per zone with {coating_table} "
                    "breakdown constants; the initial and final design cases use the "
                    "phase densities tabulated above (i_initial with f_ci, i_final with f_cf)."
                ),
                figure_id=FIG_DEMAND_VS_TIME,
                plotly=figure_from_columns(
                    "line",
                    t_years,
                    series,
                    title="Current demand vs time",
                    x_label="years in service",
                    y_label="current demand (A)",
                ),
            ),
        ],
    )

    # Anode requirements --------------------------------------------------
    n_mass = _anode_count(ver.get("count_by_mass", req.get("anode_count", 0)))
    n_initial = _anode_count(ver.get("count_by_initial_current", 0))
    n_final = _anode_count(ver.get("count_by_final_current", 0))
    recommended = _anode_count(ver.get("recommended_anode_count", max(n_mass, n_initial, n_final)))
    req_rows: list[Row] = [
        [
            f"Total net anode mass required (Sec. {chapter}.7{assumption})",
            req.get("total_mass_kg", ""),
            "kg",
        ],
        ["Individual anode net mass", req.get("individual_mass_kg", ""), "kg"],
        ["Design life", req.get("design_life_hours", ""), "h"],
        ["Anodes by mass (N_mass)", n_mass, "-"],
        ["Anodes by initial current output (N_initial)", n_initial, "-"],
        ["Anodes by final current output (N_final)", n_final, "-"],
        ["Recommended anode count", recommended, "-"],
        ["Count verified", ver.get("anode_count", ""), "-"],
        ["Count source", ver.get("anode_count_source", ""), "-"],
    ]
    anode_requirements = Section(
        key="anode-requirements",
        title="Anode requirements",
        subtitle=f"N = max(N_mass, N_initial, N_final), DNV-RP-B401 Sec. {chapter}.7-{chapter}.8{assumption}",
        blocks=[
            _kv_table(
                "Anode mass and count",
                req_rows,
                source="cfg[results][anode_requirements], cfg[results][current_output_verification]",
            ),
            _counts_figure(
                ["By mass", "By initial current", "By final current", "Recommended"],
                [n_mass, n_initial, n_final, recommended],
                "Anode count by sizing case",
            ),
        ],
    )

    # Adequacy ------------------------------------------------------------
    n_verified = ver.get("anode_count", "")
    ri_rows: list[Row] = [
        [
            "Initial (fresh anode)",
            ver.get("equivalent_radius_initial_m", ""),
            ver.get("anode_resistance_initial_ohm", ""),
            ver.get("anode_current_output_initial_A", ""),
            ver.get("total_anode_current_output_initial_A", ""),
            ver.get("initial_current_demand_A", ""),
            ver.get("initial_meets_demand", ""),
        ],
        [
            "Final (depleted anode)",
            ver.get("equivalent_radius_final_m", ""),
            ver.get("anode_resistance_final_ohm", ""),
            ver.get("anode_current_output_final_A", ""),
            ver.get("total_anode_current_output_final_A", ""),
            ver.get("final_current_demand_A", ""),
            ver.get("final_meets_demand", ""),
        ],
    ]
    adequacy = Section(
        key="adequacy",
        title="Adequacy",
        subtitle=f"DNV-RP-B401 Sec. {chapter}.8{assumption} current-output verification ({resistance_table} resistance)",
        blocks=[
            _use_status_block(status),
            _status_block(status, "Anode design adequacy"),
            TableBlock(
                title=f"Anode resistance and current output, {n_verified} anodes, fresh vs depleted",
                columns=[
                    "Case",
                    "Equivalent radius",
                    "Resistance R_a",
                    "Output per anode",
                    "Total output",
                    "Demand",
                    "Meets demand",
                ],
                units=["-", "m", "ohm", "A", "A", "A", "-"],
                rows=ri_rows,
                source="cfg[results][current_output_verification]",
            ),
            _checks_table(status),
        ],
    )

    usage: list[tuple[str, Sequence[Any]]] = []
    published = _published_density_zones(results)
    for z in zones:
        if z not in published:  # a published density replaces the tabulated one
            usage.append(
                (
                    f"{z}: design current density",
                    _mapping(densities.get(z)).get("citations") or [],
                )
            )
        usage.append((f"{z}: coating breakdown", _coating_citations(z, breakdown, published)))
    usage.append(("Anode capacity and utilisation", req.get("citations") or []))
    usage.append(("Driving voltage", ver.get("citations") or []))
    usage.extend(_input_source_usage(results))
    return [
        design_basis,
        current_demand,
        anode_requirements,
        adequacy,
        _references_section(results, usage),
    ]


# ---------------------------------------------------------------------------
# DNV-RP-F103 submarine pipeline (bracelets)
# ---------------------------------------------------------------------------


def _f103_sections(
    inputs: Mapping[str, Any], results: Mapping[str, Any]
) -> list[Section]:
    """Lay out F103 results with Boolean spacing, nonnegative integer counts and finite nonnegative output."""
    geom = _mapping(results.get("pipeline_geometry_m"))
    fc = _mapping(results.get("coating_breakdown_factors"))
    dens = _mapping(results.get("current_densities_A_m2"))
    demand = _mapping(results.get("current_demand_A"))
    req = _mapping(results.get("anode_requirements"))
    tables = f103_edition_source(results.get("edition"))
    assumption = f". Table numbers {ASSUMED_LOCATOR}" if tables.revision == "2019-09" else ""
    spacing = _mapping(results.get("anode_spacing_m"))
    atten = _mapping(results.get("attenuation_analysis"))
    status = _mapping(results.get("status"))
    environment = _mapping(inputs.get("environment"))

    design_rows: list[Row] = [
        ["Standard", results.get("standard", ""), "-"],
        ["Edition provenance", results.get("provenance", ""), "-"],
        ["Design life", results.get("design_life_years", ""), "yr"],
        ["Outer diameter", geom.get("outer_diameter_m", ""), "m"],
        ["Wall thickness", geom.get("wall_thickness_m", ""), "m"],
        ["Length", geom.get("length_m", ""), "m"],
        ["Outer surface area", geom.get("outer_surface_area_m2", ""), "m2"],
        ["Linepipe coating", fc.get("linepipe_coating", ""), "-"],
        ["Field joint coating (system id)", fc.get("field_joint_coating", ""), "-"],
        ["Field joint infill", fc.get("field_joint_infill", ""), "-"],
        ["Field joint area", geom.get("field_joint_area_m2", ""), "m2"],
        ["Burial condition", dens.get("burial_condition", ""), "-"],
        [
            "Internal fluid temperature",
            dens.get("internal_fluid_temperature_C", ""),
            "degC",
        ],
        ["Temperature band", dens.get("temperature_band", ""), "degC"],
        ["Steel resistivity", geom.get("steel_resistivity_ohm_m", ""), "ohm.m"],
        [
            "Seawater resistivity",
            environment.get("seawater_resistivity_ohm_m", "default"),
            "ohm.m",
        ],
        ["Anode material", req.get("anode_material", ""), "-"],
        ["Bracelet net mass", req.get("individual_anode_mass_kg", ""), "kg"],
        ["Bracelet exposed area", req.get("bracelet_exposed_area_m2", ""), "m2"],
        ["Utilisation factor", req.get("utilization_factor", ""), "-"],
        ["Utilisation factor source", req.get("utilization_factor_source", ""), "-"],
        [
            "Metallic voltage drop allowance",
            atten.get("metallic_voltage_drop_V", ""),
            "V",
        ],
    ]
    design_basis = Section(
        key="design-basis",
        title="Design basis",
        subtitle="Input echo: pipeline geometry, coating, exposure and anode data",
        blocks=[
            _kv_table("Design data", design_rows, source="cfg[inputs], cfg[results]")
        ],
    )

    current_demand = Section(
        key="current-demand",
        title="Coating breakdown and current demand",
        subtitle=(f"DNV-RP-F103 {tables.current_density_table} density, "
                  f"{tables.linepipe_table} breakdown, {tables.field_joint_table} field joints{assumption}"),
        blocks=[
            TableBlock(
                title="Coating breakdown factors",
                columns=["Surface", "Coating", "f_cm", "f_cf"],
                units=["-", "-", "-", "-"],
                rows=[
                    [
                        "Linepipe",
                        fc.get("linepipe_coating", ""),
                        fc.get("mean_factor", ""),
                        fc.get("final_factor", ""),
                    ],
                    [
                        "Field joints",
                        fc.get("field_joint_coating", ""),
                        fc.get("mean_factor_field_joint", ""),
                        fc.get("final_factor_field_joint", ""),
                    ],
                ],
                source="cfg[results][coating_breakdown_factors]",
            ),
            _kv_table(
                "Current demand",
                [
                    [
                        "Mean design current density",
                        dens.get("mean_current_density_A_m2", ""),
                        "A/m2",
                    ],
                    ["Linepipe area", geom.get("linepipe_area_m2", ""), "m2"],
                    ["Field joint area", geom.get("field_joint_area_m2", ""), "m2"],
                    [
                        "Mean current demand",
                        demand.get("mean_current_demand_A", ""),
                        "A",
                    ],
                    [
                        "Final current demand",
                        demand.get("final_current_demand_A", ""),
                        "A",
                    ],
                    *(
                        [
                            ["Design margin", demand["design_margin"], "-"],
                            [
                                "Mean current for mass sizing (x margin)",
                                demand.get("design_current_demand_A", ""),
                                "A",
                            ],
                        ]
                        if demand.get("design_margin", 1.0) != 1.0
                        else []
                    ),
                ],
                source="cfg[results][current_demand_A]",
            ),
        ],
    )

    n_mass = _anode_count(req.get("anode_count_by_mass", 0))
    n_final = _anode_count(req.get("anode_count_by_final_current", 0))
    n_total = _anode_count(req.get("anode_count", max(n_mass, n_final)))
    anode_requirements = Section(
        key="anode-requirements",
        title="Anode requirements",
        subtitle="Bracelet count, spacing and protected length",
        blocks=[
            _kv_table(
                "Anode mass, count and spacing",
                [
                    [
                        "Total net anode mass required",
                        req.get("total_anode_mass_kg", ""),
                        "kg",
                    ],
                    ["Anode capacity", req.get("anode_capacity_Ah_kg", ""), "Ah/kg"],
                    ["Bracelets by mass (N_mass)", n_mass, "-"],
                    ["Bracelets by final current output (N_final)", n_final, "-"],
                    ["Bracelets installed (N)", n_total, "-"],
                    ["Anode spacing", spacing.get("spacing_m", ""), "m"],
                    [
                        "Protected length (attenuation)",
                        atten.get("protected_length_m", ""),
                        "m",
                    ],
                    [
                        "Protected length reference",
                        atten.get("protected_length_reference")
                        or METALLIC_DROP_LENGTH_REFERENCE.get(results.get("edition"), ""),
                        "-",
                    ],
                    [
                        "Maximum spacing (2 x protected length)",
                        spacing.get("max_spacing_m", ""),
                        "m",
                    ],
                ],
                source="cfg[results][anode_requirements], cfg[results][anode_spacing_m]",
            ),
            _counts_figure(
                ["By mass", "By final current", "Installed"],
                [n_mass, n_final, n_total],
                "Bracelet count by sizing case",
            ),
        ],
    )

    spacing_ok = spacing.get("spacing_ok")
    if not isinstance(spacing_ok, bool):
        raise ValueError("spacing_ok must be boolean")
    adequacy = Section(
        key="adequacy",
        title="Adequacy",
        subtitle="Route status, spacing check and current output",
        blocks=[
            _use_status_block(status),
            _status_block(status, "Bracelet CP design adequacy"),
            StatusBlock(
                label="Anode spacing <= 2 x protected length",
                status="PASS" if spacing_ok else "FAIL",
                governing_case=None if spacing_ok else "spacing",
                detail=(
                    f"spacing {spacing.get('spacing_m', '')} m vs "
                    f"{spacing.get('max_spacing_m', '')} m allowed"
                ),
            ),
            TableBlock(
                title="Anode resistance and current output (fresh bracelet)",
                columns=["Item", "Value", "Unit"],
                rows=[
                    ["Driving voltage", req.get("driving_voltage_V", ""), "V"],
                    [
                        "Anode resistance R_a",
                        req.get("anode_resistance_ohm", ""),
                        "ohm",
                    ],
                    ["Output per anode", req.get("anode_current_output_A", ""), "A"],
                    [
                        "Total output (N anodes)",
                        round(
                            validate.non_negative("anode_current_output_A", req.get("anode_current_output_A"))
                            * n_total,
                            4,
                        ),
                        "A",
                    ],
                    [
                        "Final current demand",
                        demand.get("final_current_demand_A", ""),
                        "A",
                    ],
                    [
                        "Current output adequate",
                        atten.get("current_output_ok", ""),
                        "-",
                    ],
                ],
                source="cfg[results][anode_requirements], cfg[results][attenuation_analysis]",
            ),
            _checks_table(status),
        ],
    )
    usage: list[tuple[str, Sequence[Any]]] = [
        ("Route citations", results.get("citations") or [])
    ]
    return [
        design_basis,
        current_demand,
        anode_requirements,
        adequacy,
        _references_section(results, usage),
    ]


# ---------------------------------------------------------------------------
# ABS legacy routes
# ---------------------------------------------------------------------------


def _phase_rows(block: Mapping[str, Any], phases: Sequence[str]) -> list[Row]:
    rows: list[Row] = []
    for name, values in block.items():
        if isinstance(values, Mapping):
            rows.append([name, *[values.get(p, "") for p in phases]])
    return rows


def _abs_ships_sections(
    inputs: Mapping[str, Any], results: Mapping[str, Any]
) -> list[Section]:
    demand = _mapping(results.get("current_demand_A"))
    dens = _mapping(results.get("current_densities_mA_m2"))
    fc = _mapping(results.get("coating_breakdown_factors"))
    req = _mapping(results.get("anode_requirements"))
    perf = _mapping(results.get("anode_performance"))
    layout = _mapping(results.get("layout"))
    status = _mapping(results.get("status"))
    phases = ("initial", "mean", "final")
    areas = _mapping(demand.get("areas_m2"))
    bare_basis = _mapping(demand.get("bare_current_basis"))
    design_rows: list[Row] = [
        ["Design life", results.get("design_life", ""), "yr"],
        ["Anode current capacity", results.get("anode_current_capacity", ""), "Ah/kg"],
        ["Coated area", areas.get("coated", ""), "m2"],
        ["Uncoated area", areas.get("uncoated", ""), "m2"],
        ["Total area", areas.get("total", ""), "m2"],
    ]
    anode_in = _mapping(inputs.get("anode"))
    for key in ("material", "anode_Utilisation_factor"):
        if key in anode_in:
            design_rows.append([f"Anode {key}", anode_in.get(key), "-"])
    sections = [
        Section(
            key="design-basis",
            title="Design basis",
            subtitle="Input echo: hull areas, environment and anode data",
            blocks=[
                _kv_table(
                    "Design data", design_rows, source="cfg[inputs], cfg[results]"
                ),
                TableBlock(
                    title="Coating breakdown factors",
                    columns=["Factor", "Value"],
                    rows=[[k, v] for k, v in sorted(fc.items())],
                    source="cfg[results][coating_breakdown_factors]",
                ),
            ],
        ),
        Section(
            key="current-demand",
            title="Current demand",
            blocks=[
                TableBlock(
                    title="Design current densities",
                    columns=["Surface / phase", "Density"],
                    units=["-", "mA/m2"],
                    rows=[[k, v] for k, v in sorted(dens.items())],
                    source="cfg[results][current_densities_mA_m2]",
                ),
                _kv_table(
                    "Project bare-current basis (Table 3 comparator only)",
                    [
                        [
                            "Dynamic bare density",
                            bare_basis.get("dynamic_mA_m2", ""),
                            "mA/m2",
                        ],
                        [
                            "Static bare density",
                            bare_basis.get("static_mA_m2", ""),
                            "mA/m2",
                        ],
                        [
                            "Dynamic time fraction",
                            bare_basis.get("dynamic_time_fraction", ""),
                            "-",
                        ],
                        ["Source", bare_basis.get("source", ""), "-"],
                    ],
                    source="cfg[results][current_demand_A][bare_current_basis]",
                ),
                TableBlock(
                    title="Current demand by surface and phase",
                    columns=["Surface", "Initial", "Mean", "Final"],
                    units=["-", "A", "A", "A"],
                    rows=_phase_rows(
                        {
                            k: v
                            for k, v in demand.items()
                            if k
                            not in {
                                "areas_m2",
                                "densities_mA_m2",
                                "bare_current_basis",
                            }
                        },
                        phases,
                    ),
                    source="cfg[results][current_demand_A]",
                ),
            ],
        ),
        Section(
            key="anode-requirements",
            title="Anode requirements",
            blocks=[
                _kv_table(
                    "Anode mass and count",
                    [
                        ["Mean current", req.get("mean_current_A", ""), "A"],
                        [
                            "Total net anode mass required",
                            req.get("total_mass_kg", ""),
                            "kg",
                        ],
                        [
                            "Selected anode count",
                            req.get("selected_anode_count", ""),
                            "-",
                        ],
                        [
                            "Recommended minimum count",
                            req.get("recommended_anode_count", ""),
                            "-",
                        ],
                        ["Mass-basis count", req.get("mass_count", ""), "-"],
                        [
                            "Initial-output count",
                            req.get("initial_output_count", ""),
                            "-",
                        ],
                        ["Mean-output count", req.get("mean_output_count", ""), "-"],
                        ["Final-output count", req.get("final_output_count", ""), "-"],
                    ],
                    source="cfg[results][anode_requirements]",
                ),
                _kv_table(
                    "Layout and spacing",
                    [
                        ["Layout status", layout.get("status", ""), "-"],
                        [
                            "Actual maximum spacing",
                            layout.get("actual_max_spacing_m", ""),
                            "m",
                        ],
                        ["Spacing limit", layout.get("spacing_limit_m", ""), "m"],
                        [
                            "Selected locations",
                            layout.get("selected_locations", ""),
                            "-",
                        ],
                        [
                            "Anodes per location",
                            layout.get("anodes_per_location", ""),
                            "-",
                        ],
                    ],
                    source="cfg[results][layout]",
                ),
            ],
        ),
    ]
    adequacy_blocks: list[Block] = [
        _use_status_block(status),
        _status_block(status, "Assessed hull CP design scope"),
    ]
    if perf:
        resist = _mapping(perf.get("resistance_ohm"))
        out = _mapping(perf.get("current_output_A"))
        checks = _mapping(perf.get("checks"))
        totals = _mapping(demand.get("totals"))
        adequacy_blocks.append(
            TableBlock(
                title="Anode resistance and current output, fresh vs depleted",
                columns=[
                    "Case",
                    "Resistance R_a",
                    "Output per anode",
                    "Total output",
                    "Demand",
                    "Meets demand",
                ],
                units=["-", "ohm", "A", "A", "A", "-"],
                rows=[
                    [
                        "Initial (fresh anode)",
                        resist.get("initial", ""),
                        out.get("initial_per_anode", ""),
                        out.get("initial_total", ""),
                        totals.get("initial", ""),
                        checks.get("initial_current_output", ""),
                    ],
                    [
                        "Final (depleted anode)",
                        resist.get("final", ""),
                        out.get("final_per_anode", ""),
                        out.get("final_total", ""),
                        totals.get("final", ""),
                        checks.get("final_current_output", ""),
                    ],
                ],
                source="cfg[results][anode_performance]",
            )
        )
        depleted = _mapping(perf.get("depleted_geometry"))
        if depleted:
            adequacy_blocks.append(
                _kv_table(
                    "Depleted long-flush geometry",
                    [[key, value, "-"] for key, value in sorted(depleted.items())],
                    source="cfg[results][anode_performance][depleted_geometry]",
                )
            )
    limitations = results.get("limitations") or []
    assumptions = results.get("model_assumptions") or []
    adequacy_blocks.append(
        TableBlock(
            title="Accepted model assumptions",
            columns=["Interpretation"],
            rows=[[item] for item in assumptions],
            source="cfg[results][model_assumptions]",
        )
    )
    adequacy_blocks.append(
        TableBlock(
            title="Design limitations",
            columns=["Item"],
            rows=[[item] for item in limitations],
            source="cfg[results][limitations], cfg[results][citation_resolution]",
        )
    )
    adequacy_blocks.append(_checks_table(status))
    sections.append(Section(key="adequacy", title="Adequacy", blocks=adequacy_blocks))
    sections.append(
        _references_section(
            results, [("ABS route citations", results.get("citations") or [])]
        )
    )
    return sections


def _abs_offshore_sections(
    inputs: Mapping[str, Any], results: Mapping[str, Any]
) -> list[Section]:
    fc = _mapping(results.get("coating_breakdown_factors"))
    dens = _mapping(results.get("current_densities_mA_m2"))
    demand = _mapping(results.get("current_demand_A"))
    req = _mapping(results.get("anode_requirements"))
    status = _mapping(results.get("status"))
    phases = ("initial", "mean", "final")
    design_rows: list[Row] = [
        ["Zone", results.get("zone", ""), "-"],
        ["Water depth", results.get("water_depth_m", ""), "m"],
        ["Depth zone", fc.get("depth_zone", ""), "-"],
        ["Climatic region", results.get("climatic_region", ""), "-"],
        ["Surface area", results.get("surface_area_m2", ""), "m2"],
        ["Design life", results.get("design_life_years", ""), "yr"],
        [
            "Anode current capacity",
            results.get("anode_current_capacity_Ah_kg", ""),
            "Ah/kg",
        ],
        ["Anode utilisation factor", results.get("anode_utilisation_factor", ""), "-"],
    ]
    sections = [
        Section(
            key="design-basis",
            title="Design basis",
            subtitle="Input echo: zone, environment and anode data",
            blocks=[
                _kv_table(
                    "Design data", design_rows, source="cfg[inputs], cfg[results]"
                ),
                _kv_table(
                    "Coating breakdown",
                    [
                        ["alpha (initial breakdown)", fc.get("alpha", ""), "-"],
                        ["beta (mean)", fc.get("beta_mean", ""), "1/yr"],
                        ["beta (final)", fc.get("beta_final", ""), "1/yr"],
                        ["f_c initial", fc.get("initial", ""), "-"],
                        ["f_c mean", fc.get("mean", ""), "-"],
                        ["f_c final", fc.get("final", ""), "-"],
                    ],
                    source="cfg[results][coating_breakdown_factors]",
                ),
            ],
        ),
        Section(
            key="current-demand",
            title="Current demand",
            blocks=[
                TableBlock(
                    title="Design current density and demand by phase",
                    columns=["Phase", "Current density", "Current demand"],
                    units=["-", "mA/m2", "A"],
                    rows=[[p, dens.get(p, ""), demand.get(p, "")] for p in phases],
                    source="cfg[results][current_densities_mA_m2], cfg[results][current_demand_A]",
                )
            ],
        ),
        Section(
            key="anode-requirements",
            title="Anode requirements",
            blocks=[
                _kv_table(
                    "Anode mass and count",
                    [
                        [
                            "Total net anode mass required",
                            req.get("total_mass_kg", results.get("anode_mass_kg", "")),
                            "kg",
                        ],
                        [
                            "Individual anode net mass",
                            req.get("individual_mass_kg", "not given"),
                            "kg",
                        ],
                        ["Anode count", req.get("anode_count", "not derived"), "-"],
                    ],
                    source="cfg[results][anode_requirements]",
                )
            ],
        ),
        Section(
            key="adequacy",
            title="Adequacy",
            blocks=[
                _use_status_block(status),
                _status_block(status, "Offshore structure CP design adequacy"),
                _checks_table(status),
            ],
        ),
        _references_section(results, []),
    ]
    return sections


# ---------------------------------------------------------------------------
# Registered adapters
# ---------------------------------------------------------------------------


def _bank_report_rows(
    results: Mapping[str, Any],
) -> tuple[list[Row], list[Row], list[Row], list[tuple[str, list[Any], list[Any]]]]:
    """Flatten terminal-bank results into report rows and figure columns."""
    demand_rows: list[Row] = []
    resistance_rows: list[Row] = []
    attenuation_rows: list[Row] = []
    envelopes: list[tuple[str, list[Any], list[Any]]] = []
    for value in results.get("banks", []):
        bank = _mapping(value)
        bank_id = str(bank.get("bank_id", ""))
        demand = _mapping(bank.get("current_demand_A"))
        for component in ("structure", "pipeline", "total"):
            phases = _mapping(demand.get(component))
            demand_rows.append(
                [
                    bank_id,
                    component,
                    phases.get("initial", ""),
                    phases.get("mean", ""),
                    phases.get("final", ""),
                ]
            )
        resistance = _mapping(bank.get("anode_resistance_ohm"))
        for phase in ("initial", "final"):
            resistance_rows.append(
                [
                    bank_id,
                    phase,
                    _mapping(resistance.get("individual")).get(phase, ""),
                    _mapping(resistance.get("parallel")).get(phase, ""),
                    _mapping(resistance.get("total")).get(phase, ""),
                ]
            )
        for side_value in bank.get("sides", []):
            side = _mapping(side_value)
            attenuation_rows.append(
                [
                    bank_id,
                    side.get("side_id", ""),
                    _mapping(side.get("geometry_m")).get("length", ""),
                    side.get("isolated_bank_protected_length_m", side.get("f103_eq20_protected_length_m", "")),
                    side.get("isolated_bank_protected_length_reference")
                    or ISOLATED_BANK_LENGTH_REFERENCE.get(results.get("edition"), ""),
                    side.get("extended_protected_length_m", ""),
                    side.get("far_potential_V", ""),
                    side.get("protection_margin_V", ""),
                    side.get("protection_ok", ""),
                ]
            )
            envelope = _mapping(side.get("potential_envelope"))
            distances = list(envelope.get("distance_m", []))
            potentials = list(envelope.get("potential_V", []))
            envelopes.append(
                (f"{bank_id}/{side.get('side_id', '')}", distances, potentials)
            )
    return demand_rows, resistance_rows, attenuation_rows, envelopes


def _bank_envelope_figure(
    label: str, x_values: list[Any], potentials: list[Any], index: int, reference: str
) -> FigureBlock:
    """Build one conservative figure so unequal side grids remain visible."""
    locator = f" (F103 {reference})" if reference else ""
    return FigureBlock(
        title="Conservative potential attenuation envelope",
        caption=(
            f"Conservative metallic voltage-drop envelope{locator}; this is not a "
            "distributed-current potential profile."
        ),
        figure_id=f"{FIG_BANK_POTENTIAL_ENVELOPE}-{index}",
        plotly=figure_from_columns(
            "line",
            x_values,
            {label: potentials},
            title="Potential envelope from terminal bank",
            x_label="distance from bank (m)",
            y_label="potential (V)",
        ),
    )


def _bank_requirement_rows(results: Mapping[str, Any]) -> list[Row]:
    """Expose the sizing comparators and bank-topology assumptions."""
    rows: list[Row] = []
    for value in results.get("banks", []):
        bank = _mapping(value)
        bank_id = str(bank.get("bank_id", ""))
        requirement = _mapping(bank.get("anode_requirements"))
        resistance = _mapping(bank.get("anode_resistance_ohm"))
        fields = (
            ("required_mass_kg", "Required mass", "kg"),
            ("installed_mass_kg", "Installed mass", "kg"),
            ("count_by_mass", "Count by mass", "-"),
            ("count_by_initial_output", "Count by initial output", "-"),
            ("count_by_final_output", "Count by final output", "-"),
            ("count_by_attenuation", "Count by attenuation", "-"),
            ("recommended_anode_count", "Recommended count", "-"),
            ("installed_anode_count", "Installed count", "-"),
            ("search_outcome", "Count-search outcome", "-"),
        )
        rows.extend(
            [
                [bank_id, label, requirement.get(key, ""), unit]
                for key, label, unit in fields
            ]
        )
        rows.extend(
            [
                [
                    bank_id,
                    "Interaction factor",
                    resistance.get("interaction_factor", ""),
                    "-",
                ],
                [bank_id, "Cable resistance", resistance.get("cable", ""), "ohm"],
                [bank_id, "Group formula", resistance.get("group_formula", ""), "-"],
            ]
        )
    return rows


def _f103_anode_bank_sections(
    inputs: Mapping[str, Any], results: Mapping[str, Any]
) -> list[Section]:
    """Standard layout for independently assessed terminal anode banks."""
    demand, resistance, attenuation, envelopes = _bank_report_rows(results)
    requirements = _bank_requirement_rows(results)
    drop_reference = BANK_METALLIC_DROP_REFERENCE.get(results.get("edition"), "")
    figures = [
        _bank_envelope_figure(label, distances, potentials, index, drop_reference)
        for index, (label, distances, potentials) in enumerate(envelopes, 1)
    ]
    status = _mapping(results.get("status"))
    return [
        Section(
            key="design-basis",
            title="Design basis",
            blocks=[
                _kv_table(
                    "Terminal-bank basis",
                    [
                        ["Standard", results.get("standard", ""), "-"],
                        ["Edition", results.get("edition", ""), "-"],
                        ["Design life", results.get("design_life_years", ""), "years"],
                    ],
                )
            ],
        ),
        Section(
            key="current-demand",
            title="Current demand",
            blocks=[
                TableBlock(
                    title="Pipeline and structure current demand",
                    columns=["Bank", "Component", "Initial", "Mean", "Final"],
                    units=["-", "-", "A", "A", "A"],
                    rows=demand,
                )
            ],
        ),
        Section(
            key="bank-resistance",
            title="Bank resistance",
            blocks=[
                TableBlock(
                    title="Individual and group resistance",
                    columns=["Bank", "Case", "Individual", "Parallel", "Total"],
                    units=["-", "-", "ohm", "ohm", "ohm"],
                    rows=resistance,
                ),
                TableBlock(
                    title="Bank sizing and topology",
                    columns=["Bank", "Item", "Value", "Unit"],
                    rows=requirements,
                ),
            ],
        ),
        Section(
            key="attenuation",
            title="Flowline attenuation",
            blocks=[
                TableBlock(
                    title="Protected length and far-end potential",
                    columns=[
                        "Bank",
                        "Side",
                        "Length",
                        "Isolated-bank protected length",
                        "F103 reference",
                        "Fixed-load extension length",
                        "Far potential",
                        "Margin",
                        "Pass",
                    ],
                    units=["-", "-", "m", "m", "-", "m", "V", "V", "-"],
                    rows=attenuation,
                ),
                *figures,
            ],
        ),
        Section(
            key="adequacy",
            title="Adequacy",
            blocks=[
                _use_status_block(status),
                _status_block(status, "Terminal-bank and far-end adequacy"),
                _checks_table(status),
            ],
        ),
        _references_section(results, []),
    ]


_SECTION_BUILDERS = {
    KEY_B401: _b401_sections,
    KEY_F103: _f103_sections,
    KEY_F103_2010: _f103_sections,
    KEY_F103_ANODE_BANK: _f103_anode_bank_sections,
    KEY_ABS_SHIPS: _abs_ships_sections,
    KEY_ABS_SHIPS_LEGACY: _abs_ships_sections,
    KEY_ABS_OFFSHORE: _abs_offshore_sections,
}


def _published_checkpoint_section(
    inputs: Mapping[str, Any], results: Mapping[str, Any]
) -> Section | None:
    """Compare published checkpoints using one declared calculation basis."""
    evidence = _mapping(_mapping(inputs.get("structure")).get("verification_evidence"))
    if not evidence:
        return None
    demand = _mapping(results.get("current_demand_A"))
    verification = _mapping(results.get("current_output_verification"))
    quantities = {
        "initial_demand": demand["total_initial_A"],
        "mean_demand": demand["total_mean_A"],
        "final_demand": demand["total_final_A"],
        "initial_output": verification["anode_current_output_initial_A"],
        "final_output": verification["anode_current_output_final_A"],
        "count": verification["recommended_anode_count"],
    }
    rows: list[Row] = []
    for target in evidence["targets"]:
        value = float(target["printed"])
        if value <= 0:
            raise ValueError("published comparison requires positive checkpoints")
        calculated = quantities[target["quantity"]]
        difference = 100 * (calculated - value) / value
        rows.append(["Independent-estimate count" if target["quantity"] == "count" else target["label"], target["printed"], calculated, percentage_text(difference, suffix=""),
                     target["unit"], target.get("locator", "not established")])
    basis = ("The resistance estimate is independent of the aggregate verdict"
             if published_basis_matches(inputs) else
             "The calculated outputs govern because the published output basis is not established for these inputs")
    summary = (
        f"Calculated initial, mean and final demands are {quantities['initial_demand']:.3f}, "
        f"{quantities['mean_demand']:.3f} and {quantities['final_demand']:.3f} A. "
        f"{basis}. The checked arrangement contains {verification['anode_count']} anodes. "
        "Aggregate mass and output checks do not establish protection at remote or shielded areas."
    )
    return Section(key="published-comparison", title="Published values and comparison", blocks=[
        TextBlock(markdown=summary),
        TextBlock(markdown=str(evidence["assumptions"])),
        TableBlock(title="Published checkpoints and calculated differences",
                   columns=["Checkpoint", "Published", "Calculated", "Difference", "Unit", "Locator"],
                   units=["-", "-", "-", "%", "-", "-"], rows=rows),
        *[TextBlock(markdown=str(finding)) for finding in evidence.get("findings", [])],
        TextBlock(markdown="The abstract potentials (-1.006 to -1.042 V) are not attached to a level or date and are not used [1], p. 241, Abstract."),
    ])


def _report_options(inputs: Mapping[str, Any], results: Mapping[str, Any],
                    *, published: bool = False) -> list[Block]:
    """Keep incomplete recommendation data from stopping the report."""
    try:
        return measured_options(inputs, results) if published else arrangement_options(inputs, results)
    except (KeyError, TypeError, ValueError, OverflowError):
        return [TextBlock(markdown="Options are not evaluated: complete demand, output, mass and arrangement data are required.")]


def _b401_report_additions(
    inputs: Mapping[str, Any], results: Mapping[str, Any], sections: list[Section]
) -> list[Section]:
    """Add display geometry and advice to the single-arrangement B401 layout."""
    if (
        _mapping(inputs.get("design_data")).get("structure_type") != "jacket"
        or
        results.get("mode") == "b401_components"
        or results.get("riser_base_assessment")
        or results.get("anode_families")
    ):
        return []
    by_key = {section.key: section for section in sections}
    comparison = _published_checkpoint_section(inputs, results)
    if comparison:
        sections.insert(sections.index(by_key["references"]), comparison)
    by_key["design-basis"].blocks.extend(design_blocks(inputs))
    adequacy = by_key["adequacy"]
    failures = failed_keys(results)
    evidence = _mapping(_mapping(inputs.get("structure")).get("verification_evidence"))
    modern = bool(evidence or _mapping(inputs.get("structure")).get("report_geometry"))
    published = published_basis_matches(inputs)
    if published:
        verdict = published_status(inputs, results)
        adequacy.blocks = [adequacy.blocks[0], verdict, aggregate_table(inputs, results)]
        options = _report_options(inputs, results, published=True)
        adequacy.blocks.extend(options)
        adequacy.blocks.append(TextBlock(markdown="### Conclusions and recommendations\n\n" + verdict.detail + "\n\n" + "\n\n".join(published_recommendations(inputs, results, options))))
    elif modern:
        options = _report_options(inputs, results)
        adequacy.blocks.extend(options)
        conclusion = "The rechecked alternatives pass the aggregate mass and current checks. " if options and any(isinstance(b, TableBlock) for b in options) else ""
        suffix = " Monitoring and intervention triggers are stated above; local retrofit quantity requires spatial demand and allocation evidence." if conclusion else ""
        adequacy.blocks.append(TextBlock(markdown="### Conclusions and recommendations\n\n" + conclusion + monitoring_conclusion(inputs) + suffix))
    else:
        if "overall_status" in failures:
            adequacy.blocks.insert(2, recommendation_block(results, "overall_status"))
        for key in failures:
            if key != "overall_status":
                adequacy.blocks.append(recommendation_block(results, key))
        adequacy.blocks.append(conclusions_block(results))
    caveats = geometry_caveats(inputs, results, percentage_precision=1)
    if not modern:
        caveats += recommendation_caveats(results)
    else:
        caveats.append("Equivalent-cylinder alternatives require fabrication, core, attachment, clearance and anode-interaction assessment. A recurring survey interval and numerical depletion trigger require measured remaining mass, elapsed service and future demand; only baseline and post-intervention surveys are specified here.")
    caveats.extend(evidence.get("limitations", []))
    if modern and not evidence:
        life = float(results["design_life_years"])
        temperature = float(_mapping(inputs.get("environment")).get("seawater_temperature_C", 10.0))
        density = float(inputs["anode"].get("density_kg_m3", kernel.ANODE_DENSITY_ALZNI))
        by_key["design-basis"].blocks.append(TextBlock(markdown=(
            f"Design life {life:g} years and seawater temperature {temperature:g} °C, "
            "nominal mass interpreted as net alloy, and equivalent-cylinder alternatives "
            f"with alloy density {density:g} kg/m³ are declared illustrative inputs (source: illustrative input). "
            "The original radius is the stated input; alternative radii follow net mass, length "
            "and alloy density. Capacity and utilisation are illustrative inputs; governing practice is listed in References [1].")))
    if modern:
        sections[sections.index(by_key["references"])] = _verification_references(inputs, results)
        sections.insert(0, Section(key="summary", title="Summary", blocks=[
            TextBlock(markdown=verification_summary(inputs, results, options_available=any(isinstance(b, TableBlock) for b in options), options=options))]))
        _verification_presentation(sections, published=published, cited=bool(evidence),
                                   provenance=_design_input_provenance(inputs, results))
    if modern:
        caveats = [_verification_wording(str(item), bool(evidence)) for item in caveats]
    return [Section(
        key="cp-limitations", title="Limitations and items not evaluated",
        label="Appendix A",
        blocks=[TextBlock(markdown="\n\n".join(f"- {item}" for item in caveats))],
    )]


# Design-data rows whose value the cited paper prints, keyed to the published basis.
_PUBLISHED_INPUT_ROWS = {
    "Seawater resistivity": ("environment", "seawater_resistivity_ohm_m"),
    "Anode net mass": ("anode", "individual_anode_mass_kg"),
    "Anode length": ("anode", "length_m"),
}
_PUBLISHED_INPUT_LOCATOR = "[1], p. 242, Section 2"


def _design_input_provenance(inputs: Mapping[str, Any], results: Mapping[str, Any]) -> dict[str, str]:
    """Give each Design-data row its source from that input alone.

    The source of an input does not depend on which output calculation governs. A row
    the cited paper prints keeps its locator while the stated value equals the
    published basis value exactly; a changed value is a declared input. Without a cited
    paper every stated input is illustrative. A radius the engine resolved from mass,
    length and density is calculated.

    Accepted inputs: with a cited paper, the stated resistivity, net mass and length
    are finite positive real scalars (NumPy integers and floats included). Booleans,
    NaN, None, infinities, complex, timedelta, datetime and text are refused by
    :func:`digitalmodel.common.validate.positive`.
    """
    evidence = _mapping(_mapping(inputs.get("structure")).get("verification_evidence"))
    basis = _mapping(evidence.get("output_basis"))
    label = "based on previous project experience" if evidence else "illustrative input"
    provenance = {"Total surface area": "calculated from declared inputs",
                  "Utilisation factor source": ""}
    for row, (group, key) in _PUBLISHED_INPUT_ROWS.items():
        if not evidence:
            provenance[row] = label
            continue
        stated = validate.positive(f"inputs.{group}.{key}", _mapping(inputs.get(group)).get(key))
        published = _mapping(basis.get(group)).get(key)
        same = published is not None and stated == validate.positive(
            f"verification_evidence.output_basis.{group}.{key}", published)
        provenance[row] = (_PUBLISHED_INPUT_LOCATOR if same else
                           f"declared input; differs from {_PUBLISHED_INPUT_LOCATOR}")
    radius = _mapping(results.get("current_output_verification")).get("radius_source")
    if radius == "mass" or (evidence and _mapping(inputs.get("anode")).get("radius_m") is None):
        provenance["Anode equivalent radius (fresh)"] = "calculated from declared inputs"
    provenance["*"] = label
    return provenance


def _verification_wording(text: str, cited: bool) -> str:
    """Translate implementation labels into engineering wording for verification.

    ``cited`` is True when the published paper is reference [1], so the standard is [2].
    """
    number = "2" if cited else "1"
    text = re.sub(r"\[published-jacket-paper(?:,\s*([^]]+))?\]", lambda m: "[1]" + (", " + m[1] if m[1] else ""), text)
    text = re.sub(r"\[b401-[^]]+\]", f"[{number}]", text)
    # The verification layout omits section numbers and their qualification together.
    text = re.sub(r"Sec\.\s*\d+(?:\.\d+)*(?:-\d+(?:\.\d+)*)?"
                  rf"(?: {re.escape(ASSUMED_LOCATOR)})?", "", text)
    replacements = {
        "stand_off": "stand-off", "buried_mudline": "buried at mudline",
        "Count verified": "Installed count",
        "current-output verification": "current-output check",
        "arrangement verification": "arrangement assessment",
        "Table 8-8 (long_slender_standoff)": "anode utilisation factor",
        "long_slender_standoff": "long slender stand-off",
        "published area category": "published zone area",
        "upper-bare-seawater": "Bare steel in seawater, 0–30 m",
        "lower-bare-seawater": "Bare steel in seawater, 30 m to mudline",
        "coated-seawater": "Coated steel in seawater",
        "buried-steel": "Buried steel",
        "published basis": "published effective density",
        "Input echo: structure zones, environment and anode data": "Engineering inputs",
        "Use status: approved for client use subject to an engineer-of-record check of this deliverable.": "Draft for review",
        "Elevation drawn from the design data of the case.": "Illustrative elevation.",
        "DNV-RP-B401 :": "DNV-RP-B401:",
        "citation not held": "source evidence is not established",
        "Unassigned member area": "Member area outside the stated zones",
        "exceeds the stated criterion": "is more positive than the stated criterion",
    }
    for old, new in replacements.items():
        text = text.replace(old, new)
    text = text.replace("in Bare steel in seawater", "in bare steel in seawater")
    text = re.sub(r"Table 8-\d+", "declared input basis", text)
    text = re.sub(r"\brouted\b", "calculated", text)
    text = re.sub(r"\broute(?:'s|s)?\b", "calculation", text)
    text = text.replace("regression case", "illustrative example")
    text = re.sub(r"dnv-rp-b401\s+\d{4}(?:-\d{2})?\s+.*?\((anode mass|output adequacy|retrofit evidence|retrofit documentation)\)", r"\1", text)
    text = re.sub(r"\s*\((?:B401)?\s*\)", "", text)
    return text.strip()


def _append_published_references(
    blocks: list[Block], rows: list[Row], results: Mapping[str, Any], first: int,
    records: Sequence[Mapping[str, Any]],
) -> None:
    """Number one reference per document (title and URL) and list every read date."""
    numbers: dict[tuple[str, str], int] = {}
    read_on: dict[tuple[str, str], set[str]] = {}
    items = {id(r): item for r, (item, _) in
             zip(_input_source_records(results), _input_source_usage(results))}
    for record in records:
        key = (record["title"], record["url"])
        numbers.setdefault(key, first + len(numbers))
        read_on.setdefault(key, set()).add(str(record["read_on"]))
        rows.append([items[id(record)], f"[{numbers[key]}], {record['locator']}"])
    for key, k in numbers.items():
        dates = ", ".join(sorted(read_on[key]))
        blocks.append(TextBlock(markdown=f"[{k}] {key[0]}. {key[1]}. Read {dates}."))


def _verification_references(inputs: Mapping[str, Any], results: Mapping[str, Any]) -> Section:
    """List each public reference once, with locators for each use."""
    evidence = _mapping(_mapping(inputs.get("structure")).get("verification_evidence"))
    number = 2 if evidence else 1
    standard = f"[{number}] {results['standard']}, Cathodic protection design. Design current density; coating breakdown; design electrochemical capacity; anode utilisation factor; anode mass; anode resistance; protective potential criterion; output adequacy; retrofit evidence."
    blocks: list[Block] = [TextBlock(markdown=standard)]
    rows = [["Capacity and utilisation", f"[{number}], design electrochemical capacity; anode utilisation factor"],
            ["Protection criterion", f"[{number}], protective potential criterion"],
            ["Independent resistance estimate", f"[{number}], anode resistance; output adequacy"]]
    if evidence:
        source = _mapping(evidence["source"])
        title = str(source["title"]).replace("Engineering Advances, 2023, pp.", "Engineering Advances 3(3) (2023), pp.")
        # Allowances read from the same paper cite their own locator (#4450 P2),
        # and [1] lists every date the paper was read (#4450 P3).
        connected = [r for r in _input_source_records(results) if "current_A_each" in r]
        allowances = [r for r in connected if r["url"] == source["url"]]
        # An allowance from another document gets its own reference (#4456 P2).
        rows_other: list[Row] = []
        _append_published_references(
            blocks, rows_other, results, number + 1,
            [r for r in connected if r["url"] != source["url"]])
        dates = ", ".join(sorted({str(source["read_on"]), *(str(r["read_on"]) for r in allowances)}))
        blocks.insert(0, TextBlock(markdown=f"[1] {title}. {source['url']}. Read {dates}."))
        rows.extend([["Zone areas", "[1], p. 242, Table 1"],
                     ["Effective phase densities", "[1], p. 242, Table 2"],
                     *[[f"Connected allowance: {r['count']:g} x {r['current_A_each']:g} A", f"[1], {r['locator']}"]
                       for r in allowances],
                     *rows_other,
                     ["Installed arrangement and printed outputs", "[1], p. 242, Section 2"],
                     ["Measured potentials", "[1], pp. 243–244, Section 3"],
                     ["Higher bare-seawater densities", "[1], p. 244, Table 3"],
                     ["Causes and proposed remedy", "[1], p. 244, Sections 4–5"]])
    else:
        # Published input sources (#4349): number them after the standard.
        published = _published_density_zones(results)
        zones = [z for z in _mapping(results.get("surface_areas_m2")) if z != "total_m2"]
        tabulated = [z for z in zones if z not in published]
        published_zones = [z for z in zones if z in published]
        if not tabulated and zones:
            rows.append(["Coating", COATING_IN_PUBLISHED_DENSITY])
        elif published_zones:
            # Mixed: the standard applies to the tabulated zones only (#4349).
            # Zone labels contain commas, so the lists are joined with "; " (#4456 P3).
            only = f"(tabulated zones: {'; '.join(tabulated)})"
            rows.append(["Zone densities", f"[{number}], design current density {only}"])
            rows.append(["Coating", f"[{number}], coating breakdown {only}; "
                         f"{COATING_IN_PUBLISHED_DENSITY} for {'; '.join(published_zones)}"])
        else:
            rows.append(["Zone densities", f"[{number}], design current density"])
            rows.append(["Coating", f"[{number}], coating breakdown"])
        _append_published_references(
            blocks, rows, results, number + 1, _input_source_records(results))
    blocks.append(TableBlock(title="Where each cited table was used", columns=["Item", "Reference and locator"], rows=rows))
    return Section(key="references", title="References", blocks=blocks)


def _verification_presentation(sections: list[Section], *, published: bool = False,
                               cited: bool | None = None,
                               provenance: Mapping[str, str] | None = None) -> None:
    """Apply engineering labels and declared precision only to verification reports.

    ``published`` says whether the published outputs govern and selects their labels.
    ``cited`` says whether the published paper is reference [1]; it alone sets the
    number given to the standard, as in :func:`_verification_references`, and the
    source captions of cited quantities. ``provenance`` gives each Design-data row its
    source (:func:`_design_input_provenance`).
    """
    cited = published if cited is None else cited
    for section in sections:
        section.subtitle = _verification_wording(section.subtitle, cited)
        if section.key == "adequacy":
            section.subtitle = "Current-output check"
        for block in section.blocks:
            if isinstance(block, FigureBlock):
                block.caption = _verification_wording(block.caption, cited)
                if not cited and block.figure_id == FIG_DEMAND_VS_TIME:
                    block.caption = block.caption.replace(
                        "with declared input basis breakdown constants",
                        "with the declared coating breakdown constants",
                    )
                if block.svg:
                    block.svg = re.sub(r">([^<>]+)<", lambda m: ">" + _verification_wording(m[1], cited) + "<", block.svg)
                if block.plotly:
                    for trace in block.plotly.get("data", []):
                        if "name" in trace:
                            trace["name"] = _verification_wording(str(trace["name"]), cited)
                if cited and block.figure_id == FIG_DEMAND_VS_TIME:
                    block.caption = "Published effective mean densities are held constant over the assumed design life and connected allowances are added. Initial and final effective densities determine the endpoint checks; no independent coating deterioration is inferred. [1], p. 242, Tables 1–2."
                if published and block.figure_id == FIG_ANODE_COUNTS:
                    block.title = "Independent estimate: anode counts"
                    block.caption = "Independent resistance estimate; these counts do not govern the installed-arrangement verdict."
            elif isinstance(block, TextBlock):
                block.markdown = _verification_wording(block.markdown, cited)
            elif isinstance(block, StatusBlock):
                block.detail = _verification_wording(block.detail, cited)
            elif isinstance(block, TableBlock):
                _verification_table(block, published, cited, provenance)


def _verification_table(block: TableBlock, published: bool, cited: bool | None = None,
                        provenance: Mapping[str, str] | None = None) -> None:
    """Keep published locators and remove framework cells without changing quantities.

    Sources and locators follow ``cited`` and ``provenance``; only the labels of the
    independent estimates follow ``published`` (whether the published outputs govern).
    """
    cited = published if cited is None else cited
    block.source = None
    if block.title == "Design data":
        block.rows = [r for r in block.rows if r[0] not in {"Edition provenance", "Standard"}]
        label = "based on previous project experience" if cited else "illustrative input"
        sources = dict(provenance or {})
        label = sources.pop("*", label)
        for row in block.rows:
            if row[0] == "Utilisation factor source":
                row[1] = label
            row.append(sources.get(row[0], label))
        block.columns.append("Source")
        if block.units:
            block.units.append("-")
    if cited:
        if block.title.startswith("Zones and coating breakdown"):
            block.title = "Published zone areas and effective-density treatment"
        if published:
            block.source = "Published quantities: [1], p. 242, Section 2; other inputs: based on previous project experience."
        if block.title.startswith("Published zone areas"):
            columns = [block.columns.index(c) for c in ("Zone", "Area")]
            block.columns = ["Zone", "Area"]
            block.units = ["-", "m2"]
            block.rows = [[r[i] for i in columns] for r in block.rows]
            block.source = "[1], p. 242, Table 1; phase densities are effective densities without a separate coating law."
        elif block.title.startswith("Current density"):
            block.source = "Effective densities: [1], p. 242, Table 2; unity coating multipliers: based on previous project experience; demand is calculated from declared inputs."
        elif block.title.startswith("Measured potentials"):
            block.source = "[1], pp. 243–244, Section 3; day 52 and day 518."
        elif published and block.title == "Anode mass and count":
            block.title = "Independent estimate: anode mass and count"
        elif published and block.title.startswith("Anode resistance"):
            block.title = "Independent estimate: anode resistance and output"
    if not cited and (block.title.startswith("Zones and coating") or block.title.startswith("Current density")):
        block.source = "illustrative input; demands are calculated from the declared inputs."
        block.title = re.sub(r"\s*\(Table 8-\d+\)", "", block.title)
    for row in block.rows:
        for i, value in enumerate(row):
            if isinstance(value, str):
                row[i] = _verification_wording(value, published if cited is None else cited)
            elif isinstance(value, float) and value != 0 and (abs(value) < .001 or abs(value) >= 1e6):
                row[i] = f"{value:.10f}".rstrip("0").rstrip(".")
        mass_columns = [i for i, unit in enumerate(block.units or []) if unit == "kg"]
        if len(row) >= 3 and row[2] == "kg":
            mass_columns.append(1)
        if row and "(kg)" in str(row[0]):
            mass_columns.extend(range(1, len(row)))
        for i in mass_columns:
            try:
                row[i] = f"{float(row[i]):.12g}"
            except (ValueError, TypeError):
                continue


@report_adapter("cathodic_protection.anode_design")
def anode_design_report(cfg: Mapping[str, Any]) -> ReportSpec:
    """Anode-design report from a routed ``cathodic_protection`` cfg.

    Works for every engine-adapter route (B401 offshore, F103 bracelet, ABS
    ships / offshore). Raises ``ValueError`` when ``cfg["results"]`` is
    missing or the route is not one the adapter lays out.
    """
    inputs = _mapping(cfg.get("inputs"))
    results = _mapping(cfg.get("results"))
    if not results:
        raise ValueError(
            "cathodic_protection.anode_design needs cfg['results'] from "
            "run_cathodic_protection; nothing to report"
        )
    calc_type = str(inputs.get("calculation_type") or "")
    builder = _SECTION_BUILDERS.get(calc_type)
    if builder is None:
        raise ValueError(
            f"cathodic_protection.anode_design has no layout for calculation_type "
            f"{calc_type!r}; supported: {sorted(_SECTION_BUILDERS)}"
        )
    standard = str(
        results.get("standard") or _ABS_STANDARDS.get(calc_type, ("", ""))[0]
    )
    if calc_type == KEY_B401 and _mapping(cfg.get("report")).get("presentation") == "reference_analysis":
        from digitalmodel.cathodic_protection.report_reference import reference_sections

        depth = float(cfg["structural_model"]["water_depth_m"])
        document, _ = _document(cfg, f"Cathodic protection analysis: jacket at {depth:g} m water depth")
        return ReportSpec(document=document, sections=reference_sections(cfg),
                          standards=_standards(results, calc_type),
                          provenance=_provenance(
                              cfg, results, "results", bind_inputs=True),
                          verification_presentation=True)
    display = _mapping(_mapping(inputs.get("structure")).get("report_geometry"))
    default_title = f"Cathodic protection anode design - {standard}".strip(" -")
    if calc_type == KEY_B401 and display and _mapping(inputs.get("design_data")).get("structure_type") == "jacket":
        purpose = "analysis"
        example = "illustrative example " if display.get("basis") == "illustrative_regression_case" else ""
        try:
            depth = abs(float(display["mudline_m"]) - float(display["waterline_m"]))
            if not math.isfinite(depth) or depth <= 0:
                raise ValueError("depth is not established")
            description = f"{example}jacket at {depth:g} m water depth"
        except (ValueError, TypeError, KeyError, OverflowError):
            description = "jacket with incomplete display data"
        default_title = f"Cathodic protection {purpose}: {description}"
    document, doc_note = _document(cfg, default_title)
    note = f"{standard}: {results.get('provenance', 'legacy solver')}"
    echo: dict[str, Any] = {"inputs": dict(inputs)}
    if doc_note:
        echo["report.document"] = doc_note
    sections = builder(inputs, results)
    appendices = (
        _b401_report_additions(inputs, results, sections)
        if calc_type == KEY_B401 else []
    )
    sensitivity = _mapping(cfg.get("report")).get("sensitivity")
    if "sensitivity" in _mapping(cfg.get("report")):
        from digitalmodel.cathodic_protection.report_sensitivity import sensitivity_section

        if calc_type != KEY_B401:
            raise ValueError("sensitivity reporting requires DNV_RP_B401_offshore")
        sections.insert(len(sections) - 1, sensitivity_section(sensitivity))
    return ReportSpec(
        verification_presentation=calc_type == KEY_B401 and any(section.key == "summary" for section in sections),
        document=document,
        standards=_standards(results, calc_type),
        citations=[
            asdict(c)
            for c in _citations_from_labels(results.get("citations") or [], note)
        ],
        sections=sections,
        provenance=_provenance(cfg, results, "results", bind_inputs=True),
        input_echo=echo,
        appendices=appendices,
    )


# ---------------------------------------------------------------------------
# Assessment (CPAssessmentReport + survey + depletion)
# ---------------------------------------------------------------------------


def _compliance_status_block(report: CPAssessmentReport) -> StatusBlock | TextBlock:
    if not report.compliance_checks:
        return TextBlock(markdown="**NOT ASSESSED** — no compliance checks recorded.")
    failing = [
        c.check_id
        for c in report.compliance_checks
        if c.status in (ComplianceStatus.NON_COMPLIANT, ComplianceStatus.MARGINAL)
    ]
    passed = report.overall_status == ComplianceStatus.COMPLIANT and all(
        c.status == ComplianceStatus.COMPLIANT for c in report.compliance_checks
    )
    counts = {
        s.value: sum(1 for c in report.compliance_checks if c.status == s)
        for s in ComplianceStatus
    }
    detail = "; ".join(f"{k.replace('_', ' ')}: {v}" for k, v in counts.items() if v)
    return StatusBlock(
        label=f"Overall compliance ({report.system_id})",
        status="PASS" if passed else "FAIL",
        governing_case=None
        if passed
        else (", ".join(failing) or report.overall_status.value),
        detail=detail or "no compliance checks recorded",
    )


def build_assessment_spec(
    report: CPAssessmentReport,
    *,
    cis_points: Sequence[CISSurveyPoint] | None = None,
    cis_result: CISAnalysisResult | None = None,
    depletion: DepletionProfile | None = None,
    document: DocumentMeta | None = None,
    provenance: Provenance | None = None,
) -> ReportSpec:
    """Typed builder behind ``cathodic_protection.assessment``.

    ``document`` defaults to the placeholder number; ``provenance`` defaults to
    a sha256 of the report model (plus the survey / depletion models when
    given), so the spec always passes the engine's provenance rule.
    """
    doc_note: str | None = None
    if document is None:
        document = DocumentMeta(
            number=PLACEHOLDER_DOCUMENT_NUMBER,
            revision=PLACEHOLDER_REVISION,
            title=report.report_title,
            project="unassigned",
            client="unassigned",
        )
        doc_note = (
            f"placeholder {PLACEHOLDER_DOCUMENT_NUMBER} rev {PLACEHOLDER_REVISION}: "
            "no document control supplied"
        )
    if provenance is None:
        provenance = Provenance(
            code_edition=package_code_edition(),
            units_system="SI",
            validated_path="screening",
        ).add(
            "results",
            "CPAssessmentReport",
            digest=_sha256(report.model_dump_json().encode("utf-8")),
            description=f"cp_reporting assessment for {report.system_id}",
        )
        for label, model in (
            ("CISAnalysisResult", cis_result),
            ("DepletionProfile", depletion),
        ):
            if model is not None:
                provenance.add(
                    "results",
                    label,
                    digest=_sha256(model.model_dump_json().encode("utf-8")),
                )
        if cis_points:
            payload = json.dumps([p.model_dump() for p in cis_points], sort_keys=True)
            provenance.add(
                "results", "CISSurveyPoint[]", digest=_sha256(payload.encode("utf-8"))
            )

    summary_md = (
        f"**System:** {report.system_id}\n\n**Asset:** {report.asset_description}\n\n"
        f"**Report date:** {report.report_date}"
    )
    if report.summary_text:
        summary_md += f"\n\n{report.summary_text}"
    sections: list[Section] = [
        Section(
            key="summary",
            title="Summary",
            blocks=[TextBlock(markdown=summary_md), _compliance_status_block(report)],
        )
    ]

    check_rows: list[Row] = [
        [
            c.check_id,
            c.description,
            c.standard_reference,
            c.criterion_value,
            c.measured_value,
            c.unit,
            c.status.value.replace("_", " "),
            c.notes,
        ]
        for c in report.compliance_checks
    ]
    compliance_blocks: list[Block] = []
    if check_rows:
        compliance_blocks.append(
            TableBlock(
                title="Compliance checks",
                columns=[
                    "Check",
                    "Description",
                    "Standard reference",
                    "Criterion",
                    "Measured",
                    "Unit",
                    "Status",
                    "Notes",
                ],
                rows=check_rows,
                source="CPAssessmentReport.compliance_checks",
            )
        )
    else:
        compliance_blocks.append(
            TextBlock(markdown="No compliance checks were recorded.")
        )
    sections.append(
        Section(key="compliance", title="Compliance", blocks=compliance_blocks)
    )

    if cis_points or cis_result is not None:
        survey_blocks: list[Block] = []
        if cis_points:
            electrode = cis_result.reference_electrode.value if cis_result else "CSE"
            distances = [p.distance_m for p in cis_points]
            series: dict[str, list[float]] = {
                "ON potential": [p.on_potential_V for p in cis_points]
            }
            if all(p.off_potential_V is not None for p in cis_points):
                series["OFF potential"] = [
                    float(p.off_potential_V or 0.0) for p in cis_points
                ]
            survey_blocks.append(
                FigureBlock(
                    title="Structure-to-electrolyte potential vs distance",
                    caption=f"Close-interval survey; potentials vs {electrode}.",
                    figure_id=FIG_POTENTIAL_VS_DISTANCE,
                    plotly=figure_from_columns(
                        "line",
                        distances,
                        series,
                        title="Potential vs distance",
                        x_label="distance (m)",
                        y_label=f"potential (V vs {electrode})",
                    ),
                )
            )
        if cis_result is not None:
            survey_blocks.append(
                _kv_table(
                    "CIS analysis",
                    [
                        ["Survey points", cis_result.total_points, "-"],
                        ["Protected points", cis_result.protected_points, "-"],
                        [
                            "Under-protected points",
                            cis_result.underprotected_points,
                            "-",
                        ],
                        ["Over-protected points", cis_result.overprotected_points, "-"],
                        [
                            "Protection percentage",
                            cis_result.protection_percentage,
                            "%",
                        ],
                        ["Most negative potential", cis_result.min_potential_V, "V"],
                        ["Least negative potential", cis_result.max_potential_V, "V"],
                        ["Mean potential", cis_result.mean_potential_V, "V"],
                        [
                            "Deficiency locations",
                            ", ".join(f"{d:g}" for d in cis_result.deficiency_locations)
                            or "none",
                            "m",
                        ],
                    ],
                    source="CISAnalysisResult",
                )
            )
        sections.append(Section(key="survey", title="Survey", blocks=survey_blocks))

    if report.remaining_life is not None or depletion is not None:
        life_blocks: list[Block] = []
        if report.remaining_life is not None:
            rl = report.remaining_life
            life_blocks.append(
                _kv_table(
                    "Remaining life",
                    [
                        ["Installation date", rl.installation_date or "not given", "-"],
                        ["Design life", rl.design_life_years, "yr"],
                        ["Elapsed", rl.elapsed_years, "yr"],
                        ["Remaining anode life", rl.remaining_anode_life_years, "yr"],
                        ["Remaining design life", rl.remaining_design_life_years, "yr"],
                        ["Life extension feasible", rl.life_extension_feasible, "-"],
                        ["Limiting factor", rl.limiting_factor, "-"],
                    ],
                    source="CPAssessmentReport.remaining_life",
                )
            )
        if depletion is not None:
            series = {"Remaining gross mass": list(depletion.remaining_mass_kg)}
            if depletion.usable_mass_kg and len(depletion.usable_mass_kg) == len(
                depletion.years
            ):
                series["Remaining usable mass"] = list(depletion.usable_mass_kg)
            life_blocks.append(
                FigureBlock(
                    title="Remaining anode mass vs years in service",
                    caption=(
                        "Usable mass has no finite exhaustion time."
                        if depletion.end_of_life_year == math.inf
                        else f"Usable mass exhausted at {depletion.end_of_life_year:g} years."
                    ),
                    figure_id=FIG_REMAINING_MASS,
                    plotly=figure_from_columns(
                        "line",
                        list(depletion.years),
                        series,
                        title="Remaining anode mass",
                        x_label="years in service",
                        y_label="mass (kg)",
                    ),
                )
            )
        sections.append(
            Section(key="remaining-life", title="Remaining life", blocks=life_blocks)
        )

    rec_rows: list[Row] = [
        [
            r.recommendation_id,
            r.priority.value,
            r.description,
            r.action_required,
            r.estimated_cost_category,
            r.timeframe,
        ]
        for r in report.recommendations
    ]
    rec_blocks: list[Block] = (
        [
            TableBlock(
                title="Recommendations",
                columns=[
                    "ID",
                    "Priority",
                    "Description",
                    "Action",
                    "Cost category",
                    "Timeframe",
                ],
                rows=rec_rows,
                source="CPAssessmentReport.recommendations",
            )
        ]
        if rec_rows
        else [TextBlock(markdown="No recommendations.")]
    )
    sections.append(
        Section(key="recommendations", title="Recommendations", blocks=rec_blocks)
    )

    echo: dict[str, Any] = {
        "system_id": report.system_id,
        "asset_description": report.asset_description,
        "compliance_checks": len(report.compliance_checks),
        "cis_points": len(cis_points or []),
        "depletion_profile": depletion is not None,
    }
    if doc_note:
        echo["report.document"] = doc_note
    return ReportSpec(
        document=document, sections=sections, provenance=provenance, input_echo=echo
    )


def _model(model_type: type[Any], value: Any) -> Any:
    if value is None or isinstance(value, model_type):
        return value
    return model_type.model_validate(value)


@report_adapter("cathodic_protection.assessment")
def assessment_report(cfg: Mapping[str, Any]) -> ReportSpec:
    """Assessment report from ``cfg["assessment"]`` (or ``cfg["results"]``).

    The block carries ``report`` (a :class:`CPAssessmentReport` or its
    mapping) and optionally ``cis_points``, ``cis_result`` and
    ``depletion_profile``; ``report.document`` in the cfg supplies document
    control as for the anode-design adapter.
    """
    block = _mapping(cfg.get("assessment")) or _mapping(cfg.get("results"))
    if "report" not in block:
        raise ValueError(
            "cathodic_protection.assessment needs cfg['assessment']['report'] "
            "(a CPAssessmentReport or its mapping)"
        )
    report = _model(CPAssessmentReport, block["report"])
    points_raw = block.get("cis_points") or []
    cis_points = [_model(CISSurveyPoint, p) for p in points_raw]
    supplied = _mapping(_mapping(cfg.get("report")).get("document"))
    document = DocumentMeta.model_validate(dict(supplied)) if supplied else None
    prov = _provenance(
        cfg,
        {"report": report.model_dump(), "cis_points": len(cis_points)},
        "assessment",
        bind_inputs=False,
    )
    return build_assessment_spec(
        report,
        cis_points=cis_points or None,
        cis_result=_model(CISAnalysisResult, block.get("cis_result")),
        depletion=_model(DepletionProfile, block.get("depletion_profile")),
        document=document,
        provenance=prov,
    )


__all__ = [
    "DEMAND_CURVE_SAMPLES",
    "FIG_ANODE_COUNTS",
    "FIG_BANK_POTENTIAL_ENVELOPE",
    "FIG_DEMAND_VS_TIME",
    "FIG_POTENTIAL_VS_DISTANCE",
    "FIG_REMAINING_MASS",
    "PLACEHOLDER_DOCUMENT_NUMBER",
    "PLACEHOLDER_REVISION",
    "anode_design_report",
    "assessment_report",
    "build_assessment_spec",
]
