"""OrcaFlex YAML format validator.

Validates generated YAML files match OrcaFlex's expected structure
without requiring an OrcaFlex license or OrcFxAPI.

Rules are derived from empirical testing documented in
docs/domains/orcaflex/CRITICAL_YAML_FORMAT_FINDINGS.md
"""

from __future__ import annotations

import re
from dataclasses import dataclass, field
from enum import Enum
from numbers import Integral
from pathlib import Path
from typing import Any

import yaml

from digitalmodel.common.validate import finite, positive

from .turbine_version_gate import turbine_version_issue
from .starting_shape_validation import StartingShapeFinding, validate_starting_shapes
from .yaml_timestep_validation import inspect_source, source_pairs


class Severity(Enum):
    ERROR = "error"      # Will definitely fail to load
    WARNING = "warning"  # May cause issues
    INFO = "info"        # Suggestion for improvement


@dataclass
class ValidationIssue:
    severity: Severity
    message: str
    file: str = ""
    line: int | None = None
    property: str = ""

    def __str__(self) -> str:
        parts = [f"[{self.severity.value.upper()}]"]
        if self.file:
            parts.append(f"({self.file})")
        if self.property:
            parts.append(f"'{self.property}':")
        parts.append(self.message)
        return " ".join(parts)


@dataclass
class ValidationResult:
    valid: bool
    issues: list[ValidationIssue] = field(default_factory=list)
    format_detected: str = ""  # "flat" or "include-based" or "hybrid" or "unknown"

    starting_shapes: list[StartingShapeFinding] = field(default_factory=list)

    @property
    def errors(self) -> list[ValidationIssue]:
        return [i for i in self.issues if i.severity == Severity.ERROR]

    @property
    def warnings(self) -> list[ValidationIssue]:
        return [i for i in self.issues if i.severity == Severity.WARNING]

    def add(self, severity: Severity, message: str, *,
            file: str = "", line: int | None = None, prop: str = "") -> None:
        self.issues.append(ValidationIssue(severity, message, file=file, line=line, property=prop))
        if severity == Severity.ERROR:
            self.valid = False


# ---------------------------------------------------------------------------
# Known-good schemas
# ---------------------------------------------------------------------------

# The one list of section names, also used by format_converter.section_mapping
# (its keys) and format_converter.format_detector. There used to be three lists
# that disagreed (#4955).
# Confirmed names are a top-level key in at least one file in this repository
# whose header says OrcaFlex wrote it; test_validators_one_rule_4955.py names
# the files. Unconfirmed names are used by this package but are in no such
# file: they are still read, and the validator warns that OrcaFlex may not
# accept them.
CONFIRMED_SECTIONS: frozenset[str] = frozenset({
    "General", "VariableData", "ExpansionTables", "RayleighDampingCoefficients",
    "Environment", "VesselTypes", "LineTypes", "ClumpTypes", "WingTypes",
    "FlexJointTypes", "StiffenerTypes", "SupportTypes", "MorisonElementTypes",
    "P-yModels", "Vessels", "Lines", "6DBuoys", "3DBuoys", "Shapes",
    "Constraints", "Links", "Winches", "Turbines", "MultibodyGroups",
    "FrictionCoefficients", "LineContactData", "CodeChecks", "Groups",
})

UNCONFIRMED_SECTIONS: frozenset[str] = frozenset({
    "AttachedBuoys", "BrowserGroups", "Buoys", "BuoyTypes", "DragChains",
    "DragChainTypes", "FlexJoints", "LineContents", "Shear7Data",
    "SolidFrictionCoefficients", "SolidTypes", "Supports", "TurbineTypes",
    "VIVAData", "WakeModels",
})

VALID_TOP_LEVEL_SECTIONS: frozenset[str] = CONFIRMED_SECTIONS | UNCONFIRMED_SECTIONS
_OBJECT_SECTIONS = {key.casefold(): key for key in ("Lines", "LineTypes", "Vessels", "VesselTypes")}

# Valid top-level keys in include-file fragments (no section wrapper)
VALID_FRAGMENT_TOP_LEVEL = {
    "BaseFile", "includefile",
    # Properties that appear bare at top level inside fragments:
    "StageDuration", "StaticsMinDamping", "DynamicsSolutionMethod",
    "ImplicitConstantTimeStep", "TargetLogSampleInterval", "LogPrecision",
    "StartTime", "FirstStage", "RampStartTime", "RampFinishTime",
    "TimeHistoryImportFrom", "TimeHistoryImportTo",
    "RestartStateRecordingPeriodicCount", "RestartStateRecordingTest",
    # New: declarations for named objects
    "New",
    # Wave fragment properties (inside Environment context)
    "KinematicStretchingMethod", "UserSpecifiedRandomWaveSeeds",
    "WaveFrequencySpectrumDiscretisationMethod", "WaveTrains",
    # Current / wind properties (inside Environment context)
    "RefCurrentSpeed", "RefCurrentDirection",
    "CurrentDepth", "CurrentFactor", "CurrentRotation",
    "WindSpeed", "WindDirection", "WindType",
}

# Properties that are known INVALID (commonly generated incorrectly)
INVALID_PROPERTIES = {
    "CategoryType",                 # Not a valid LineType property
    "NumMooringLines",              # Not a valid OrcaFlex variable
}

# Wave properties that must live inside WaveTrains list items,
# never at the Environment level directly.
WAVE_TRAIN_ONLY_PROPERTIES = {
    "WaveType", "WaveHs", "WaveHeight", "WaveTz", "WaveTp",
    "WaveDirection", "WaveOrigin", "WaveTimeOrigin",
    "WaveJONSWAPParameters", "WaveGamma",
    "WaveNumberOfComponents", "WaveNumberOfSpectralDirections",
    "WaveSpectrumMinRelFrequency", "WaveSpectrumMaxRelFrequency",
    "WaveSpectrumMaxComponentFrequencyRange",
}

KNOWN_GENERAL_PROPS = {
    "ImplicitUseVariableTimeStep", "ImplicitVariableMaxTimeStep",
    "UnitsSystem", "StageDuration", "StaticsMinDamping",
    "DynamicsSolutionMethod", "ImplicitConstantTimeStep",
    "TargetLogSampleInterval", "LogPrecision",
    "StartTime", "FirstStage", "RampStartTime", "RampFinishTime",
    "TimeHistoryImportFrom", "TimeHistoryImportTo",
    "RestartStateRecordingPeriodicCount", "RestartStateRecordingTest",
    "StaticsStep1", "StaticsMinConvergenceSteps",
}

KNOWN_ENVIRONMENT_PROPS = {
    "WaterDepth", "Density", "WaterSurfaceZ", "SeabedOriginDepth",
    "SeabedSlope", "SeabedSlopeDirection", "SeabedType", "SeabedModel",
    "SeabedNormalStiffness", "SeabedShearStiffness", "SeabedOrigin",
    "WaveTrains", "RefCurrentSpeed", "RefCurrentDirection",
    "CurrentDepth", "CurrentFactor", "CurrentRotation",
    "WindSpeed", "WindDirection", "WindType",
    "KinematicStretchingMethod", "KinematicViscosity",
    "UserSpecifiedRandomWaveSeeds",
    "WaveFrequencySpectrumDiscretisationMethod",
    "includefile",
}


def _check_water_depth(container, result, filename):
    """Require a finite WaterDepth greater than zero, or the default token ``~``.

    The domain is unit-independent; bool, NaN, infinity, zero, negatives,
    text, dates and collections are refused (#2519). OrcaFlex files only:
    an OrcaWave deck's ``WaterDepth: Infinity`` is out of this domain.
    """
    if "WaterDepth" not in container or container["WaterDepth"] is None:
        return
    try:
        positive("WaterDepth", container["WaterDepth"])
    except (TypeError, ValueError) as exc:
        # The first ", got " splits: no common.validate rule text holds one.
        got = str(exc).partition(", got ")[2]
        result.add(
            Severity.ERROR, f"WaterDepth must be numeric, finite and positive, got {got}",
            file=filename, prop="WaterDepth",
        )


def _collect_objects(data, result, filename):
    """Keep all object lists in assignment order without modifying YAML aliases."""
    model = {}
    for key, section in data.items():
        name = _OBJECT_SECTIONS.get(key.casefold()) if isinstance(key, str) else None
        if name is None:
            model[key] = section
            continue
        objects = model.setdefault(name, [])
        if isinstance(section, list):
            objects.extend(section)
        else:
            result.add(Severity.ERROR, f"{name} must be a list, got {type(section).__name__}",
                       file=filename, prop=name)
    return model


def _known_names(data, section, result, filename):
    """Only scalar names can identify objects in a cross-reference."""
    names = set()
    items = data.get(section)
    if not isinstance(items, list):
        return names
    for idx, item in enumerate(items):
        if not isinstance(item, dict) or "Name" not in item:
            continue
        name = item["Name"]
        if isinstance(name, (list, dict, set)):
            result.add(Severity.ERROR, f"{section}[{idx}] Name must be a scalar",
                       file=filename, prop="Name")
        else:
            names.add(name)
    return names


def _source_unit_selectors(raw_text: str) -> list | None:
    """Read effective General UnitsSystem assignments from preflighted YAML text.

    The caller has checked the alias graph and loaded the text with SafeLoader.
    A non-mapping root has no selector list. Resolve merge conflicts by exact
    YAML key before matching OrcaFlex names case-insensitively; within one
    merge list the earlier mapping wins for case variants too. Keep repeated
    explicit assignments in order, which constructing a dict would lose.
    """
    if not isinstance(raw_text, str):
        raise TypeError("raw_text must be YAML text")
    loader = yaml.SafeLoader(raw_text)
    try:
        root = loader.get_single_node()
        if not isinstance(root, yaml.MappingNode):
            return None

        def pairs(node: yaml.MappingNode):
            """Yield inherited string keys that survive, then all local assignments."""
            local = []
            merges = []
            for key, value in node.value:
                if key.tag == "tag:yaml.org,2002:merge":
                    merges.append(value.value if isinstance(value, yaml.SequenceNode) else [value])
                elif key.tag == "tag:yaml.org,2002:str":
                    local.append((key.value, value))

            # Local keys win over every source. Earlier mappings win within
            # a merge sequence (https://yaml.org/type/merge.html).
            # For repeated << directives the last directive wins in SafeLoader.
            # The caller takes the last matching assignment, so a later
            # source is yielded first; keys that differ only in letter case
            # then also give way to the earlier mapping, as in SafeLoader's
            # flatten_mapping, which reverses the merge sequence.
            claimed = {key for key, _ in local}
            inherited = []
            for sources in reversed(merges):
                group = []
                for source in sources:
                    # Claim keys only after reading the entire source so its
                    # own repeated explicit assignments stay in order.
                    kept = [(k, v) for k, v in pairs(source) if k not in claimed]
                    group.append(kept)
                    claimed.update(k for k, _ in kept)
                inherited.append(group)
            for group in reversed(inherited):
                for kept in reversed(group):
                    yield from kept
            yield from local

        selectors = []
        for section, general in pairs(root):
            if section.casefold() != "general" or not isinstance(general, yaml.MappingNode):
                continue
            for key, value in pairs(general):
                if key.casefold() == "unitssystem":
                    selectors.append(value)
        return [loader.construct_object(value, deep=True) for value in selectors]
    finally:
        loader.dispose()


def _add_source_issues(result, source_issues, filename):
    """Prefer source locations to legacy diagnostics without losing occurrences."""
    for severity, message, prop, line in source_issues:
        result.issues[:] = [i for i in result.issues if not (
            i.line is None and i.property == prop and i.message == message
        )]
        if not any(i.property == prop and i.message == message and i.line == line
                   for i in result.issues):
            result.add(Severity(severity), message, file=filename, prop=prop, line=line)


def _scalar_name(value: Any) -> str | None:
    """Accept nonblank text or a finite real object name."""
    if isinstance(value, str):
        return value if value.strip() else None
    try:
        finite("Name", value)
    except (TypeError, ValueError):
        return None
    return str(value)


_INDEXED_KEY = re.compile(r"^\s*([A-Za-z][A-Za-z0-9]*)\s*\[(.*)\]\s*$")
_DIRECTIVES = {"BaseFile", "IncludeFile", "includefile"}
_SECTION_COLUMNS = {"LineType", "Length", "TargetSegmentLength", "NumberOfSegments"}


def _indexed_key(key: Any) -> tuple[str, int | None] | None:
    """(property, index) of a native indexed assignment such as ``StageDuration[3]``.

    Orcina, OrcaFlex help, Text data files, Examples of setting data
    (https://www.orcina.com/webhelp/OrcaFlex/Content/html/Textdatafiles%2CExamplesofsettingdata.htm)
    sets one table cell with ``Name[index]: value``; table rows are numbered
    from 1. Retain the property even when the index is malformed.
    """
    if not isinstance(key, str):
        return None
    match = _INDEXED_KEY.match(key)
    if not match:
        return None
    token = match.group(2).strip()
    try:
        index = int(token) if re.fullmatch(r"-?[0-9]+", token) else None
    except ValueError:  # Python limits the length of decimal integers.
        index = None
    return match.group(1), index


def _indexed_name(key: Any) -> str | None:
    """Property name of a native indexed assignment; None for any other key."""
    indexed = _indexed_key(key)
    return indexed[0] if indexed else None


def _row_count(value: Any) -> int | None:
    """A positive integer YAML row count, or None for invalid data."""
    try:
        positive("row count", value)
    except (TypeError, ValueError):
        return None
    return int(value) if isinstance(value, Integral) else None


def _index_issue(key: str, rows: int | None) -> str | None:
    """Require a one-based ASCII decimal index within any known row count."""
    index = _indexed_key(key)[1]
    if index is None:
        return f"{key}: expected a decimal table index"
    if index < 1:
        return f"{key}: table index {index} is invalid; OrcaFlex table rows start at 1"
    if rows is not None and index > rows:
        return f"{key}: table index {index} exceeds the {rows} active rows"
    return None


def _construct(node: yaml.Node) -> Any:
    loader = yaml.SafeLoader("")
    try:
        return loader.construct_object(node, deep=True)
    finally:
        loader.dispose()


def _source_pairs(node: yaml.Node) -> list[tuple[Any, yaml.Node]]:
    """Decode keys of a validated YAML mapping without collapsing assignments."""
    return [(_construct(key), value) for key, value in source_pairs(node)]


def _stage_duration_issues(pairs: list[tuple[Any, yaml.Node]], state: dict) -> list[str]:
    """Check every stage duration assignment of one General section in source order.

    Orcina, Text data files: data are read in source order, so each assignment
    is checked against the method and stage count active at its line. ``state``
    holds ``method`` and ``rows`` and is updated in place, so a repeated
    General section continues from the one before it.

    Domain of each duration: a real, finite number greater than zero (s),
    checked by ``digitalmodel.common.validate.positive``; bool, None, NaN,
    infinity, text, dates, times and collections are refused. A list form must
    be nonempty. An indexed form needs a table index from 1 to the known row
    count (an earlier ``StageCount`` or ``StageDuration`` list). Orcina's
    analysis data make stage durations unavailable in a frequency-domain
    analysis
    (https://www.orcina.com/webhelp/OrcaFlex/Content/html/Generaldata%2CAnalysis.htm).
    """
    issues: list[str] = []
    for key, node in pairs:
        if key in _DIRECTIVES:
            state.update(method=None, rows=None)
        elif key == "DynamicsSolutionMethod":
            state["method"] = _construct(node)
        elif key == "StageCount":
            state["rows"] = _row_count(_construct(node))
            if state["rows"] is None:
                issues.append("StageCount must be a positive integer")
        elif key == "StageDuration" or _indexed_name(key) == "StageDuration":
            if state["method"] == "Frequency domain":
                issues.append(f"{key} is unavailable with DynamicsSolutionMethod Frequency domain")
                continue
            value = _construct(node)
            if key == "StageDuration":
                if not isinstance(value, list) or not value:
                    issues.append("StageDuration must be a nonempty list")
                    continue
                state["rows"] = len(value)
                cells = [(f"StageDuration[{idx}]", item) for idx, item in enumerate(value)]
            else:
                index_issue = _index_issue(key, state["rows"])
                if index_issue:
                    issues.append(index_issue)
                cells = [(key, value)]
            for name, item in cells:
                try:
                    positive(name, item)
                except (TypeError, ValueError) as exc:
                    issues.append(str(exc))
    return issues


def _line_type_issues(lines: yaml.SequenceNode, defined: set[str], defined_anywhere: set[str],
                      referenced: set[str]):
    """Check a Lines sequence and collect its surviving local type references.

    Assume one initial section per new line. Counts are positive integers,
    indices are one-based and names are nonblank text or finite real numbers.
    A nonempty section table sets the row count even when it omits LineType, as in
    https://www.orcina.com/webhelp/OrcaFlex/Content/html/Textdatafiles.htm.
    Keep sparse cells so a large declared count never allocates empty rows.
    """
    for idx, line in enumerate(lines.value):
        rows = 1
        active = {}
        for key, node in _source_pairs(line):
            if key in _DIRECTIVES:
                rows = None
                continue
            if not isinstance(key, str):
                continue
            indexed = _indexed_key(key)
            columns = [column.strip() for column in key.split(",")]
            if indexed and indexed[0] == "LineType":
                issue = _index_issue(key, rows)
                if issue:
                    yield Severity.ERROR, f"Lines[{idx}] {issue}"
                cells = [(indexed[1], _construct(node))]
            elif key == "NumberOfSections":
                rows = _row_count(_construct(node))
                if rows is None:
                    yield Severity.ERROR, f"Lines[{idx}] NumberOfSections must be a positive integer"
                    continue
                active = {i: name for i, name in active.items() if i <= rows}
                continue
            elif _SECTION_COLUMNS.intersection(columns):
                value = _construct(node)
                table = value if isinstance(value, list) else [value]
                if len(columns) > 1 and table and not any(isinstance(row, list) for row in table):
                    table = [table]
                count = _row_count(len(table))
                if count is None:
                    yield Severity.ERROR, f"Lines[{idx}] section table must have a positive row count"
                    continue
                rows = count
                if "LineType" not in columns:
                    active = {i: name for i, name in active.items() if i <= rows}
                    continue
                active.clear()
                if len(columns) > 1:
                    pos = columns.index("LineType")
                    table = [row[pos] if isinstance(row, list) and pos < len(row) else None
                             for row in table]
                cells = enumerate(table, start=1)
            else:
                continue
            for index, cell in cells:
                name = _scalar_name(cell)
                if index is not None:
                    active[index] = name
                if name is None:
                    yield Severity.ERROR, f"Lines[{idx}] needs a valid LineType name"
                elif name in defined:
                    continue
                elif name in defined_anywhere:
                    yield Severity.ERROR, f"Lines[{idx}] references LineType {name!r} before its definition"
                elif defined_anywhere:
                    yield Severity.WARNING, f"Lines[{idx}] references LineType {name!r} which is not defined in this file"
        referenced.update(defined.intersection(active.values()))


def _source_order_issues(root: yaml.Node, fragment: bool):
    """(severity, property, message) from every source occurrence of a section.

    Accept a preflighted YAML graph and a boolean fragment flag. Check
    each effective object name (nonblank text or a finite real number)
    and Turbines sequence (mapping records only) before reference lookup.
    Read General, Lines and LineTypes in order. A Lines sequence
    replaces all prior lines, including their references to local types.
    A model starts with the implicit method. A base file, include or bare
    fragment leaves the inherited method and row count unknown.
    """
    if not isinstance(root, yaml.MappingNode):
        return []
    general = {"method": None if fragment else "Implicit time domain", "rows": None}
    if fragment:
        return [(Severity.ERROR, "StageDuration", message)
                for message in _stage_duration_issues(_source_pairs(root), general)]
    # Apply the same object section names as _collect_objects without
    # collapsing repeated assignments or changing their order.
    sections = [
        (_OBJECT_SECTIONS.get(key.casefold(), key) if isinstance(key, str) else key, node)
        for key, node in _source_pairs(root)
    ]
    issues = []
    named = {"LineTypes", "Lines", "VesselTypes", "Vessels", "6DBuoys", "3DBuoys"}
    type_names: dict[yaml.Node, set[str]] = {}
    for section, node in sections:
        if section == "Turbines":
            if node.tag != "tag:yaml.org,2002:seq" or any(
                item.tag != "tag:yaml.org,2002:map" for item in node.value
            ):
                issues.append((Severity.ERROR, section, "Turbines must be a list of records"))
        if section not in named or not isinstance(node, yaml.SequenceNode):
            continue
        names = set()
        for idx, record in enumerate(node.value):
            name = None
            for key, value in source_pairs(record):
                if key.value == "Name":
                    name = _scalar_name(_construct(value))
                    if name is None:
                        issues.append((Severity.ERROR, "Name", f"{section}[{idx}] needs a scalar Name"))
            if name is not None:
                names.add(name)
        if section == "LineTypes":
            type_names[node] = names

    defined_anywhere = set().union(*type_names.values())
    defined, referenced = set(), set()
    for name, node in sections:
        if name in _DIRECTIVES:
            general.update(method=None, rows=None)
        elif name == "General":
            if not isinstance(node, yaml.MappingNode):
                general.update(method=None, rows=None)
            else:
                issues.extend((Severity.ERROR, "StageDuration", message)
                              for message in _stage_duration_issues(_source_pairs(node), general))
        elif name == "LineTypes" and isinstance(node, yaml.SequenceNode):
            # Orcina, Examples of setting data, Creating new objects. A sequence
            # removes the old objects before creating any of the new ones.
            for used in sorted(referenced):
                issues.append((Severity.ERROR, "LineType",
                               f"Cannot replace LineTypes while Lines still reference {used!r}"))
            defined = type_names[node]
        elif name == "Lines" and isinstance(node, yaml.SequenceNode):
            referenced.clear()
            issues.extend((severity, "LineType", message) for severity, message
                          in _line_type_issues(node, defined, defined_anywhere, referenced))
    return issues


class OrcaFlexYAMLValidator:
    """Validates OrcaFlex YAML files for structural correctness."""

    def __init__(
        self, *, strict_profile: bool = False, target_orcaflex_version: Any = None,
    ) -> None:
        """Optionally require unique string keys and preflight input shapes.

        Native numeric names and repeated directives fall outside that profile.
        Existing callers retain the default compatibility checks.

        ``target_orcaflex_version`` (for example ``"12.0"`` or the value of
        ``OrcFxAPI.DLLVersion()``) adds the turbine text-file check of #4821:
        12.0 and later cannot open a turbine text file written before 12.0.
        """
        self.strict_profile = strict_profile
        self.target_orcaflex_version = target_orcaflex_version

    def validate_file(self, path: Path) -> ValidationResult:
        """Validate a single YAML file.

        Args:
            path: Path to the YAML file.

        Returns:
            ValidationResult with any issues found.
        """
        result = ValidationResult(valid=True)
        filename = path.name

        if not path.exists():
            result.add(Severity.ERROR, f"File does not exist: {path}", file=filename)
            return result

        if not path.suffix.lower() in (".yml", ".yaml"):
            result.add(Severity.WARNING, "File does not have .yml or .yaml extension", file=filename)

        try:
            raw_text = path.read_text(encoding="utf-8-sig")
        except Exception as exc:
            result.add(Severity.ERROR, f"Cannot read file: {exc}", file=filename)
            return result

        if not raw_text.strip():
            result.add(Severity.ERROR, "File is empty", file=filename)
            return result

        source_issues = []
        try:
            source_issues, halt = inspect_source(
                raw_text, VALID_TOP_LEVEL_SECTIONS, INVALID_PROPERTIES,
                strict_profile=self.strict_profile,
            )
            if halt:
                _add_source_issues(result, source_issues, filename)
                return result
            data = yaml.safe_load(raw_text)
        except (yaml.YAMLError, RecursionError) as exc:
            # The YAML composer can exhaust recursion before our graph check.
            result.add(Severity.ERROR, f"YAML parse error: {exc}", file=filename)
            _add_source_issues(result, source_issues, filename)
            return result

        if data is None:
            # Read like a blank file: a check that found no data is not a pass (#4955).
            result.add(
                Severity.ERROR,
                "File parses to null/empty (comments only); nothing was validated",
                file=filename,
            )
            return result

        if isinstance(data, dict) and "PyModels" in data:
            result.add(
                Severity.ERROR,
                "Unknown top-level section: 'PyModels'; use 'P-yModels'.",
                file=filename, prop="PyModels",
            )

        root = yaml.compose(raw_text, Loader=yaml.SafeLoader)
        self._check_include_paths(root, result, path)
        units_selectors = None
        if isinstance(data, dict):
            units_selectors = _source_unit_selectors(raw_text)
            # Judge singular sections against the keys as written, before
            # mixed-case plural sections are merged under the canonical name.
            self._check_singular_section_keys(data, result, filename)
            data = _collect_objects(data, result, filename)
            _check_water_depth(data, result, filename)
            for prop in WAVE_TRAIN_ONLY_PROPERTIES:
                if prop in data:
                    result.add(
                        Severity.ERROR,
                        f"Wave property '{prop}' must be inside a WaveTrains list item, "
                        f"not at the top level",
                        file=filename, prop=prop,
                    )

        fmt = self._detect_format(data)
        result.format_detected = fmt
        if fmt in ("flat", "fragment"):
            for severity, prop, message in _source_order_issues(root, fmt == "fragment"):
                result.add(severity, message, file=filename, prop=prop)

        if self.target_orcaflex_version is not None and not any(
            issue.property == "Turbines" for issue in result.errors
        ):
            issue = turbine_version_issue(raw_text, self.target_orcaflex_version, data)
            if issue is not None:
                result.add(Severity(issue[0]), issue[1], file=filename, prop="Turbines")

        if fmt == "flat":
            # Invalid names cannot safely enter reference sets.
            if not any(issue.property == "Name" for issue in result.errors):
                self._validate_flat_format(data, result, filename, units_selectors=units_selectors)
        elif fmt == "include-based":
            self._validate_include_format(data, result, filename)
        elif fmt == "hybrid":
            result.add(
                Severity.ERROR,
                "Hybrid format detected (list with non-include items). "
                "OrcaFlex requires either pure flat YAML (dict) or pure include-based (list of includefile entries).",
                file=filename,
            )
            # Still validate individual items for more diagnostics
            self._validate_include_format(data, result, filename)
        elif fmt == "fragment":
            self._validate_fragment(data, result, filename)
        else:
            result.add(Severity.ERROR, f"Unrecognized YAML structure (type: {type(data).__name__})", file=filename)

        _add_source_issues(result, source_issues, filename)
        return result

    def validate_directory(self, path: Path) -> ValidationResult:
        """Validate all YAML files in a directory (master + includes).

        Args:
            path: Directory containing YAML files.

        Returns:
            Aggregated ValidationResult.
        """
        result = ValidationResult(valid=True)

        if not path.is_dir():
            result.add(Severity.ERROR, f"Not a directory: {path}")
            return result

        yml_files = sorted(path.glob("*.yml")) + sorted(path.glob("*.yaml"))

        if not yml_files:
            result.add(
                Severity.ERROR,
                f"No YAML files found in {path}; nothing was validated",
            )
            return result

        for yml_file in yml_files:
            file_result = self.validate_file(yml_file)
            result.issues.extend(file_result.issues)
            result.starting_shapes.extend(file_result.starting_shapes)
            if not file_result.valid:
                result.valid = False

        return result

    # ------------------------------------------------------------------
    # Format detection
    # ------------------------------------------------------------------

    def _detect_format(self, data: Any) -> str:
        """Detect whether file is flat, include-based, fragment, or hybrid.

        Returns:
            One of: "flat", "include-based", "hybrid", "fragment", "unknown".
        """
        if isinstance(data, list):
            all_includes = all(
                isinstance(item, dict) and "includefile" in item
                for item in data
                if isinstance(item, dict)
            )
            # Also check that every item is a dict
            all_dicts = all(isinstance(item, dict) for item in data)
            if all_dicts and all_includes and len(data) > 0:
                return "include-based"
            return "hybrid"
        elif isinstance(data, dict):
            # Check if it has any recognized top-level sections -> flat
            has_sections = any(k in VALID_TOP_LEVEL_SECTIONS for k in data)
            if has_sections:
                return "flat"
            # Otherwise it's a fragment file (e.g. stages, wave params)
            return "fragment"
        return "unknown"

    # ------------------------------------------------------------------
    # Flat format validation
    # ------------------------------------------------------------------

    def _validate_flat_format(
        self, data: dict, result: ValidationResult, filename: str, *,
        units_selectors: list | None = None,
    ) -> None:
        """Validate a flat model dictionary after checking all source object names."""
        for key in data:
            if key in UNCONFIRMED_SECTIONS:
                result.add(
                    Severity.WARNING,
                    f"Section '{key}' is in no OrcaFlex-written file in this "
                    f"repository; whether OrcaFlex accepts it is not established",
                    file=filename, prop=key,
                )
                continue
            if key in VALID_TOP_LEVEL_SECTIONS or key == "BaseFile":
                continue
            if key in WAVE_TRAIN_ONLY_PROPERTIES:
                continue  # already checked at the root
            # Check if it looks like a named object declaration (New: pattern)
            if key == "New":
                continue
            result.issues.append(ValidationIssue(
                Severity.WARNING,
                f"Unknown top-level section: '{key}'. "
                f"Valid sections include: General, Environment, VesselTypes, Lines, etc.",
                file=filename, property=key,
            ))

        if "Environment" in data and isinstance(data["Environment"], dict):
            self._validate_environment(data["Environment"], result, filename)

        if "General" in data and isinstance(data["General"], dict):
            self._validate_general(data["General"], result, filename)

        if "VesselTypes" in data:
            self._validate_vessel_types(data["VesselTypes"], result, filename)

        if "Vessels" in data:
            self._validate_vessels(data, result, filename)

        if "LineTypes" in data:
            self._validate_line_types(data["LineTypes"], result, filename)

        if "Lines" in data:
            self._validate_lines(data, result, filename)

        for finding in validate_starting_shapes(data, units_selectors=units_selectors):
            result.starting_shapes.append(finding)
            if finding.status != "PASS":
                result.add(
                    Severity.ERROR if finding.status == "FAIL" else Severity.WARNING,
                    f"Starting shape [{finding.line}] {finding.check}: "
                    f"{finding.status}: {finding.message}",
                    file=filename, prop="StartingShape",
                )

    # ------------------------------------------------------------------
    # Include-based format validation
    # ------------------------------------------------------------------

    def _check_include_paths(self, root: yaml.Node, result: ValidationResult, path: Path) -> None:
        """Check effective includes in a preflighted YAML graph for the given file.

        Each path must be nonblank text naming an existing file, resolved
        relative to the model. Report each assignment from the winning
        merge source unless the containing mapping overrides it.
        """
        stack = [root]
        visited: set[int] = set()
        while stack:
            node = stack.pop()
            if id(node) in visited:
                continue
            visited.add(id(node))
            if isinstance(node, yaml.SequenceNode):
                stack.extend(reversed(node.value))
                continue
            pending = []
            for key_node, value in source_pairs(node):
                key = key_node.value
                if key not in ("IncludeFile", "includefile"):
                    pending.append(value)
                    continue
                line = key_node.start_mark.line + 1
                if not (isinstance(value, yaml.ScalarNode)
                        and value.tag == "tag:yaml.org,2002:str" and value.value.strip()):
                    result.add(Severity.ERROR, f"{key} needs a nonblank file path",
                               file=path.name, prop=key, line=line)
                elif not (path.parent / value.value).is_file():
                    result.add(Severity.ERROR, f"Include file not found: {value.value!r}",
                               file=path.name, prop=key, line=line)
            stack.extend(reversed(pending))

    def _validate_include_format(
        self, data: list, result: ValidationResult, filename: str,
    ) -> None:
        """Validate include-based format (list of includefile entries)."""
        for idx, item in enumerate(data):
            if not isinstance(item, dict):
                result.add(
                    Severity.ERROR,
                    f"Item {idx} in include list is not a dict: {type(item).__name__}",
                    file=filename,
                )
                continue

            if "includefile" not in item:
                result.add(
                    Severity.ERROR,
                    f"Item {idx} in include list has no 'includefile' key. "
                    f"Keys found: {list(item.keys())}",
                    file=filename,
                )
                continue

    # ------------------------------------------------------------------
    # Fragment validation (modular files without section wrappers)
    # ------------------------------------------------------------------

    # Combined whitelist of property names that may legitimately appear
    # bare at the top level of a fragment: generic fragment keys plus known
    # General-section and Environment-section properties (fragments included
    # in a section context carry that section's bare properties).
    _FRAGMENT_KNOWN_KEYS = (
        VALID_FRAGMENT_TOP_LEVEL | KNOWN_GENERAL_PROPS | KNOWN_ENVIRONMENT_PROPS
    )

    def _validate_fragment(self, data: dict, result: ValidationResult, filename: str) -> None:
        """Validate a fragment file (bare properties, not wrapped in a section)."""
        self._check_invalid_properties_recursive(data, result, filename)

        # Flag property names not in the known-good whitelists — these are
        # frequently typos (e.g. 'StageDurations' for 'StageDuration') or
        # invented properties that OrcaFlex will reject at load time.
        # WARNING (not ERROR) because the whitelists are not exhaustive.
        for key in data:
            if key in self._FRAGMENT_KNOWN_KEYS or _indexed_name(key) in self._FRAGMENT_KNOWN_KEYS:
                continue
            if key in WAVE_TRAIN_ONLY_PROPERTIES or key in INVALID_PROPERTIES:
                continue  # already reported above with a specific message
            if key in ("Vessel", "LineType", "VesselType", "Line"):
                continue  # singular-key mistakes reported above as errors
            if key in VALID_TOP_LEVEL_SECTIONS:
                continue
            result.add(
                Severity.WARNING,
                f"Unknown fragment property '{key}' — not in the known "
                f"OrcaFlex property whitelist (possible typo; OrcaFlex "
                f"rejects unknown properties at load time)",
                file=filename, prop=key,
            )

    # ------------------------------------------------------------------
    # Section-specific validation
    # ------------------------------------------------------------------

    def _validate_environment(self, env: dict, result: ValidationResult, filename: str) -> None:
        """Validate Environment section properties."""
        # Check for globally invalid properties
        self._check_invalid_properties(env, result, filename)

        # Check for wave properties at Environment level (must be in WaveTrains)
        for prop in WAVE_TRAIN_ONLY_PROPERTIES:
            if prop in env:
                result.add(
                    Severity.ERROR,
                    f"Wave property '{prop}' must be inside WaveTrains list, "
                    f"not at Environment level",
                    file=filename, prop=prop,
                )

        # Validate WaveTrains structure if present
        if "WaveTrains" in env:
            self._validate_wave_trains(env["WaveTrains"], result, filename)

        _check_water_depth(env, result, filename)

        # Check for include-based environment (list of includes under Environment)
        if isinstance(env, dict):
            for key, val in env.items():
                if isinstance(val, list) and all(
                    isinstance(item, dict) and "includefile" in item for item in val if isinstance(item, dict)
                ):
                    # This is valid: Environment with nested include files
                    pass

    def _validate_general(self, gen: dict, result: ValidationResult, filename: str) -> None:
        """Validate General section properties."""
        self._check_invalid_properties(gen, result, filename)

    def _validate_wave_trains(self, wave_trains: Any, result: ValidationResult, filename: str) -> None:
        """Validate WaveTrains structure."""
        if not isinstance(wave_trains, list):
            result.add(
                Severity.ERROR,
                f"WaveTrains must be a list, got {type(wave_trains).__name__}",
                file=filename, prop="WaveTrains",
            )
            return

        for idx, train in enumerate(wave_trains):
            if not isinstance(train, dict):
                result.add(
                    Severity.ERROR,
                    f"WaveTrains[{idx}] must be a dict, got {type(train).__name__}",
                    file=filename, prop="WaveTrains",
                )
                continue

            if "Name" not in train:
                result.add(
                    Severity.WARNING,
                    f"WaveTrains[{idx}] is missing 'Name' property",
                    file=filename, prop="WaveTrains",
                )

    def _validate_vessel_types(self, vessel_types: Any, result: ValidationResult, filename: str) -> None:
        """Validate VesselTypes section structure."""
        if not isinstance(vessel_types, list):
            result.add(
                Severity.ERROR,
                f"VesselTypes must be a list, got {type(vessel_types).__name__}",
                file=filename, prop="VesselTypes",
            )
            return

        for idx, vt in enumerate(vessel_types):
            if not isinstance(vt, dict):
                result.add(
                    Severity.ERROR,
                    f"VesselTypes[{idx}] must be a dict",
                    file=filename, prop="VesselTypes",
                )
                continue

            if "Name" not in vt:
                result.add(
                    Severity.WARNING,
                    f"VesselTypes[{idx}] is missing 'Name'",
                    file=filename, prop="VesselTypes",
                )

            for key in (
                "AMDMethod", "ReferenceOrigin", "ReferenceOriginDatumPosition",
                "HydrostaticStiffnessMethod",
                "HydrostaticStiffnessz, HydrostaticStiffnessRx, HydrostaticStiffnessRy",
            ):
                if key in vt:
                    result.add(
                        Severity.ERROR,
                        f"VesselTypes[{idx}] property '{key}' belongs inside Draughts.",
                        file=filename, prop=key,
                    )

            # Check for inline vessel type definition (common mistake)
            if "VesselType" in vt and isinstance(vt.get("VesselType"), dict):
                result.add(
                    Severity.ERROR,
                    f"VesselTypes[{idx}] has nested 'VesselType' dict. "
                    f"VesselType and Vessel definitions must be separate.",
                    file=filename, prop="VesselType",
                )

    def _validate_vessels(self, data: dict, result: ValidationResult, filename: str) -> None:
        """Validate Vessels section and cross-reference VesselTypes."""
        vessels = data.get("Vessels")
        if not isinstance(vessels, list):
            result.add(
                Severity.ERROR,
                f"Vessels must be a list, got {type(vessels).__name__}",
                file=filename, prop="Vessels",
            )
            return

        known_types = _known_names(data, "VesselTypes", result, filename)

        for idx, vessel in enumerate(vessels):
            if not isinstance(vessel, dict):
                result.add(
                    Severity.ERROR,
                    f"Vessels[{idx}] must be a dict",
                    file=filename, prop="Vessels",
                )
                continue

            if "Name" not in vessel:
                result.add(
                    Severity.WARNING,
                    f"Vessels[{idx}] is missing 'Name'",
                    file=filename, prop="Vessels",
                )

            # VesselType reference should be a string, not a dict
            vt_ref = vessel.get("VesselType")
            if isinstance(vt_ref, dict):
                result.add(
                    Severity.ERROR,
                    f"Vessels[{idx}] 'VesselType' must be a string reference, not an inline dict. "
                    f"Define vessel types in VesselTypes section separately.",
                    file=filename, prop="VesselType",
                )
            elif isinstance(vt_ref, str) and known_types and vt_ref not in known_types:
                result.add(
                    Severity.WARNING,
                    f"Vessels[{idx}] references VesselType '{vt_ref}' which is not defined in this file. "
                    f"This is fine if it's defined in an include file.",
                    file=filename, prop="VesselType",
                )

    def _validate_line_types(self, line_types: Any, result: ValidationResult, filename: str) -> None:
        """Validate LineTypes section structure."""
        if not isinstance(line_types, list):
            result.add(
                Severity.ERROR,
                f"LineTypes must be a list, got {type(line_types).__name__}",
                file=filename, prop="LineTypes",
            )
            return

        for idx, lt in enumerate(line_types):
            if not isinstance(lt, dict):
                result.add(
                    Severity.ERROR,
                    f"LineTypes[{idx}] must be a dict",
                    file=filename, prop="LineTypes",
                )
                continue

            if "Name" not in lt:
                result.add(
                    Severity.WARNING,
                    f"LineTypes[{idx}] is missing 'Name'",
                    file=filename, prop="LineTypes",
                )

            self._check_invalid_properties(lt, result, filename)

    def _validate_lines(self, data: dict, result: ValidationResult, filename: str) -> None:
        """Validate Lines records; _line_type_issues checks LineType references."""
        lines = data.get("Lines")
        if not isinstance(lines, list):
            result.add(
                Severity.ERROR,
                f"Lines must be a list, got {type(lines).__name__}",
                file=filename, prop="Lines",
            )
            return

        for section in ("Vessels", "6DBuoys", "3DBuoys", "LineTypes"):
            _known_names(data, section, result, filename)

        for idx, line in enumerate(lines):
            if not isinstance(line, dict):
                result.add(
                    Severity.ERROR,
                    f"Lines[{idx}] must be a dict",
                    file=filename, prop="Lines",
                )
                continue

            if "Name" not in line:
                result.add(
                    Severity.WARNING,
                    f"Lines[{idx}] is missing 'Name'",
                    file=filename, prop="Lines",
                )

            # Validate Connection format
            conn = line.get("Connection")
            if conn is not None and not isinstance(conn, (list, str)):
                result.add(
                    Severity.WARNING,
                    f"Lines[{idx}] 'Connection' should be a list [EndA, EndB] or string",
                    file=filename, prop="Connection",
                )

    # ------------------------------------------------------------------
    # Utility methods
    # ------------------------------------------------------------------

    def _check_singular_section_keys(self, data: dict, result: ValidationResult, filename: str) -> None:
        """Check for common singular-key mistakes (Vessel vs Vessels, etc.)."""
        _SINGULAR_TO_PLURAL = {
            "Vessel": "Vessels",
            "LineType": "LineTypes",
            "VesselType": "VesselTypes",
            "Line": "Lines",
        }
        for singular, plural in _SINGULAR_TO_PLURAL.items():
            if singular in data and plural not in data:
                result.add(
                    Severity.ERROR,
                    f"Found '{singular}:' — OrcaFlex expects '{plural}:' (plural) as the top-level section",
                    file=filename, prop=singular,
                )

    def _check_invalid_properties(self, section: dict, result: ValidationResult, filename: str) -> None:
        """Check a dict for known-invalid property names."""
        for prop in INVALID_PROPERTIES:
            if prop in section:
                result.add(
                    Severity.ERROR,
                    f"Invalid property '{prop}' — this property does not exist in OrcaFlex",
                    file=filename, prop=prop,
                )

    def _check_invalid_properties_recursive(self, data: Any, result: ValidationResult, filename: str) -> None:
        """Recursively check for invalid properties in nested dicts."""
        if isinstance(data, dict):
            self._check_invalid_properties(data, result, filename)
            for value in data.values():
                self._check_invalid_properties_recursive(value, result, filename)
        elif isinstance(data, list):
            for item in data:
                self._check_invalid_properties_recursive(item, result, filename)


def validate_orcaflex_yaml(
    path: Path, *, strict_profile: bool = False, target_orcaflex_version: Any = None,
) -> ValidationResult:
    """Convenience function to validate an OrcaFlex YAML file or directory.

    Args:
        path: Path to a YAML file or directory of YAML files.
        strict_profile: Require unique string keys and strict input shapes.
        target_orcaflex_version: OrcaFlex version that will open the file;
            adds the pre-12.0 turbine text-file check (#4821).

    Returns:
        ValidationResult with issues found.
    """
    validator = OrcaFlexYAMLValidator(
        strict_profile=strict_profile, target_orcaflex_version=target_orcaflex_version,
    )
    if path.is_dir():
        return validator.validate_directory(path)
    return validator.validate_file(path)
