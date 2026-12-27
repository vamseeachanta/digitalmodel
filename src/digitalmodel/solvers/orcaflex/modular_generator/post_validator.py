"""Post-generation cross-builder validation for OrcaFlex models.

Validates that generated model components are internally consistent:
- Lines reference existing vessels and line types
- Winches reference valid vessel or buoy hosts and lines
- Equipment (stinger/tensioner) is positioned coherently with vessel
- No duplicate object names across builders
- No OrcaFlex collection key is written in list style by more than one
  includefile composed into the same master file
"""

from __future__ import annotations

import logging
from dataclasses import dataclass, field
from pathlib import Path
from typing import Any

import yaml

from digitalmodel.common import fast_yaml
from .schema.generic import SECTION_REGISTRY, SINGLETON_SECTIONS
from .starting_shape import StartingShapeNotCertified, check_starting_shape

logger = logging.getLogger(__name__)

# OrcaFlex built-in connection targets that don't need to reference
# a user-defined object.
_BUILTIN_CONNECTIONS = frozenset({
    "Fixed",
    "Anchored",
    "Free",
    "(none)",
    "None",
})

# Named parents shared by line ends and winch connection points. Lines can
# also be targets, but a line cannot connect an end to itself.
_CONNECTABLE_PARENT_SECTIONS = (
    "Vessels", "6DBuoys", "3DBuoys", "Constraints", "Turbines",
)

# OrcaFlex section names that define named objects.
_OBJECT_SECTIONS = (
    "LineTypes",
    "VesselTypes",
    "Vessels",
    "Lines",
    "6DBuoys",
    "3DBuoys",
    "Shapes",
    "Winches",
    "Links",
    "Constraints",
    "FlexJoints",
    "DragChains",
    "Turbines",
    "ClumpTypes",
    "WingTypes",
    "StiffenerTypes",
    "SupportTypes",
    "MorisonElementTypes",
    "AttachedBuoys",
    "MultibodyGroups",
    "P-yModels",
    "WakeModels",
    "FlexJointTypes",
    "DragChainTypes",
)


# Top-level OrcaFlex keys that are recognised but are not name-keyed
# collections: a singleton section, or the master-file include directive.
# Listed so that a legitimate key is not reported as unrecognised.
_NON_COLLECTION_SECTIONS = frozenset(SINGLETON_SECTIONS) | frozenset(
    {
        "General",
        "Environment",
        # Master-file directive rather than a model section.
        "includefile",
        "BaseFile",
    }
)

# Every top-level key this ecosystem recognises.  Union of the two existing
# authorities: ``_OBJECT_SECTIONS`` above and ``SECTION_REGISTRY`` in
# ``schema/generic.py`` (which additionally carries VariableData,
# ExpansionTables and BrowserGroups), plus the non-collection keys.
# ``BuilderRegistry`` is deliberately NOT a source here: it keys on output
# file name, not on collection key.
_KNOWN_TOP_LEVEL_KEYS = (
    frozenset(_OBJECT_SECTIONS)
    | frozenset(SECTION_REGISTRY)
    | _NON_COLLECTION_SECTIONS
)


def _object_name_key(name: Any) -> str:
    """Return a comparison key, preserving source spelling outside lookup.

    Orcina OrcaFlex webhelp, "The model", object names paragraph
    (unversioned, accessed 2026-10-19) specifies case-insensitive names:
    https://www.orcina.com/webhelp/OrcaFlex/Content/html/Themodel.htm
    Stringification matches the registry's handling of numeric YAML names.
    """
    return str(name).casefold()


def _header_column_index(header: Any, column: str) -> int | None:
    """Return the position of ``column`` in a comma-separated table header.

    OrcaFlex text data files write a multi-column table under one key that
    lists its column names separated by commas (Orcina OrcaFlex webhelp,
    "Text data files", unversioned:
    https://www.orcina.com/webhelp/OrcaFlex/Content/html/Textdatafiles.htm).
    Names are trimmed and matched exactly, so ``MidLineConnection`` does not
    match ``Connection``. Returns ``None`` when the column is absent.
    """
    names = [name.strip() for name in str(header).split(",")]
    try:
        return names.index(column)
    except ValueError:
        return None


@dataclass
class ValidationWarning:
    """A single validation finding."""

    level: str  # "error", "warning"
    category: str  # "reference", "duplicate", "wave_type", "coherence", "unrecognised"
    message: str
    file: str = ""
    object_name: str = ""
    # True only for a starting-shape geometry finding on valid data, which a
    # named starting-guess line may downgrade. Data errors never set it.
    certification_only: bool = False


@dataclass
class CollectionCollision:
    """One collection key written in list style by more than one file.

    Attributes:
        key: The OrcaFlex collection key, e.g. ``LineTypes``.
        files: The composed files that each emit *key* in list style, in
            composition order.  The last one wins in OrcaFlex; every
            earlier one is destroyed.
    """

    key: str
    files: list[str]

    def describe(self) -> str:
        """Return a one-line operator-readable statement of the collision."""
        return (
            f"Collection '{self.key}' is written in list style by "
            f"{len(self.files)} composed includefiles: "
            f"{', '.join(self.files)}. A list of '- Name:' entries REPLACES "
            f"the collection in OrcaFlex, so '{self.files[-1]}' silently "
            f"deletes every object written by "
            f"{', '.join(self.files[:-1])}. Write each collection from "
            f"exactly one includefile, or use name-keyed mapping style "
            f"(which patches rather than replaces)."
        )


class CollectionCollisionError(Exception):
    """Raised when composed includefiles destructively overwrite a collection.

    Attributes:
        collisions: Every collision found, not only the first.
    """

    def __init__(self, message: str, collisions: list[CollectionCollision]):
        super().__init__(message)
        self.collisions = collisions


@dataclass
class CollectionScanResult:
    """Outcome of scanning a master file for collection-key collisions.

    Attributes:
        master: The master file scanned.
        composed_files: Resolved includefiles, in composition order.
        emitters: ``key -> [(display_path, style)]`` where *style* is
            ``"list"`` or ``"mapping"``, in composition order.
        unrecognised: ``(display_path, key)`` for every top-level key not
            recognised as an OrcaFlex section.  Surfaced, never ignored.
        collisions: Collection keys emitted in list style more than once.
        warnings: Findings that do not by themselves fail the check
            (unrecognised keys, unreadable or missing includefiles).
    """

    master: Path
    composed_files: list[Path] = field(default_factory=list)
    emitters: dict[str, list[tuple[str, str]]] = field(default_factory=dict)
    unrecognised: list[tuple[str, str]] = field(default_factory=list)
    collisions: list[CollectionCollision] = field(default_factory=list)
    warnings: list[ValidationWarning] = field(default_factory=list)


class PostGenerationValidator:
    """Validates cross-builder consistency of generated OrcaFlex model files."""

    def validate_directory(self, output_dir: Path) -> list[ValidationWarning]:
        """Validate all generated files in a directory for cross-consistency.

        Loads every YAML file under *output_dir* (typically the ``includes/``
        sub-directory) and checks that references between objects are valid.

        Args:
            output_dir: Root output directory or the ``includes/`` sub-directory.

        Returns:
            List of validation warnings/errors found.
        """
        warnings: list[ValidationWarning] = []

        # Load all generated YAML files
        files = self._load_all_yaml(output_dir, warnings)

        if not files:
            warnings.append(
                ValidationWarning(
                    level="warning",
                    category="coherence",
                    message=f"No YAML files found in {output_dir}",
                )
            )
            return warnings

        return warnings + self.validate_data(files)

    # ------------------------------------------------------------------
    # Internal helpers
    # ------------------------------------------------------------------

    def _load_all_yaml(
        self, output_dir: Path, findings: list[ValidationWarning]
    ) -> dict[str, Any]:
        """Load all YAML files in directory.

        Scans *output_dir* for ``*.yml`` / ``*.yaml`` files.  If
        *output_dir* itself has no YAML files but contains an ``includes/``
        sub-directory, that sub-directory is scanned instead.

        Args:
            output_dir: Directory to scan.
            findings: Receives one error per file that cannot be read.

        Returns:
            Dict mapping filename to parsed YAML content (dict).
        """
        result: dict[str, Any] = {}
        search_dir = output_dir

        # If pointed at the root output dir, look inside includes/
        includes_dir = output_dir / "includes"
        if includes_dir.is_dir():
            search_dir = includes_dir

        for yaml_path in sorted(search_dir.iterdir()):
            if yaml_path.suffix.lower() not in (".yml", ".yaml"):
                continue
            if not yaml_path.is_file():
                continue
            try:
                with open(yaml_path, encoding="utf-8") as fh:
                    data = fast_yaml.safe_load(fh)
                if isinstance(data, dict):
                    result[yaml_path.name] = data
            except (yaml.YAMLError, OSError) as exc:
                logger.warning("Failed to load %s: %s", yaml_path.name, exc)
                findings.append(
                    ValidationWarning(
                        level="error",
                        category="coherence",
                        message=f"Cannot read {yaml_path.name}: {exc}",
                        file=yaml_path.name,
                    )
                )

        return result

    def _build_object_registry(
        self, files: dict[str, Any]
    ) -> dict[str, dict[str, str]]:
        """Build dict of {section: {name: source_file}} from all files.

        Args:
            files: Mapping of filename -> parsed YAML dict.

        Returns:
            Nested dict, e.g.::

                {
                    "Vessels": {"FPSO": "06_vessels.yml"},
                    "LineTypes": {"Chain": "04_line_types.yml"},
                }
        """
        registry: dict[str, dict[str, str]] = {}

        for file_name, data in files.items():
            for section in _OBJECT_SECTIONS:
                objects = data.get(section)
                if not objects:
                    continue
                if not isinstance(objects, list):
                    continue
                section_reg = registry.setdefault(section, {})
                for obj in objects:
                    if isinstance(obj, dict) and "Name" in obj:
                        # Stringify names so int/float YAML names
                        # (e.g. buoy named 1) are consistently keyed.
                        section_reg[str(obj["Name"])] = file_name

        return registry

    def _check_line_type_references(
        self,
        files: dict[str, Any],
        defined: dict[str, dict[str, str]],
    ) -> list[ValidationWarning]:
        """Check that Lines reference existing LineTypes.

        Inspects segment table entries for each Line and verifies that the
        referenced LineType name exists in the ``LineTypes`` section.

        Args:
            files: Loaded YAML files.
            defined: Object registry from ``_build_object_registry``.

        Returns:
            List of validation warnings for missing line type references.
        """
        warnings: list[ValidationWarning] = []
        defined_lt = {_object_name_key(n) for n in defined.get("LineTypes", {})}

        if not defined_lt:
            # No line types defined at all; skip check (might be a
            # partial model or the LineTypes file wasn't generated).
            return warnings

        for file_name, data in files.items():
            lines = data.get("Lines")
            if not lines or not isinstance(lines, list):
                continue
            for line_obj in lines:
                if not isinstance(line_obj, dict):
                    continue
                line_name = line_obj.get("Name", "<unknown>")

                # Find the segment table key (varies in header format)
                for key, value in line_obj.items():
                    if "LineType" in str(key) and "Length" in str(key):
                        if not isinstance(value, list):
                            continue
                        for row in value:
                            if isinstance(row, list) and len(row) >= 1:
                                lt_name = row[0]
                                if lt_name and _object_name_key(lt_name) not in defined_lt:
                                    warnings.append(
                                        ValidationWarning(
                                            level="error",
                                            category="reference",
                                            message=(
                                                f"Line '{line_name}' references "
                                                f"LineType '{lt_name}' which is "
                                                f"not defined"
                                            ),
                                            file=file_name,
                                            object_name=line_name,
                                        )
                                    )

        return warnings

    def _check_vessel_references(
        self,
        files: dict[str, Any],
        defined: dict[str, dict[str, str]],
    ) -> list[ValidationWarning]:
        """Check that Line connections reference existing connection targets.

        Inspects scalar and tabular End A / End B connections and checks
        that each target is a connectable object (or a built-in keyword).

        Args:
            files: Loaded YAML files.
            defined: Object registry.

        Returns:
            List of validation warnings for invalid line-end parents.
        """
        warnings: list[ValidationWarning] = []
        valid_targets = {
            _object_name_key(name)
            for section in (*_CONNECTABLE_PARENT_SECTIONS, "Lines")
            for name in defined.get(section, {})
        }

        for file_name, data in files.items():
            lines = data.get("Lines")
            if not lines or not isinstance(lines, list):
                continue
            for line_obj in lines:
                if not isinstance(line_obj, dict):
                    continue
                line_name = line_obj.get("Name", "<unknown>")

                connections = [
                    (end_label, line_obj[key])
                    for key, end_label in (
                        ("EndAConnection", "End A"), ("EndBConnection", "End B")
                    )
                    if key in line_obj
                ]
                # Collect connection rows (multi-column header). The target
                # is read from the column named exactly ``Connection``,
                # wherever it sits; tables without that column are ignored.
                for key, value in line_obj.items():
                    column = _header_column_index(key, "Connection")
                    if column is None or not isinstance(value, list):
                        continue
                    for row_idx, row in enumerate(value):
                        if isinstance(row, list) and len(row) > column:
                            connections.append((
                                "End A" if row_idx == 0 else "End B",
                                row[column],
                            ))
                for end_label, target in connections:
                    self_connection = (
                        isinstance(target, (str, int, float))
                        and target not in _BUILTIN_CONNECTIONS
                        and _object_name_key(target) == _object_name_key(line_name)
                    )
                    # Compare names first: zero and other numbers may name this line.
                    # Containers, including empty ones, are malformed targets.
                    if (
                        not self_connection
                        and not isinstance(target, (list, dict))
                        and not target
                    ):
                        continue
                    # Unrelated numeric targets retain their reference handling.
                    if not self_connection and isinstance(target, (int, float)):
                        continue
                    if (
                        not isinstance(target, str)
                        or self_connection
                        or (
                            target not in _BUILTIN_CONNECTIONS
                            and _object_name_key(target) not in valid_targets
                        )
                    ):
                        warnings.append(
                            ValidationWarning(
                                level="error",
                                category="reference",
                                message=(
                                    f"Line '{line_name}' {end_label} cannot "
                                    f"connect to itself via '{target}'"
                                    if self_connection else
                                    f"Line '{line_name}' {end_label} "
                                    f"connection is a "
                                    f"{type(target).__name__}, not the name "
                                    f"of a defined Vessel, 6D Buoy, 3D Buoy, "
                                    f"Constraint, Turbine, other Line, "
                                    f"or built-in connection"
                                    if isinstance(target, (list, dict)) else
                                    f"Line '{line_name}' {end_label} "
                                    f"references '{target}' which "
                                    f"is not a defined Vessel, 6D Buoy, 3D Buoy, "
                                    f"Constraint, Turbine, other Line, "
                                    f"or built-in connection"
                                ),
                                file=file_name,
                                object_name=line_name,
                            )
                        )

        return warnings

    def _check_winch_references(
        self,
        files: dict[str, Any],
        defined: dict[str, dict[str, str]],
    ) -> list[ValidationWarning]:
        """Check native winch connection points and legacy host/line pairs.

        Args:
            files: Loaded YAML files.
            defined: Object registry.

        Returns:
            List of validation warnings for invalid winch references.
        """
        warnings: list[ValidationWarning] = []
        defined_hosts = {
            _object_name_key(name)
            for section in ("Vessels", "6DBuoys", "3DBuoys")
            for name in defined.get(section, {})
        }
        defined_lines = {_object_name_key(n) for n in defined.get("Lines", {})}
        # Winch connection objects: hosts, constraints, turbines and line points.
        # Winches, shapes, links and other non-connectable objects are excluded.
        defined_targets = defined_lines | {
            _object_name_key(name)
            for section in _CONNECTABLE_PARENT_SECTIONS
            for name in defined.get(section, {})
        }

        for file_name, data in files.items():
            winches = data.get("Winches")
            if not winches or not isinstance(winches, list):
                continue
            for winch_obj in winches:
                if not isinstance(winch_obj, dict):
                    continue
                winch_name = winch_obj.get("Name", "<unknown>")
                points = winch_obj.get(
                    "Connection, ConnectionX, ConnectionY, ConnectionZ, ConnectionzRelativeTo", []
                )
                for point in points if isinstance(points, list) else []:
                    # Native winches can run through multiple hosts or line points
                    # in either order. Only line points specify an arc-length origin.
                    if not isinstance(point, list) or not point:
                        continue
                    target = point[0]
                    if str(target) in _BUILTIN_CONNECTIONS:
                        continue
                    targets = defined_targets
                    if len(point) == 5 and point[4] in ("End A", "End B"):
                        targets = defined_lines
                    if _object_name_key(target) not in targets:
                        warnings.append(ValidationWarning(
                            level="error", category="reference", file=file_name,
                            object_name=winch_name,
                            message=f"Winch '{winch_name}' has no matching connection target '{target}'",
                        ))
                connection = winch_obj.get("Connection")
                if not isinstance(connection, list):
                    continue
                # Connection is typically [host_name, line_name]
                if len(connection) >= 1 and connection[0]:
                    host_ref = connection[0]
                    if _object_name_key(host_ref) not in defined_hosts:
                        warnings.append(
                            ValidationWarning(
                                level="error",
                                category="reference",
                                message=(
                                    f"Winch '{winch_name}' references "
                                    f"vessel or buoy '{host_ref}' which is "
                                    f"not defined"
                                ),
                                file=file_name,
                                object_name=winch_name,
                            )
                        )
                if len(connection) >= 2 and connection[1]:
                    line_ref = connection[1]
                    if _object_name_key(line_ref) not in defined_lines:
                        warnings.append(
                            ValidationWarning(
                                level="error",
                                category="reference",
                                message=(
                                    f"Winch '{winch_name}' references "
                                    f"line '{line_ref}' which is "
                                    f"not defined"
                                ),
                                file=file_name,
                                object_name=winch_name,
                            )
                        )

        return warnings

    def _check_connection_targets(
        self,
        files: dict[str, Any],
        defined: dict[str, dict[str, str]],
    ) -> list[ValidationWarning]:
        """Check EndA/EndB connections reference valid objects or built-ins.

        This is a broader check than ``_check_vessel_references`` since
        it also validates connections in Winches, Links, Constraints,
        and other object types that have Connection fields.

        Args:
            files: Loaded YAML files.
            defined: Object registry.

        Returns:
            List of validation warnings for invalid connection targets.
        """
        warnings: list[ValidationWarning] = []

        # Build object lookup keys; built-in keywords are checked separately.
        all_names: set[str] = set()
        for section_names in defined.values():
            all_names.update(_object_name_key(n) for n in section_names)

        for file_name, data in files.items():
            # Check Links
            links = data.get("Links")
            if links and isinstance(links, list):
                for link_obj in links:
                    if not isinstance(link_obj, dict):
                        continue
                    link_name = link_obj.get("Name", "<unknown>")
                    for header, rows in link_obj.items():
                        index = _header_column_index(header, "Connection")
                        if index is None or not isinstance(rows, list):
                            continue
                        for row in rows:
                            if isinstance(row, list):
                                if index >= len(row):
                                    continue
                                target = row[index]
                            else:
                                target = row
                            if (
                                target
                                and isinstance(target, str)
                                and target not in _BUILTIN_CONNECTIONS
                                and _object_name_key(target) not in all_names
                            ):
                                warnings.append(
                                    ValidationWarning(
                                        level="error",
                                        category="reference",
                                        message=(
                                            f"Link '{link_name}' references "
                                            f"'{target}' which is not defined"
                                        ),
                                        file=file_name,
                                        object_name=link_name,
                                    )
                                )

            # Check Constraints
            constraints = data.get("Constraints")
            if constraints and isinstance(constraints, list):
                for constraint_obj in constraints:
                    if not isinstance(constraint_obj, dict):
                        continue
                    c_name = constraint_obj.get("Name", "<unknown>")
                    for conn_key in (
                        "InFrameConnection",
                        "OutFrameConnection",
                        "Connection",
                    ):
                        target = constraint_obj.get(conn_key)
                        if (
                            target
                            and isinstance(target, str)
                            and target not in _BUILTIN_CONNECTIONS
                            and _object_name_key(target) not in all_names
                        ):
                            warnings.append(
                                ValidationWarning(
                                    level="error",
                                    category="reference",
                                    message=(
                                        f"Constraint '{c_name}' {conn_key} "
                                        f"references '{target}' which is "
                                        f"not defined"
                                    ),
                                    file=file_name,
                                    object_name=c_name,
                                )
                            )

        return warnings

    # ------------------------------------------------------------------
    # Convenience: validate from in-memory data (for testing)
    # ------------------------------------------------------------------

    def validate_data(
        self, files: dict[str, dict[str, Any]]
    ) -> list[ValidationWarning]:
        """Validate from in-memory file data (no filesystem access).

        This is the same as ``validate_directory`` but accepts pre-loaded
        YAML data.  Useful for unit testing.

        Args:
            files: Dict mapping filename -> parsed YAML dict.

        Returns:
            List of validation warnings/errors.
        """
        warnings: list[ValidationWarning] = []

        defined_objects = self._build_object_registry(files)

        warnings.extend(self._check_starting_shapes(files))
        warnings.extend(self._check_line_type_references(files, defined_objects))
        warnings.extend(self._check_vessel_references(files, defined_objects))
        warnings.extend(self._check_winch_references(files, defined_objects))
        warnings.extend(self._check_duplicate_names_from_files(files))
        warnings.extend(self._check_wave_types(files))
        warnings.extend(self._check_connection_targets(files, defined_objects))
        warnings.extend(self._check_support_type_references(files, defined_objects))

        return warnings

    @staticmethod
    def _check_starting_shapes(files: dict[str, Any]) -> list[ValidationWarning]:
        findings = []
        units = [data["General"]["UnitsSystem"] for data in files.values()
                 if isinstance(data.get("General"), dict) and "UnitsSystem" in data["General"]]
        for filename, data in files.items():
            lines = data.get("Lines", [])
            if isinstance(lines, dict):
                entries = lines.items()
            elif isinstance(lines, list):
                entries = ((line.get("Name", "<unknown>"), line) for line in lines
                           if isinstance(line, dict))
            else:
                continue
            for name, line in entries:
                if not isinstance(line, dict) or line.get("StaticsStep1") != "User specified":
                    continue
                try:
                    if not units or any(unit != "SI" for unit in units):
                        raise ValueError("SI length units not established")
                    check_starting_shape(line)
                except (ValueError, OverflowError) as exc:
                    findings.append(ValidationWarning(
                        level="error", category="starting_shape", file=filename,
                        object_name=str(name), message=f"Line '{name}': {exc}",
                        certification_only=isinstance(exc, StartingShapeNotCertified),
                    ))
        return findings

    def _check_support_type_references(
        self,
        files: dict[str, Any],
        defined: dict[str, dict[str, str]],
    ) -> list[ValidationWarning]:
        """Check that every support names a defined support type (#4954).

        Supports are read from a ``Supports`` list of mappings and from a
        table whose comma-separated header has a ``SupportType`` column, on
        any named object (vessels, 6D buoys and others).
        """
        warnings: list[ValidationWarning] = []
        defined_types = {_object_name_key(n) for n in defined.get("SupportTypes", {})}
        # OrcaFlex also writes collections name-keyed: ``New: <name>`` and a
        # ``<name>:`` block (route A stern-chute model); the registry reads
        # list-style collections only.
        for data in files.values():
            mapping = data.get("SupportTypes")
            if isinstance(mapping, dict):
                defined_types.update(
                    _object_name_key(n) for n in self._mapping_style_names(mapping)
                )

        for file_name, data in files.items():
            for section, objects in data.items():
                if section == "SupportTypes" or not isinstance(objects, list):
                    continue
                for obj in objects:
                    if not isinstance(obj, dict):
                        continue
                    obj_name = str(obj.get("Name", "<unknown>"))
                    for support_type in self._support_types_named(obj):
                        if _object_name_key(support_type) in defined_types:
                            continue
                        warnings.append(
                            ValidationWarning(
                                level="error",
                                category="reference",
                                message=(
                                    f"{section} '{obj_name}' has a support with "
                                    f"SupportType '{support_type}' which is not defined"
                                ),
                                file=file_name,
                                object_name=obj_name,
                            )
                        )
        return warnings

    @staticmethod
    def _mapping_style_names(mapping: dict[str, Any]) -> list[str]:
        """Object names of a name-keyed collection: the ``New`` entries and
        every key whose value is an object block."""
        names: list[str] = []
        new = mapping.get("New")
        if isinstance(new, list):
            names.extend(str(n) for n in new)
        elif new is not None:
            names.append(str(new))
        names.extend(
            str(key) for key, value in mapping.items()
            if key != "New" and isinstance(value, dict)
        )
        return names

    @staticmethod
    def _support_types_named(obj: dict[str, Any]) -> list[str]:
        """Support type names used by the supports of one object."""
        names: list[str] = []
        supports = obj.get("Supports")
        if isinstance(supports, list):
            names.extend(
                str(row["SupportType"]) for row in supports
                if isinstance(row, dict) and row.get("SupportType")
            )
        for key, rows in obj.items():
            if "," not in str(key) or not isinstance(rows, list):
                continue
            index = _header_column_index(key, "SupportType")
            if index is None:
                continue
            names.extend(
                str(row[index]) for row in rows
                if isinstance(row, list) and len(row) > index and row[index]
            )
        return names

    def _check_duplicate_names_from_files(
        self, files: dict[str, Any]
    ) -> list[ValidationWarning]:
        """Reject reused names across list-style object collections.

        Native names are unique and case-insensitive, including type objects:
        https://www.orcina.com/webhelp/OrcaFlex/Content/html/Datafields.htm
        https://www.orcina.com/webhelp/OrcaFlex/Content/html/Themodel.htm
        """
        warnings: list[ValidationWarning] = []
        seen: dict[str, list[str]] = {}
        display_names: dict[str, str] = {}
        for file_name, data in files.items():
            for section in _OBJECT_SECTIONS:
                objects = data.get(section)
                if not isinstance(objects, list):
                    continue
                for obj in objects:
                    if isinstance(obj, dict) and "Name" in obj:
                        name = str(obj["Name"])
                        key = name.casefold()
                        display_names.setdefault(key, name)
                        seen.setdefault(key, []).append(f"{file_name}:{section}")
        for key, sources in seen.items():
            name = display_names[key]
            if len(sources) > 1:
                warnings.append(ValidationWarning(
                    level="error", category="duplicate",
                    message=f"Duplicate object name '{name}' found in: {', '.join(sources)}",
                    object_name=name,
                ))
        return warnings

    def _check_wave_types(self, files: dict[str, Any]) -> list[ValidationWarning]:
        """Reject the known native-invalid still-water selector."""
        warnings: list[ValidationWarning] = []
        for file_name, data in files.items():
            environment = data.get("Environment")
            if not isinstance(environment, dict):
                continue
            trains = environment.get("WaveTrains", [])
            if not isinstance(trains, list):
                continue
            for train in trains:
                if not isinstance(train, dict):
                    continue
                if str(train.get("WaveType", "")).strip().casefold() == "no waves":
                    warnings.append(ValidationWarning(
                        level="error", category="wave_type", file=file_name,
                        object_name=str(train.get("Name", "")),
                        message="Unsupported WaveType 'No waves'; use zero-height Airy for still water",
                    ))
        return warnings

    # ------------------------------------------------------------------
    # Collection-key collision (destructive list-style overwrite)
    # ------------------------------------------------------------------

    def check_collection_collisions(
        self, master_path: Path | str, *, raise_on_collision: bool = True
    ) -> CollectionScanResult:
        """Check a master file for destructive collection-key collisions.

        See the module-level :func:`check_collection_collisions` for the
        full contract.  This method exists so callers already holding a
        validator instance need not import the function separately.

        Args:
            master_path: Master file that composes the includefiles.
            raise_on_collision: Fail closed when a collision is found.

        Returns:
            The scan result.

        Raises:
            CollectionCollisionError: On collision, unless
                *raise_on_collision* is False.
        """
        return check_collection_collisions(
            master_path, raise_on_collision=raise_on_collision
        )


# ----------------------------------------------------------------------
# Collection-key collision check
# ----------------------------------------------------------------------
#
# OrcaFlex text data files encode a collection two ways, with different
# semantics (Orcina webhelp, "Text data files: Examples of setting data"):
#
#   LineTypes:            <- name-keyed MAPPING: patches the collection
#     Chain_84mm_R4:
#       OD: 0.084
#
#   LineTypes:            <- LIST: REPLACES the collection; anything not
#     - Name: Chain        listed is deleted
#       OD: 0.084
#
# The generator emits list style, which is correct for authoring but safe
# only while each collection is written by exactly one includefile.  Two
# composed includefiles emitting the same key in list style means the later
# one silently deletes the earlier one's objects, and OrcaFlex raises
# nothing.  This check makes that condition fail closed.


def _iter_includefile_refs(data: Any) -> list[str]:
    """Collect ``includefile`` references in document order.

    Walks the parsed document because OrcaFlex accepts the directive at the
    top level (a list of ``- includefile:`` entries, the shape the
    generator writes) and nested inside mappings.

    Implemented here rather than reusing
    ``modular_input_validation.utils.extract_includefiles`` because
    importing that package executes its ``__init__``, which imports
    ``OrcFxAPI`` at module scope.  This validator must stay importable
    without a licensed solver installation.

    Args:
        data: Parsed YAML document.

    Returns:
        Include references as written, in document order.
    """
    refs: list[str] = []

    def traverse(node: Any) -> None:
        if isinstance(node, dict):
            for key, value in node.items():
                if key == "includefile" and isinstance(value, str):
                    refs.append(value)
                else:
                    traverse(value)
        elif isinstance(node, list):
            for item in node:
                traverse(item)

    traverse(data)
    return refs


def _display_path(path: Path, base: Path) -> str:
    """Render *path* relative to *base* with forward slashes when possible.

    Args:
        path: Path to render.
        base: Directory to render relative to (the master file's parent).

    Returns:
        A stable, operator-readable path string.
    """
    try:
        return path.relative_to(base).as_posix()
    except ValueError:
        return str(path)


def _load_yaml_document(path: Path) -> tuple[Any, str | None]:
    """Load a single YAML document.

    Args:
        path: File to load.

    Returns:
        Tuple of (parsed document or None, error message or None).
    """
    try:
        with open(path, encoding="utf-8") as fh:
            return fast_yaml.safe_load(fh), None
    except (yaml.YAMLError, OSError) as exc:
        return None, str(exc)


def _compose(
    master_path: Path, base: Path
) -> tuple[list[tuple[Path, Any]], list[ValidationWarning]]:
    """Resolve the includefiles a master composes, in composition order.

    Nested includes are followed depth-first at the point of reference,
    which is the order OrcaFlex applies them.  A file already composed is
    not revisited, so an include cycle terminates.

    Args:
        master_path: The master file.
        base: Directory used to render paths in findings.

    Returns:
        Tuple of (list of (resolved path, parsed document), warnings).
    """
    composed: list[tuple[Path, Any]] = []
    warnings: list[ValidationWarning] = []
    seen: set[Path] = {master_path}

    def walk(parent: Path, data: Any) -> None:
        for ref in _iter_includefile_refs(data):
            ref_path = Path(ref)
            resolved = (
                ref_path
                if ref_path.is_absolute()
                else (parent.parent / ref_path)
            )
            try:
                resolved = resolved.resolve()
            except OSError:  # pragma: no cover - platform dependent
                resolved = resolved.absolute()

            if resolved in seen:
                warnings.append(
                    ValidationWarning(
                        level="warning",
                        category="coherence",
                        message=(
                            f"Includefile '{ref}' is composed more than once "
                            f"(referenced from "
                            f"'{_display_path(parent, base)}'); the repeat "
                            f"is not re-scanned"
                        ),
                        file=_display_path(parent, base),
                    )
                )
                continue
            seen.add(resolved)

            if not resolved.is_file():
                warnings.append(
                    ValidationWarning(
                        level="error",
                        category="reference",
                        message=(
                            f"Includefile '{ref}' referenced from "
                            f"'{_display_path(parent, base)}' does not exist"
                        ),
                        file=_display_path(parent, base),
                    )
                )
                continue

            child, error = _load_yaml_document(resolved)
            if error is not None:
                warnings.append(
                    ValidationWarning(
                        level="error",
                        category="coherence",
                        message=(
                            f"Includefile '{_display_path(resolved, base)}' "
                            f"could not be parsed: {error}"
                        ),
                        file=_display_path(resolved, base),
                    )
                )
                continue

            composed.append((resolved, child))
            walk(resolved, child)

    master_data, master_error = _load_yaml_document(master_path)
    if master_error is not None:
        warnings.append(
            ValidationWarning(
                level="error",
                category="coherence",
                message=(
                    f"Master file '{_display_path(master_path, base)}' could "
                    f"not be parsed: {master_error}"
                ),
                file=_display_path(master_path, base),
            )
        )
        return composed, warnings

    walk(master_path, master_data)
    return composed, warnings


def check_collection_collisions(
    master_path: Path | str, *, raise_on_collision: bool = True
) -> CollectionScanResult:
    """Fail closed when composed includefiles destructively overwrite a collection.

    Takes a master file rather than generator state, so it validates a
    hand-edited ``includes/`` directory that never passed through the
    generator — the case most likely to trigger the defect.

    A collection key emitted in **list** style by more than one composed
    includefile is a collision: OrcaFlex applies a list as a replacement,
    so the last file silently deletes the objects written by the earlier
    ones.  Mapping-style repeats are legitimate and do not fire, because a
    name-keyed mapping patches the collection.

    Any top-level key not recognised as an OrcaFlex section is recorded in
    ``result.unrecognised`` and as a ``ValidationWarning``, so an unknown
    key cannot pass silently.

    Args:
        master_path: Master file that composes the includefiles.
        raise_on_collision: When True (the default) a collision raises.
            Set False to inspect the result instead, e.g. to report every
            finding at once.

    Returns:
        A :class:`CollectionScanResult` describing the composition.

    Raises:
        CollectionCollisionError: A collection key is written in list style
            by more than one composed includefile.
    """
    master = Path(master_path)
    base = master.parent

    composed, warnings = _compose(master, base)

    result = CollectionScanResult(master=master, warnings=list(warnings))
    result.composed_files = [path for path, _ in composed]

    for path, data in composed:
        display = _display_path(path, base)
        if not isinstance(data, dict):
            # A composed file that is not a mapping defines no sections.
            continue
        for key, value in data.items():
            if not isinstance(key, str):
                continue
            if isinstance(value, list):
                style = "list"
            elif isinstance(value, dict):
                style = "mapping"
            else:
                # Scalar or null: defines no collection.
                continue
            result.emitters.setdefault(key, []).append((display, style))

            if key not in _KNOWN_TOP_LEVEL_KEYS:
                result.unrecognised.append((display, key))
                result.warnings.append(
                    ValidationWarning(
                        level="warning",
                        category="unrecognised",
                        message=(
                            f"Top-level key '{key}' in '{display}' is not a "
                            f"recognised OrcaFlex section. It is not covered "
                            f"by the collection-collision check; confirm it "
                            f"is intended and, if it is a collection, add it "
                            f"to the known-section set"
                        ),
                        file=display,
                        object_name=key,
                    )
                )

    # The collision rule keys on style, not on section classification: a
    # list REPLACES whatever the key names, recognised or not.
    for key, entries in result.emitters.items():
        list_emitters = [name for name, style in entries if style == "list"]
        if len(list_emitters) > 1:
            result.collisions.append(
                CollectionCollision(key=key, files=list_emitters)
            )

    if result.collisions and raise_on_collision:
        raise CollectionCollisionError(
            "Destructive collection-key collision in "
            f"'{_display_path(master, base)}': "
            + " ".join(collision.describe() for collision in result.collisions),
            result.collisions,
        )

    return result
