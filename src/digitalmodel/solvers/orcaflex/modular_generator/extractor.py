"""Extract spec.yml-compatible dicts from native OrcaFlex YAML files.

Monolithic OrcaFlex YAML files are exported by OrcFxAPI (.dat -> .yml) as
multi-document YAML with ``---`` separators. This module converts them into
a dict structure that can be loaded into ``ProjectInputSpec``. For generic
models written by ModularModelGenerator, use GeneratedModelExtractor on
the generated master.yml instead.

Usage::

    from pathlib import Path
    from digitalmodel.solvers.orcaflex.modular_generator.extractor import (
        MonolithicExtractor,
    )

    extractor = MonolithicExtractor(Path("model.yml"))
    spec_dict = extractor.extract()
"""

from __future__ import annotations

import re
from collections.abc import Iterator
from pathlib import Path
from typing import Any

from digitalmodel.common import fast_yaml, validate

from ..yaml_utils import OrcaFlexLoader, model_direction, read_compound_table
from .schema.environment import (
    NONLINEAR_MODEL, SPECTRAL_WAVE_TYPES, NonlinearSoil, native_wave_type,
    require_si_soil_units,
)
from .schema.generic import (
    FIELD_TO_SECTION,
    SECTION_REGISTRY,
    SINGLETON_SECTIONS,
    TYPED_FIELD_MAP,
)

# Reverse map: OrcaFlex YAML section key -> spec field name
SECTION_TO_FIELD: dict[str, str] = {v: k for k, v in FIELD_TO_SECTION.items()}

# Reverse map: OrcaFlex YAML key -> typed field name
ORCAFLEX_TO_TYPED: dict[str, str] = {v: k for k, v in TYPED_FIELD_MAP.items()}

# Keys extracted into the simulation section (excluded from general_properties)
_SIMULATION_KEYS = {"StageDuration", "ImplicitConstantTimeStep", "NorthDirection"}

# OrcaFlex YAML uses "VariableData" with sub-categories, but the generic
# schema uses "VariableDataSources" as a flat list section. Map both forms
# so the extractor can handle either key.
_VARIABLE_DATA_YAML_KEY = "VariableData"
_VARIABLE_DATA_SCHEMA_KEY = "VariableData"

# OrcaFlex section name aliases: YAML export names may differ from API names.
# The key is the canonical SINGLETON_SECTIONS key; values are fallback names.
_SECTION_ALIASES: dict[str, list[str]] = {
    "FrictionCoefficients": ["SolidFrictionCoefficients"],
    "Groups": ["BrowserGroups"],
}


def _sanitize_name(raw: str) -> str:
    """Convert a filename stem to a snake_case identifier.

    Replaces spaces, hyphens, and runs of non-alphanumeric characters with
    underscores, then collapses consecutive underscores and strips edges.

    Args:
        raw: The raw string to sanitize (typically a filename stem).

    Returns:
        A cleaned snake_case string.
    """
    cleaned = re.sub(r"[^a-zA-Z0-9]+", "_", raw)
    cleaned = re.sub(r"_+", "_", cleaned)
    return cleaned.strip("_").lower()


def _topo_sort_groups(structure: dict[str, str]) -> dict[str, str]:
    """Topologically sort Groups.Structure so parents precede children.

    OrcFxAPI.SaveData() alphabetically sorts group entries, but OrcaFlex
    requires parent groups to be defined before any child references them.

    Args:
        structure: Dict mapping group name -> parent name.

    Returns:
        New dict with the same entries, ordered parent-first.
    """
    if not structure:
        return structure

    # Build child -> parent mapping and collect all unique names
    all_names = set(structure.keys())
    ordered: list[str] = []
    visited: set[str] = set()

    def _visit(name: str) -> None:
        if name in visited or name not in all_names:
            return
        visited.add(name)
        # Visit parent first (if it's also a group entry)
        parent = structure.get(name)
        if parent and parent in all_names:
            _visit(parent)
        ordered.append(name)

    for name in structure:
        _visit(name)

    return {name: structure[name] for name in ordered}


# Native names for one quantity. OrcaFlex reads a text data file line by
# line into one model (Orcina, Text data files), so a later document's value
# replaces an earlier value spelled with another name.
_EQUIVALENT_NAMES = (
    {"WaterDepth", "SeabedOriginDepth"},
    {"CurrentMethod", "VerticalCurrentVariationMethod"},
)


def _property_identity(key: str):
    """One identity per quantity: alias groups, and compound keys by column set."""
    if not isinstance(key, str):
        return key
    for names in _EQUIVALENT_NAMES:
        if key in names:
            return frozenset(names)
    if "," in key:
        return frozenset(name.strip() for name in key.split(","))
    return key


def _assign_in_order(section: dict, update: dict) -> None:
    """Apply a later document's section, dropping equivalent earlier spellings."""
    for key, value in update.items():
        identity = _property_identity(key)
        for earlier in [k for k in section if k != key and _property_identity(k) == identity]:
            del section[earlier]
        section[key] = value


class MonolithicExtractor:
    """Extract a spec.yml-compatible dict from a monolithic OrcaFlex YAML.

    The extractor reads a multi-document OrcaFlex YAML file, merges all
    documents into a single dict, and maps the OrcaFlex-native keys into
    the ``ProjectInputSpec`` schema structure.

    Attributes:
        yaml_path: Path to the monolithic OrcaFlex YAML file.
    """

    def __init__(self, yaml_path: Path) -> None:
        self.yaml_path = Path(yaml_path)
        self._raw: dict[str, Any] = self._load_yaml()

    def extract(self) -> dict[str, Any]:
        """Extract a spec-compatible dict from the loaded YAML.

        Returns:
            Dict with ``metadata``, ``environment``, ``simulation``, and
            ``generic`` keys suitable for ``ProjectInputSpec(**result)``.
        """
        return {
            "metadata": self._extract_metadata(),
            "environment": self._extract_environment(),
            "simulation": self._extract_simulation(),
            "generic": self._extract_generic_model(),
        }

    # ------------------------------------------------------------------
    # YAML loading
    # ------------------------------------------------------------------

    def _load_yaml(self) -> dict[str, Any]:
        """Load a multi-document OrcaFlex YAML, merging all documents.

        OrcaFlex exports may use ``---`` separators to split sections
        across documents. The first document usually contains everything,
        but subsequent documents are merged in to handle split files.

        Returns:
            A single merged dict of all YAML documents.

        Raises:
            FileNotFoundError: If the YAML file does not exist.
            yaml.YAMLError: If the file cannot be parsed.
        """
        try:
            text = self.yaml_path.read_text(encoding="utf-8-sig")
        except UnicodeDecodeError:
            text = self.yaml_path.read_text(encoding="latin-1")
        merged: dict[str, Any] = {}
        for doc in fast_yaml.safe_load_all(text):
            if isinstance(doc, dict):
                for section, data in doc.items():
                    if isinstance(data, dict) and isinstance(merged.get(section), dict):
                        _assign_in_order(merged[section], data)
                    else:
                        merged[section] = data
        return merged

    def _general(self) -> dict[str, Any]:
        """The General section; a blank ``General:`` holds no data."""
        general = self._raw.get("General")
        if general is None or general == "":
            return {}
        if not isinstance(general, dict):
            raise ValueError("General must be a mapping")
        return general

    # ------------------------------------------------------------------
    # Metadata
    # ------------------------------------------------------------------

    def _extract_metadata(self) -> dict[str, Any]:
        """Build metadata from the source filename.

        Returns:
            Dict with ``name``, ``description``, ``structure``,
            ``operation``, and ``project`` keys.
        """
        stem = self.yaml_path.stem
        return {
            "name": _sanitize_name(stem),
            "description": f"Extracted from {self.yaml_path.name}",
            "structure": "generic",
            "operation": "generic",
            "project": "model_library",
        }

    # ------------------------------------------------------------------
    # Environment
    # ------------------------------------------------------------------

    def _extract_environment(self) -> dict[str, Any]:
        """Map OrcaFlex Environment keys to the environment schema.

        Captures ALL raw Environment properties into ``raw_properties`` for
        round-trip fidelity.  The typed schema fields (water, seabed, waves,
        current, wind) are also populated from specific keys so the spec
        remains human-readable.

        Returns:
            Dict compatible with the ``Environment`` Pydantic model.
        """
        env = dict(self._raw.get("Environment", {}))
        if (env.get("MultipleCurrentDataCanBeDefined") in (True, "Yes")
                or "ActiveCurrent" in env or "SelectedCurrent" in env):
            raise ValueError("Multiple current sets cannot be extracted safely")
        if "CurrentMethod" in env:
            env["VerticalCurrentVariationMethod"] = env.pop("CurrentMethod")

        result: dict[str, Any] = {
            "water": self._extract_water(env),
            "seabed": self._extract_seabed(env),
        }

        waves = self._extract_waves(env)
        if waves:
            result["waves"] = waves

        current = self._extract_current(env)
        if current:
            result["current"] = current

        wind = self._extract_wind(env)
        if wind:
            result["wind"] = wind

        # Capture ALL raw OrcaFlex Environment properties for pass-through.
        # The EnvironmentBuilder uses this as a base layer, overlaying
        # spec-derived values on top.
        if env:
            result["raw_properties"] = dict(env)

        return result

    def _extract_water(self, env: dict[str, Any]) -> dict[str, Any]:
        """Extract water properties from the Environment section.

        OrcaFlex uses ``WaterDepth`` (or ``SeabedOriginDepth`` in some
        versions) for the depth value. A model with neither is refused: the
        former 100 m default had no source and changed every depth-dependent
        result of the extracted spec (#4954).
        """
        depth = env.get("WaterDepth")
        if depth is None:
            depth = env.get("SeabedOriginDepth")
        if depth is None:
            raise ValueError(
                f"{self.yaml_path.name}: the Environment has neither WaterDepth nor "
                "SeabedOriginDepth; the water depth is not established, so no spec "
                "is extracted (#4954)"
            )
        if isinstance(depth, bool):
            raise ValueError("Water depth cannot be boolean")
        density = env.get("Density", 1.025)
        return {
            "depth": depth,
            "density": density,
        }

    def _extract_seabed(self, env: dict[str, Any]) -> dict[str, Any]:
        """Extract seabed properties from the Environment section."""
        if env.get("SeabedModel") == NONLINEAR_MODEL:
            require_si_soil_units(self._raw.get("General") or {})
            return {
                "slope": env.get("SeabedSlope", 0.0),
                "stiffness": {"shear": env.get("SeabedShearStiffness")},
                "nonlinear_soil": {
                    name: env.get(field.serialization_alias)
                    for name, field in NonlinearSoil.model_fields.items()
                },
            }
        normal = env.get("SeabedNormalStiffness", 100.0)
        shear = env.get("SeabedShearStiffness", 100.0)
        slope = env.get("SeabedSlope", 0.0)
        return {
            "slope": slope,
            "stiffness": {
                "normal": normal,
                "shear": shear,
            },
        }

    def _extract_waves(self, env: dict[str, Any]) -> dict[str, Any] | None:
        """Extract wave parameters from ALL wave trains, if present.

        Each raw wave train is mapped into a typed train dict so multi-train
        models (e.g. wind sea + swell) round-trip with the same number of
        trains.  Missing-key checks use explicit ``is None`` tests so that
        legitimate zero values (e.g. ``WaveHs: 0``) are preserved.
        """
        wave_trains = env.get("WaveTrains")
        if wave_trains is None:
            return None
        if not isinstance(wave_trains, list):
            raise ValueError("WaveTrains must be a list of mappings")

        trains: list[dict[str, Any]] = []
        for wt in wave_trains:
            if not isinstance(wt, dict):
                raise ValueError("Each WaveTrains entry must be a mapping")
            trains.append(self._extract_wave_train(wt))

        return {"trains": trains} if trains else None

    def _extract_wave_train(self, wt: dict[str, Any]) -> dict[str, Any]:
        """Map a single raw OrcaFlex wave train dict to typed train fields."""
        train: dict[str, Any] = {}

        name = wt.get("Name")
        if name is not None:
            train["name"] = name

        wave_type = wt.get("WaveType")
        if wave_type is not None:
            train["type"] = wave_type

        height = wt.get("WaveHs")
        if height is None:
            height = wt.get("WaveHeight")
        if height is not None:
            train["height"] = height

        # Spectral trains keep the meaning of their period (#4954): WaveTz is
        # carried as tz (preferred when both are exported, as the generator
        # wrote Tz before), WaveTp as tp; regular trains carry WavePeriod.
        spectral = (
            isinstance(wave_type, str)
            and native_wave_type(wave_type) in SPECTRAL_WAVE_TYPES
        )
        if spectral and wt.get("WaveTz") is not None:
            train["tz"] = wt["WaveTz"]
        elif spectral and wt.get("WaveTp") is not None:
            train["tp"] = wt["WaveTp"]
        elif not spectral and wt.get("WavePeriod") is not None:
            train["period"] = wt["WavePeriod"]

        direction = wt.get("WaveDirection")
        if direction is not None:
            train["direction"] = model_direction(direction, self._general().get("NorthDirection"))

        # Only capture gamma when it fits the typed schema range (1 < g <= 7).
        # Real exports can carry values outside it (e.g. WaveGamma: 1 in
        # docs/domains/orcaflex/structures/mudmat/SUT_MM_SZ.yml); those are
        # preserved via the raw_properties base layer instead.
        gamma = wt.get("WaveGamma")
        if isinstance(gamma, (int, float)) and 1 < gamma <= 7:
            train["gamma"] = gamma

        return train

    def _extract_current(self, env: dict[str, Any]) -> dict[str, Any] | None:
        """Extract current parameters from the Environment section.

        The native mapping can supply a nonnegative speed and finite direction.
        Profile rows require finite nonnegative depths and factors. Rotation
        is a finite signed angle in degrees, defaulting to zero when omitted.
        """
        power = env.get("VerticalCurrentVariationMethod") == "Power law"
        speed_key = "CurrentSpeedAtSurface" if power else "RefCurrentSpeed"

        result: dict[str, Any] = {}
        if speed_key in env:
            result["speed"] = validate.non_negative(speed_key, env[speed_key])
        if "RefCurrentDirection" in env:
            result["direction"] = model_direction(
                validate.finite("RefCurrentDirection", env["RefCurrentDirection"]),
                self._general().get("NorthDirection"),
            )

        # Extract current profile from multi-column key
        profile_key = "CurrentDepth, CurrentFactor, CurrentRotation"
        fields = set(profile_key.split(", "))
        if any(name.strip() in fields for key in env if isinstance(key, str) for name in key.split(",")):
            key, columns, rows = read_compound_table(env, {"CurrentDepth", "CurrentFactor"})
            canonical = []
            for row in rows:
                cells = dict(zip(columns, row))
                rotation = cells.get("CurrentRotation", 0)
                validate.non_negative("CurrentDepth", cells["CurrentDepth"])
                validate.non_negative("CurrentFactor", cells["CurrentFactor"])
                validate.finite("CurrentRotation", rotation)
                canonical.append([cells["CurrentDepth"], cells["CurrentFactor"], rotation])
            del env[key]
            env[profile_key] = canonical
            result["profile"] = [row[:2] for row in canonical]

        return result or None

    def _extract_wind(self, env: dict[str, Any]) -> dict[str, Any] | None:
        """Extract wind parameters from the Environment section."""
        speed = env.get("WindSpeed")
        direction = env.get("WindDirection")

        if speed is None and direction is None:
            return None

        result: dict[str, Any] = {}
        if speed is not None:
            result["speed"] = speed
        if direction is not None:
            result["direction"] = model_direction(direction, self._general().get("NorthDirection"))
        return result

    # ------------------------------------------------------------------
    # Simulation
    # ------------------------------------------------------------------

    def _extract_simulation(self) -> dict[str, Any]:
        """Extract simulation control parameters from the General section.

        Returns:
            Dict with ``stages`` and optionally ``time_step`` keys.
        """
        general = self._general()
        result: dict[str, Any] = {}

        if general.get("NorthDirection") is not None:
            result["north_direction"] = general["NorthDirection"]

        stages = general.get("StageDuration")
        if stages is not None:
            result["stages"] = stages

        time_step = general.get("ImplicitConstantTimeStep")
        if time_step is not None:
            result["time_step"] = time_step

        return result

    # ------------------------------------------------------------------
    # Generic model
    # ------------------------------------------------------------------

    def _extract_generic_model(self) -> dict[str, Any]:
        """Extract all OrcaFlex object sections into a GenericModel dict.

        Processes:
        - List sections (LineTypes, Vessels, Lines, etc.)
        - Singleton sections (SolidFrictionCoefficients, etc.)
        - VariableData (special nested structure)
        - General properties (everything in General except simulation keys)

        Returns:
            Dict compatible with the ``GenericModel`` Pydantic model.
        """
        result: dict[str, Any] = {}

        # List-based sections
        for section_key, field_name in SECTION_TO_FIELD.items():
            # VariableDataSources handled separately below
            if section_key == _VARIABLE_DATA_SCHEMA_KEY:
                continue
            items = self._extract_list_section(section_key)
            if items:
                result[field_name] = items

        # VariableData: OrcaFlex exports as nested categories, flatten to list
        var_data_items = self._extract_variable_data()
        if var_data_items:
            result["variable_data_sources"] = var_data_items

        # Singleton sections
        for section_key, field_name in SINGLETON_SECTIONS.items():
            singleton = self._extract_singleton(section_key)
            if singleton is not None:
                result[field_name] = singleton

        # General properties (excluding simulation keys)
        general_props = self._extract_general_properties()
        if general_props:
            result["general_properties"] = general_props

        return result

    def _extract_list_section(self, section_key: str) -> list[dict[str, Any]]:
        """Extract a list-based OrcaFlex section into spec-compatible dicts.

        Args:
            section_key: The OrcaFlex YAML section name (e.g. "LineTypes").

        Returns:
            List of dicts, each with typed fields and a ``properties`` bag.
            Empty list if the section is absent or empty.
        """
        items = self._raw.get(section_key, [])
        if not items:
            return []
        if not isinstance(items, list):
            return []

        # Only map keys into typed fields that the section's model class
        # actually defines.  Mapping a key (e.g. StiffenerTypes' OD) into a
        # typed field the class lacks would be silently discarded by Pydantic
        # (extra='ignore') and lost from the regenerated model.
        model_cls = SECTION_REGISTRY.get(section_key, (None, True))[0]
        allowed_fields: set[str] | None = (
            set(model_cls.model_fields) if model_cls is not None else None
        )

        return [
            self._extract_object(item, allowed_fields)
            for item in items
            if isinstance(item, dict)
        ]

    def _extract_object(
        self,
        raw: dict[str, Any],
        allowed_fields: set[str] | None = None,
    ) -> dict[str, Any]:
        """Convert a raw OrcaFlex object dict into a spec-compatible dict.

        Splits keys into typed fields (via ``ORCAFLEX_TO_TYPED``) and
        remaining properties that go into the ``properties`` bag.  Keys whose
        typed field is not defined on the target model class stay in the
        ``properties`` bag so they pass through verbatim.

        Args:
            raw: A single OrcaFlex object dict from the YAML.
            allowed_fields: Typed field names defined on the target model
                class.  ``None`` allows all mapped fields (legacy behavior).

        Returns:
            Dict with typed field keys and a ``properties`` dict.
        """
        typed: dict[str, Any] = {}
        properties: dict[str, Any] = {}

        for key, value in raw.items():
            typed_field = ORCAFLEX_TO_TYPED.get(key)
            if typed_field is not None and (
                allowed_fields is None or typed_field in allowed_fields
            ):
                typed[typed_field] = value
            else:
                properties[key] = value

        typed["properties"] = properties
        return typed

    def _extract_variable_data(self) -> list[dict[str, Any]]:
        """Extract the VariableData section into a flat list of objects.

        OrcaFlex exports VariableData as a nested dict where each key is
        a data category (e.g. "Dragcoefficient", "Coatingsorlinings") and
        each value is a list of named entries. This method flattens all
        categories into a single list of spec-compatible objects.

        Returns:
            List of dicts with ``name``, ``data_type``, ``entries``, and
            ``properties`` keys. Empty list if no VariableData present.
        """
        var_data = self._raw.get(_VARIABLE_DATA_YAML_KEY, {})
        if not var_data or not isinstance(var_data, dict):
            return []

        result: list[dict[str, Any]] = []
        for category_key, entries in var_data.items():
            if not isinstance(entries, list):
                continue
            for entry in entries:
                if not isinstance(entry, dict):
                    continue

                name = entry.get("Name", "")
                properties = {
                    k: v for k, v in entry.items() if k != "Name"
                }
                result.append({
                    "name": name,
                    "data_type": category_key,
                    "properties": properties,
                })

        return result

    def _extract_singleton(self, section_key: str) -> dict[str, Any] | None:
        """Extract a singleton OrcaFlex section.

        Singleton sections (FrictionCoefficients, LineContactData,
        Groups, etc.) are single dicts rather than lists. Falls back to
        alias names if the primary key is not found.

        Args:
            section_key: The OrcaFlex YAML section name.

        Returns:
            Dict with a ``data`` key containing the section contents,
            or None if the section is absent or empty.
        """
        data = self._raw.get(section_key)
        if not data or not isinstance(data, (dict, list)):
            # Try alias names (e.g. SolidFrictionCoefficients for
            # FrictionCoefficients, BrowserGroups for Groups)
            for alias in _SECTION_ALIASES.get(section_key, []):
                data = self._raw.get(alias)
                if data and isinstance(data, (dict, list)):
                    break
            else:
                return None

        # Groups.Structure: reorder so parents are defined before children.
        # OrcFxAPI.SaveData() alphabetically sorts group entries, but OrcaFlex
        # requires parent groups to exist before they are referenced.
        if section_key == "Groups" and "Structure" in data:
            data = dict(data)
            data["Structure"] = _topo_sort_groups(data["Structure"])

        return {"data": data}

    def _extract_general_properties(self) -> dict[str, Any]:
        """Extract General section properties, excluding simulation keys.

        Keys that belong to the simulation section (``StageDuration``,
        ``ImplicitConstantTimeStep``) are excluded since they are handled
        by ``_extract_simulation()``.

        Returns:
            Dict of remaining General properties, empty if none.
        """
        general = self._general()
        if not general:
            return {}
        return {
            k: v for k, v in general.items()
            if k not in _SIMULATION_KEYS
        }

    # ------------------------------------------------------------------
    # Public helpers
    # ------------------------------------------------------------------

    @property
    def raw(self) -> dict[str, Any]:
        """Access the raw merged YAML data (read-only)."""
        return dict(self._raw)

    def get_section_keys(self) -> list[str]:
        """List all top-level section keys found in the YAML.

        Returns:
            Sorted list of top-level keys present in the loaded YAML.
        """
        return sorted(self._raw.keys())

    def get_object_names(self, section_key: str) -> list[str]:
        """Get the names of all objects in a given section.

        Args:
            section_key: OrcaFlex YAML section name (e.g. "LineTypes").

        Returns:
            List of ``Name`` values, empty if section is missing or has
            no named objects.
        """
        items = self._raw.get(section_key, [])
        if not isinstance(items, list):
            return []
        return [
            item["Name"]
            for item in items
            if isinstance(item, dict) and "Name" in item
        ]


class GeneratedModelExtractor(MonolithicExtractor):
    """Recover generic spec fields from a generated master.yml and its includes.

    Only the flat master produced by ModularModelGenerator is supported.
    The returned generic lines retain their native properties and expose
    ordered, resolved section names in ``line_type_refs``.
    """

    _SECTIONS = {"Environment", *SECTION_TO_FIELD, *SINGLETON_SECTIONS}

    def _unique_names(self, section: str) -> set[str]:
        objects = self._raw.get(section, [])
        if not isinstance(objects, list):
            raise ValueError(f"Expected a list in {section}")
        names = {
            name for name in self.get_object_names(section)
            if isinstance(name, str) and name
        }
        if len(names) != len(objects):
            raise ValueError(f"Expected a list of uniquely named objects in {section}")
        return names

    def _extract_generic_model(self) -> dict[str, Any]:
        self._unique_names("Lines")
        defined = self._unique_names("LineTypes")
        generic = super()._extract_generic_model()
        for line in generic.get("lines", []):
            try:
                refs = self._line_type_refs(line["properties"])
                for ref in refs:
                    if not isinstance(ref, str) or ref not in defined:
                        raise ValueError(f"undefined LineType {ref!r}")
                line["line_type_refs"] = refs
            except ValueError as exc:
                raise ValueError(f"Line {line['name']!r}: {exc}") from exc
        return generic

    @staticmethod
    def _line_type_refs(props: dict[str, Any]) -> list[str]:
        """Keep one reference per section, including repetitions and tapered ends."""
        if "Sections" in props:
            if any("LineType" in map(str.strip, str(key).split(",")) for key in props):
                raise ValueError("Ambiguous section tables")
            sections = props["Sections"]
            if not isinstance(sections, list) or not sections or not all(
                isinstance(row, dict) and "LineType" in row for row in sections
            ):
                raise ValueError("Expected Sections rows with a LineType")
            return [row["LineType"] for row in sections]

        _, columns, rows = read_compound_table(props, {"LineType", "Length"})
        index = columns.index("LineType")
        return [row[index] for row in rows]

    @staticmethod
    def _read_document(path: Path) -> Any:
        if path.suffix.lower() not in {".yml", ".yaml"}:
            raise ValueError("Only OrcaFlex YAML inputs are supported")
        with path.open(encoding="utf-8-sig") as stream:
            return fast_yaml.safe_load(stream, OrcaFlexLoader)

    def _include_paths(self) -> Iterator[Path]:
        directives = self._read_document(self.yaml_path)
        if not isinstance(directives, list) or not directives:
            raise ValueError("Expected a nonempty list of includefile directives")
        root = self.yaml_path.parent.resolve()
        for directive in directives:
            if not isinstance(directive, dict) or set(directive) != {"includefile"}:
                raise ValueError("Expected a single includefile directive per entry")
            ref = directive["includefile"]
            if not isinstance(ref, str) or Path(ref).parent != Path("includes"):
                raise ValueError("Expected an includefile directly under includes/")
            path = (root / ref).resolve()
            if path.parent != root / "includes":
                raise ValueError("Resolved includefile is outside includes/")
            yield path

    def _load_yaml(self) -> dict[str, Any]:
        # Generated models require unique object sections, even where the
        # format converter permits includes to declare additional objects.
        merged: dict[str, Any] = {}
        for path in self._include_paths():
            sections = self._read_document(path)
            if not isinstance(sections, dict) or not sections:
                raise ValueError(f"Expected a section mapping in {path.name}")
            for key, value in sections.items():
                if key == "General":
                    if not isinstance(value, dict):
                        raise ValueError(f"Expected a General mapping in {path.name}")
                    merged.setdefault(key, {}).update(value)
                    continue
                if key in merged:
                    raise ValueError(f"Repeated section {key} in {path.name}")
                if key not in self._SECTIONS:
                    raise ValueError(f"Unsupported section {key} in {path.name}")
                merged[key] = value

        # These are always written by GeneralBuilder and EnvironmentBuilder.
        # Do not let the monolithic reader or schema fill in missing values.
        general = merged.get("General", {})
        for key in ("StageDuration", "ImplicitConstantTimeStep"):
            if general.get(key) is None:
                raise ValueError(f"Missing General.{key}")
        env = merged.get("Environment")
        if not isinstance(env, dict) or env.get("Density") is None:
            raise ValueError("Missing Environment.Density")
        if env.get("WaterDepth") is None and env.get("SeabedOriginDepth") is None:
            raise ValueError("Missing Environment.WaterDepth or SeabedOriginDepth")
        return merged
