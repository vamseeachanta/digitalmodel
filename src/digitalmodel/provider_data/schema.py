"""Structured vendor equipment data, independent of standards citations.

Provider provenance records the source brochure without resolving wiki pages,
reading private documents, or invoking a solver. The companion provider library
owns the parameter YAML and the human-readable model-field mapping.
"""

from __future__ import annotations

import math
from dataclasses import dataclass, field
from pathlib import Path
from typing import ClassVar

import yaml

from digitalmodel.common.validate import non_negative, positive


@dataclass(frozen=True)
class ProviderDataSource:
    """Vendor-document provenance; the PDF and its checksum are not fetched."""

    vendor: str
    vendor_slug: str
    document_name: str
    revision_date: str
    origin_url: str
    private_mount_path: str
    inventory_ref: str
    retrieved_date: str
    sha256: str = ""
    note: str = ""

    def __post_init__(self) -> None:
        for name in (
            "vendor",
            "vendor_slug",
            "document_name",
            "revision_date",
            "origin_url",
            "private_mount_path",
            "inventory_ref",
            "retrieved_date",
        ):
            value = getattr(self, name)
            if not isinstance(value, str) or not value.strip():
                raise ValueError(f"ProviderDataSource.{name} must be non-empty string")
        for name in ("sha256", "note"):
            if not isinstance(getattr(self, name), str):
                raise ValueError(f"ProviderDataSource.{name} must be a string")


@dataclass(frozen=True)
class SpecValue:
    """A finite non-negative real with units or nonblank categorical text.

    Units are nonblank strings and the optional note is text.
    """

    value: float | str
    unit: str
    note: str = ""

    def __post_init__(self) -> None:
        if not isinstance(self.unit, str) or not self.unit.strip():
            raise ValueError("SpecValue.unit must be non-empty string")
        if not isinstance(self.note, str):
            raise ValueError("SpecValue.note must be a string")
        if isinstance(self.value, str) != (self.unit == "categorical"):
            raise ValueError("SpecValue: string values require unit='categorical'")
        if isinstance(self.value, str):
            if not self.value.strip():
                raise ValueError("SpecValue categorical value must be non-empty")
            return
        try:
            number = non_negative("SpecValue.value", self.value)
        except TypeError as exc:
            raise ValueError(str(exc)) from exc
        if not isinstance(self.value, int):
            object.__setattr__(self, "value", number)


@dataclass
class ProviderDataRecord:
    """One equipment-system variant with specifications and optional mappings.

    Numeric values must be finite and non-negative. Lists represent multiple
    specification variants and must contain at least one value. Validation
    checks data structure and ratings, without performing engineering sizing.
    """

    provider: ProviderDataSource
    system_name: str
    system_slug: str
    specifications: dict[str, SpecValue | list[SpecValue]]
    orcaflex_mapping: dict[str, str] = field(default_factory=dict)

    _REQUIRED_UNITS: ClassVar[dict[str, str]] = {
        "mwd_m": "m",
        "mwp_psi": "psi",
        "bore_production_id_m": "m",
        "design_temp_min_degF": "degF",
        "design_temp_max_degF": "degF",
        "subsea_package_weight_kg": "kg",
    }

    def validate(self) -> None:
        if not isinstance(self.provider, ProviderDataSource):
            raise ValueError("ProviderDataRecord.provider must be ProviderDataSource")
        for name in ("system_name", "system_slug"):
            value = getattr(self, name)
            if not isinstance(value, str) or not value.strip():
                raise ValueError(f"ProviderDataRecord.{name} must be non-empty string")
        if not isinstance(self.specifications, dict):
            raise ValueError("ProviderDataRecord.specifications must be a mapping")
        missing = self._REQUIRED_UNITS.keys() - self.specifications.keys()
        if missing:
            raise ValueError(
                f"ProviderDataRecord missing required specs: {sorted(missing)}"
            )
        units = self._REQUIRED_UNITS | {
            "mwd_ft": "ft", "bore_production_id_in": "in",
            "subsea_package_weight_lbs": "lbs",
            "subsea_package_weight_with_safety_head_lbs": "lbs",
            "subsea_package_weight_with_safety_head_kg": "kg",
        }
        for key, spec in self.specifications.items():
            if not isinstance(key, str) or not key.strip():
                raise ValueError("Specification keys must be non-empty strings")
            items = spec if isinstance(spec, list) else [spec]
            if not items:
                raise ValueError(f"Spec {key!r} must contain at least one value")
            for item in items:
                if not isinstance(item, SpecValue):
                    raise ValueError(f"Spec {key!r} must contain SpecValue entries")
                if key in units and item.unit != units[key]:
                    raise ValueError(f"Spec {key!r} requires a numeric value in {units[key]}")
                if key == "bore_production_id_m":
                    positive(key, item.value)
        for low, high in self._pairs("design_temp_min_degF", "design_temp_max_degF"):
            if low >= high:
                raise ValueError("design_temp_min_degF must be below design_temp_max_degF")
        # Conversion factors and reporting precision from the paired pilot ratings.
        for metric, other, factor, tolerance in (
            ("mwd_m", "mwd_ft", 0.3048, 0.0),
            ("bore_production_id_m", "bore_production_id_in", 0.0254, 0.00001),
            ("subsea_package_weight_kg", "subsea_package_weight_lbs", 0.45359237, 1.0),
            ("subsea_package_weight_with_safety_head_kg",
             "subsea_package_weight_with_safety_head_lbs", 0.45359237, 0.1),
        ):
            if metric in self.specifications and other in self.specifications:
                for value, equivalent in self._pairs(metric, other):
                    if not math.isclose(value, equivalent * factor, rel_tol=1e-6, abs_tol=tolerance):
                        raise ValueError(f"{metric} disagrees with {other}")
        _validate_orcaflex_mapping(self.orcaflex_mapping, self.specifications)

    def _pairs(self, first: str, second: str):
        """Match variants in order. A single rating applies to all variants."""
        left, right = self.specifications[first], self.specifications[second]
        a = left if isinstance(left, list) else [left]
        b = right if isinstance(right, list) else [right]
        if len(a) != len(b) and min(len(a), len(b)) != 1:
            raise ValueError(f"{first} and {second} have different variant counts")
        for i in range(max(len(a), len(b))):
            yield a[i % len(a)].value, b[i % len(b)].value


def _validate_orcaflex_mapping(mapping: object, specifications: dict) -> None:
    if not isinstance(mapping, dict):
        raise ValueError("ProviderDataRecord.orcaflex_mapping must be a mapping")
    for key, description in mapping.items():
        if not isinstance(key, str) or not key.strip():
            raise ValueError("orcaflex_mapping keys must be non-empty strings")
        if key not in specifications:
            raise ValueError(f"orcaflex_mapping key {key!r} has no specification")
        if not isinstance(description, str) or not description.strip():
            raise ValueError(
                f"orcaflex_mapping description for {key!r} must be non-empty string"
            )


def _mapping(value: object, name: str) -> dict:
    if not isinstance(value, dict):
        raise ValueError(f"{name} must be a mapping")
    return value


def _spec_value(raw: object, key: str) -> SpecValue:
    try:
        return SpecValue(**_mapping(raw, f"Spec {key!r}"))
    except (TypeError, ValueError) as exc:
        raise ValueError(f"Spec {key!r}: {exc}") from exc


class _ProviderLoader(yaml.SafeLoader):
    def construct_mapping(self, node, deep=False):
        mapping = super().construct_mapping(node, deep=deep)
        if len(mapping) != len(node.value):
            raise ValueError(f"Duplicate mapping key at {node.start_mark}")
        return mapping

    def construct_scalar(self, node):
        """Reject base-60 numbers and ambiguous integers before YAML conversion."""
        if node.tag in ("tag:yaml.org,2002:int", "tag:yaml.org,2002:float") and ":" in node.value:
            raise ValueError(f"Ambiguous base-60 number {node.value!r}")
        if node.tag == "tag:yaml.org,2002:int":
            digits = node.value.lstrip("+-").replace("_", "")
            if digits.startswith("0") and len(digits) > 1 and digits.isdigit():
                raise ValueError(f"Ambiguous leading zero in {node.value!r}")
        return super().construct_scalar(node)


def load_provider_yaml(yaml_path: Path) -> ProviderDataRecord:
    """Read a provider YAML file and validate its structure and specifications.

    The UTF-8 file must use unique keys and finite non-negative ratings.
    Write ratings without leading-zero integers or colon-separated numbers.
    Quote dates and times used as text. Invalid records raise ValueError.
    Malformed YAML raises yaml.YAMLError and filesystem errors propagate.
    """
    raw = _mapping(yaml.load(yaml_path.read_text(encoding="utf-8"), Loader=_ProviderLoader), "Record")
    try:
        source_fields = _mapping(raw["source"], "source")
        system = _mapping(raw["system"], "system")
        raw_specs = _mapping(raw["specifications"], "specifications")
    except KeyError as exc:
        raise ValueError(f"Record missing required section: {exc.args[0]}") from exc

    try:
        source = ProviderDataSource(**source_fields)
    except (TypeError, ValueError) as exc:
        raise ValueError(f"Invalid source: {exc}") from exc
    try:
        system_name, system_slug = system["name"], system["slug"]
    except KeyError as exc:
        raise ValueError(f"system missing required field: {exc.args[0]}") from exc

    specs = {}
    for key, value in raw_specs.items():
        specs[key] = (
            [_spec_value(item, key) for item in value]
            if isinstance(value, list)
            else _spec_value(value, key)
        )
    record = ProviderDataRecord(
        provider=source,
        system_name=system_name,
        system_slug=system_slug,
        specifications=specs,
        orcaflex_mapping=raw.get("orcaflex_mapping", {}),
    )
    record.validate()
    return record
