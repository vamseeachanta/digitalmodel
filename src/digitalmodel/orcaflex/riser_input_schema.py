"""Unified declarative riser input schema (issue #809).

A single canonical ``input.yml`` schema spanning the riser variants the repo
currently accepts as separate models:

- ``SCR``      -> Steel Catenary Riser           (legacy: ``SCRDesignInput``)
- ``SLWR``     -> Steel Lazy-Wave Riser          (legacy: ``LazyWaveDesignInput``)
- ``TTR``      -> Top-Tensioned Riser            (legacy: ``TTRDesignInput``)
- ``DRILLING`` -> Drilling riser (top-tensioned variant)
- ``FLEXIBLE`` -> Flexible riser (lazy-wave style)

The schema is a *discriminated union* on the ``riser_type`` field, sharing
common ``geometry`` / ``material`` / ``environment`` / ``analysis`` blocks and
adding per-type extension blocks. It validates loudly (Pydantic v2), supports a
``from_yaml`` loader, and provides ``to_legacy_*`` adapters that map a unified
input back onto the existing ``riser_config`` design-input models so the
existing analytical calculators keep working unchanged.

This module is **additive and backward-compatible**: it imports (and does not
modify) the existing ``riser_config`` types, and the legacy loaders are left
untouched.

``python -m digitalmodel <input.yml>`` runs a file whose YAML mapping has a
top-level ``riser_type`` and no ``basename`` through ``run_riser_input``.
Every float input shall be a finite real number: booleans, text, None,
complex and infinite or NaN values are refused. The three boolean flags take
only ``true`` or ``false``. A lazy-wave (SLWR, flexible) hang-off angle
shall lie in [0, 90) degrees. An optional ``output_dir`` (non-empty text; a
relative path is taken from the input file's folder) makes the entry also
write ``riser_report.json``, ``riser_results.csv`` and ``riser_report.html``
there through ``write_riser_outputs``. Migrating ``scripts/run_riser_analysis.py`` (which
needs OrcFxAPI) behind this entry is not done here.

References:
    - API RP 2RD: Design of Risers for Floating Production Systems
    - DNV-OS-F201: Dynamic Risers
"""

from __future__ import annotations

import csv
import html
import json
from enum import Enum
from pathlib import Path
from typing import Annotated, Literal, Optional, Union

import yaml
from pydantic import BaseModel, Field, model_serializer, model_validator

from digitalmodel.common.validate import finite

from .riser_config import (
    LazyWaveDesignInput,
    PipeGrade,
    RiserPipeProperties,
    SCRDesignInput,
    TTRDesignInput,
)


# ---------------------------------------------------------------------------
# Riser-type discriminator
# ---------------------------------------------------------------------------

class UnifiedRiserType(str, Enum):
    """Discriminator values for the unified riser input schema.

    Distinct from ``riser_config.RiserType`` (which is the analytical-model
    enum); this is the *input-schema* discriminator covering the five
    end-to-end study variants named in issue #809.
    """

    SCR = "SCR"
    SLWR = "SLWR"
    TTR = "TTR"
    DRILLING = "drilling"
    FLEXIBLE = "flexible"


# ---------------------------------------------------------------------------
# Shared blocks
# ---------------------------------------------------------------------------

class _FiniteFloats(BaseModel):
    """Refuse a float input that is not a finite real number, before coercion."""

    @model_validator(mode="before")
    @classmethod
    def _finite_floats(cls, data):
        if not isinstance(data, dict):
            return data
        checked = dict(data)
        for key, info in cls.model_fields.items():
            if info.annotation is float and key in checked:
                try:
                    checked[key] = finite(key, checked[key])
                except TypeError as exc:
                    raise ValueError(str(exc)) from exc
        return checked


class GeometryBlock(_FiniteFloats):
    """Shared riser geometry common to all riser types."""

    model_config = {"extra": "forbid"}

    water_depth: float = Field(1500.0, gt=0.0, description="Water depth (m)")
    hang_off_elevation: float = Field(
        -10.0, description="Hang-off point elevation relative to MSL (m)"
    )
    vessel_draft: float = Field(12.0, ge=0.0, description="Vessel draft (m)")


class MaterialBlock(_FiniteFloats):
    """Shared pipe / material properties.

    Mirrors the fields of ``RiserPipeProperties`` so a unified input maps
    cleanly onto the legacy pipe model.
    """

    model_config = {"extra": "forbid"}

    outer_diameter: float = Field(0.2731, gt=0.0, description="Outer diameter (m)")
    wall_thickness: float = Field(0.0254, gt=0.0, description="Wall thickness (m)")
    coating_thickness: float = Field(0.04, ge=0.0, description="External coating thickness (m)")
    coating_density: float = Field(900.0, ge=0.0, description="Coating density (kg/m^3)")
    grade: PipeGrade = Field(PipeGrade.X65, description="Pipe steel grade")
    contents_density: float = Field(800.0, ge=0.0, description="Internal fluid density (kg/m^3)")
    corrosion_allowance: float = Field(0.003, ge=0.0, description="Corrosion allowance (m)")
    seawater_density: float = Field(1025.0, gt=0.0, description="Seawater density (kg/m^3)")

    def to_pipe_properties(self) -> RiserPipeProperties:
        """Adapt to the legacy ``RiserPipeProperties`` model."""
        return RiserPipeProperties(**self.model_dump())


class EnvironmentBlock(_FiniteFloats):
    """Shared metocean / environment block.

    Optional; informational for the schema today (the analytical legacy models
    take explicit motion amplitudes per-type). Kept here so the unified
    ``input.yml`` is one declarative document.
    """

    model_config = {"extra": "forbid"}

    surface_current: float = Field(0.0, ge=0.0, description="Surface current speed (m/s)")
    wave_height: float = Field(0.0, ge=0.0, description="Significant wave height Hs (m)")
    wave_period: float = Field(0.0, ge=0.0, description="Peak wave period Tp (s)")


class AnalysisBlock(_FiniteFloats):
    """Shared analysis options."""

    model_config = {"extra": "forbid"}

    run_statics: bool = Field(True, strict=True, description="Run statics analysis")
    run_dynamics: bool = Field(False, strict=True, description="Run dynamics simulation")
    safety_factor: float = Field(1.5, gt=0.0, description="Design safety factor")


# ---------------------------------------------------------------------------
# Common base for every riser variant
# ---------------------------------------------------------------------------

class _RiserInputBase(_FiniteFloats):
    """Common envelope shared by all unified riser inputs."""

    model_config = {"extra": "forbid"}

    name: str = Field("riser", description="Model / case name")
    geometry: GeometryBlock = Field(default_factory=GeometryBlock)
    material: MaterialBlock = Field(default_factory=MaterialBlock)
    environment: EnvironmentBlock = Field(default_factory=EnvironmentBlock)
    analysis: AnalysisBlock = Field(default_factory=AnalysisBlock)
    output_dir: Optional[str] = Field(
        None,
        strict=True,
        min_length=1,
        description="Folder for JSON, CSV and HTML outputs (omit for none)",
    )

    @model_validator(mode="before")
    @classmethod
    def _output_dir_not_null(cls, data):
        if isinstance(data, dict) and "output_dir" in data and data["output_dir"] is None:
            raise ValueError("output_dir shall be non-empty text; omit it for no files")
        return data

    @model_serializer(mode="wrap")
    def _omit_unset_output_dir(self, handler):
        # An unset output_dir is left out, so a dump validates again.
        dumped = handler(self)
        if isinstance(dumped, dict) and dumped.get("output_dir", "") is None:
            del dumped["output_dir"]
        return dumped


# ---------------------------------------------------------------------------
# Per-type variants (discriminated on ``riser_type``)
# ---------------------------------------------------------------------------

class SCRInput(_RiserInputBase):
    """Steel Catenary Riser unified input."""

    riser_type: Literal[UnifiedRiserType.SCR] = UnifiedRiserType.SCR
    hang_off_angle_from_vertical: float = Field(
        12.0, ge=0.0, le=30.0, description="Hang-off angle from vertical (deg)"
    )
    min_tdp_offset: float = Field(
        200.0, ge=0.0, description="Minimum TDP offset from vessel (m)"
    )

    def to_legacy(self) -> SCRDesignInput:
        """Adapt to legacy ``SCRDesignInput``."""
        return SCRDesignInput(
            water_depth=self.geometry.water_depth,
            pipe=self.material.to_pipe_properties(),
            hang_off_angle_from_vertical=self.hang_off_angle_from_vertical,
            vessel_draft=self.geometry.vessel_draft,
            hang_off_elevation=self.geometry.hang_off_elevation,
            min_tdp_offset=self.min_tdp_offset,
        )


class _LazyWaveLikeInput(_RiserInputBase):
    """Shared lazy-wave geometry for SLWR and flexible risers."""

    buoyancy_od: float = Field(0.65, gt=0.0, description="Buoyancy module OD (m)")
    buoyancy_density: float = Field(
        450.0, gt=0.0, description="Buoyancy module effective density (kg/m^3)"
    )
    hog_bend_depth: float = Field(
        800.0, gt=0.0, description="Hog-bend target depth below MSL (m)"
    )
    sag_bend_clearance: float = Field(
        50.0, ge=0.0, description="Min clearance above seabed at sag-bend (m)"
    )
    hang_off_angle_deg: float = Field(
        8.0, ge=0.0, lt=90.0, description="Hang-off angle from vertical (deg)"
    )

    def to_legacy(self) -> LazyWaveDesignInput:
        """Adapt to legacy ``LazyWaveDesignInput``."""
        return LazyWaveDesignInput(
            water_depth=self.geometry.water_depth,
            pipe=self.material.to_pipe_properties(),
            buoyancy_od=self.buoyancy_od,
            buoyancy_density=self.buoyancy_density,
            hang_off_elevation=self.geometry.hang_off_elevation,
            hog_bend_depth=self.hog_bend_depth,
            sag_bend_clearance=self.sag_bend_clearance,
            hang_off_angle_deg=self.hang_off_angle_deg,
        )


class SLWRInput(_LazyWaveLikeInput):
    """Steel Lazy-Wave Riser unified input."""

    riser_type: Literal[UnifiedRiserType.SLWR] = UnifiedRiserType.SLWR


class FlexibleInput(_LazyWaveLikeInput):
    """Flexible riser unified input (lazy-wave style geometry).

    Adds a bend-stiffener flag; maps onto the lazy-wave legacy model for
    geometry sizing.
    """

    riser_type: Literal[UnifiedRiserType.FLEXIBLE] = UnifiedRiserType.FLEXIBLE
    min_bend_radius: float = Field(
        4.0, gt=0.0, description="Manufacturer minimum bend radius (m)"
    )
    bend_stiffener: bool = Field(True, strict=True, description="Bend stiffener fitted at hang-off")


class _TopTensionedInput(_RiserInputBase):
    """Shared top-tensioned geometry for TTR and drilling risers."""

    vessel_heave_amplitude: float = Field(
        3.0, ge=0.0, description="Vessel heave amplitude (m)"
    )
    vessel_pitch_amplitude_deg: float = Field(
        5.0, ge=0.0, description="Vessel pitch amplitude (deg)"
    )
    tensioner_offset: float = Field(
        20.0, ge=0.0, description="Tensioner radial offset from CL (m)"
    )
    overpull_pct: float = Field(
        50.0, ge=0.0, description="Overpull as percentage of riser weight (%)"
    )

    def to_legacy(self) -> TTRDesignInput:
        """Adapt to legacy ``TTRDesignInput``."""
        return TTRDesignInput(
            water_depth=self.geometry.water_depth,
            pipe=self.material.to_pipe_properties(),
            vessel_heave_amplitude=self.vessel_heave_amplitude,
            vessel_pitch_amplitude_deg=self.vessel_pitch_amplitude_deg,
            tensioner_offset=self.tensioner_offset,
            overpull_pct=self.overpull_pct,
        )


class TTRInput(_TopTensionedInput):
    """Top-Tensioned Riser unified input."""

    riser_type: Literal[UnifiedRiserType.TTR] = UnifiedRiserType.TTR


class DrillingInput(_TopTensionedInput):
    """Drilling riser unified input (top-tensioned variant).

    Adds drilling-specific mud parameters; maps onto the TTR legacy model for
    stroke / tension estimation.
    """

    riser_type: Literal[UnifiedRiserType.DRILLING] = UnifiedRiserType.DRILLING
    mud_density: float = Field(
        1500.0, gt=0.0, description="Drilling mud density (kg/m^3)"
    )
    dynamic_factor: float = Field(
        1.25, gt=0.0, description="Dynamic safety factor on top tension"
    )


# ---------------------------------------------------------------------------
# Discriminated union + loader
# ---------------------------------------------------------------------------

RiserInput = Annotated[
    Union[SCRInput, SLWRInput, TTRInput, DrillingInput, FlexibleInput],
    Field(discriminator="riser_type"),
]
"""The single canonical unified riser input type (a discriminated union)."""


# Validator wrapper so callers can write ``RiserInputModel.validate_python(...)``
# style usage and ``from_yaml`` without importing TypeAdapter themselves.
from pydantic import TypeAdapter  # noqa: E402

_RISER_INPUT_ADAPTER: TypeAdapter = TypeAdapter(RiserInput)


def validate_riser_input(data: dict) -> "RiserInputUnion":
    """Validate a plain dict into the correct riser-input variant.

    Raises ``pydantic.ValidationError`` on invalid / missing-discriminator
    input.
    """
    return _RISER_INPUT_ADAPTER.validate_python(data)


def load_riser_input(path: str | Path) -> "RiserInputUnion":
    """Load and validate a unified riser ``input.yml`` from disk.

    Args:
        path: Path to a YAML file with at least a ``riser_type`` key.

    Returns:
        The validated riser-input variant (SCRInput / SLWRInput / ...).

    Raises:
        pydantic.ValidationError: invalid or incomplete input.
        FileNotFoundError: missing file.
    """
    path = Path(path)
    with open(path) as f:
        data = yaml.safe_load(f)
    if not isinstance(data, dict):
        raise ValueError(f"Riser input {path} must be a YAML mapping, got {type(data).__name__}")
    return validate_riser_input(data)


# Concrete union alias for type hints / isinstance-style checks.
RiserInputUnion = Union[SCRInput, SLWRInput, TTRInput, DrillingInput, FlexibleInput]


_RISER_INPUT_CLASSES = (SCRInput, SLWRInput, TTRInput, DrillingInput, FlexibleInput)

# Material inputs that reach every calculator but change no result.
# ``corrosion_allowance`` is read only by ``RiserPipeProperties.nominal_wt``,
# which no calculator calls. ``grade`` selects density and E, which are the
# same (7850 kg/m^3, 207 GPa) for every grade; SMYS and SMTS are never read.
_MATERIAL_NOT_USED = ("grade", "corrosion_allowance")

# Legacy model fields that the calculator receives and never reads.
_RECEIVED_NOT_USED = {
    SCRDesignInput: ("vessel_draft", "min_tdp_offset"),
    LazyWaveDesignInput: (),
    TTRDesignInput: (),
}


def run_riser_input(model: RiserInputUnion) -> dict:
    """Run the ``riser_config`` calculator for a validated unified input.

    SCR runs ``calculate_geometry``; SLWR and flexible run
    ``size_buoyancy_section``; TTR and drilling run ``calculate_stroke`` and
    ``calculate_top_tension``. ``inputs_not_passed`` names every input that
    no result depends on, so a result is never read as using it: the inputs
    the calculator does not receive, and the received inputs it never reads
    (``_RECEIVED_NOT_USED``).

    Accepted domain: ``model`` shall be an ``SCRInput``, ``SLWRInput``,
    ``TTRInput``, ``DrillingInput`` or ``FlexibleInput``; anything else is
    refused with ``TypeError``. The model is validated again before it runs,
    so a field changed after validation to NaN, infinity, None, a boolean,
    text or any value outside its schema domain (each float checked with
    ``digitalmodel.common.validate.finite``, then its schema bound) raises
    ``pydantic.ValidationError``.
    """
    if not isinstance(model, _RISER_INPUT_CLASSES):
        raise TypeError(
            f"model must be a unified riser input, got {type(model).__name__}"
        )
    model = validate_riser_input(model.model_dump())
    legacy = model.to_legacy()
    if isinstance(legacy, SCRDesignInput):
        results = legacy.calculate_geometry()
    elif isinstance(legacy, LazyWaveDesignInput):
        results = legacy.size_buoyancy_section()
    else:
        results = {**legacy.calculate_stroke(), **legacy.calculate_top_tension()}
    used = set(type(legacy).model_fields) - set(_RECEIVED_NOT_USED[type(legacy)])
    shared = set(_RiserInputBase.model_fields) | {"riser_type"}
    not_passed = [k for k in GeometryBlock.model_fields if k not in used]
    not_passed += [*_MATERIAL_NOT_USED, "environment", "analysis"]
    not_passed += [k for k in type(model).model_fields if k not in shared | used]
    return {
        "riser_type": model.riser_type.value,
        "name": model.name,
        "calculator": f"riser_config.{type(legacy).__name__}",
        "results": results,
        "inputs_not_passed": not_passed,
        "input": model.model_dump(mode="json"),
    }


RISER_OUTPUT_NAMES = {
    "json": "riser_report.json",
    "csv": "riser_results.csv",
    "html": "riser_report.html",
}


def write_riser_outputs(report: dict, output_dir: str | Path) -> dict[str, Path]:
    """Write a ``run_riser_input`` report as JSON, CSV and HTML files.

    Every ``report["results"]`` value shall be a finite real number
    (``digitalmodel.common.validate.finite``); booleans, NumPy booleans,
    text, None, complex and NaN or infinite values are refused before any
    file is written. The CSV holds one ``quantity,value`` row per result.

    Returns:
        The written paths keyed ``json``, ``csv`` and ``html``.
    """
    results = {key: finite(key, value) for key, value in report["results"].items()}
    clean = {**report, "results": results}
    text = json.dumps(clean, indent=2, allow_nan=False)
    folder = Path(output_dir)
    folder.mkdir(parents=True, exist_ok=True)
    paths = {kind: folder / name for kind, name in RISER_OUTPUT_NAMES.items()}
    paths["json"].write_text(text + "\n", encoding="utf-8")
    with paths["csv"].open("w", newline="", encoding="utf-8") as stream:
        writer = csv.writer(stream)
        writer.writerow(["quantity", "value"])
        writer.writerows([key, repr(value)] for key, value in results.items())
    esc = html.escape
    rows = "\n".join(
        f"<tr><td>{esc(key)}</td><td>{value!r}</td></tr>" for key, value in results.items()
    )
    unused = "\n".join(f"<li>{esc(key)}</li>" for key in report["inputs_not_passed"])
    title = esc(f"{report['riser_type']} riser: {report['name']}")
    paths["html"].write_text(
        f"<!DOCTYPE html>\n<html><head><meta charset=\"utf-8\"><title>{title}</title>"
        f"</head><body>\n<h1>{title}</h1>\n<p>Calculator: {esc(report['calculator'])}</p>\n"
        f"<table>\n<tr><th>quantity</th><th>value</th></tr>\n{rows}\n</table>\n"
        f"<p>Inputs no result depends on:</p>\n<ul>\n{unused}\n</ul>\n"
        "</body></html>\n",
        encoding="utf-8",
    )
    return paths


__all__ = [
    "run_riser_input",
    "write_riser_outputs",
    "UnifiedRiserType",
    "GeometryBlock",
    "MaterialBlock",
    "EnvironmentBlock",
    "AnalysisBlock",
    "SCRInput",
    "SLWRInput",
    "TTRInput",
    "DrillingInput",
    "FlexibleInput",
    "RiserInput",
    "RiserInputUnion",
    "validate_riser_input",
    "load_riser_input",
]
