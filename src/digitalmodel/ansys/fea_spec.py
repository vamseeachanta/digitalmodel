# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""FEA specification and APDL text generation (YAML in, APDL text out).

``FEASpec`` is one validated description of a finite element job:
geometry, materials, element types, mesh, load cases, load combinations,
solution settings and post-processing requests.  ``FEASpecRunner`` turns
the spec into APDL text, one deck per load case, by calling the existing
text generators in this package.

Boundaries of this module:

* It only writes text.  It never starts the analysis program and imports
  none of the runner modules.
* The geometry blocks come from helper generators that are not full
  runnable models (see ``agent-pack.md``).  A deck from this module
  inherits that status: review it before any use.
* Load combinations are validated and listed in a comment block only.
  No ``LCDEF`` / ``LCOPER`` commands and no multi-step solves yet.
* Units are mm, N, MPa, tonne ("MPA") only.
"""

from __future__ import annotations

import dataclasses
import math
import re
import warnings
from pathlib import Path
from typing import Annotated, Any, Literal, Union

import yaml
from pydantic import BaseModel, ConfigDict, Field, model_validator

from digitalmodel.ansys.apdl_generator import (
    APDLGenerator,
    APDLScriptConfig,
    BoundaryCondition,
    ElementTypeConfig,
    MaterialConfig,
    MeshConfig,
    PostProcessConfig,
    SolutionConfig,
)
from digitalmodel.ansys.bolt_analysis import BoltAnalysisGenerator, FlangeConfig
from digitalmodel.ansys.pressure_vessel import (
    NozzleLoad,
    PressureVesselGenerator,
    VesselGeometry,
)
from digitalmodel.ansys.weld_assessment import (
    StressClassificationLine,
    WeldAssessmentGenerator,
)

_NAME_RE = re.compile(r"^[A-Za-z0-9_-]+$")
_BC_TYPES = {"displacement", "force", "pressure", "convection"}
_ANALYSIS_TYPES = {"STATIC", "MODAL", "TRANS", "HARMIC"}
_MESH_SHAPES = {"TET", "HEX", "QUAD", "TRI"}


def _bool_field_names() -> set[str]:
    """Names of all bool-typed fields in the reused dataclasses."""
    names = {"vessel_scls"}
    for dc in (SolutionConfig, PostProcessConfig, MeshConfig, BoundaryCondition):
        names |= {f.name for f in dataclasses.fields(dc) if f.type in ("bool", bool)}
    return names


_BOOL_FIELDS = _bool_field_names()


def _check_text(text: str, key: str) -> None:
    if "\n" in text or "\r" in text:
        raise ValueError(f"'{key}': line breaks are not allowed in text values")
    if "$" in text:
        raise ValueError(f"'{key}': '$' (APDL command separator) is not allowed")


def _check_raw(value: Any, key: str = "") -> None:
    """Reject bool in number fields and APDL-injecting text (line break, $)."""
    if isinstance(value, bool):
        if key not in _BOOL_FIELDS:
            raise ValueError(f"'{key}': a bool is not a valid number")
    elif isinstance(value, str):
        _check_text(value, key)
    elif isinstance(value, dict):
        for k, v in value.items():
            if isinstance(k, str):
                _check_text(k, str(k))
            _check_raw(v, str(k) if not isinstance(v, (dict, list)) else key)
    elif isinstance(value, (list, tuple)):
        for v in value:
            _check_raw(v, key)


def _check_finite(value: Any, path: str = "") -> None:
    if isinstance(value, float) and not math.isfinite(value):
        raise ValueError(f"'{path}': NaN or infinity is not allowed")
    if isinstance(value, dict):
        for k, v in value.items():
            _check_finite(v, f"{path}.{k}")
    elif isinstance(value, (list, tuple)):
        for i, v in enumerate(value):
            _check_finite(v, f"{path}[{i}]")


class LoadCase(BaseModel):
    """One load case: boundary conditions plus optional nozzle loads."""

    model_config = ConfigDict(extra="forbid")

    name: str
    boundary_conditions: list[BoundaryCondition] = Field(default_factory=list)
    nozzle_loads: list[NozzleLoad] = Field(default_factory=list)


class LoadCombination(BaseModel):
    """Named combination: load case name -> factor (listed in a comment only)."""

    model_config = ConfigDict(extra="forbid")

    name: str
    factors: dict[str, float]


class VesselGeometrySpec(BaseModel):
    """Pressure vessel geometry (mm)."""

    model_config = ConfigDict(extra="forbid")

    kind: Literal["pressure_vessel"]
    vessel: VesselGeometry


class FlangeGeometrySpec(BaseModel):
    """Flange geometry (mm)."""

    model_config = ConfigDict(extra="forbid")

    kind: Literal["flange"]
    flange: FlangeConfig


class MeshChecks(BaseModel):
    """Modelling heuristics for mesh warnings (not code requirements)."""

    model_config = ConfigDict(extra="forbid")

    max_size_to_thickness: float = 1.0  # element size / governing thickness
    max_size_to_span: float = 0.25  # element size / characteristic span


class PostprocessSpec(BaseModel):
    """Post-processing requests."""

    model_config = ConfigDict(extra="forbid")

    results: PostProcessConfig = Field(default_factory=PostProcessConfig)
    scls: list[StressClassificationLine] = Field(default_factory=list)
    vessel_scls: bool = False  # standard vessel paths (pressure_vessel only)


class OutputSpec(BaseModel):
    """Output preferences."""

    model_config = ConfigDict(extra="forbid")

    basename: str = "deck"


class FEASpec(BaseModel):
    """Complete FEA job description."""

    model_config = ConfigDict(extra="forbid")

    version: Literal["1.0"] = "1.0"
    title: str
    units: Literal["MPA"] = "MPA"
    geometry: Annotated[
        Union[VesselGeometrySpec, FlangeGeometrySpec], Field(discriminator="kind")
    ]
    materials: list[MaterialConfig]
    element_types: list[ElementTypeConfig]
    mesh: MeshConfig = Field(default_factory=MeshConfig)
    mesh_checks: MeshChecks = Field(default_factory=MeshChecks)
    load_cases: list[LoadCase]
    combinations: list[LoadCombination] = Field(default_factory=list)
    solution: SolutionConfig = Field(default_factory=SolutionConfig)
    postprocess: PostprocessSpec = Field(default_factory=PostprocessSpec)
    output: OutputSpec = Field(default_factory=OutputSpec)

    @model_validator(mode="before")
    @classmethod
    def _raw_checks(cls, data: Any) -> Any:
        _check_raw(data)
        return data

    @model_validator(mode="after")
    def _cross_checks(self) -> FEASpec:
        _check_finite(self.model_dump(mode="python"))
        if not self.materials or not self.element_types:
            raise ValueError("at least one material and one element type are required")
        if not self.load_cases:
            raise ValueError("at least one load case is required")
        _unique([m.mat_id for m in self.materials], "material id")
        _unique([e.type_id for e in self.element_types], "element type id")
        case_names = [c.name for c in self.load_cases]
        _unique(case_names, "load case name")
        _unique([c.name for c in self.combinations], "combination name")
        for name in case_names + [c.name for c in self.combinations]:
            if not _NAME_RE.match(name):
                raise ValueError(f"name '{name}' must match [A-Za-z0-9_-]+")
        if not _NAME_RE.match(self.output.basename):
            raise ValueError("output.basename must match [A-Za-z0-9_-]+")
        if "\n" in self.title or "\r" in self.title:
            raise ValueError("title must be one line")
        for combo in self.combinations:
            for key in combo.factors:
                if key not in case_names:
                    raise ValueError(
                        f"combination '{combo.name}': unknown load case '{key}'"
                    )
        for bc in (b for c in self.load_cases for b in c.boundary_conditions):
            if bc.bc_type not in _BC_TYPES:
                raise ValueError(f"unknown bc_type '{bc.bc_type}'")
        if self.solution.analysis_type.upper() not in _ANALYSIS_TYPES:
            raise ValueError(f"unknown analysis_type '{self.solution.analysis_type}'")
        if self.mesh.mesh_shape.upper() not in _MESH_SHAPES:
            raise ValueError(f"unknown mesh_shape '{self.mesh.mesh_shape}'")
        self._check_geometry()
        return self

    def _governing(self) -> tuple[float, float]:
        """Return (governing thickness, characteristic span) in mm."""
        g = self.geometry
        if isinstance(g, VesselGeometrySpec):
            return g.vessel.wall_thickness_mm, g.vessel.inner_diameter_mm
        return g.flange.flange_thickness_mm, g.flange.flange_od_mm

    def _check_geometry(self) -> None:
        thickness, span = self._governing()
        if min(thickness, span, self.mesh.element_size_mm) <= 0:
            raise ValueError("thickness, span and mesh element size must be positive")
        g = self.geometry
        if isinstance(g, FlangeGeometrySpec):
            if g.flange.material_id not in {m.mat_id for m in self.materials}:
                raise ValueError(
                    f"flange material_id {g.flange.material_id} is not in materials"
                )
            if any(c.nozzle_loads for c in self.load_cases):
                raise ValueError("nozzle_loads need pressure_vessel geometry")
            if self.postprocess.vessel_scls:
                raise ValueError("vessel_scls needs pressure_vessel geometry")
        else:
            known = {n.nozzle_id for n in g.vessel.nozzle_locations}
            for case in self.load_cases:
                for load in case.nozzle_loads:
                    if load.nozzle_id not in known:
                        raise ValueError(
                            f"load case '{case.name}': unknown nozzle '{load.nozzle_id}'"
                        )
        size = self.mesh.element_size_mm
        if size > self.mesh_checks.max_size_to_thickness * thickness:
            warnings.warn(
                f"element size {size} mm exceeds "
                f"{self.mesh_checks.max_size_to_thickness} x thickness {thickness} mm",
                UserWarning,
                stacklevel=2,
            )
        if size > self.mesh_checks.max_size_to_span * span:
            warnings.warn(
                f"element size {size} mm exceeds "
                f"{self.mesh_checks.max_size_to_span} x span {span} mm",
                UserWarning,
                stacklevel=2,
            )

    # -- file helpers -------------------------------------------------------

    @classmethod
    def from_yaml(cls, path: str | Path) -> FEASpec:
        """Load a spec from a YAML file."""
        with open(path, encoding="utf-8") as f:
            data = yaml.safe_load(f)
        return cls.model_validate(data)

    def to_yaml(self, path: str | Path) -> Path:
        """Save the spec to a YAML file."""
        path = Path(path)
        data = self.model_dump(mode="json", exclude_none=True)
        with open(path, "w", encoding="utf-8", newline="\n") as f:
            yaml.dump(data, f, default_flow_style=False, sort_keys=False)
        return path

    def to_json_schema(self) -> dict:
        """Export JSON Schema for external validation."""
        return self.model_json_schema()


def _unique(values: list, label: str) -> None:
    if len(set(values)) != len(values):
        raise ValueError(f"duplicate {label}")


class FEASpecRunner:
    """Turn an :class:`FEASpec` into APDL text.  Does not run anything."""

    def __init__(self, spec: FEASpec) -> None:
        self.spec = spec

    def generate(self, case_name: str) -> str:
        """Return the APDL deck text for one load case."""
        spec = self.spec
        cases = {c.name: c for c in spec.load_cases}
        if case_name not in cases:
            raise ValueError(f"unknown load case '{case_name}'")
        case = cases[case_name]
        gen = APDLGenerator()
        et0 = spec.element_types[0]
        mat_id = spec.materials[0].mat_id

        g = spec.geometry
        if isinstance(g, VesselGeometrySpec):
            geometry = PressureVesselGenerator().generate_vessel_geometry(g.vessel)
        else:
            geometry = BoltAnalysisGenerator().generate_flange_model(g.flange)
            mat_id = g.flange.material_id
        geometry = _drop_first_line(geometry, "/PREP7")  # materials block opens it

        attrs = ["! Meshing attributes: first element type; flange or first material",
                 f"TYPE,{et0.type_id}", f"MAT,{mat_id}"]
        if et0.real_constants:
            attrs.append(f"REAL,{et0.type_id}")
        attrs.append("")

        parts = [
            gen.generate_header(APDLScriptConfig(title=spec.title, units=spec.units)),
            f"! Spec: {spec.title}  (version {spec.version})",
            f"! Load case: {case_name}",
            "! Generated text; not executed. Review before use.",
            "",
            gen.generate_materials(spec.materials),
            gen.generate_element_types(spec.element_types),
            geometry,
            "\n".join(attrs),
            gen.generate_mesh_commands(spec.mesh),
            f"! ===== Load case: {case_name} =====",
            gen.generate_boundary_conditions(case.boundary_conditions),
        ]
        if case.nozzle_loads:
            ids = ", ".join(f"NOZZLE_{n.nozzle_id}_PILOT" for n in case.nozzle_loads)
            parts.append(
                f"! NOTE: this deck does not create the component(s) {ids}.\n"
                "! Define each as the pilot node of its nozzle end (CM,name,NODE)\n"
                "! before the loads below are applied.\n"
            )
            parts.append(PressureVesselGenerator().generate_nozzle_loads(case.nozzle_loads))
        if spec.combinations:
            parts.append(_combination_comment(spec.combinations))
        parts.append(gen.generate_solution(spec.solution))
        parts.append(gen.generate_postprocess(spec.postprocess.results))
        if spec.postprocess.vessel_scls and isinstance(g, VesselGeometrySpec):
            parts.append(
                PressureVesselGenerator().generate_stress_classification_paths(g.vessel)
            )
        for scl in spec.postprocess.scls:
            parts.append(WeldAssessmentGenerator().generate_stress_linearization(scl))
        if len(parts[-1].splitlines()) and not parts[-1].rstrip().endswith("FINISH"):
            parts.append("FINISH\n")  # SCL blocks do not close /POST1
        return "\n".join(parts)

    def generate_all(self) -> dict[str, str]:
        """Return one deck per load case, keyed by case name."""
        return {c.name: self.generate(c.name) for c in self.spec.load_cases}

    def write(self, out_dir: str | Path) -> list[Path]:
        """Write ``<basename>_<case>.inp`` per load case; return the paths."""
        out = Path(out_dir)
        out.mkdir(parents=True, exist_ok=True)
        paths = []
        for name, text in self.generate_all().items():
            path = out / f"{self.spec.output.basename}_{name}.inp"
            with open(path, "w", encoding="utf-8", newline="\n") as f:
                f.write(text)
            paths.append(path)
        return paths


def _drop_first_line(text: str, line: str) -> str:
    lines = text.split("\n")
    return "\n".join(lines[1:]) if lines and lines[0] == line else text


def _combination_comment(combos: list[LoadCombination]) -> str:
    lines = ["! --- Load combinations (listed only; not solved here) ---"]
    for c in combos:
        terms = " + ".join(f"{f} x {k}" for k, f in c.factors.items())
        lines.append(f"! {c.name}: {terms}")
    lines.append("")
    return "\n".join(lines)


__all__ = [
    "FEASpec",
    "FEASpecRunner",
    "LoadCase",
    "LoadCombination",
    "MeshChecks",
    "OutputSpec",
    "PostprocessSpec",
    "FlangeGeometrySpec",
    "VesselGeometrySpec",
]
