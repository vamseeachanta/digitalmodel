#!/usr/bin/env python3
# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""
ABOUTME: CalculiX INP file writer — converts mesh data (nodes + elements) into
Abaqus-format .inp files for CalculiX ccx solver.
"""

import math
import re
from numbers import Real
from pathlib import Path
from typing import Optional

import numpy as np

from digitalmodel.common.validate import finite_values, non_negative_values

from .beam_connectivity import beam_connectivity, validate_beam_node_order
from .beam_validation import validate_beam_sections

# Element type mapping: gmsh name -> CalculiX type
ELEMENT_TYPE_MAP = {
    "Tetrahedron 4": "C3D4",
    "Tetrahedron 10": "C3D10",
    "Hexahedron 8": "C3D8",
    "Hexahedron 20": "C3D20",
    "Wedge 6": "C3D6",
    "Wedge 15": "C3D15",
    "Line 2": "B31",
    "Line 3": "B32",
    # CalculiX 2.22 manual (2024), sections 6.2 and 7.117.
    "Quadrilateral 4": "S4",
    "Quadrilateral 8": "S8R",
}

# CalculiX beam element types
BEAM_ELEMENT_TYPES = {"B31", "B32", "B32R"}
SHELL_ELEMENT_TYPES = {"S4", "S8R"}


def _name(value: str) -> str:
    """Reject input-deck delimiters in symbolic identifiers."""
    if not re.fullmatch(r"[A-Za-z][A-Za-z0-9_]*", value):
        raise ValueError("Names must start with a letter and contain letters, digits or underscores")
    return value


def _finite(value: float) -> float:
    value = float(value)
    if not math.isfinite(value):
        raise ValueError("Numeric input must be finite")
    return value


def plastic_curve(rows) -> list[tuple[float, float]]:
    """Return ``*PLASTIC`` rows as float pairs, refusing a curve ccx should not get.

    The curve must be non-empty pairs of finite (true stress, equivalent
    plastic strain), start at zero strain, keep stress above zero and strain
    at or above zero, with strain rising and stress never falling.
    """
    curve = [tuple(map(_finite, row)) for row in rows]
    if not curve or any(len(row) != 2 for row in curve):
        raise ValueError("Plastic rows require stress and plastic strain")
    if curve[0][1] != 0 or any(s <= 0 or e < 0 for s, e in curve):
        raise ValueError("Plastic curve must start at zero strain with positive stress")
    if any(b[1] <= a[1] or b[0] < a[0] for a, b in zip(curve, curve[1:])):
        raise ValueError("Plastic strain must increase and stress must not decrease")
    return curve


class INPWriter:
    """
    Write CalculiX-compatible INP files from mesh data.

    Mesh data uses 0-based indexing (gmsh convention). This writer converts
    all IDs to 1-based when writing the INP file (CalculiX convention).
    ``beam_node_order`` defaults to "calculix" (start, midpoint, end). With
    "gmsh", B32 and B32R rows (start, end, midpoint) are validated and reordered
    only during serialization; caller arrays and other element types are unchanged.
    ``quadratic_beam_type`` names the CalculiX element written for "Line 3":
    "B32" (default) or the reduced-integration "B32R" required for PIPE and BOX.

    Element groups without a CalculiX mapping make ``write`` fail (#2080).
    A caller that deliberately drops a group, such as boundary triangles of a
    volume mesh, names it in ``ignored_element_types``; ignored groups are not
    written and do not count toward exported element IDs. A supported type
    cannot be ignored.

    Solid elements take their material from ``add_solid_section``. Without
    one, the writer assigns ``EALL`` to the single defined material, and fails
    when zero or several materials make that assignment ambiguous.
    """

    def __init__(self, nodes: np.ndarray, elements: dict, *,
                 beam_node_order: str = "calculix",
                 quadratic_beam_type: str = "B32",
                 ignored_element_types=()):
        validate_beam_node_order(beam_node_order)
        if quadratic_beam_type not in ("B32", "B32R"):
            raise ValueError("quadratic_beam_type must be 'B32' or 'B32R'")
        self._element_types = {**ELEMENT_TYPE_MAP, "Line 3": quadratic_beam_type}
        if isinstance(ignored_element_types, str):
            raise ValueError("ignored_element_types must be a collection of names")
        ignored = frozenset(ignored_element_types)
        supported = sorted(ignored & self._element_types.keys())
        if supported:
            raise ValueError(f"Supported element types cannot be ignored: {supported}")
        self.ignored_element_types = ignored
        self.beam_node_order = beam_node_order
        self.nodes = nodes
        self.elements = elements
        self._materials: list[dict] = []
        self._node_sets: list[dict] = []
        self._element_sets: list[dict] = []
        self._beam_sections: list[dict] = []
        self._shell_sections: list[dict] = []
        self._solid_sections: list[dict] = []
        self._boundary_conditions: list[dict] = []
        self._loads: list[dict] = []
        self._steps: list[dict] = []

    def add_material(
        self, name: str, youngs_modulus: float, poissons_ratio: float
    ):
        """Add a material definition."""
        self._materials.append({
            "name": _name(name),
            "E": youngs_modulus,
            "nu": poissons_ratio,
        })

    def add_plasticity(self, material: str, rows):
        """Add (true stress, equivalent plastic strain) pairs.

        CalculiX 2.22 (2024), section 7.105: first strain is zero; stresses
        use the same units as E. Accepts TrueStressStrainCurve.plastic_table()
        output from the existing FFS material library; no allowables are inferred.
        """
        curve = plastic_curve(rows)
        for mat in self._materials:
            if mat["name"] == material:
                if "user" in mat:
                    raise ValueError("*PLASTIC is not written for a *USER MATERIAL")
                mat["plastic"] = curve
                return
        raise ValueError("Plasticity requires an existing material")

    def add_user_material(self, name: str, constants, depvar: int = 0):
        """Add an external (MFront) material: ``*USER MATERIAL`` and ``*DEPVAR``.

        ``name`` is ``@LIBRARY_FUNCTION`` (``mfront.mfront_material_name``);
        ``constants`` are finite values in the behaviour's order, written eight
        per line in fields of at most 20 characters (``_ccx_field``); ``depvar`` is the integer count of state variables, at least 0.
        Solid elements take it through the single-material ``EALL`` default.
        """
        if not isinstance(name, str) or not re.fullmatch(r"@[A-Z][A-Z0-9]*_[A-Z][A-Z0-9]*", name):
            raise ValueError("User material names have the form @LIBRARY_FUNCTION")
        values = finite_values("constants", constants).ravel().tolist()
        if not values:
            raise ValueError("A user material needs at least one constant")
        if type(depvar) is not int and not isinstance(depvar, np.integer) or depvar < 0:
            raise ValueError("depvar must be an integer of at least zero")
        self._materials.append({"name": name, "user": values, "depvar": int(depvar)})

    def add_shell_section(self, elset: str, material: str, thickness: float):
        """Homogeneous shell thickness; CalculiX 2.22 (2024), section 7.117."""
        thickness = _finite(thickness)
        if thickness <= 0:
            raise ValueError("Shell thickness must be positive")
        self._shell_sections.append({"elset": _name(elset),
                                     "material": _name(material), "thickness": thickness})

    def add_solid_section(self, elset: str, material: str):
        """Assign a material to a solid-only element set (CalculiX *SOLID SECTION).

        Solid sections must together cover every solid element exactly once.
        """
        self._solid_sections.append({"elset": _name(elset), "material": _name(material)})

    def add_node_set(self, name: str, node_ids: list[int]):
        """Define a named node set. node_ids are 0-based."""
        self._node_sets.append({"name": _name(name), "ids": node_ids})

    def add_element_set(self, name: str, element_ids: list[int]):
        """Define a named element set. element_ids are 0-based."""
        self._element_sets.append({"name": _name(name), "ids": element_ids})

    def add_boundary_condition(
        self, node_set: str, dof: int, value: float = 0.0
    ):
        """Add a boundary condition on a named node set."""
        if isinstance(dof, bool) or dof not in range(1, 7):
            raise ValueError("Structural degree of freedom must be from 1 through 6")
        target = self._steps[-1]["bcs"] if self._steps else self._boundary_conditions
        target.append({
            "node_set": _name(node_set), "dof": dof, "value": _finite(value),
        })

    def add_load(
        self,
        element_set: str,
        load_type: str,
        magnitude: float,
        direction: Optional[tuple] = None,
    ):
        """Add a load definition."""
        if load_type.lower() != "cload":
            raise ValueError("Use add_pressure for distributed loading; only cload is supported here")
        if direction is not None:
            direction = tuple(map(_finite, direction))
            if not any(direction) and magnitude != 0:
                raise ValueError("Nonzero load requires a nonzero direction")
            if len(direction) != 3:
                raise ValueError("Concentrated load direction requires three components")
        target = self._steps[-1]["loads"] if self._steps else self._loads
        target.append({
            "set": _name(element_set),
            "type": "cload",
            "magnitude": _finite(magnitude),
            "direction": direction,
        })

    def add_pressure(self, element_set: str, magnitude: float, face: str = "P"):
        """DLOAD pressure; shell P or solid P1..P6, per 2.22 section 7.43.

        Shell P acts along the positive element normal for positive magnitude;
        negative magnitude reverses it. Connectivity defines that normal.
        Solid pressures act on the selected numbered face.
        """
        if not re.fullmatch(r"P[1-6]?", face):
            raise ValueError("Pressure face must be P or P1 through P6")
        target = self._steps[-1]["loads"] if self._steps else self._loads
        target.append({"set": _name(element_set), "type": "pressure",
                       "magnitude": _finite(magnitude), "face": face})

    def add_hydrostatic_pressure(self, element_elevations: dict[int, float], *,
                                 density: float, gravity: float,
                                 surface_elevation: float, face: str = "P"):
        """Piecewise constant centroid pressure from dp/dz=-rho*g.

        Density, gravity and vertical elevations are required consistent-unit
        inputs. Pressure is zero above the free surface; mesh refinement is
        required at the wet/dry boundary. Not an exact facewise linear load.
        DLOAD representation: CalculiX 2.22 (2024), section 7.43.
        For shell P the non-negative pressure acts along the positive element
        normal, representing fluid on the negative-normal side. Orient shell
        connectivity accordingly. For the opposite direction, reverse the
        connectivity or use add_pressure with a negative magnitude; this helper
        does not choose the wetted side from elevation alone.
        """
        density, gravity, surface_elevation = map(_finite, (density, gravity, surface_elevation))
        if density <= 0 or gravity <= 0 or not re.fullmatch(r"P[1-6]?", face):
            raise ValueError("Positive density and gravity and a valid pressure face are required")
        loads = []
        total = sum(len(data["connectivity"]) for name, data in self.elements.items()
                    if name in ELEMENT_TYPE_MAP)
        for eid, elevation in element_elevations.items():
            if (not isinstance(eid, (int, np.integer)) or isinstance(eid, bool)
                    or eid < 0 or eid >= total):
                raise ValueError("Element IDs must index the exported mesh")
            pressure = _finite(density * gravity * max(surface_elevation - _finite(elevation), 0))
            loads.append({"set": str(eid + 1), "type": "pressure",
                          "magnitude": pressure, "face": face})
        target = self._steps[-1]["loads"] if self._steps else self._loads
        target.extend(loads)

    def add_beam_section(
        self,
        elset: str,
        material: str,
        section_type: str,
        dimensions: tuple,
        direction: tuple = (0.0, 0.0, 1.0),
        offset1: float = 0.0,
        offset2: float = 0.0,
    ):
        """Add a beam section definition.

        Args:
            elset: Beam element set identifier (letters, digits and underscores,
                starting with a letter).
            material: Identifier in the same format or a registered user material.
            section_type: RECT, CIRC, PIPE or BOX in ASCII letters.
                Whitespace is removed and case is ignored.
            dimensions: Nonempty vector of positive finite real parameters.
                RECT: (width, height), CIRC: (diameter,), PIPE: (outer_r, thickness).
                BOX: (a, b, t1, t2, t3, t4). One wall may be zero for a U or C.
            direction: Normal direction vector for the beam cross-section.
                Supply three finite real components with at least one nonzero.
            offset1, offset2: Position of the reference line (the nodes)
                relative to the beam axis, in units of the section thickness
                in the local 1- and 2-direction. CalculiX 2.22 manual, 7.3
                *BEAM SECTION: 0.5 puts the reference line on the positive
                surface of the beam, -0.5 on the negative one. Written as
                OFFSET1 and OFFSET2 only when not zero.

        CIRC takes a diameter, not a radius; values are serialized unchanged.
        PIPE retains outer radius and wall thickness. Issue #1676's approved
        review cites CalculiX 2.22 sections 6.2 and 7.3 for these dimensions.
        At write time, CIRC requires B32 or B32R under the issue's recorded v2.21
        compatibility policy. PIPE and BOX require a nonempty set of B32R
        elements. Use quadratic beams with quadratic_beam_type="B32R".

        CalculiX 2.24 §§6.3.2, 6.3.3 and 7.3 define BOX and GENERAL. GENERAL
        requires U1 with I12 = 0, so this B31/B32/B32R writer rejects it.
        """
        name = "".join(section_type.split()) if isinstance(section_type, str) else ""
        shape = name.upper()
        if shape == "GENERAL":
            raise ValueError("GENERAL requires U1 with I12 = 0. This writer cannot export U1.")
        if not name.isascii() or shape not in {"RECT", "CIRC", "PIPE", "BOX"}:
            raise ValueError(
                f"Unknown beam section shape {section_type!r}. Expected RECT, CIRC, PIPE or BOX"
            )
        values = non_negative_values("dimensions", dimensions)
        if values.ndim != 1 or not values.size:
            raise ValueError("dimensions must be a nonempty vector")
        if shape == "BOX":
            if values.size != 6 or not values[:2].all() or (values[2:] == 0).sum() > 1:
                raise ValueError("BOX requires positive a, b and four walls with at most one zero")
        elif not values.all():
            raise ValueError("Section dimensions must be positive")
        vector = finite_values("direction", direction)
        if vector.shape != (3,) or not vector.any():
            raise ValueError("direction must be a nonzero three-component vector")
        if not isinstance(material, str) or material not in {m["name"] for m in self._materials}:
            _name(material)
        for name, value in (("offset1", offset1), ("offset2", offset2)):
            if (isinstance(value, bool) or not isinstance(value, Real)
                    or not np.isfinite(value)):
                raise ValueError(f"Beam section {name} must be a finite number")
        self._beam_sections.append({
            "offset1": float(offset1),
            "offset2": float(offset2),
            "elset": _name(elset),
            "material": material,
            "section_type": shape,
            "dimensions": tuple(values.tolist()),
            "direction": tuple(vector.tolist()),
        })

    def add_step(self, step_type: str = "static", description: str = "", *,
                 nlgeom: bool = False, increments: tuple | None = None,
                 modes: int | None = None, max_increments: int | None = None,
                 perturbation: bool = False, output_2d: bool = False,
                 dat_stress_set: str | None = None,
                 dat_force_sets: tuple[str, ...] = ()):
        """Start a step; subsequent BCs and loads belong to this step only.

        output_2d requests original shell nodes in FRD. dat_stress_set requests
        global integration-point tensors separately in DAT. dat_force_sets
        requests total nodal forces for each named set. These include applied
        loads, so use unloaded constrained sets for reactions.

        Pending BCs/loads before the first step move into that step. CalculiX
        itself retains static loads/BCs between steps (2.22 sections 7.5, 7.122,
        7.124); no OP=NEW reset is implied. Section 7.124 (*STEP), NLGEOM
        clause: geometric nonlinearity persists in later static steps until
        NLGEOM=NO. A static nlgeom=False writes that reset after an enabled
        step, including across an intervening buckling step. Buckling does not
        reset the static setting; its reference state follows PERTURBATION.
        """
        kind = step_type.lower()
        if kind in {"riks", "arc_length"}:
            raise NotImplementedError("Riks arc-length is not documented in CalculiX 2.22; collapse NOT_EVALUATED")
        if kind not in {"static", "buckle"}:
            raise ValueError("Supported steps are static and buckle")
        if kind == "buckle" and (type(modes) is not int or modes <= 0):
            raise ValueError("Buckling requires a positive integer mode count")
        if kind == "buckle" and (nlgeom or increments or max_increments):
            raise ValueError("Static controls cannot be applied to a buckling step")
        if kind == "static" and (modes is not None or perturbation):
            raise ValueError("Modes and perturbation are buckling-only controls")
        if max_increments is not None and (type(max_increments) is not int or max_increments <= 0):
            raise ValueError("Maximum increments must be a positive integer")
        if increments is not None:
            increments = tuple(map(_finite, increments))
            if len(increments) != 4 or not 0 < increments[2] <= increments[0] <= increments[3] <= increments[1]:
                raise ValueError("Require 0 < minimum <= initial <= maximum <= period")
        if isinstance(dat_force_sets, str):
            raise ValueError("DAT force output requires a collection of node sets")
        force_sets = tuple(_name(name) for name in dat_force_sets)
        self._steps.append({"type": kind, "description": description,
                            "dat_force_sets": force_sets,
                            "output_2d": output_2d,
                            "dat_stress_set": None if dat_stress_set is None else _name(dat_stress_set),
                            "nlgeom": nlgeom, "increments": increments, "modes": modes,
                            "max_increments": max_increments, "perturbation": perturbation,
                            "bcs": self._boundary_conditions, "loads": self._loads})
        self._boundary_conditions, self._loads = [], []

    # ------------------------------------------------------------------
    # Write
    # ------------------------------------------------------------------

    def write(self, filepath: Path) -> Path:
        """Write the .inp file and return its path."""
        filepath = Path(filepath)
        self._validate_element_types()
        validate_beam_sections(
            self.elements, self._element_sets, self._beam_sections,
            element_type_map=self._element_types, beam_types=BEAM_ELEMENT_TYPES,
            shell_types=SHELL_ELEMENT_TYPES,
        )
        solid_sections = self._validate_shell_sections()
        lines: list[str] = []

        self._write_heading(lines)
        self._write_nodes(lines)
        self._write_elements(lines)
        self._write_node_sets(lines)
        self._write_element_sets(lines)
        self._write_materials(lines)
        self._write_solid_sections(lines, solid_sections)
        self._write_beam_sections(lines)
        self._write_shell_sections(lines)
        self._write_steps(lines)

        filepath.write_text("\n".join(lines) + "\n")
        return filepath

    # ------------------------------------------------------------------
    # Private section writers
    # ------------------------------------------------------------------

    def _write_heading(self, lines: list[str]):
        lines.append("*HEADING")
        lines.append("CalculiX analysis generated by digitalmodel")

    def _write_nodes(self, lines: list[str]):
        lines.append("*NODE")
        for i, (x, y, z) in enumerate(self.nodes):
            lines.append(f"{i + 1}, {_ccx_field(x)}, {_ccx_field(y)}, {_ccx_field(z)}")

    def _write_elements(self, lines: list[str]):
        elem_id = 1
        for gmsh_name, data in self.elements.items():
            ccx_type = self._element_types.get(gmsh_name)
            if ccx_type is None:
                continue
            if ccx_type in BEAM_ELEMENT_TYPES:
                elset = f"EBEAM_{ccx_type}"
            elif ccx_type in SHELL_ELEMENT_TYPES:
                elset = f"ESHELL_{ccx_type}"
            else:
                elset = "EALL"
            lines.append(f"*ELEMENT, TYPE={ccx_type}, ELSET={elset}")
            connectivity = beam_connectivity(
                data["connectivity"], ccx_type, self.beam_node_order, len(self.nodes),
            )
            for row in connectivity:
                fields = [str(elem_id), *(str(int(n) + 1) for n in row)]
                # CalculiX splitline.f accepts 16 entries per record.
                if len(fields) > 16:
                    lines.append(", ".join(fields[:16]) + ",")
                    fields = fields[16:]
                lines.append(", ".join(fields))
                elem_id += 1

    def _write_node_sets(self, lines: list[str]):
        for ns in self._node_sets:
            lines.append(f"*NSET, NSET={ns['name']}")
            ids_1based = [str(nid + 1) for nid in ns["ids"]]
            for i in range(0, len(ids_1based), 16):
                lines.append(", ".join(ids_1based[i:i + 16]))

    def _write_element_sets(self, lines: list[str]):
        for es in self._element_sets:
            lines.append(f"*ELSET, ELSET={es['name']}")
            ids_1based = [str(eid + 1) for eid in es["ids"]]
            for i in range(0, len(ids_1based), 16):
                lines.append(", ".join(ids_1based[i:i + 16]))

    def _write_materials(self, lines: list[str]):
        for mat in self._materials:
            lines.append(f"*MATERIAL, NAME={mat['name']}")
            if "user" in mat:
                values = mat["user"]
                lines.append(f"*USER MATERIAL, CONSTANTS={len(values)}")
                # ccx usermaterials.f reads int(CONSTANTS/8)+1 lines, eight
                # values each, then the temperature; at a multiple of eight the
                # temperature line is mandatory (0.0: one set, so not used).
                fields = [_ccx_field(v) for v in values]
                if len(fields) % 8 == 0:
                    fields.append("0.0")
                lines.extend(", ".join(fields[i:i + 8])
                             for i in range(0, len(fields), 8))
                if mat["depvar"]:
                    lines.extend(["*DEPVAR", str(mat["depvar"])])
                continue
            lines.append("*ELASTIC")
            lines.append(f"{mat['E']}, {mat['nu']}")
            if "plastic" in mat:
                lines.append("*PLASTIC")
                lines.extend(f"{_ccx_field(stress)}, {_ccx_field(strain)}"
                             for stress, strain in mat["plastic"])

    def _write_solid_sections(self, lines: list[str], sections):
        for section in sections:
            lines.append(
                f"*SOLID SECTION, ELSET={section['elset']}, MATERIAL={section['material']}"
            )

    def _validate_element_types(self):
        """Reject element groups that would be dropped without being named."""
        unknown = sorted(
            str(name) for name in self.elements
            if name not in self._element_types and name not in self.ignored_element_types
        )
        if unknown:
            raise ValueError(
                f"Unsupported element types {unknown}; map them or name them in "
                "ignored_element_types"
            )

    def _validate_solid_sections(self, groups, solid_ids):
        """Resolve one material per solid element; reject ambiguous assignment."""
        materials = {m["name"] for m in self._materials}
        if not self._solid_sections:
            if solid_ids and len(materials) != 1:
                raise ValueError(
                    "Solid elements need add_solid_section unless exactly one "
                    f"material is defined; found {len(materials)}"
                )
            if not solid_ids:
                return []
            return [{"elset": "EALL", "material": self._materials[0]["name"]}]
        assigned = set()
        for section in self._solid_sections:
            ids = groups.get(section["elset"].upper(), set())
            if not ids or not ids <= solid_ids or assigned & ids:
                raise ValueError("Solid section requires a nonempty, disjoint solid-only set")
            if section["material"] not in materials:
                raise ValueError("Solid section material is undefined")
            assigned.update(ids)
        if assigned != solid_ids:
            raise ValueError("Every solid element requires exactly one solid section")
        return list(self._solid_sections)

    def _write_beam_sections(self, lines: list[str]):
        for bs in self._beam_sections:
            head = (
                f"*BEAM SECTION, ELSET={bs['elset']}, "
                f"MATERIAL={bs['material']}, SECTION={bs['section_type']}"
            )
            for name in ("offset1", "offset2"):
                if bs.get(name, 0.0):
                    head += f", {name.upper()}={bs[name]!r}"
            lines.append(head)
            lines.append(", ".join(str(d) for d in bs["dimensions"]))
            lines.append(", ".join(str(v) for v in bs["direction"]))

    def _write_shell_sections(self, lines):
        for section in self._shell_sections:
            lines.append(f"*SHELL SECTION, ELSET={section['elset']}, MATERIAL={section['material']}")
            lines.append(str(section["thickness"]))

    def _validate_shell_sections(self):
        """Require exactly one section per shell and solid element; reject mixed sets.

        Returns the solid sections to write.
        """
        groups, shell_ids, solid_ids, kinds, eid = {}, set(), set(), {}, 0
        for name, data in self.elements.items():
            kind = self._element_types.get(name)
            if kind is None:
                continue
            ids = set(range(eid, eid + len(data["connectivity"])))
            kinds.update(dict.fromkeys(ids, kind))
            if kind in SHELL_ELEMENT_TYPES:
                groups[f"ESHELL_{kind}"] = ids
                shell_ids.update(ids)
            else:
                group = f"EBEAM_{kind}" if kind in BEAM_ELEMENT_TYPES else "EALL"
                groups.setdefault(group, set()).update(ids)
                if kind not in BEAM_ELEMENT_TYPES:
                    solid_ids.update(ids)
            eid += len(ids)
        for group in self._element_sets:
            groups.setdefault(group["name"].upper(), set()).update(group["ids"])
        assigned = set()
        for section in self._shell_sections:
            ids = groups.get(section["elset"].upper(), set())
            if not ids or not ids <= shell_ids or assigned & ids:
                raise ValueError("Shell section requires a nonempty, disjoint shell-only set")
            if section["material"] not in {m["name"] for m in self._materials}:
                raise ValueError("Shell section material is undefined")
            assigned.update(ids)
        if assigned != shell_ids:
            raise ValueError("Every shell element requires a shell section")
        solid_sections = self._validate_solid_sections(groups, solid_ids)
        for step in self._steps:
            target = step["dat_stress_set"]
            if target is not None and not groups.get(target.upper()):
                raise ValueError("DAT stress output requires a nonempty element set")
        self._validate_pressures(groups, shell_ids, kinds)
        return solid_sections

    def _validate_pressures(self, groups, shell_ids, kinds):
        loads = self._loads + [load for step in self._steps for load in step["loads"]]
        for load in loads:
            if load["type"] != "pressure":
                continue
            ids = ({int(load["set"]) - 1} if load["set"].isdigit()
                   else groups.get(load["set"].upper(), set()))
            if not ids or not ids <= kinds.keys() or (ids & shell_ids and not ids <= shell_ids):
                raise ValueError("Pressure requires a nonempty, unmixed element set")
            shell = ids <= shell_ids
            if shell != (load["face"] == "P"):
                raise ValueError("Pressure requires P for shells and a numbered solid face")
            if not shell:
                # Face counts follow CalculiX 2.22 (2024), section 7.43.
                faces = {"C3D4": 4, "C3D10": 4, "C3D6": 5, "C3D15": 5,
                         "C3D8": 6, "C3D20": 6}
                if any(int(load["face"][1:]) > faces.get(kinds[i], 0) for i in ids):
                    raise ValueError("Pressure face is not supported by the selected elements")

    def _write_steps(self, lines: list[str]):
        if not self._steps and (self._boundary_conditions or self._loads):
            self.add_step()
        nlgeom_active = False
        for step in self._steps:
            options = []
            if step["nlgeom"]:
                options.append("NLGEOM")
                nlgeom_active = True
            elif step["type"] == "static" and nlgeom_active:
                options.append("NLGEOM=NO")
                nlgeom_active = False
            if step["perturbation"]:
                options.append("PERTURBATION")
            if step["max_increments"] is not None:
                options.append(f"INC={step['max_increments']}")
            lines.append("*STEP" + (", " + ", ".join(options) if options else ""))
            lines.append(f"*{step['type'].upper()}")
            if step["type"] == "buckle":
                lines.append(str(step["modes"]))
            elif step["increments"] is not None:
                lines.append(", ".join(map(str, step["increments"])))
            self._write_boundary_conditions(lines, step["bcs"])
            self._write_loads(lines, step["loads"])
            for name in step["dat_force_sets"]:
                if not any(ns["name"] == name and len(ns["ids"]) for ns in self._node_sets):
                    raise ValueError("DAT force output requires a nonempty node set")
                lines.extend([f"*NODE PRINT, NSET={name}, TOTALS=ONLY", "RF"])
            if step["dat_stress_set"] is not None:
                lines.extend([f"*EL PRINT, ELSET={step['dat_stress_set']}, GLOBAL=YES", "S"])
            output = ", OUTPUT=2D" if step["output_2d"] else ""
            lines.append("*NODE FILE" + output)
            lines.append("U")
            lines.append("*EL FILE" + output)
            lines.append("S, E, PEEQ" if step["type"] == "static" else "S")
            lines.append("*END STEP")

    def _write_boundary_conditions(self, lines: list[str], conditions):
        if not conditions:
            return
        lines.append("*BOUNDARY")
        for bc in conditions:
            lines.append(
                f"{bc['node_set']}, {bc['dof']}, {bc['dof']}, {_ccx_field(bc['value'])}"
            )

    def _write_loads(self, lines: list[str], loads):
        for load in loads:
            if load["type"] == "pressure":
                lines.extend(["*DLOAD",
                              f"{load['set']}, {load['face']}, {_ccx_field(load['magnitude'])}"])
            if load["type"].lower() == "cload":
                lines.append("*CLOAD")
                direction = load.get("direction") or (1, 0, 0)
                for dof_idx, component in enumerate(direction, start=1):
                    if component != 0:
                        mag = load["magnitude"] * component
                        lines.append(f"{load['set']}, {dof_idx}, {_ccx_field(mag)}")


def _ccx_field(value) -> str:
    """Write a constant in at most 20 characters, as ccx reads it.

    Used for material constants and for the *BOUNDARY, *CLOAD and *DLOAD
    values. CalculiX 2.23 refused a 22-character *CLOAD value
    (``-1.043964670300677E-13``) with ``*ERROR reading *CLOAD`` (#6788).

    CalculiX ``usermaterials.f`` reads each field as ``textpart(i)(1:20)``
    with ``f20.0``, so a longer ``repr`` is cut and misread without error
    (``1.234567890123456e-05`` is read as ``1.234567890123456``). The shortest
    round-trip ``repr`` is kept when it fits; otherwise the most digits that
    fit in E format: 13 after the point for a two-digit exponent, 12 for a
    three-digit one, a relative error of at most 5e-13.
    """
    value = float(value)
    text = repr(value)
    if len(text) <= 20:
        return text
    for digits in range(16, 0, -1):
        text = f"{value:.{digits}E}"
        if len(text) <= 20:
            return text
    raise ValueError(f"Cannot write {value!r} in 20 characters")  # pragma: no cover
