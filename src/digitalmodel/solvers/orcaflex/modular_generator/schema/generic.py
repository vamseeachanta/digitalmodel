"""Generic OrcaFlex model schema with typed core fields + properties pass-through.

Covers all OrcaFlex object types (28+ found across 62 example models).
Each object has typed core fields for key properties and a ``properties``
bag that passes through all remaining OrcaFlex properties verbatim.
This guarantees round-trip fidelity between monolithic and modular models.
"""

from __future__ import annotations

import math
from typing import Any, Literal

import numpy as np
from pydantic import BaseModel, Field, field_validator, model_validator

from ._numbers import reject_boolean
from .beam_blade import BeamBlade
from .wave_drift import VesselSlowDrift, VesselTypeWaveDrift


class GenericObject(BaseModel):
    """Base for all generic OrcaFlex objects.

    Attributes:
        name: Object name (unique within its type).
        properties: Pass-through dict of all OrcaFlex properties not
            captured by typed fields. Builder merges these verbatim
            into the output YAML.
    """

    name: str = Field(..., min_length=1, description="Object name")
    properties: dict[str, Any] = Field(
        default_factory=dict,
        description="Pass-through OrcaFlex properties",
    )


class GenericLineType(GenericObject):
    """OrcaFlex LineType definition.

    Attributes:
        category: LineType category (General, Homogeneous Pipe, etc.).
        outer_diameter: Outer diameter (m).
        inner_diameter: Inner diameter (m).
        mass_per_length: Mass per unit length (te/m).
        bending_stiffness: Bending stiffness EI (kN.m2).
        axial_stiffness: Axial stiffness EA (kN).
    """

    category: str | None = Field(default=None, description="LineType category")
    outer_diameter: float | str | None = Field(default=None, description="OD (m) or data name ref")
    inner_diameter: float | str | None = Field(default=None, description="ID (m) or data name ref")
    mass_per_length: float | str | None = Field(
        default=None, description="Mass per length (te/m) or data name ref"
    )
    routed_mass_and_od: tuple[float, float] | None = Field(
        default=None,
        description="Original polyester dry mass (te/m) and displacement OD (m) from routing",
    )
    bending_stiffness: float | str | list | None = Field(
        default=None, description="EI (kN.m2) or data name ref"
    )
    axial_stiffness: float | str | None = Field(default=None, description="EA (kN) or data name ref")

    @field_validator("outer_diameter", mode="before")
    @classmethod
    def _check_od(cls, value):
        return reject_boolean(value)

    def validate_displacement_override(self, properties: dict[str, Any]) -> None:
        """Check the final mass and OD after typed fields override native properties."""
        if self.routed_mass_and_od is None:
            return
        routed_mass, routed_od = self.routed_mass_and_od
        if properties.get("MassPerUnitLength") == routed_mass:
            return

        od = properties.get("OD")
        if isinstance(od, str):
            try:
                number = float(od)
            except ValueError:
                valid_od = bool(od.strip())  # Named data reference.
            else:
                valid_od = math.isfinite(number) and number > 0
        else:
            valid_od = type(od) in (float, int) and math.isfinite(od) and od > 0
        # A typed OD can explicitly confirm the original displacement.
        if valid_od and (self.outer_diameter is not None or od != routed_od):
            return
        raise ValueError(
            f"{self.name}: changing polyester dry mass requires a paired "
            "displacement OD (outer_diameter) for that construction"
        )


class GenericVesselType(GenericObject):
    """OrcaFlex VesselType definition.

    Attributes:
        length: Vessel length (m).
        wave_drift: Wave drift QTF method and data for the draughts.
    """

    length: float | None = Field(default=None, description="Vessel length (m)")
    wave_drift: VesselTypeWaveDrift | None = Field(
        default=None, description="Wave drift QTF method and data"
    )


class GenericVessel(GenericObject):
    """OrcaFlex Vessel instance.

    Attributes:
        vessel_type: Reference to VesselType name.
        connection: Connection string.
        initial_position: Initial position [x, y, z] (m).
        length: Vessel length (m).
        slow_drift: Second-order effects included in a calculated motion.
    """

    vessel_type: str | None = Field(default=None, description="VesselType reference")
    connection: str | None = Field(default=None, description="Connection")
    initial_position: list[float] | None = Field(
        default=None, description="Initial position [x, y, z] (m)"
    )
    length: float | None = Field(default=None, description="Vessel length (m)")
    slow_drift: VesselSlowDrift | None = Field(
        default=None, description="Slow-drift effects and motion split"
    )


class GenericLine(GenericObject):
    """OrcaFlex Line instance.

    Lines are complex objects with sections, connections, attachments.
    Most properties pass through via the ``properties`` bag.

    Attributes:
        line_type_refs: Informational list of line type names used
            (extracted from sections). Not used by builder directly.
    """

    line_type_refs: list[str] = Field(
        default_factory=list,
        description="Line type names used (informational)",
    )


class GenericBuoy6D(GenericObject):
    """OrcaFlex 6D Buoy instance.

    Attributes:
        buoy_type: Buoy type reference.
        connection: Connection string.
        initial_position: Initial position [x, y, z] (m).
        mass: Buoy mass (te).
        volume: Displaced volume (m3).
    """

    buoy_type: str | None = Field(default=None, description="Buoy type reference")
    connection: str | None = Field(default=None, description="Connection")
    initial_position: list[float] | None = Field(
        default=None, description="Initial position [x, y, z] (m)"
    )
    mass: float | None = Field(default=None, description="Mass (te)")
    volume: float | None = Field(default=None, description="Displaced volume (m3)")


class GenericBuoy3D(GenericObject):
    """OrcaFlex 3D Buoy instance.

    Attributes:
        connection: Connection string.
        initial_position: Initial position [x, y, z] (m).
        mass: Buoy mass (te).
        volume: Displaced volume (m3).
    """

    connection: str | None = Field(default=None, description="Connection")
    initial_position: list[float] | None = Field(
        default=None, description="Initial position [x, y, z] (m)"
    )
    mass: float | None = Field(default=None, description="Mass (te)")
    volume: float | None = Field(default=None, description="Displaced volume (m3)")


class GenericShape(GenericObject):
    """OrcaFlex Shape instance.

    Attributes:
        shape_type: Shape type (Drawing, Elastic solid, etc.).
        shape: Shape geometry reference.
        connection: Connection string.
        origin: Shape origin [x, y, z] (m).
    """

    shape_type: str | None = Field(default=None, description="Shape type")
    shape: str | None = Field(default=None, description="Shape geometry")
    connection: str | None = Field(default=None, description="Connection")
    origin: list[float] | None = Field(
        default=None, description="Shape origin [x, y, z] (m)"
    )
    length: float | None = Field(default=None, description="Shape length (m)")
    mass: float | None = Field(default=None, description="Shape mass (te)")
    volume: float | None = Field(default=None, description="Shape volume (m3)")


ConstraintDOF = Literal["x", "y", "z", "Rx", "Ry", "Rz"]
CONSTRAINT_DOFS: tuple[str, ...] = ("x", "y", "z", "Rx", "Ry", "Rz")


class GenericConstraint(GenericObject):
    """OrcaFlex Constraint instance.

    Give ``out_frame_connection`` to join two bodies: the constraint is then
    double-sided and solved by the indirect method. ``stiffness_matrix`` and
    ``damping_matrix`` select the matrix method, which needs OrcaFlex 11.6 or
    later. Rows and columns are x, y, z, Rx, Ry, Rz in the in-frame axes, in
    kN, m, s and rad; six values mean a diagonal matrix.

    To hinge two rigid bodies, free all six degrees of freedom and give every
    direction but the hinge axis a high stiffness. This keeps the system
    solvable, where fixed directions would over-determine it.

    Attributes:
        in_frame_connection: In-frame connection string.
        constraint_type: Constraint type (Calculated DOFs, Imposed motion).
        in_frame_initial_position: In-frame position on its parent (m).
        in_frame_initial_attitude: In-frame azimuth, declination, gamma (deg).
        out_frame_connection: Second body, for a double-sided constraint.
        out_frame_initial_position: Out-frame position on its parent (m).
        out_frame_initial_attitude: Out-frame azimuth, declination, gamma (deg).
        free_dofs: Free degrees of freedom; the others are fixed.
        stiffness_matrix: 6x6 stiffness, or its six diagonal terms.
        damping_matrix: 6x6 damping, or its six diagonal terms.
    """

    in_frame_connection: str | None = Field(
        default=None, description="In-frame connection"
    )
    constraint_type: str | None = Field(
        default=None, description="Constraint type"
    )
    in_frame_initial_position: list[float] | None = Field(
        default=None, min_length=3, max_length=3,
        description="In-frame position on its parent [x, y, z] (m)",
    )
    in_frame_initial_attitude: list[float] | None = Field(
        default=None, min_length=3, max_length=3,
        description="In-frame azimuth, declination, gamma (deg)",
    )
    out_frame_connection: str | None = Field(
        default=None, description="Second body of a double-sided constraint"
    )
    out_frame_initial_position: list[float] | None = Field(
        default=None, min_length=3, max_length=3,
        description="Out-frame position on its parent [x, y, z] (m)",
    )
    out_frame_initial_attitude: list[float] | None = Field(
        default=None, min_length=3, max_length=3,
        description="Out-frame azimuth, declination, gamma (deg)",
    )
    free_dofs: list[ConstraintDOF] | None = Field(
        default=None, description="Free degrees of freedom; the others are fixed"
    )
    stiffness_matrix: list[list[float]] | None = Field(
        default=None,
        description="6x6 stiffness (kN/m, kN/rad, kN.m/m, kN.m/rad) or its diagonal",
    )
    damping_matrix: list[list[float]] | None = Field(
        default=None,
        description="6x6 damping (stiffness units x s) or its diagonal",
    )

    @field_validator("stiffness_matrix", "damping_matrix", mode="before")
    @classmethod
    def _expand_diagonal(cls, value: Any) -> Any:
        """Read six plain numbers as the diagonal of a 6x6 matrix."""
        if (
            isinstance(value, (list, tuple)) and len(value) == 6
            and not any(isinstance(v, (list, tuple)) for v in value)
        ):
            return [[v if i == j else 0 for j in range(6)]
                    for i, v in enumerate(value)]
        return value

    @field_validator("stiffness_matrix", "damping_matrix")
    @classmethod
    def _check_passive_matrix(cls, value: list[list[float]] | None, info: Any) -> Any:
        """Require a finite, symmetric 6x6 matrix that adds no energy."""
        if value is None:
            return None
        if len(value) != 6 or any(len(row) != 6 for row in value):
            raise ValueError("must be 6x6, or six diagonal terms")
        matrix = np.array(value, dtype=float)
        if not np.isfinite(matrix).all():
            raise ValueError("entries must be finite")
        for i in range(6):
            for j in range(i + 1, 6):
                # Exact to roundoff: a typing error must not pass as a tolerance.
                if not math.isclose(matrix[i, j], matrix[j, i], rel_tol=1e-9):
                    raise ValueError(
                        f"must be symmetric: [{CONSTRAINT_DOFS[i]}, {CONSTRAINT_DOFS[j]}] "
                        f"is {matrix[i, j]:g} but [{CONSTRAINT_DOFS[j]}, "
                        f"{CONSTRAINT_DOFS[i]}] is {matrix[j, i]:g}"
                    )
        # Scale to a unit diagonal first, so that kN/m and kN.m/rad compare.
        diagonal = np.diag(matrix)
        scale = np.sqrt(np.where(diagonal > 0, diagonal, 1.0))
        if np.linalg.eigvalsh(matrix / np.outer(scale, scale)).min() < -1e-9:
            raise ValueError(
                "must be positive semi-definite: a joint cannot push its bodies "
                "away from the rest position"
            )
        return value

    @model_validator(mode="after")
    def _check_constraint_is_consistent(self) -> "GenericConstraint":
        """Reject typed data that OrcaFlex would hide or ignore."""
        out_frame_data = (
            self.out_frame_initial_position, self.out_frame_initial_attitude,
        )
        if self.out_frame_connection is None:
            connected = "OutFrameConnection" in self.properties
            if not connected and any(v is not None for v in out_frame_data):
                raise ValueError("out-frame position needs out_frame_connection")
        else:
            if self.properties.get("SolutionMethod", "Indirect") != "Indirect":
                raise ValueError(
                    "out_frame_connection needs SolutionMethod 'Indirect'"
                )
            if self.properties.get("DoubleSidedConnection", True) in (False, "No"):
                raise ValueError(
                    "out_frame_connection needs DoubleSidedConnection 'Yes'"
                )
        calculated = (
            self.free_dofs, self.stiffness_matrix, self.damping_matrix,
        )
        if any(v is not None for v in calculated) and (
            self.constraint_type not in (None, "Calculated DOFs")
        ):
            raise ValueError(
                "free_dofs and matrices need constraint_type 'Calculated DOFs'"
            )
        if self.stiffness_matrix is not None or self.damping_matrix is not None:
            method = self.properties.get("StiffnessAndDampingMethod", "Matrices")
            if method != "Matrices":
                raise ValueError(
                    f"StiffnessAndDampingMethod {method!r} conflicts with the matrices"
                )
            free = self.free_dofs
            rows = self.properties.get("DOFFree, DOFInitialValue")
            if free is None and rows is not None:
                if not isinstance(rows, (list, tuple)) or len(rows) != 6 or any(
                    not isinstance(row, (list, tuple)) or not row
                    or row[0] not in (True, False, "Yes", "No") for row in rows
                ):
                    raise ValueError("expected six native DOFFree flags")
                free = [axis for axis, row in zip(CONSTRAINT_DOFS, rows)
                        if row[0] in (True, "Yes")]
            if free is not None:
                ignored = [
                    dof for i, dof in enumerate(CONSTRAINT_DOFS)
                    if dof not in free
                    and any(m is not None and m[i][i]
                            for m in (self.stiffness_matrix, self.damping_matrix))
                ]
                if ignored:
                    raise ValueError(
                        f"matrix terms on fixed directions {ignored} have no "
                        "effect; add them to free_dofs"
                    )
        return self

    def native_properties(self) -> dict[str, Any]:
        """Return the typed joint data under their OrcaFlex names.

        These fields stay out of ``TYPED_FIELD_MAP``, so a model read back from
        OrcaFlex keeps them in ``properties`` as before. Data names follow the
        OrcaFlex 12.0 data list. An absent companion matrix defaults to zero only when the
        native properties also omit it.
        """
        native: dict[str, Any] = {}
        if self.out_frame_connection is not None:
            native["SolutionMethod"] = "Indirect"
            native["DoubleSidedConnection"] = True
            native["OutFrameConnection"] = self.out_frame_connection
        for key, value in (
            ("InFrameInitialPosition", self.in_frame_initial_position),
            ("InFrameInitialAttitude", self.in_frame_initial_attitude),
            ("OutFrameInitialPosition", self.out_frame_initial_position),
            ("OutFrameInitialAttitude", self.out_frame_initial_attitude),
        ):
            if value is not None:
                native[key] = list(value)
        if self.free_dofs is not None:
            # A double-sided constraint has no initial values to set.
            values = [] if self.out_frame_connection is not None else [0]
            native["DOFFree, DOFInitialValue"] = [
                [True, *values] if dof in self.free_dofs else [False]
                for dof in CONSTRAINT_DOFS
            ]
        if self.stiffness_matrix is not None or self.damping_matrix is not None:
            native["StiffnessAndDampingMethod"] = "Matrices"
            zeros = [[0] * 6 for _ in range(6)]
            for prefix, matrix in (
                ("StiffnessMatrix", self.stiffness_matrix),
                ("DampingMatrix", self.damping_matrix),
            ):
                key = ", ".join(f"{prefix}{dof[0].upper()}{dof[1:]}"
                                for dof in CONSTRAINT_DOFS)
                if matrix is not None or key not in self.properties:
                    native[key] = [list(row) for row in (matrix or zeros)]
        return native


class GenericLink(GenericObject):
    """OrcaFlex Link instance.

    Attributes:
        link_type: Link type (Tether, Spring/damper, etc.).
    """

    link_type: str | None = Field(default=None, description="Link type")


class GenericWinch(GenericObject):
    """OrcaFlex Winch instance."""


class GenericClumpType(GenericObject):
    """OrcaFlex ClumpType definition.

    Attributes:
        mass: Clump mass (te).
        volume: Displaced volume (m3).
    """

    mass: float | None = Field(default=None, description="Mass (te)")
    volume: float | None = Field(default=None, description="Displaced volume (m3)")


class GenericWingType(GenericObject):
    """OrcaFlex WingType definition."""


class GenericFlexJointType(GenericObject):
    """OrcaFlex FlexJointType definition."""


class GenericFlexJoint(GenericObject):
    """OrcaFlex FlexJoint instance."""


class GenericDragChainType(GenericObject):
    """OrcaFlex DragChainType definition."""


class GenericDragChain(GenericObject):
    """OrcaFlex DragChain instance."""


class GenericStiffenerType(GenericObject):
    """OrcaFlex StiffenerType definition."""


class GenericSupportType(GenericObject):
    """OrcaFlex SupportType definition."""


class GenericMorisonElementType(GenericObject):
    """OrcaFlex MorisonElementType definition."""


class GenericTurbine(GenericObject):
    """OrcaFlex Turbine instance.

    Attributes:
        connection: Connection string.
        beam_blade: Beam-model blade data (OrcaFlex 12.0).
    """

    connection: str | None = Field(default=None, description="Connection")
    beam_blade: BeamBlade | None = Field(
        default=None, description="Beam-model blade data (OrcaFlex 12.0)"
    )


class GenericAttachedBuoy(GenericObject):
    """OrcaFlex AttachedBuoy instance."""


class GenericVariableData(GenericObject):
    """OrcaFlex VariableDataSource.

    Attributes:
        data_type: Variable data type name.
        entries: Data entries (format depends on data type).
    """

    data_type: str | None = Field(default=None, description="Variable data type")
    entries: list[Any] | None = Field(default=None, description="Data entries")


class GenericFrictionCoefficients(BaseModel):
    """OrcaFlex SolidFrictionCoefficients section.

    This is a single-instance object, not a list. All properties
    pass through the ``data`` dict.

    Attributes:
        data: Pass-through dict of all friction coefficient properties.
    """

    data: dict[str, Any] = Field(
        default_factory=dict,
        description="Pass-through friction properties",
    )


class GenericSingletonSection(BaseModel):
    """Pass-through for singleton OrcaFlex sections.

    Used for: LineContactData, CodeChecks, Shear7Data, VIVAData,
    RayleighDampingCoefficients (list of named sets).

    Attributes:
        data: Pass-through section properties. Usually a dict, but some
            sections (RayleighDampingCoefficients) are lists of named dicts.
    """

    data: dict[str, Any] | list[dict[str, Any]] = Field(
        default_factory=dict,
        description="Pass-through section properties (dict or list)",
    )


# ---------------------------------------------------------------------------
# Section name -> (model class, is_list) mapping for builder/extractor
# ---------------------------------------------------------------------------

SECTION_REGISTRY: dict[str, tuple[type, bool]] = {
    "LineTypes": (GenericLineType, True),
    "VesselTypes": (GenericVesselType, True),
    "Vessels": (GenericVessel, True),
    "Lines": (GenericLine, True),
    "6DBuoys": (GenericBuoy6D, True),
    "3DBuoys": (GenericBuoy3D, True),
    "Shapes": (GenericShape, True),
    "Constraints": (GenericConstraint, True),
    "Links": (GenericLink, True),
    "Winches": (GenericWinch, True),
    "ClumpTypes": (GenericClumpType, True),
    "WingTypes": (GenericWingType, True),
    "FlexJointTypes": (GenericFlexJointType, True),
    "FlexJoints": (GenericFlexJoint, True),
    "DragChainTypes": (GenericDragChainType, True),
    "DragChains": (GenericDragChain, True),
    "StiffenerTypes": (GenericStiffenerType, True),
    "SupportTypes": (GenericSupportType, True),
    "MorisonElementTypes": (GenericMorisonElementType, True),
    "Turbines": (GenericTurbine, True),
    "AttachedBuoys": (GenericAttachedBuoy, True),
    "VariableData": (GenericVariableData, True),
    "ExpansionTables": (GenericObject, True),
    "P-yModels": (GenericObject, True),
    "WakeModels": (GenericObject, True),
    "MultibodyGroups": (GenericObject, True),
    "BrowserGroups": (GenericObject, True),
}

SINGLETON_SECTIONS: dict[str, str] = {
    "FrictionCoefficients": "friction_coefficients",
    "LineContactData": "line_contact_data",
    "CodeChecks": "code_checks",
    "Shear7Data": "shear7_data",
    "VIVAData": "viva_data",
    "RayleighDampingCoefficients": "rayleigh_damping",
    "Groups": "groups",
}

# Map spec field name -> OrcaFlex YAML section key
FIELD_TO_SECTION: dict[str, str] = {
    "line_types": "LineTypes",
    "vessel_types": "VesselTypes",
    "vessels": "Vessels",
    "lines": "Lines",
    "buoys_6d": "6DBuoys",
    "buoys_3d": "3DBuoys",
    "shapes": "Shapes",
    "constraints": "Constraints",
    "links": "Links",
    "winches": "Winches",
    "clump_types": "ClumpTypes",
    "wing_types": "WingTypes",
    "flex_joint_types": "FlexJointTypes",
    "flex_joints": "FlexJoints",
    "drag_chain_types": "DragChainTypes",
    "drag_chains": "DragChains",
    "stiffener_types": "StiffenerTypes",
    "support_types": "SupportTypes",
    "morison_element_types": "MorisonElementTypes",
    "turbines": "Turbines",
    "attached_buoys": "AttachedBuoys",
    "variable_data_sources": "VariableData",
    "expansion_tables": "ExpansionTables",
    "py_models": "P-yModels",
    "wake_models": "WakeModels",
    "multibody_groups": "MultibodyGroups",
    "browser_groups": "BrowserGroups",
}

# Map typed field name -> OrcaFlex YAML key for _merge_object()
TYPED_FIELD_MAP: dict[str, str] = {
    "name": "Name",
    "category": "Category",
    "outer_diameter": "OD",
    "inner_diameter": "ID",
    "mass_per_length": "MassPerUnitLength",
    "bending_stiffness": "EI",
    "axial_stiffness": "EA",
    "vessel_type": "VesselType",
    "connection": "Connection",
    "initial_position": "InitialPosition",
    "buoy_type": "BuoyType",
    "shape_type": "ShapeType",
    "shape": "Shape",
    "origin": "Origin",
    "in_frame_connection": "InFrameConnection",
    "constraint_type": "ConstraintType",
    "link_type": "LinkType",
    "mass": "Mass",
    "volume": "Volume",
    "length": "Length",
    "data_type": "DataType",
}


class GenericModel(BaseModel):
    """Complete generic OrcaFlex model specification.

    Composes all object types as optional lists plus pass-through dicts
    for singleton sections. Any field that is ``None`` or empty will be
    skipped by the builder.

    Attributes:
        general_properties: Pass-through for General section overrides.
        line_types: LineType definitions.
        vessel_types: VesselType definitions.
        vessels: Vessel instances.
        lines: Line instances.
        buoys_6d: 6D Buoy instances.
        buoys_3d: 3D Buoy instances.
        shapes: Shape instances.
        constraints: Constraint instances.
        links: Link instances.
        winches: Winch instances.
        clump_types: ClumpType definitions.
        wing_types: WingType definitions.
        flex_joint_types: FlexJointType definitions.
        flex_joints: FlexJoint instances.
        drag_chain_types: DragChainType definitions.
        drag_chains: DragChain instances.
        stiffener_types: StiffenerType definitions.
        support_types: SupportType definitions.
        morison_element_types: MorisonElementType definitions.
        turbines: Turbine instances.
        attached_buoys: AttachedBuoy instances.
        variable_data_sources: VariableDataSource definitions.
        expansion_tables: ExpansionTable definitions.
        py_models: PyModel definitions.
        wake_models: WakeModel definitions.
        multibody_groups: MultibodyGroup definitions.
        browser_groups: BrowserGroup definitions.
        friction_coefficients: SolidFrictionCoefficients section.
        line_contact_data: LineContactData section.
        code_checks: CodeChecks section.
        shear7_data: Shear7Data section.
        viva_data: VIVAData section.
        rayleigh_damping: RayleighDampingCoefficients section.
    """

    # General overrides (merged with builder-generated General section)
    general_properties: dict[str, Any] = Field(
        default_factory=dict,
        description="Pass-through General section overrides",
    )

    # List-based object sections
    line_types: list[GenericLineType] = Field(default_factory=list)
    vessel_types: list[GenericVesselType] = Field(default_factory=list)
    vessels: list[GenericVessel] = Field(default_factory=list)
    lines: list[GenericLine] = Field(default_factory=list)
    buoys_6d: list[GenericBuoy6D] = Field(default_factory=list)
    buoys_3d: list[GenericBuoy3D] = Field(default_factory=list)
    shapes: list[GenericShape] = Field(default_factory=list)
    constraints: list[GenericConstraint] = Field(default_factory=list)
    links: list[GenericLink] = Field(default_factory=list)
    winches: list[GenericWinch] = Field(default_factory=list)
    clump_types: list[GenericClumpType] = Field(default_factory=list)
    wing_types: list[GenericWingType] = Field(default_factory=list)
    flex_joint_types: list[GenericFlexJointType] = Field(default_factory=list)
    flex_joints: list[GenericFlexJoint] = Field(default_factory=list)
    drag_chain_types: list[GenericDragChainType] = Field(default_factory=list)
    drag_chains: list[GenericDragChain] = Field(default_factory=list)
    stiffener_types: list[GenericStiffenerType] = Field(default_factory=list)
    support_types: list[GenericSupportType] = Field(default_factory=list)
    morison_element_types: list[GenericMorisonElementType] = Field(
        default_factory=list
    )
    turbines: list[GenericTurbine] = Field(default_factory=list)
    attached_buoys: list[GenericAttachedBuoy] = Field(default_factory=list)
    variable_data_sources: list[GenericVariableData] = Field(default_factory=list)
    expansion_tables: list[GenericObject] = Field(default_factory=list)
    py_models: list[GenericObject] = Field(default_factory=list)
    wake_models: list[GenericObject] = Field(default_factory=list)
    multibody_groups: list[GenericObject] = Field(default_factory=list)
    browser_groups: list[GenericObject] = Field(default_factory=list)

    # Singleton sections (pass-through dicts)
    friction_coefficients: GenericFrictionCoefficients | None = Field(default=None)
    line_contact_data: GenericSingletonSection | None = Field(default=None)
    code_checks: GenericSingletonSection | None = Field(default=None)
    shear7_data: GenericSingletonSection | None = Field(default=None)
    viva_data: GenericSingletonSection | None = Field(default=None)
    rayleigh_damping: GenericSingletonSection | None = Field(default=None)
    groups: GenericSingletonSection | None = Field(default=None)
