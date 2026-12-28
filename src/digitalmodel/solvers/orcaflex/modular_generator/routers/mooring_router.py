"""Router for mooring system specifications.

Converts MooringSystem domain objects into GenericModel-compatible dicts
for processing by GenericModelBuilder.
"""

from __future__ import annotations

import math
from typing import Any

from ..schema.mooring import (
    MooringLine,
    MooringSegment,
    MooringSegmentType,
    MooringSystem,
)
from .base_router import BaseRouter
from ..schema.simulation import Simulation

# Citation limitations: docs/domains/orcaflex/generator-standards.md
# Inventory entries: chain-defaults and chain-breaking-load (NOT_EVALUATED).
# Legacy attribution below is unqualified: no edition or clause is selected.
# Studless chain properties per DNV-OS-E302 (breaking load formula).
# Key: ChainGrade, Value: dict with MBL coefficient and weight coefficient.
# MBL (kN) = mbl_coeff * d^2 * (44 - 0.08*d)   where d = diameter in mm
#   (DNV-OS-E302 grade coefficients: R3=0.0223, R3S=0.0249, R4=0.0274,
#    R4S=0.0304, R5=0.0320; e.g. 76mm R3 -> 4884 kN)
# Mass (te/m) = mass_coeff * d^2   where d = diameter in mm
#   (Orcina, OrcaFlex help, Chain, studless construction.)
# EA (kN) = ea_coeff * d^2 * 100   where d = diameter in mm
#   (equivalent to 0.854e8 * d^2 kN with d in m; matches curated library
#    component docs/domains/orcaflex/library/line_types/chain_76mm_r4.yml
#    EA = 490000 kN for 76mm)
CHAIN_DATABASE: dict[str, dict[str, float]] = {
    "R3": {
        "mbl_coeff": 0.0223,  # MBL = 0.0223 * d^2 * (44 - 0.08d) (kN, d in mm)
        "mass_coeff": 0.0199e-3,  # mass/m = 0.0199 * d^2 (kg/m, d in mm) -> te/m
        "ea_coeff": 0.854,  # EA = 0.854 * d^2 * 100 (kN, d in mm)
        "cd": 2.4,  # Normal drag coefficient for chain
        "ca": 1.0,  # Added mass coefficient
    },
    "R3S": {
        "mbl_coeff": 0.0249,
        "mass_coeff": 0.0199e-3,
        "ea_coeff": 0.854,
        "cd": 2.4,
        "ca": 1.0,
    },
    "R4": {
        "mbl_coeff": 0.0274,
        "mass_coeff": 0.0199e-3,
        "ea_coeff": 0.854,
        "cd": 2.4,
        "ca": 1.0,
    },
    "R4S": {
        "mbl_coeff": 0.0304,
        "mass_coeff": 0.0199e-3,
        "ea_coeff": 0.854,
        "cd": 2.4,
        "ca": 1.0,
    },
    "R5": {
        "mbl_coeff": 0.0320,
        "mass_coeff": 0.0199e-3,
        "ea_coeff": 0.854,
        "cd": 2.4,
        "ca": 1.0,
    },
}

# Construction-dependent chain data, Orcina OrcaFlex help "Chain" (d in m):
# mass 19.9 d^2 (studless) or 21.9 d^2 te/m (studlink); displacement OD 1.80 d
# or 1.89 d; normal drag Cd 2.4 or 2.6 on d; axial drag Cd 1.15 or 1.4 on
# d/pi; EA 0.854e8 d^2 or 1.01e8 d^2 kN. Added mass 1.0 normal, 0.5 axial.
# https://www.orcina.com/webhelp/OrcaFlex/Content/html/Chain.htm
# The grade table above holds the studless values; studlink replaces them.
CHAIN_CONSTRUCTIONS: dict[str, dict[str, float]] = {
    "studless": {"mass_coeff": 0.0199e-3, "od_factor": 1.80, "cd": 2.4,
                 "cd_axial": 1.15, "ea_coeff": 0.854},
    "studlink": {"mass_coeff": 0.0219e-3, "od_factor": 1.89, "cd": 2.6,
                 "cd_axial": 1.4, "ea_coeff": 1.01},
}

# Default wire rope properties (6x36 IWRC, as in the curated library
# components docs/domains/orcaflex/library/line_types/wire_rope_*.yml).
# EA (kN) = ea_coeff * d^2 * 100   where d = diameter in mm
#   (equivalent to 0.78e8 * d^2 kN with d in m; matches wire_rope_64mm
#    EA=320000, wire_rope_76mm EA=450000, wire_rope_84mm EA=550000)
WIRE_ROPE_DEFAULTS: dict[str, float] = {
    # mass/m = 0.00437 * d^2 (kg/m, d in mm) -> te/m; reproduces wire_rope_64mm
    # 0.018, wire_rope_76mm 0.025 and wire_rope_84mm 0.031 te/m within 1 %.
    # The former 0.0340e-3 gave 0.196 te/m at 76 mm (7.9 times high, #3981).
    "mass_coeff": 0.00437e-3,
    "ea_coeff": 0.78,  # EA = 0.78 * d^2 * 100 (kN, d in mm)
    "cd": 1.2,
    "ca": 1.0,
}

# Default polyester rope properties (as in the curated library components
# docs/domains/orcaflex/library/line_types/polyester_rope_*.yml).
# EA (kN) = ea_coeff * d^2 * 100   where d = diameter in mm
#   (equivalent to 0.07e8 * d^2 kN with d in m; matches polyester_rope_120mm
#    EA=100000, polyester_rope_140mm EA=140000, polyester_rope_160mm EA=180000)
POLYESTER_DEFAULTS: dict[str, float] = {
    # mass/m = 0.000555 * d^2 (kg/m, d in mm) -> te/m; reproduces
    # polyester_rope_120mm 0.008, _140mm 0.011 and _160mm 0.014 te/m within 2 %.
    # The former 0.0080e-3 gave 0.115 te/m at 120 mm (14.4 times high, #3981).
    "mass_coeff": 0.000555e-3,
    # Assume a free-flooding, all-polyester rope. Use Orcina's fibre density
    # and displaced-area method with the library mass. Its published 0.86 OD
    # factor is paired with a different dry mass for eight-strand polyester.
    # https://www.orcina.com/webhelp/OrcaFlex/Content/html/Ropewire,Outer,innerandcontactdiameters.htm
    "fibre_density_te_m3": 1.38,
    "ea_coeff": 0.07,  # EA = 0.07 * d^2 * 100 (kN, d in mm)
    "cd": 1.2,
    "ca": 1.0,
}


class MooringRouter(BaseRouter):
    """Route mooring system specs to GenericModel-compatible dicts.

    Converts MooringSystem objects into dicts with:
    - line_types: OrcaFlex LineType dicts (General category)
    - lines: OrcaFlex Line dicts with multi-section definitions
    - winches: OrcaFlex Winch dicts (when pretension is specified)

    Line types are deduplicated by name: segment type, diameter, chain grade
    and every override that changes the line-type data (see
    :meth:`_linetype_name`). A shared name with different data is rejected.
    """

    def route(self, spec: MooringSystem, *, stage_count: int | None = None) -> dict[str, Any]:
        """Convert MooringSystem to GenericModel-compatible dict.

        Args:
            spec: MooringSystem specification.
            stage_count: Number of dynamic stages. Defaults to the simulation schema.

        Returns:
            Dict with line_types, lines, and optionally winches keys.
        """
        line_types: list[dict[str, Any]] = []
        lines: list[dict[str, Any]] = []
        winches: list[dict[str, Any]] = []
        seen_lt_names: set[str] = set()

        for ml in spec.lines:
            # Build and deduplicate line types
            for seg in ml.segments:
                lt = self._segment_to_linetype(seg)
                if lt["name"] not in seen_lt_names:
                    line_types.append(lt)
                    seen_lt_names.add(lt["name"])
                else:
                    # A shared name must mean identical exported properties.
                    first = next(x for x in line_types if x["name"] == lt["name"])
                    if first != lt:
                        previous = first["properties"]
                        differences = ", ".join(
                            f"{key} ({previous[key]} vs {value})"
                            for key, value in lt["properties"].items() if previous[key] != value
                        )
                        raise ValueError(
                            f"Line type name {lt['name']!r} is shared by segments "
                            f"with different properties: {differences}"
                        )

            # Build multi-section line
            line = self._build_line(ml)
            lines.append(line)

            # Pretension winch if specified
            if ml.pretension is not None:
                if stage_count is None:
                    stage_count = len(Simulation().stages)
                winch = self._build_winch(ml, stage_count)
                winches.append(winch)

        result: dict[str, Any] = {
            "line_types": line_types,
            "lines": lines,
        }
        if spec.clump_types:
            result["clump_types"] = [self._clump_type(ct) for ct in spec.clump_types]
        if winches:
            result["winches"] = winches

        return result

    def _segment_to_linetype(self, seg: MooringSegment) -> dict[str, Any]:
        """Convert a mooring segment to an OrcaFlex LineType dict.

        Args:
            seg: MooringSegment specification.

        Returns:
            Dict with 'name' and 'properties' for GenericLineType.
        """
        if seg.type == MooringSegmentType.CHAIN:
            return self._chain_linetype(seg)
        elif seg.type == MooringSegmentType.WIRE_ROPE:
            return self._wire_linetype(seg)
        elif seg.type in (MooringSegmentType.HMPE, MooringSegmentType.NYLON):
            return self._explicit_fibre_linetype(seg)
        else:
            return self._polyester_linetype(seg)

    def _chain_linetype(self, seg: MooringSegment) -> dict[str, Any]:
        """Build LineType for chain segment from grade database."""
        grade_key = seg.grade.value if seg.grade else "R3"
        db = CHAIN_DATABASE[grade_key]
        d_mm = seg.diameter * 1000  # Convert m to mm

        # DNV-OS-E302 breaking load: MBL = c * d^2 * (44 - 0.08d) (kN, d in mm)
        mbl = seg.breaking_load if seg.breaking_load else (
            db["mbl_coeff"] * d_mm ** 2 * (44 - 0.08 * d_mm)
        )
        kind = CHAIN_CONSTRUCTIONS[seg.chain_construction or seg.construction or "studless"]
        mass = kind["mass_coeff"] * d_mm ** 2
        ea = seg.axial_stiffness if seg.axial_stiffness else kind["ea_coeff"] * d_mm ** 2 * 100

        # Orcina Chain, by construction. Normal drag uses d, axial drag uses
        # circumference pi * (d/pi). Keep the original contact envelope.
        name = self._linetype_name(seg)

        return {
            "name": name,
            "properties": {
                "Category": "General",
                "OD": kind["od_factor"] * seg.diameter,
                "OuterContactDiameter": 2 * seg.diameter,
                "NormalDragLiftDiameter": seg.diameter,
                "AxialDragLiftDiameter": seg.diameter / math.pi,
                "ID": 0,
                "MassPerUnitLength": mass,
                "EA": ea,
                "EI": [0, None],
                "GJ": 0,
                "PoissonRatio": 0.5,
                "Cd": [kind["cd"], None, kind["cd_axial"]],
                "Ca": [db["ca"], None, 0.5],
                "Cm": [None, None, None],
                "CompressionIsLimited": "Yes",
                "AllowableTension": mbl,
                "SeabedLateralFrictionCoefficient": self._friction(seg, 1.0),
                "SeabedAxialFrictionCoefficient": None,
                "RayleighDampingCoefficients": "(no damping)",
            },
        }

    def _wire_linetype(self, seg: MooringSegment) -> dict[str, Any]:
        """Build LineType for wire rope segment."""
        d_mm = seg.diameter * 1000
        mbl = seg.breaking_load if seg.breaking_load else 0
        mass = WIRE_ROPE_DEFAULTS["mass_coeff"] * d_mm ** 2
        # EA from diameter (0.78e8 * d^2 kN, d in m), not from MBL: an
        # EA/MBL ratio of 0.45 would imply >200% elongation at break.
        ea = seg.axial_stiffness if seg.axial_stiffness else (
            WIRE_ROPE_DEFAULTS["ea_coeff"] * d_mm ** 2 * 100
        )

        name = self._linetype_name(seg)

        return {
            "name": name,
            "properties": {
                "Category": "General",
                # Free-flooding steel wire displaces only its steel volume.
                "OD": math.sqrt(4 * mass / (math.pi * 7.85)),
                "OuterContactDiameter": seg.diameter,
                "NormalDragLiftDiameter": seg.diameter,
                "AxialDragLiftDiameter": seg.diameter,
                "StressOD": seg.diameter,
                "ID": 0,
                "MassPerUnitLength": mass,
                "EA": ea,
                "EI": [0, None],
                "GJ": 0,
                "PoissonRatio": 0.5,
                "Cd": [WIRE_ROPE_DEFAULTS["cd"], None, 0.008],
                "Ca": [WIRE_ROPE_DEFAULTS["ca"], None, 0],
                "Cm": [None, None, None],
                "CompressionIsLimited": "Yes",
                "AllowableTension": mbl if mbl else None,
                "SeabedLateralFrictionCoefficient": self._friction(seg, 0.5),
                "SeabedAxialFrictionCoefficient": None,
                "RayleighDampingCoefficients": "(no damping)",
            },
        }

    def _polyester_linetype(self, seg: MooringSegment) -> dict[str, Any]:
        """Build a free-flooding polyester line type.

        When changing construction in the routed generic spec, override
        ``mass_per_length`` and ``outer_diameter`` together. The latter is
        the displacement diameter for that construction.
        """
        d_mm = seg.diameter * 1000
        mbl = seg.breaking_load if seg.breaking_load else 0
        mass = POLYESTER_DEFAULTS["mass_coeff"] * d_mm ** 2
        displaced_area = mass / POLYESTER_DEFAULTS["fibre_density_te_m3"]
        displacement_od = math.sqrt(4 * displaced_area / math.pi)
        # EA from diameter (0.07e8 * d^2 kN, d in m), not from MBL.
        ea = seg.axial_stiffness if seg.axial_stiffness else (
            POLYESTER_DEFAULTS["ea_coeff"] * d_mm ** 2 * 100
        )

        name = self._linetype_name(seg)

        return {
            "name": name,
            "routed_mass_and_od": [mass, displacement_od],
            "properties": {
                "Category": "General",
                "OD": displacement_od,
                "ID": 0,
                # Keep geometry that previously inherited the nominal OD.
                "OuterContactDiameter": seg.diameter,
                "NormalDragLiftDiameter": seg.diameter,
                "AxialDragLiftDiameter": seg.diameter,
                "StressOD": seg.diameter,
                "MassPerUnitLength": mass,
                "EA": ea,
                "EI": [0, None],
                "GJ": 0,
                "PoissonRatio": 0.5,
                "Cd": [POLYESTER_DEFAULTS["cd"], None, 0.008],
                "Ca": [POLYESTER_DEFAULTS["ca"], None, 0],
                "Cm": [None, None, None],
                "CompressionIsLimited": "Yes",
                "AllowableTension": mbl if mbl else None,
                "SeabedLateralFrictionCoefficient": self._friction(seg, 0.3),
                "SeabedAxialFrictionCoefficient": None,
                "RayleighDampingCoefficients": "(no damping)",
            },
        }

    def _explicit_fibre_linetype(self, seg: MooringSegment) -> dict[str, Any]:
        """Build a free-flooding HMPE or nylon line type from caller data (#3977).

        No material default is used: mass, EA, MBL, fibre density, normal Cd
        and Ca and seabed friction come from the segment (schema-enforced).
        The displacement OD is that of the fibre alone, sqrt(4 m / (pi rho_f)),
        as for polyester; drag and contact use the nominal diameter. EA is
        linear; a load-dependent stiffness is not modelled.
        """
        mass = seg.mass_per_length
        displacement_od = math.sqrt(4 * mass / seg.fibre_density / math.pi)
        return {
            "name": self._linetype_name(seg),
            "routed_mass_and_od": [mass, displacement_od],
            "properties": {
                "Category": "General",
                "OD": displacement_od,
                "ID": 0,
                "OuterContactDiameter": seg.diameter,
                "NormalDragLiftDiameter": seg.diameter,
                "AxialDragLiftDiameter": seg.diameter,
                "StressOD": seg.diameter,
                "MassPerUnitLength": mass,
                "EA": seg.axial_stiffness,
                "EI": [0, None],
                "GJ": 0,
                "PoissonRatio": 0.5,
                "Cd": [seg.drag_coefficient, None, 0.008],
                "Ca": [seg.added_mass_coefficient, None, 0],
                "Cm": [None, None, None],
                "CompressionIsLimited": "Yes",
                "AllowableTension": seg.breaking_load,
                "SeabedLateralFrictionCoefficient": seg.seabed_lateral_friction,
                "SeabedAxialFrictionCoefficient": None,
                "RayleighDampingCoefficients": "(no damping)",
            },
        }

    def _build_line(self, ml: MooringLine) -> dict[str, Any]:
        """Build an OrcaFlex Line dict from a MooringLine.

        Creates a multi-section line with End A at anchor and End B at fairlead.

        Args:
            ml: MooringLine specification.

        Returns:
            Dict with 'name' and 'properties' for GenericLine.
        """
        # Build section data: [LineType, Length, SegmentCount] per segment
        section_data = []
        for seg in ml.segments:
            lt_name = self._linetype_name(seg)
            num_segments = max(1, round(seg.length / seg.segment_length))
            section_data.append([lt_name, seg.length, num_segments])

        # End A = anchor, End B = fairlead
        end_a_conn = self._endpoint_connection(ml.anchor)
        end_b_conn = self._endpoint_connection(ml.fairlead)
        end_b = ml.fairlead.position
        if ml.pretension is not None:
            if ml.line_end_position is None:
                raise ValueError(f"{ml.name}: pretension winch requires global line_end_position")
            end_b_conn = "Free"
            end_b = ml.line_end_position

        properties: dict[str, Any] = {
            "EndAConnection": end_a_conn,
            "EndBConnection": end_b_conn,
            "EndAX": ml.anchor.position[0],
            "EndAY": ml.anchor.position[1],
            "EndAZ": ml.anchor.position[2],
            "EndBX": end_b[0],
            "EndBY": end_b[1],
            "EndBZ": end_b[2],
            "NumberOfSections": len(section_data),
            "LineType, Length, NumberOfSegments": section_data,
            "StaticsStep1": "Catenary",
        }

        if ml.lay_azimuth is not None:
            properties["LayAzimuth"] = ml.lay_azimuth

        if ml.attachments:
            # Native attachment table (public example "A01 Lazy wave riser"):
            # z is the arc length measured from End A, which is the anchor.
            properties[
                "AttachmentType, Attachmentx, Attachmenty, Attachmentz, AttachmentzRelativeTo"
            ] = [
                [att.clump_type, 0, 0, att.arc_length, "End A"]
                for att in sorted(ml.attachments, key=lambda att: att.arc_length)
            ]

        return {
            "name": ml.name,
            "properties": properties,
        }

    def _build_winch(self, ml: MooringLine, stage_count: int) -> dict[str, Any]:
        """Apply the target tension between the vessel fairlead and free End B.

        Native table format: docs/domains/orcaflex/examples/yml/D02/D02 Pull in analysis.yml.
        The first control row is for statics; each dynamic stage has a further row.
        """
        return {
            "name": f"Winch_{ml.name}",
            "properties": {
                "WinchType": "Simple",
                "Connection, ConnectionX, ConnectionY, ConnectionZ, ConnectionzRelativeTo": [
                    [ml.fairlead.vessel, *ml.fairlead.position],
                    [ml.name, 0, 0, 0, "End B"],
                ],
                "WinchControlType": "By stage",
                "StageMode, StageValue": [
                    ["Specified tension", ml.pretension] for _ in range(stage_count + 1)
                ],
            },
        }

    @staticmethod
    def _clump_type(ct) -> dict[str, Any]:
        """ClumpType in the format of builders/riser_clumptype_builder.py.

        Directional properties are [normal, ~, axial]; a clump whose
        displaced mass (1.025 x volume in seawater) exceeds its mass is a
        submerged buoy.
        """
        properties: dict[str, Any] = {
            "Mass": ct.mass,
            "Volume": ct.volume,
            "Height": ct.height,
            "AlignWith": "Line axes",
        }
        # Key order follows the native example: DragArea, Cd, Ca.
        if ct.drag_area:
            properties["DragArea"] = [ct.drag_area[0], None, ct.drag_area[1]]
        properties["Cd"] = [ct.drag_coefficient[0], None, ct.drag_coefficient[1]]
        properties["Ca"] = [ct.added_mass_coefficient[0], None, ct.added_mass_coefficient[1]]
        return {"name": ct.name, "properties": properties}

    @staticmethod
    def _friction(seg: MooringSegment, default: float) -> float:
        """Segment seabed lateral friction, or the material default (#3989)."""
        if seg.seabed_lateral_friction is None:
            return default
        return seg.seabed_lateral_friction

    @staticmethod
    def _endpoint_connection(endpoint) -> str:
        """Map endpoint type to OrcaFlex connection string."""
        if endpoint.type == "anchor" or endpoint.type == "fixed":
            return "Fixed"
        elif endpoint.type == "fairlead" and endpoint.vessel:
            return endpoint.vessel
        return "Free"

    @staticmethod
    def _linetype_name(seg: MooringSegment) -> str:
        """Generate a consistent line type name for deduplication.

        Format: {type}_{diameter_mm}mm[_{grade}][_studlink][_mbl{kN}][_ea{kN}][_mu{friction}].
        Each segment override that changes the exported line-type data is part
        of the name, so that de-duplication by name cannot merge it with the
        material default or with another override:

        * ``_mbl``: chain ``breaking_load``, which replaces the grade formula
          (#4015). Wire and polyester names carry no ``_mbl`` suffix because
          their breaking load is the primary input, not an override; two rope
          segments of one diameter with different breaking loads are rejected
          by :meth:`route` rather than merged.
        * ``_ea``: ``axial_stiffness`` for every material, which replaces the
          diameter-based EA (#4015).
        * ``_mu``: ``seabed_lateral_friction`` (#3989).

        Values are written with ``repr`` (shortest string that round-trips the
        float), so distinct values give distinct names. A segment without
        overrides keeps the unsuffixed name.
        """
        d_mm = round(seg.diameter * 1000)
        if seg.type == MooringSegmentType.CHAIN:
            grade = seg.grade.value if seg.grade else "R3"
            name = f"chain_{d_mm}mm_{grade}"
            if (seg.chain_construction or seg.construction) == "studlink":
                name += "_studlink"
        elif seg.type == MooringSegmentType.WIRE_ROPE:
            name = f"wire_{d_mm}mm"
        elif seg.type in (MooringSegmentType.HMPE, MooringSegmentType.NYLON):
            name = f"{seg.type.value}_{d_mm}mm"
        else:
            name = f"polyester_{d_mm}mm"
        if seg.type == MooringSegmentType.CHAIN and seg.breaking_load:
            name += f"_mbl{float(seg.breaking_load)!r}"
        if seg.axial_stiffness:
            name += f"_ea{float(seg.axial_stiffness)!r}"
        if seg.seabed_lateral_friction is not None:
            name += f"_mu{float(seg.seabed_lateral_friction)!r}"
        return name
