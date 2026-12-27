"""Builder for the Lines section of OrcaFlex riser models.

This builder generates Lines with riser configuration including:
- End connections (vessel at top, anchor/seabed at bottom)
- Segment array with LineType, Length, TargetSegmentLength
- Buoyancy zones for wave configurations
- Clump attachments for discrete buoyancy/weights
"""

import math
from itertools import accumulate, pairwise
from typing import Any

from .base import BaseBuilder
from .registry import BuilderRegistry

_RADIANS_PER_DEGREE = math.pi / 180.0


@BuilderRegistry.register("07_riser_lines.yml", order=92)
class RiserLinesBuilder(BaseBuilder):
    """Builds the Lines section for riser models.

    Generates Line definitions including:
    - Complete connection specification (End A at vessel, End B at anchor)
    - Segment array with line types, lengths, and mesh sizes
    - Statics method appropriate for configuration
    - Contents specification

    Reference: OrcaFlex Line documentation.
    """

    # Object sections emitted by build(); read by
    # writers.basefile.object_section_order() to derive a section
    # dependency order from this builder's registered order.
    _sections = (
        "Lines",
    )

    def should_generate(self) -> bool:
        """Only generate for riser models."""
        return self.spec.is_riser()

    def build(self) -> dict[str, Any]:
        """Build the Lines section from riser configuration.

        Returns:
            Dictionary with 'Lines' key containing list of riser line definitions.
        """
        riser = self.spec.riser
        lines_list = []
        line_names = []

        for riser_line in riser.lines:
            line_def = self._build_riser_line(riser_line, riser)
            lines_list.append(line_def)
            line_names.append(riser_line.name)

        # Register line names for cross-builder reference
        self._register_entity("riser_line_names", line_names)
        self._register_entity("line_names", line_names)

        return {"Lines": lines_list}

    def _build_riser_line(self, riser_line, riser) -> dict[str, Any]:
        """Build a single riser line definition.

        Args:
            riser_line: RiserLine object from spec.
            riser: Parent Riser object for cross-references.

        Returns:
            Dictionary representing an OrcaFlex Line definition.
        """
        # Build segment table entries, with the buoyancy zone (if any) applied
        segment_data = self._apply_buoyancy_zone(
            self._build_segment_data(riser_line.sections), riser_line.buoyancy_zone
        )

        # Build connection data
        connection_data = self._build_connection_data(riser_line)

        line_def = {
            "Name": riser_line.name,
            "IncludeTorsion": "Yes" if riser_line.include_torsion else "No",
            "TopEnd": "End A",
            "LengthAndEndOrientations": "Explicit",
            "Representation": "Finite element",
            "PyModel": "(none)",
            "PreBendSpecifiedBy": "Bend angle",
            "DragFormulation": "Standard",
            "StaticsVIV": "None",
            "DynamicsVIV": "None",
            "WaveCalculationMethod": "Specified by environment",
            # Connection specification (multi-column format)
            "Connection, ConnectionX, ConnectionY, ConnectionZ, "
            "ConnectionAzimuth, ConnectionDeclination, ConnectionGamma, "
            "ConnectionReleaseStage, ConnectionzRelativeTo": connection_data["connections"],
            # Connection stiffness
            "ConnectionxBendingStiffness, ConnectionyBendingStiffness, "
            "ConnectionTwistingStiffness, ConnectionDamping": connection_data["stiffness"],
            # Segment data (multi-column format)
            "LineType, Length, TargetSegmentLength": segment_data,
            # Statics method
            "StaticsStep1": riser_line.statics_method,
            "LayAzimuth": riser_line.lay_azimuth,
            # Contents
            "ContentsMethod": "Uniform",
            "ContentsDensity": riser_line.contents.density,
            # Gauge pressure, kPa (kN/m2) in the OrcaFlex SI unit system
            # (kN, m, te, s). ContentsPressureRefZ is not emitted; OrcaFlex
            # documents "~" as the top end in the reset state (Line data:
            # Contents), but the value applied when the key is omitted has not
            # been read back from a loaded model.
            "ContentsPressure": riser_line.contents.pressure,
        }

        # The schema states flow rate in m/s, but OrcaFlex "Flow rate" is a
        # mass flow rate (Line data: Contents). The velocity-to-mass-flow
        # conversion is not specified here, so a non-zero value is refused
        # instead of being emitted in the wrong quantity or dropped.
        if riser_line.contents.flow_rate:
            raise ValueError(
                f"Line '{riser_line.name}': contents flow_rate "
                f"{riser_line.contents.flow_rate} is not supported; its OrcaFlex "
                "input is a mass flow rate and no conversion from the schema's "
                "m/s is specified (see #3983). Set flow_rate to 0."
            )

        # Add StaticsStep2 if specified (needed for wave configurations)
        if riser_line.statics_step2:
            line_def["StaticsStep2"] = riser_line.statics_step2

        # Add clump attachments if defined (multi-column format)
        if riser_line.clump_attachments:
            attachments = self._build_clump_attachments(riser_line.clump_attachments)
            if attachments:
                line_def[
                    "AttachmentType, Attachmentx, Attachmenty, "
                    "Attachmentz, AttachmentzRelativeTo"
                ] = attachments

        return line_def

    def _build_segment_data(self, sections: list) -> list[list]:
        """Build segment data array for OrcaFlex Line definition.

        Each segment entry is [LineType, Length, TargetSegmentLength].

        Args:
            sections: List of RiserSection objects from spec.

        Returns:
            List of segment data entries.
        """
        segment_data = []

        for section in sections:
            entry = [
                section.line_type,  # LineType name
                section.length,  # Total length
                section.segment_length,  # Target mesh segment length
            ]
            segment_data.append(entry)

        return segment_data

    @staticmethod
    def _apply_buoyancy_zone(
        segment_data: list[list], zone, *, line_type_column: int = 0,
        length_column: int = 1, target_column: int = 2, count_column: int | None = None,
    ) -> list[list]:
        """Split the section table at the zone ends and assign the zone type.

        Arc lengths are measured from End A. Each piece keeps the target
        segment length of the section it came from; pieces fully inside the
        zone take the zone's (buoyant) line type. Cuts that coincide with a
        section boundary create no zero-length piece. Total length is unchanged.

        Cuts within 1e-9 m of a section boundary use that boundary. Distinct
        interior cuts retain their positive floating-point difference without
        decimal rounding, even when their separation is less than 1e-9 m.
        Unmapped cells and row widths are copied from the parent section.
        """
        if zone is None:
            return segment_data
        boundaries = list(accumulate((row[length_column] for row in segment_data), initial=0.0))

        def snap(endpoint: float) -> float:
            nearest = min(boundaries, key=lambda boundary: abs(boundary - endpoint))
            return nearest if abs(nearest - endpoint) <= 1e-9 else endpoint

        start, end = snap(zone.start_arc_length), snap(zone.end_arc_length)
        if start == end:
            raise ValueError("Both buoyancy_zone endpoints snap to the same section boundary")
        result: list[list] = []
        for row, (s0, s1) in zip(segment_data, pairwise(boundaries), strict=True):
            line_type, length = row[line_type_column], row[length_column]
            cuts = [s0] + [c for c in (start, end) if s0 < c < s1] + [s1]
            for a, b in zip(cuts, cuts[1:]):
                inside = a >= start and b <= end
                piece = length if len(cuts) == 2 else b - a
                entry = row.copy()
                entry[line_type_column] = zone.line_type if inside else line_type
                entry[length_column] = piece
                if len(cuts) > 2 and count_column is not None and count_column < len(row):
                    if row[count_column] is not None:
                        entry[count_column] = max(1, round(piece / row[target_column]))
                result.append(entry)
        return result

    def _build_connection_data(self, riser_line) -> dict[str, list]:
        """Build connection specification data for End A and End B.

        Args:
            riser_line: RiserLine object from spec.

        Returns:
            Dictionary with 'connections' and 'stiffness' keys.
        """
        end_a = riser_line.end_a
        end_b = riser_line.end_b

        # End A connection (typically vessel)
        conn_a = self._format_connection(end_a)

        # End B connection (typically anchor)
        conn_b = self._format_connection(end_b)

        # Connection stiffness: the constant end bending stiffness, or the
        # name of a Bendingconnectionstiffness variable-data table
        # (02_var_data.yml), as the A05 "Flexjoint Stiffness" End A.
        # Twisting stiffness (third column) is blank unless the end gives
        # one; OrcaFlex uses it only on a line that includes torsion.
        stiffness = [
            [self._end_stiffness(end_a), None, self._twisting_stiffness(end_a)],
            [self._end_stiffness(end_b), None, self._twisting_stiffness(end_b)],
        ]

        return {
            "connections": [conn_a, conn_b],
            "stiffness": stiffness,
        }

    @staticmethod
    def _end_stiffness(end_conn) -> float | str:
        """Constant stiffness, table name, or ``Infinity`` for a fixed end.

        OrcaFlex writes a fixed end's stiffness as the string ``Infinity``
        (public Orcina example "A02 Steep S", ``includes/07_lines.yml``,
        Arch ends of ``Umb upper`` and ``Umb lower``, #7296); YAML would
        otherwise emit ``math.inf`` as ``.inf``.
        """
        table = end_conn.bending_stiffness_table
        if table is not None:
            return table
        if end_conn.bending_stiffness == 0:
            return end_conn.bending_stiffness  # Preserve the pinned-end YAML representation.
        if math.isinf(end_conn.bending_stiffness):
            return "Infinity"
        # EndConnection uses kN.m/rad. OrcaFlex connection rows use kN.m/degree.
        return end_conn.bending_stiffness * _RADIANS_PER_DEGREE

    @staticmethod
    def _twisting_stiffness(end_conn) -> float | str | None:
        """End twisting stiffness in kN.m/degree, ``Infinity``, or None.

        EndConnection gives kN.m/rad; OrcaFlex connection rows use moment per
        degree for the whole row (Orcina OrcaFlex 11.6 help,
        ``Attachments,Flexjoints.htm``: "line end connection stiffness ... is
        specified in terms of moment per degree"), as ``_end_stiffness`` does
        for the bending column. Accepted domain: None, ``math.inf`` or a real,
        finite value >= 0, as the EndConnection field checks it.
        """
        value = getattr(end_conn, "twisting_stiffness", None)
        if value is None:
            return None
        if math.isinf(value):
            return "Infinity"
        return value * _RADIANS_PER_DEGREE

    def _format_connection(self, end_conn) -> list:
        """Format an EndConnection as OrcaFlex connection array.

        Args:
            end_conn: EndConnection object from spec.

        Returns:
            List representing OrcaFlex connection data.
        """
        from ..schema.riser import ConnectionType

        # Map connection type to OrcaFlex format
        if end_conn.type == ConnectionType.VESSEL:
            conn_type = end_conn.name  # Use vessel name
        elif end_conn.type == ConnectionType.ANCHOR:
            conn_type = "Anchored"
        elif end_conn.type == ConnectionType.FIXED:
            conn_type = "Fixed"
        elif end_conn.type == ConnectionType.FREE:
            conn_type = "Free"
        elif end_conn.type in (ConnectionType.BUOY, ConnectionType.LINE):
            conn_type = end_conn.name  # Use buoy or line name
        else:
            conn_type = "Fixed"

        row = [
            conn_type,
            end_conn.position[0],  # X
            end_conn.position[1],  # Y
            end_conn.position[2],  # Z
            end_conn.azimuth,
            end_conn.declination,
            end_conn.gamma,
            None,  # ReleaseStage
        ]
        if end_conn.type == ConnectionType.LINE:
            # ConnectionzRelativeTo: the connected line's end (#7296)
            row.append(end_conn.z_relative_to)
        return row

    def _build_clump_attachments(self, clump_config) -> list[list]:
        """Build attachment list in OrcaFlex multi-column format.

        Generates attachments at arc-length positions based on spacing.
        Output format matches OrcaFlex YAML:
            [AttachmentType, x, y, z, zRelativeTo]

        Args:
            clump_config: ClumpAttachments object from spec.

        Returns:
            List of [type, x, y, z, reference] entries.
        """
        positions = []
        current = clump_config.start_arc_length
        while current <= clump_config.end_arc_length + 1e-9:
            positions.append(round(current, 6))
            current += clump_config.spacing

        attachments = []
        for arc_length in positions:
            attachments.append([
                clump_config.clump_type,
                0,  # x offset
                0,  # y offset
                arc_length,  # z = arc length from reference
                "End A",  # z relative to End A
            ])

        return attachments
