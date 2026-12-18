# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""Map supplied dynamic-jumper properties to generic line-type and line data.

The dictionaries follow the General-category conversion pattern in
``marine_ops.installation.jumper_to_modular_spec`` and is consumed by the
existing ``GenericLineType`` schema and ``GenericModelBuilder``. The
installation converter's geometry and engineering defaults are not reused.
No solver binding is imported or queried.
"""

from __future__ import annotations

import math
from numbers import Real
from collections.abc import Mapping, Sequence
from typing import Any

from .jumper_catalog import JumperSpec
from .section_properties import PipeSection

# BIPM, SI Brochure, ninth edition (2019), Table 7: kilo = 10^3;
# Table 8: tonne = 10^3 kg. The generic schema uses kN, m and tonnes.
# https://www.bipm.org/documents/20126/41483022/SI-Brochure-9.pdf
_N_PER_KN = 1e3
_KG_PER_TONNE = 1e3


def _quantity(value: float, name: str, *, positive: bool = False) -> float:
    """Check mathematical input domains, not code acceptance criteria."""
    if (
        isinstance(value, bool)
        or not isinstance(value, Real)
        or not math.isfinite(value)
        or value < 0
        or (positive and value == 0)
    ):
        domain = "positive" if positive else "nonnegative"
        raise ValueError(f"{name} must be finite and {domain}")
    return float(value)


def build_jumper_line_type(
    spec: JumperSpec,
    section: PipeSection,
    *,
    name: str,
    mass_per_length_kg_m: float,
    axial_stiffness_n: float,
    bending_stiffness_nm2: tuple[float, float],
    torsional_stiffness_nm2: float,
) -> dict[str, Any]:
    """Build a structural fragment for ``generic.line_types``.

    Args:
        spec: Catalogue entry with its dynamic flag enabled.
        section: Equivalent outer/bore diameters in metres. This geometry
            does not determine effective stiffness or layer stresses.
        name: Nonempty line-type identifier supplied by the caller.
        mass_per_length_kg_m: Positive dry structural mass per length in kg/m.
            Contents mass belongs to the line definition and is excluded.
        axial_stiffness_n: Positive effective axial stiffness EA in N.
        bending_stiffness_nm2: Nonnegative effective EI in N.m2 for each of
            the local x and y bending directions, in that order.
        torsional_stiffness_nm2: Nonnegative effective torsional GJ in N.m2.

    Returns:
        Generic line-type data in metres, tonnes/m, kN and kN.m2. Conversion
        uses the SI factors cited above, with no derived material properties
        or standard-derived coefficients. Effective properties for flexible
        construction must be supplied from a qualified engineering basis.

        This is not a complete model. Hydrodynamics, pressure response,
        damping, contents, line geometry, connections, environment and
        simulation settings still require explicit model assembly and review.
        No API 17R/17J/17B design acceptance is evaluated by this mapping.

    Raises:
        ValueError: If the entry is static, the name is empty, the geometry
            is nonfinite, or a structural property has an invalid domain.
    """
    if not spec.dynamic:
        raise ValueError("line-type export requires a dynamic catalogue entry")
    if not isinstance(name, str) or not name.strip():
        raise ValueError("name must be a nonempty string")
    if not all(math.isfinite(value) for value in (
        section.outer_diameter, section.wall_thickness,
    )):
        raise ValueError("section dimensions must be finite")
    if not isinstance(bending_stiffness_nm2, (tuple, list)) or len(
        bending_stiffness_nm2
    ) != 2:
        raise ValueError("bending_stiffness_nm2 requires local x and y values")

    mass = _quantity(mass_per_length_kg_m, "mass_per_length_kg_m", positive=True)
    ea = _quantity(axial_stiffness_n, "axial_stiffness_n", positive=True)
    ei = [_quantity(value, "bending_stiffness_nm2")
          for value in bending_stiffness_nm2]
    gj = _quantity(torsional_stiffness_nm2, "torsional_stiffness_nm2")

    return {
        "name": name,
        "category": "General",
        "outer_diameter": section.outer_diameter,
        "inner_diameter": section.inner_diameter,
        "mass_per_length": mass / _KG_PER_TONNE,
        "axial_stiffness": ea / _N_PER_KN,
        "bending_stiffness": [value / _N_PER_KN for value in ei],
        "properties": {"GJ": gj / _N_PER_KN},
    }


def _vector(value: Sequence[float], name: str) -> list[float]:
    """Require three finite components; units are stated by the caller name."""
    if isinstance(value, (str, bytes)) or not isinstance(value, Sequence) or len(
        value
    ) != 3 or any(
        isinstance(item, bool) or not isinstance(item, Real)
        or not math.isfinite(item) for item in value
    ):
        raise ValueError(f"{name} requires three finite values")
    return [float(item) for item in value]


def build_jumper_line(
    line_type: Mapping[str, Any],
    *,
    name: str,
    end_a_m: Sequence[float],
    end_b_m: Sequence[float],
    end_a_orientation_deg: Sequence[float],
    end_b_orientation_deg: Sequence[float],
    section_lengths_m: Sequence[float],
    target_segment_lengths_m: Sequence[float],
) -> dict[str, Any]:
    """Assemble one fixed-end line for ``generic.lines`` from a line-type fragment.

    The connection and section tables use the row format of
    ``marine_ops.installation.jumper_to_modular_spec.build_modular_spec``.
    Its M-profile geometry, catalogue values, contents and statics defaults
    are installation-specific and are not reused.

    Args:
        line_type: Fragment from ``build_jumper_line_type``; its ``name`` is
            the only line-type reference, used for every section.
        name: Nonblank line identifier.
        end_a_m: Global End A hub position (x, y, z) in metres.
        end_b_m: Global End B hub position (x, y, z) in metres.
        end_a_orientation_deg: End A azimuth, declination and gamma in degrees.
        end_b_orientation_deg: End B azimuth, declination and gamma in degrees.
        section_lengths_m: Positive unstretched section lengths in metres,
            ordered from End A.
        target_segment_lengths_m: Positive target segment length in metres
            for each section.

    Returns:
        ``GenericLine`` data. Both ends are ``Fixed`` with torsion included and
        infinite x, y and twisting end stiffness, so the supplied azimuth,
        declination and gamma are held. The
        orientations are not inferred from a bend radius or geometry.

        This is not a complete dynamic model. Contents, hydrodynamic
        coefficients, damping, environment and simulation settings are not
        emitted, and no API 17R/17J/17B design acceptance is evaluated.

    Raises:
        ValueError: If the reference, name, coordinates, orientations or
            section lengths are invalid, or if the total unstretched length
            is shorter than the straight-line distance between the hubs.
    """
    reference = line_type.get("name") if isinstance(line_type, Mapping) else None
    if not isinstance(reference, str) or not reference.strip():
        raise ValueError("line_type requires a nonblank name")
    if not isinstance(name, str) or not name.strip():
        raise ValueError("name must be a nonempty string")
    if name.casefold() == reference.casefold():
        # The generic generator treats names as one case-insensitive set.
        raise ValueError("name must differ from the line_type name")
    end_a = _vector(end_a_m, "end_a_m")
    end_b = _vector(end_b_m, "end_b_m")
    orient_a = _vector(end_a_orientation_deg, "end_a_orientation_deg")
    orient_b = _vector(end_b_orientation_deg, "end_b_orientation_deg")

    for label, values in (("section_lengths_m", section_lengths_m),
                          ("target_segment_lengths_m", target_segment_lengths_m)):
        if isinstance(values, (str, bytes)) or not isinstance(values, Sequence):
            raise ValueError(f"{label} must be a sequence")
    if not section_lengths_m or len(section_lengths_m) != len(
        target_segment_lengths_m
    ):
        raise ValueError(
            "section_lengths_m and target_segment_lengths_m require one "
            "value per section"
        )
    lengths = [_quantity(value, "section_lengths_m", positive=True)
               for value in section_lengths_m]
    targets = [_quantity(value, "target_segment_lengths_m", positive=True)
               for value in target_segment_lengths_m]

    # Euclidean distance between the hubs; a shorter unstretched line
    # cannot span the ends without axial strain.
    chord = math.dist(end_a, end_b)
    total = math.fsum(lengths)
    if total < chord and not math.isclose(total, chord, rel_tol=1e-9):
        raise ValueError(
            f"total section length {total} m is shorter than the "
            f"hub-to-hub distance {chord} m"
        )

    return {
        "name": name,
        "line_type_refs": [reference],
        "properties": {
            "IncludeTorsion": "Yes",
            "LengthAndEndOrientations": "Explicit",
            (
                "Connection, ConnectionX, ConnectionY, ConnectionZ, "
                "ConnectionAzimuth, ConnectionDeclination, ConnectionGamma, "
                "ConnectionReleaseStage, ConnectionzRelativeTo"
            ): [
                ["Fixed", *end_a, *orient_a, None, None],
                ["Fixed", *end_b, *orient_b, None, None],
            ],
            "ConnectionxBendingStiffness, ConnectionyBendingStiffness, "
            "ConnectionTwistingStiffness": [
                ["Infinity", None, "Infinity"],
                ["Infinity", None, "Infinity"],
            ],
            "LineType, Length, TargetSegmentLength": [
                [reference, length, target]
                for length, target in zip(lengths, targets)
            ],
        },
    }
