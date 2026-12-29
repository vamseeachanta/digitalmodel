# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""Builder for the SupportTypes section of OrcaFlex models."""

from typing import Any

from ..schema.equipment import Equipment, SupportTypeGeometry
from .base import BaseBuilder
from .registry import BuilderRegistry


@BuilderRegistry.register("13_supports.yml", order=44)
class SupportsBuilder(BaseBuilder):
    """Builds the SupportTypes section of the OrcaFlex model.

    The SupportTypes section defines support type properties used by lines
    for pipe-soil or pipe-structure interaction. Each support type defines:
    - Geometry (Flat, Curved, etc.)
    - Stiffness values (normal, shear)
    - Dimensions (diameter, length)
    - Visual properties (pen style)

    Reference: 13_supports.yml in modular include format.
    """

    # Object sections emitted by build(); read by
    # writers.basefile.object_section_order() to derive a section
    # dependency order from this builder's registered order.
    _sections = (
        "SupportTypes",
    )

    def should_generate(self) -> bool:
        """Only generate for pipeline models."""
        return self.spec.is_pipeline()

    def build(self) -> dict[str, Any]:
        """Build the SupportTypes section.

        Creates support type definitions based on roller configuration
        from the equipment spec. Generates default support types for
        pipeline installation scenarios. Supplied geometries must have
        case-insensitively unique names and valid dimensions for their shape.

        Returns:
            Dictionary with 'SupportTypes' key containing support definitions.
        """
        # Reuse the schema checks after in-place list or dimension edits.
        supplied = Equipment(
            support_types=getattr(self.spec.equipment, "support_types", [])
        ).support_types

        # Default support type 1 - larger diameter for main supports
        support_type1 = {
            "Name": "Support type1",
            "Geometry": "Flat",
            "NormalStiffness": 10e3,
            "ShearStiffness": 100,
            "Diameter": 5,
            "FlatSupportLength": 10,
            "Pen": [2, "Solid", "$40FF00"],
        }

        # Default support type 2 - smaller diameter for roller supports
        support_type2 = {
            "Name": "Support type2",
            "Geometry": "Flat",
            "NormalStiffness": 10e3,
            "ShearStiffness": 100,
            "Diameter": 2,
            "FlatSupportLength": 10,
        }

        # Repeated references share a default. Only a validated definition
        # can replace its geometry, keeping the default stiffness (#7300).
        by_name = {entry["Name"].casefold(): entry for entry in (support_type1, support_type2)}
        for name in self._referenced_support_types():
            if name:
                by_name.setdefault(name.casefold(), {**support_type2, "Name": name})
        for geometry in supplied:
            key = geometry.name.casefold()
            by_name[key] = self._with_geometry(by_name.get(key, support_type2), geometry)
        support_types = list(by_name.values())

        # Register support type names for cross-builder reference
        self._register_entity("support_type_names", [entry["Name"] for entry in support_types])

        return {"SupportTypes": support_types}

    @staticmethod
    def _with_geometry(entry: dict[str, Any], geometry: SupportTypeGeometry) -> dict[str, Any]:
        """Apply a validated geometry to a default support definition."""
        out = {k: v for k, v in entry.items() if k != "FlatSupportLength"}
        out["Name"] = geometry.name
        out["Geometry"] = geometry.geometry
        out["Diameter"] = geometry.diameter
        keys = {
            "Flat": {"FlatSupportLength": geometry.flat_length},
            "U shaped": {"USupportHorizontalLength": geometry.horizontal_length,
                         "USupportVerticalLength": geometry.vertical_length},
            "V shaped": {"VSupportLength": geometry.length,
                         "VSupportAngle": geometry.angle},
        }[geometry.geometry]
        # Keep Pen (if any) last, after the geometry keys
        pen = out.pop("Pen", None)
        out.update(keys)
        if pen is not None:
            out["Pen"] = pen
        return out

    def _referenced_support_types(self) -> list[str]:
        """Support type names used by rollers, roller stations and the stinger."""
        equipment = self.spec.equipment
        names = []
        if equipment.rollers:
            names.append(equipment.rollers.support_type)
        arrangement = equipment.get_effective_rollers()
        if arrangement:
            names.extend(station.support_type for station in arrangement.stations)
        if equipment.stinger:
            names.extend(roller.support_type for roller in equipment.stinger.rollers)
        return names
