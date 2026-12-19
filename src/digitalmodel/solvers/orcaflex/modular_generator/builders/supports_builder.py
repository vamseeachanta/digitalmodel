# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""Builder for the SupportTypes section of OrcaFlex models."""

from typing import Any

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
        pipeline installation scenarios.

        Returns:
            Dictionary with 'SupportTypes' key containing support definitions.
        """
        support_types = []
        support_type_names = []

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
        support_types.append(support_type1)
        support_type_names.append("Support type1")

        # Default support type 2 - smaller diameter for roller supports
        support_type2 = {
            "Name": "Support type2",
            "Geometry": "Flat",
            "NormalStiffness": 10e3,
            "ShearStiffness": 100,
            "Diameter": 2,
            "FlatSupportLength": 10,
        }
        support_types.append(support_type2)
        support_type_names.append("Support type2")

        # Define every other support type that the vessel and roller builders
        # reference, with the default roller support properties
        for name in self._referenced_support_types():
            if name and name not in support_type_names:
                support_types.append({**support_type2, "Name": name})
                support_type_names.append(name)

        # Register support type names for cross-builder reference
        self._register_entity("support_type_names", support_type_names)

        return {"SupportTypes": support_types}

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
