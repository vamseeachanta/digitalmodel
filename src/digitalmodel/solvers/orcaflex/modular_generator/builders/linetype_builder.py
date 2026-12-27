"""Builder for the LineTypes section of OrcaFlex models.

This builder generates LineType definitions for homogeneous pipe segments,
referencing coating names from the VarDataBuilder via context.
"""

from typing import Any

from digitalmodel.materials import smys_kn_m2

from .base import BaseBuilder
from .registry import BuilderRegistry


# Citation limitations: docs/domains/orcaflex/generator-standards.md
# Inventory entries: pipe-material and pipe-code-inputs (NOT_EVALUATED).
# Default material properties by grade. The DNV-ST-F101 yield (kN/m2) is sourced
# from the canonical grade matrix (issue #1089) — these grades already used the
# canonical ISO SMYS (X52 360, X60 415, X65 450, X70 485 MPa), so smys_kn_m2()
# reproduces the legacy literals exactly. E / density / Poisson are OrcaFlex
# modelling defaults (PoissonRatio 0.293 is intentionally not the canonical nu).
MATERIAL_PROPERTIES = {
    "X65": {
        "MaterialDensity": 7.85,  # te/m3
        "E": 207e6,  # kN/m2
        "PoissonRatio": 0.293,
        "DNVSTF101Fy": smys_kn_m2("X65"),  # kN/m2
    },
    "X70": {
        "MaterialDensity": 7.85,
        "E": 207e6,
        "PoissonRatio": 0.293,
        "DNVSTF101Fy": smys_kn_m2("X70"),
    },
    "X52": {
        "MaterialDensity": 7.85,
        "E": 207e6,
        "PoissonRatio": 0.293,
        "DNVSTF101Fy": smys_kn_m2("X52"),
    },
    "X60": {
        "MaterialDensity": 7.85,
        "E": 207e6,
        "PoissonRatio": 0.293,
        "DNVSTF101Fy": smys_kn_m2("X60"),
    },
}

# Default hydrodynamic coefficients for pipes
DEFAULT_HYDRO_COEFFS = {
    "Cdn": 1.18,  # Normal drag coefficient
    "Cdz": 0.008,  # Axial drag coefficient
    "Cl": 0,  # Lift coefficient
    "Can": 1,  # Normal added mass coefficient
    "Caz": 0,  # Axial added mass coefficient
    "Cs": 0,  # Slam coefficient
    "Ce": 0,  # Exit coefficient
}


def material_properties(material: str) -> dict:
    """Return the default properties of a supported pipeline grade.

    The lookup is case-insensitive. An unsupported grade raises ValueError:
    a silent X65 fallback assigns the wrong yield strength (DNVSTF101Fy) to
    any other grade, e.g. X80 (#3984).
    """
    grade = material.upper()
    if grade not in MATERIAL_PROPERTIES:
        raise ValueError(
            f"Unsupported pipeline material '{material}'. "
            f"Supported grades: {', '.join(sorted(MATERIAL_PROPERTIES))}"
        )
    return MATERIAL_PROPERTIES[grade]


@BuilderRegistry.register("05_line_types.yml", order=40)
class LineTypeBuilder(BaseBuilder):
    """Builds the LineTypes section of the OrcaFlex model.

    Generates LineType entries for each unique segment type in the pipeline
    definition. Each LineType includes:
    - Pipe dimensions (OD, ID)
    - Material properties (density, elastic modulus)
    - Hydrodynamic coefficients
    - Coating reference (from VarData)
    - DNV-ST-F101 parameters for code checks

    Reference: 05_line_types.yml in modular include format.
    """

    # Object sections emitted by build(); read by
    # writers.basefile.object_section_order() to derive a section
    # dependency order from this builder's registered order.
    _sections = (
        "LineTypes",
    )

    def should_generate(self) -> bool:
        """Only generate for pipeline models."""
        return self.spec.is_pipeline()

    def _seabed_friction(self) -> float:
        """Lateral friction from the spec, or the uncited default of 0.5 (#4954)."""
        value = self.spec.environment.seabed.friction_coefficient
        return 0.5 if value is None else value

    def build(self) -> dict[str, Any]:
        """Build the LineTypes section from pipeline segments.

        Returns:
            Dictionary with 'LineTypes' key containing list of line type
            definitions for each unique segment type.
        """
        pipeline = self.spec.pipeline
        dimensions = pipeline.dimensions

        # Calculate inner diameter
        od = dimensions.outer_diameter
        id_value = od - 2 * dimensions.wall_thickness

        # Get material properties
        material_props = material_properties(pipeline.material)

        # Override with spec values if provided
        youngs_modulus = (
            pipeline.youngs_modulus
            if pipeline.youngs_modulus
            else material_props["E"]
        )
        poissons_ratio = (
            pipeline.poissons_ratio
            if pipeline.poissons_ratio
            else material_props["PoissonRatio"]
        )

        # Get unique segment types
        unique_types = []
        seen = set()
        for segment in pipeline.segments:
            if segment.type not in seen:
                unique_types.append(segment.type)
                seen.add(segment.type)

        line_types_list = []
        line_type_names = []

        # Use coating names registered by VarDataBuilder (order=20)
        registered_coating_names = self.context.coating_names
        general = {t.name: t for t in pipeline.general_line_types}

        for segment_type in unique_types:
            if segment_type in general:
                line_types_list.append(self._build_general_line_type(general[segment_type]))
                line_type_names.append(segment_type)
                continue
            coating_name = self._resolve_coating_name(
                segment_type, registered_coating_names
            )

            line_type = self._build_line_type_entry(
                name=segment_type,
                od=od,
                id_value=id_value,
                material_density=material_props["MaterialDensity"],
                youngs_modulus=youngs_modulus,
                poissons_ratio=poissons_ratio,
                coating_name=coating_name,
                dnv_fy=material_props.get("DNVSTF101Fy", 450e3),
            )
            line_types_list.append(line_type)
            line_type_names.append(segment_type)

        # Optionally add winch wire line type if needed for installation models
        if self.spec.equipment.tugs or self.spec.equipment.tensioner:
            winch_wire = self._build_winch_wire_line_type()
            line_types_list.append(winch_wire)
            line_type_names.append("Winch wire_LT")

        # Register line type names for cross-builder reference
        self._register_entity("line_type_names", line_type_names)

        return {"LineTypes": line_types_list}

    def _build_line_type_entry(
        self,
        name: str,
        od: float,
        id_value: float,
        material_density: float,
        youngs_modulus: float,
        poissons_ratio: float,
        coating_name: str,
        dnv_fy: float,
    ) -> dict[str, Any]:
        """Build a single homogeneous pipe LineType entry.

        Args:
            name: LineType name (segment type identifier)
            od: Outer diameter (m)
            id_value: Inner diameter (m)
            material_density: Steel density (te/m3)
            youngs_modulus: Young's modulus (kN/m2)
            poissons_ratio: Poisson's ratio
            coating_name: Reference name for VarData coating
            dnv_fy: DNV-ST-F101 yield strength (kN/m2)

        Returns:
            Dictionary representing an OrcaFlex LineType entry.
        """
        return {
            "Name": name,
            "Category": "Homogeneous pipe",
            "OD": od,
            "ID": id_value,
            "MaterialDensity": material_density,
            "E": youngs_modulus,
            "PoissonRatio": poissons_ratio,
            "ExpansionTable": "None",
            # Hydrodynamic coefficients
            "Cdn": DEFAULT_HYDRO_COEFFS["Cdn"],
            "Cdz": DEFAULT_HYDRO_COEFFS["Cdz"],
            "Cl": DEFAULT_HYDRO_COEFFS["Cl"],
            "Can": DEFAULT_HYDRO_COEFFS["Can"],
            "Caz": DEFAULT_HYDRO_COEFFS["Caz"],
            "Cs": DEFAULT_HYDRO_COEFFS["Cs"],
            "Ce": DEFAULT_HYDRO_COEFFS["Ce"],
            # Seabed interaction
            "SeabedLateralFrictionCoefficient": self._seabed_friction(),
            "SeabedAxialFrictionCoefficient": None,
            "ClashStiffness": 0,
            "AllowableStress": None,
            # Damping
            "RayleighDampingCoefficients": "(no damping)",
            # Coating reference (from VarData)
            "CoatingThickness": coating_name,
            "LiningThickness": 0,
            "AdditionalEI": 0,
            # DNV-ST-F101 parameters
            "DNVSTF101Pmin": None,
            "DNVSTF101T2": None,
            "DNVSTF101Fy": dnv_fy,
            "DNVSTF101Fu": 0,
            "DNVSTF101E": 0,
            "DNVSTF101AlphaH": 0,
            "DNVSTF101O0": 0,
            "DNVSTF101SimplifiedStrainLimit": 0.25,
            "DNVSTF101GammaSCLB": 0,
            "DNVSTF101GammaSCDC": 0,
            "DNVSTF101GammaM": 0,
            "DNVSTF101AlphaFab": 0,
            "DNVSTF101AlphaGW": 0,
            "DNVSTF101AlphaPm": 0,
            "DNVSTF101AlphaEpsilonC": 0,
            "DNVSTF101AlphaMat": None,
            "DNVSTF101TCRA": 0,
            "DNVSTF101FyCRA": 0,
            "DNVSTF101FuCRA": 0,
        }

    @staticmethod
    def _resolve_coating_name(
        segment_type: str,
        registered_coating_names: list[str],
    ) -> str:
        """Resolve the VarData coating reference for a segment type.

        Matches the weight coating suffix from the segment type name
        against coating names registered by VarDataBuilder. This avoids
        hard-coupling between the user-chosen segment type label and the
        internal coating naming convention.

        Args:
            segment_type: Segment type identifier (e.g., "X65+3LPP+CWC80").
            registered_coating_names: Coating names from VarDataBuilder context.

        Returns:
            Matching coating name from VarData, or fallback from segment type.
        """
        parts = segment_type.split("+")

        if registered_coating_names and len(parts) >= 2:
            # Match by weight coating suffix (last part, e.g., "CWC80")
            weight_suffix = parts[-1]
            for name in registered_coating_names:
                if name.split("+")[-1] == weight_suffix:
                    return name

        # Fallback: reconstruct from segment type parts (backward compat)
        if len(parts) >= 2:
            return "+".join(parts[1:])
        return "coating"

    def _build_general_line_type(self, line_type: Any) -> dict[str, Any]:
        """General-category LineType of a non-pipe section, e.g. a slider (#7300).

        Keys follow the source E02 ``Laypipe Slider`` entry; y entries of EI,
        Ca and Cd are blank (equal to x).
        """
        friction = line_type.seabed_lateral_friction
        return {
            "Name": line_type.name,
            "Category": "General",
            "OD": line_type.outer_diameter,
            "ID": line_type.inner_diameter,
            "CentreOfMass": [0, 0],
            "BulkModulus": "Infinity",
            "MassPerUnitLength": line_type.mass_per_length,
            "CompressionIsLimited": "No",
            "AllowableTension": None,
            "MinRadius": [None, None],
            "EI": [line_type.bending_stiffness, None],
            "EA": line_type.axial_stiffness,
            "PoissonRatio": line_type.poissons_ratio,
            "ExpansionTable": "None",
            "GJ": line_type.torsional_stiffness,
            "TensionTorqueCoupling": 0,
            "OuterContactDiameter": None,
            "InnerContactDiameter": None,
            "ClashStiffness": 0,
            "Ca": [line_type.added_mass_coefficient_normal, None,
                   line_type.added_mass_coefficient_axial],
            "Cm": [None, None, None],
            "Cs": 0,
            "Ce": 0,
            "Cd": [line_type.drag_coefficient_normal, None,
                   line_type.drag_coefficient_axial],
            "Cl": 0,
            "SeabedLateralFrictionCoefficient": (
                self._seabed_friction() if friction is None else friction),
            "SeabedAxialFrictionCoefficient": None,
            "RayleighDampingCoefficients": "(no damping)",
        }

    def _build_winch_wire_line_type(self) -> dict[str, Any]:
        """Build a winch wire LineType for installation models.

        Returns:
            Dictionary representing a general (wire) LineType entry.
        """
        return {
            "Name": "Winch wire_LT",
            "Category": "General",
            "OD": 0.08,
            "ID": 0,
            "CentreOfMass": [0, 0],
            "BulkModulus": "Infinity",
            "MassPerUnitLength": 0.0399,
            "CompressionIsLimited": "Yes",
            "AllowableTension": 6300,
            "MinRadius": [None, None],
            "EI": [0, None],
            "EA": 404e3,
            "PoissonRatio": 0.5,
            "ExpansionTable": "None",
            "GJ": 80,
            "TensionTorqueCoupling": 0,
            "OuterContactDiameter": None,
            "InnerContactDiameter": None,
            "ClashStiffness": 0,
            "Ca": [1, None, 0],
            "Cm": [None, None, None],
            "Cs": 0,
            "Ce": 0,
            "Cd": [1.2, None, 0.008],
            "Cl": 0,
            "NormalDragLiftDiameter": None,
            "AxialDragLiftDiameter": None,
            "StressOD": None,
            "StressID": None,
            "AllowableStress": None,
            "TensileStressLoadingFactor": 1,
            "BendingStressLoadingFactor": 1,
            "ShearStressLoadingFactor": 1,
            "TorsionalStressLoadingFactor": 1,
            "SeabedLateralFrictionCoefficient": self._seabed_friction(),
            "SeabedAxialFrictionCoefficient": None,
            "RayleighDampingCoefficients": "(no damping)",
            "Pen": [1, "Solid", "Lime"],
        }
