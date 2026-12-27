"""
OrcaFlex Library Component Generator

Generates library component YAML files from equipment CSV catalogs.
Library components use object-level properties only (no section headers)
for use with OrcaFlex's IncludeFile directive.

Usage:
    from digitalmodel.solvers.orcaflex.library_generator import LibraryGenerator

    generator = LibraryGenerator(library_path="docs/domains/orcaflex/library")
    generator.generate_from_csv("equipment/buoys.csv", "buoy_types")
"""
import math

import csv
import warnings
import yaml
from pathlib import Path
from typing import Dict, Any, List, Optional
from datetime import datetime

from digitalmodel.solvers.orcaflex.yaml_utils import OrcaFlexDumper

# Backward-compat alias
OrcaFlexLibraryDumper = OrcaFlexDumper


def _cell(row: Dict[str, Any], key: str) -> Optional[str]:
    """Return the row value for key, treating missing keys and blank cells as None.

    csv.DictReader yields '' for blank cells, so key-presence checks are not
    enough — a blank optional cell must behave like an absent column.
    """
    value = row.get(key)
    if value is None or value == "":
        return None
    return value


def _required(row: Dict[str, Any], keys: tuple, what: str, component: str) -> str:
    """Return the first non-blank cell among ``keys`` or raise naming them.

    Missing physical data is an error: the generator used to fill it with
    invented values (e.g. 95 te and 12 m for a buoy, #4962).
    """
    for key in keys:
        value = _cell(row, key)
        if value is not None:
            return value
    name = next(
        (row[k] for k in ("Name", "LineTypeID", "RiserID", "BuoyID", "VesselID")
         if _cell(row, k) is not None),
        "<unnamed row>",
    )
    raise ValueError(
        f"{component} {name!r}: {what} is missing; supply one of the columns "
        f"{', '.join(keys)} (no default value is assumed)"
    )


# Library values held without a source (#5434, PRO-118). A studless chain of
# nominal diameter d (mm) weighs about 0.0199 d^2 kg/m (the studless mass
# coefficient 19.9 d^2/1000 of the historical "Chain Data" sheet, recorded in
# mooring_analysis/component_database.py, #5432); these two files carry less and no source for
# their value is held in this repository. They are kept, marked in the file,
# and warned about when a workflow includes them.
UNCONFIRMED_LIBRARY_VALUES: Dict[str, str] = {
    "chain_84mm_r4.yml": (
        "MassPerUnitLength 0.088 te/m is not confirmed: no source is held in "
        "this repository; 0.0199 d^2 studless gives 0.140 te/m"
    ),
    "chain_120mm_r4.yml": (
        "MassPerUnitLength 0.180 te/m is not confirmed: no source is held in "
        "this repository; 0.0199 d^2 studless gives 0.287 te/m"
    ),
}


def warn_unconfirmed_library_value(path: Path) -> Optional[str]:
    """Warn (UserWarning) when ``path`` is a library line type whose value is
    not confirmed; return the message, or None for any other file."""
    path = Path(path)
    message = UNCONFIRMED_LIBRARY_VALUES.get(path.name)
    if message is None or path.parent.name != "line_types":
        return None
    text = f"library line type {path.name}: {message} (#5434)"
    warnings.warn(text, UserWarning, stacklevel=2)
    return text


def csv_row_to_line_type(row: Dict[str, Any]) -> Dict[str, Any]:
    """
    Convert a CSV row to line type properties.

    Supports multiple CSV column naming conventions:
    - OD_m, ID_m, MassPerUnitLength_kg_m (standard)
    - OD, ID, Mass (risers.csv format)
    - Diameter_m, Mass_kg_per_m (alternative)

    Output units follow the OrcaFlex SI units system (m, te, kN) used by the
    curated library components (see docs/domains/orcaflex/library/line_types/
    chain_84mm_r3.yml: MassPerUnitLength in te/m, EA in kN, EI in kN.m^2).
    CSV mass columns are kg/m and bare EA/EI columns are N-based, so they are
    converted; EA_kN / EI_kNm2 columns are already in OrcaFlex units.

    OD, mass per unit length and EA are required; a missing one raises
    ValueError naming the accepted columns (no invented defaults, #4962).

    Args:
        row: Dictionary with CSV column values

    Returns:
        Dictionary of OrcaFlex line type properties (no section header)
    """
    # Handle different column naming conventions for outer diameter
    od = float(_required(row, ("OD_m", "OD", "Diameter_m"), "outside diameter", "Line type"))

    # Handle different column naming conventions for inner diameter
    # Note: "ID" in risers.csv is inner diameter, not identifier
    id_val = float(row.get("ID_m", row.get("ID", 0)) if row.get("ID_m") or row.get("ID") else 0)

    # Handle different column naming conventions for mass.
    # All mass columns are kg/m; OrcaFlex SI expects te/m, so convert.
    mass_raw = (
        _cell(row, "MassPerUnitLength_kg_m")
        or _cell(row, "Mass_kg_per_m")
        or _cell(row, "Mass")
    )
    if mass_raw is None:
        _required(row, ("MassPerUnitLength_kg_m", "Mass_kg_per_m", "Mass"),
                  "mass per unit length (kg/m)", "Line type")
    mass = float(mass_raw) / 1000.0  # kg/m -> te/m

    # Handle EA (axial stiffness): EA_kN is already kN; bare EA is in N -> kN
    if _cell(row, "EA_kN") is not None:
        ea = float(row["EA_kN"])
    elif _cell(row, "EA") is not None:
        ea = float(row["EA"]) / 1000.0  # N -> kN
    else:
        _required(row, ("EA_kN", "EA"), "axial stiffness EA", "Line type")
    # #5364: a NaN or negative size, mass or stiffness gave a line type.
    for name, value in (("outside diameter", od), ("mass per unit length", mass), ("EA", ea)):
        if not math.isfinite(value) or value <= 0:
            raise ValueError(f"Line type {name} must be finite and > 0, got {value}")
    if not math.isfinite(id_val) or not 0 <= id_val < od:
        raise ValueError(f"Line type inner diameter must be in [0, OD), got {id_val}")

    # Handle EI (bending stiffness): EI_kNm2 is already kN.m^2; bare EI is N.m^2
    if _cell(row, "EI_kNm2") is not None:
        ei = [float(row["EI_kNm2"]), None]
    elif _cell(row, "EI") is not None:
        ei = [float(row["EI"]) / 1000.0, None]  # N.m^2 -> kN.m^2
    else:
        ei = [0, None]

    # Handle Poisson ratio
    poisson = float(row.get("PoissonRatio", row.get("Poisson", 0.5)))

    props = {
        "OD": od,
        "ID": id_val,
        "MassPerUnitLength": mass,
        "EA": ea,
        "CompressionIsLimited": True,
        "EI": ei,
        "GJ": 0,
        "PoissonRatio": poisson,
    }

    # Optional properties (blank cells are treated as absent, not converted)
    if _cell(row, "Cd") is not None:
        props["Cd"] = [float(row["Cd"]), None, 0.4]
    if _cell(row, "Ca") is not None:
        props["Ca"] = [float(row["Ca"]), None, 0.07]
    if _cell(row, "SeabedFriction") is not None:
        props["SeabedLateralFrictionCoefficient"] = float(row["SeabedFriction"])

    return props


def csv_row_to_buoy_type(row: Dict[str, Any]) -> Dict[str, Any]:
    """
    Convert a CSV row to 6D buoy type properties.

    Output units follow the OrcaFlex SI units system (m, te, kN): buoy Mass is
    in te and MomentsOfInertia in te.m^2, matching the curated library
    components (see docs/domains/orcaflex/library/buoy_types/calm_12m_100m.yml,
    which uses te-scale Mass) and the SI UnitsSystem declared by the consuming
    templates (e.g. mooring_systems/calm_buoy_hybrid/base/calm_buoy_base.yml).

    Mass, diameter, height and the cylinder drag and added-mass
    coefficients are required; a missing one raises ValueError naming the
    accepted columns (no invented defaults, #4962).

    Args:
        row: Dictionary with CSV column values

    Returns:
        Dictionary of OrcaFlex 6D buoy properties (no section header)
    """
    # Handle mass in tonnes (te) or kg; OrcaFlex SI mass unit is te
    if _cell(row, "Mass_te") is not None:
        mass = float(row["Mass_te"])
    elif _cell(row, "Mass_kg") is not None:
        mass = float(row["Mass_kg"]) / 1000.0  # kg -> te
    else:
        _required(row, ("Mass_te", "Mass_kg"), "mass", "Buoy type")

    diameter = float(_required(row, ("Diameter_m",), "diameter (m)", "Buoy type"))
    height = float(_required(row, ("Height_m",), "height (m)", "Buoy type"))

    # Estimate moments of inertia for cylinder (te.m^2, since mass is in te)
    radius = diameter / 2
    ixx = iyy = mass * (3 * radius**2 + height**2) / 12
    izz = mass * radius**2 / 2

    props = {
        "BuoyType": "Spar buoy",
        "Connection": "Free",
        "DampingRelativeTo": "Earth",
        "Mass": mass,
        "MomentsOfInertia": [ixx, iyy, izz],
        "CentreOfMass": [0, 0, 0],
        "StackBaseCentre": [0, 0, -height/2],
        "BulkModulus": "Infinity",
        "NormalDragAreaCalculatedFromGeometry": True,
    }

    # Add cylinder data if we have diameter/height
    if diameter and height:
        cd_normal = float(_required(row, ("Cd_Normal", "Cd"), "normal drag coefficient", "Buoy type"))
        cd_axial = float(_required(row, ("Cd_Axial",), "axial drag coefficient", "Buoy type"))
        ca_normal = _normal_added_mass(row)
        ca_axial = float(_required(row, ("Ca_Axial",), "axial added-mass coefficient", "Buoy type"))

        props["Cylinders"] = [{
            "CylinderOuterDiameter": diameter,
            "CylinderInnerDiameter": 0,
            "CylinderLength": height,
            "CylinderAxialDragArea": math.pi * radius**2,
            "DragForceCoefficient": [cd_normal, cd_axial],
            "AddedMassForceCoefficient": [ca_normal, ca_axial],
        }]

    return props


def _normal_added_mass(row: Dict[str, Any]) -> float:
    """Normal added-mass coefficient Ca, from ``Ca_Normal`` or ``Cm``.

    ``Cm`` is the inertia coefficient of the Morison equation, Cm = 1 + Ca on
    the displaced volume, so it is not used as Ca itself (#4962).
    """
    ca = _cell(row, "Ca_Normal")
    cm = _cell(row, "Cm")
    if cm is None:
        return float(_required(row, ("Ca_Normal", "Cm"), "normal added-mass coefficient", "Buoy type"))
    from_cm = float(cm) - 1.0
    if from_cm < 0:
        raise ValueError(f"Buoy type: Cm = {cm} gives a negative added mass (Ca = Cm - 1)")
    if ca is not None and abs(float(ca) - from_cm) > 1e-6:
        raise ValueError(f"Buoy type: Ca_Normal = {ca} and Cm = {cm} disagree (Cm = 1 + Ca)")
    return from_cm if ca is None else float(ca)


def csv_row_to_vessel_type(row: Dict[str, Any]) -> Dict[str, Any]:
    """
    Convert a CSV row to vessel type properties.

    Note: This creates a basic vessel type. RAO data should be imported
    separately from hydrodynamic analysis tools.

    Args:
        row: Dictionary with CSV column values

    Returns:
        Dictionary of OrcaFlex vessel type properties (no section header)
    """
    props = {
        "Length": float(_required(row, ("Length_m",), "length (m)", "Vessel type")),
        "RAOResponseUnits": "degrees",
        "RAOWaveUnit": "amplitude",
        "WavesReferredToBy": "period (s)",
        "RAOPhaseConvention": "lags",
        "RAOPhaseUnitsConvention": "degrees",
        "SurgePositive": "forward",
        "SwayPositive": "port",
        "HeavePositive": "up",
        "Symmetry": "xz plane",
    }

    return props


class LibraryGenerator:
    """
    Generates OrcaFlex library component files from CSV equipment catalogs.
    """

    def __init__(self, library_path: str):
        """
        Initialize the library generator.

        Args:
            library_path: Path to the library root directory
        """
        self.library_path = Path(library_path)
        self.library_path.mkdir(parents=True, exist_ok=True)

        # Conversion functions for each category
        self.converters = {
            "line_types": csv_row_to_line_type,
            "buoy_types": csv_row_to_buoy_type,
            "vessel_types": csv_row_to_vessel_type,
        }

    @staticmethod
    def _filename(name):
        return name.lower().replace(" ", "_").replace("-", "_") + ".yml"

    def generate_component(
        self,
        name: str,
        props: Dict[str, Any],
        category: str,
        description: str = ""
    ) -> Path:
        """
        Generate a single library component file.

        Args:
            name: Component name (used for filename)
            props: Dictionary of OrcaFlex properties
            category: Library category (e.g., "line_types")
            description: Optional description comment

        Returns:
            Path to the generated file
        """
        # Create category directory
        category_dir = self.library_path / category
        category_dir.mkdir(parents=True, exist_ok=True)

        # Generate filename (lowercase, underscores)
        filename = self._filename(name)
        file_path = category_dir / filename

        # Build file content
        header = f"""# {name} - Library Component
# Category: {category}
# Generated: {datetime.now().strftime('%Y-%m-%d %H:%M:%S')}
"""
        if description:
            header += f"# Description: {description}\n"
        header += "# NOTE: No section header - properties only for IncludeFile\n"

        # Dump properties
        yaml_content = yaml.dump(
            props,
            Dumper=OrcaFlexLibraryDumper,
            default_flow_style=False,
            allow_unicode=True,
            sort_keys=False,
            width=1000,
        )

        # Write file
        file_path.write_text(header + yaml_content)

        return file_path

    def generate_from_csv(
        self,
        csv_path: str,
        category: str,
        name_column: str = None
    ) -> List[Path]:
        """
        Generate library components from a CSV file.

        Args:
            csv_path: Path to CSV file
            category: Library category to generate
            name_column: Column to use for component name (auto-detected if None)

        Returns:
            List of generated file paths
        """
        csv_file = Path(csv_path)
        if not csv_file.exists():
            raise FileNotFoundError(f"CSV file not found: {csv_path}")

        converter = self.converters.get(category)
        if not converter:
            raise ValueError(f"Unknown category: {category}")

        pending = {}

        with open(csv_file, 'r', encoding='utf-8') as f:
            reader = csv.DictReader(f)

            for row in reader:
                # Determine name column
                if name_column:
                    name = row[name_column]
                else:
                    # Auto-detect name column - prioritize specific ID columns over generic "ID"
                    # (generic "ID" may be inner diameter in line type CSVs)
                    name_columns = [
                        "Name", "RiserID", "RiserName", "PipelineID", "PipelineName",
                        "UmbilicalID", "UmbilicalName", "LineTypeID", "LineName",
                        "BuoyID", "BuoyName", "VesselID", "VesselName",
                        "ChainID", "ChainName", "ComponentID", "ComponentName"
                    ]
                    for col in name_columns:
                        if col in row and row[col]:
                            name = row[col]
                            break
                    else:
                        name = f"Component_{len(pending)+1}"

                # Get description if available
                description = row.get("Description", "")

                # Convert row to properties
                props = converter(row)

                filename = self._filename(name)
                if filename in pending:
                    raise ValueError(f"duplicate catalogue filename {filename}")
                pending[filename] = (name, props, description)

        return [self.generate_component(name, props, category, description)
                for name, props, description in pending.values()]

    def generate_index(self) -> Dict[str, List[Dict]]:
        """
        Generate an index of all library components.

        Returns:
            Dictionary mapping categories to component lists
        """
        index = {}

        for category_dir in self.library_path.iterdir():
            if category_dir.is_dir():
                category = category_dir.name
                index[category] = []

                for component_file in sorted(category_dir.glob("*.yml")):
                    try:
                        data = yaml.safe_load(component_file.read_text())
                        index[category].append({
                            "file": component_file.name,
                            "path": str(component_file.relative_to(self.library_path)),
                            "properties": list(data.keys()) if data else []
                        })
                    except yaml.YAMLError:
                        pass

        return index

    def write_index(self) -> Path:
        """
        Write the library index to a YAML file.

        Returns:
            Path to the index file
        """
        index = self.generate_index()
        index_path = self.library_path / "index.yml"

        content = f"""# OrcaFlex Library Index
# Generated: {datetime.now().strftime('%Y-%m-%d %H:%M:%S')}
#
# Usage in model files:
#   LineTypes:
#     - Name: Chain_84mm
#       IncludeFile: library/line_types/chain_84mm_r4.yml
#
"""
        yaml_content = yaml.dump(index, default_flow_style=False, sort_keys=False)
        index_path.write_text(content + yaml_content)

        return index_path


def main():
    """CLI entry point for library generation."""
    import argparse

    parser = argparse.ArgumentParser(
        description="Generate OrcaFlex library components from CSV"
    )
    parser.add_argument("csv_file", help="Path to CSV equipment catalog")
    parser.add_argument("category", choices=["line_types", "buoy_types", "vessel_types"],
                        help="Library category to generate")
    parser.add_argument("-o", "--output", default="docs/domains/orcaflex/library",
                        help="Library output directory")
    parser.add_argument("--name-column", help="CSV column for component names")

    args = parser.parse_args()

    generator = LibraryGenerator(args.output)
    generated = generator.generate_from_csv(
        args.csv_file,
        args.category,
        args.name_column
    )

    print(f"Generated {len(generated)} components in {args.category}/")
    for path in generated:
        print(f"  - {path.name}")

    # Update index
    index_path = generator.write_index()
    print(f"\nUpdated index: {index_path}")


if __name__ == "__main__":
    main()
