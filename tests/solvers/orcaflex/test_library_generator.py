"""
Unit tests for OrcaFlex Library Generator.

Tests the CSV-to-YAML conversion functions and library generation capabilities.
"""

import pytest
import yaml
import tempfile
from pathlib import Path

from digitalmodel.solvers.orcaflex.library_generator import (
    csv_row_to_line_type,
    csv_row_to_buoy_type,
    csv_row_to_vessel_type,
    LibraryGenerator,
    OrcaFlexLibraryDumper,
)


class TestCsvRowToLineType:
    """Tests for csv_row_to_line_type function."""

    def test_standard_columns(self):
        """Test with standard column naming convention.

        Mass columns are kg/m in the CSVs and must be emitted in OrcaFlex SI
        te/m (see curated docs/domains/orcaflex/library/line_types/
        chain_84mm_r3.yml: MassPerUnitLength 0.088 te/m, EA 540000 kN).
        """
        row = {
            "OD_m": "0.2731",
            "ID_m": "0.2461",
            "MassPerUnitLength_kg_m": "80.5",
            "EA_kN": "785000",
        }
        result = csv_row_to_line_type(row)

        assert result["OD"] == 0.2731
        assert result["ID"] == 0.2461
        assert result["MassPerUnitLength"] == pytest.approx(0.0805)  # kg/m -> te/m
        assert result["EA"] == 785000  # already kN
        assert result["CompressionIsLimited"] is True

    def test_risers_csv_columns(self):
        """Test with risers.csv column naming convention (OD, ID, Mass).

        risers.csv Mass is kg/m and EA/EI are N-based; output must be
        te/m and kN-based (OrcaFlex SI, per curated chain_84mm_r3.yml).
        """
        row = {
            "RiserID": "SCR_10inch_X65",
            "OD": "0.2731",
            "ID": "0.2461",
            "Mass": "80.5",
            "EA": "785000000",
            "EI": "1850000",
            "PoissonRatio": "0.3",
        }
        result = csv_row_to_line_type(row)

        assert result["OD"] == 0.2731
        assert result["ID"] == 0.2461
        assert result["MassPerUnitLength"] == pytest.approx(0.0805)  # kg/m -> te/m
        assert result["EA"] == pytest.approx(785000.0)  # N -> kN
        assert result["EI"] == [pytest.approx(1850.0), None]  # N.m^2 -> kN.m^2
        assert result["PoissonRatio"] == 0.3

    def test_alternative_columns(self):
        """Test with alternative column naming (Diameter_m, Mass_kg_per_m)."""
        row = {
            "Diameter_m": "0.15",
            "Mass_kg_per_m": "25.4",
            "EA": "285000000",
        }
        result = csv_row_to_line_type(row)

        assert result["OD"] == 0.15
        assert result["MassPerUnitLength"] == pytest.approx(0.0254)  # kg/m -> te/m

    def test_optional_drag_coefficients(self):
        """Test optional Cd and Ca properties."""
        row = {
            "OD": "0.1",
            "Mass": "50",
            "EA": "100000",
            "Cd": "1.2",
            "Ca": "1.0",
        }
        result = csv_row_to_line_type(row)

        assert "Cd" in result
        assert result["Cd"] == [1.2, None, 0.4]
        assert "Ca" in result
        assert result["Ca"] == [1.0, None, 0.07]

    def test_seabed_friction(self):
        """Test seabed friction coefficient."""
        row = {
            "OD": "0.1",
            "Mass": "50",
            "EA": "100000",
            "SeabedFriction": "0.6",
        }
        result = csv_row_to_line_type(row)

        assert result["SeabedLateralFrictionCoefficient"] == 0.6

    def test_blank_optional_cells_are_skipped(self):
        """Blank Cd/Ca/SeabedFriction cells (csv.DictReader yields '') must
        not crash and must be treated as absent."""
        row = {
            "OD": "0.1",
            "Mass": "50",
            "EA": "100000",
            "Cd": "",
            "Ca": "",
            "SeabedFriction": "",
        }
        result = csv_row_to_line_type(row)

        assert "Cd" not in result
        assert "Ca" not in result
        assert "SeabedLateralFrictionCoefficient" not in result

    def test_missing_required_columns_raise(self):
        """OD, mass and EA are not invented when absent (#4962).

        This test used to pin the invented defaults OD 0.1 m, 0.1 te/m and
        EA 100000 kN; each missing quantity now raises naming its columns.
        """
        with pytest.raises(ValueError, match="outside diameter"):
            csv_row_to_line_type({"Mass": "80", "EA": "1e9"})
        with pytest.raises(ValueError, match="mass per unit length"):
            csv_row_to_line_type({"OD": "0.27", "EA": "1e9"})
        with pytest.raises(ValueError, match="EA"):
            csv_row_to_line_type({"OD": "0.27", "Mass": "80"})

    def test_optional_defaults_when_required_columns_present(self):
        """ID 0 (solid), EI 0, GJ 0 and the OrcaFlex default Poisson ratio
        0.5 are still applied when those optional columns are absent."""
        result = csv_row_to_line_type({"OD": "0.27", "Mass": "80", "EA": "1e9"})
        assert result["ID"] == 0
        assert result["PoissonRatio"] == 0.5
        assert result["GJ"] == 0


class TestCsvRowToBuoyType:
    """Tests for csv_row_to_buoy_type function."""

    def test_basic_buoy(self):
        """Test basic buoy conversion.

        OrcaFlex SI mass unit is te, matching the te-scale Mass of curated
        docs/domains/orcaflex/library/buoy_types/calm_12m_100m.yml — Mass_te
        must NOT be multiplied by 1000.
        """
        row = {
            "BuoyID": "CALM_12m",
            "Diameter_m": "12.0",
            "Height_m": "4.5",
            "Mass_te": "95",
            "Cd_Normal": "0.8",
            "Cd_Axial": "1.13",
            "Ca_Normal": "1.0",
            "Ca_Axial": "0.92",
        }
        result = csv_row_to_buoy_type(row)

        assert result["BuoyType"] == "Spar buoy"
        assert result["Connection"] == "Free"
        assert result["Mass"] == 95  # te (OrcaFlex SI), not kg
        assert "MomentsOfInertia" in result
        assert len(result["MomentsOfInertia"]) == 3
        # MomentsOfInertia in te.m^2: 95 * (3*6^2 + 4.5^2) / 12 = 1015.3
        assert result["MomentsOfInertia"][0] == pytest.approx(
            95 * (3 * 6**2 + 4.5**2) / 12, abs=1e-4
        )

    def test_small_buoy_keeps_its_inertia(self):
        """A 0.5 te marker buoy has inertias below 1 te.m^2, not zero."""
        row = {"BuoyID": "Marker", "Diameter_m": "1.0", "Height_m": "1.0", "Mass_te": "0.5",
               "Cd_Normal": "0.8", "Cd_Axial": "1.13", "Ca_Normal": "1.0", "Ca_Axial": "0.92"}
        ixx, iyy, izz = csv_row_to_buoy_type(row)["MomentsOfInertia"]
        assert ixx == iyy == pytest.approx(0.5 * 1.75 / 12, abs=1e-4)
        assert izz == pytest.approx(0.0625, abs=1e-4)

    def test_buoy_with_drag_coefficients(self):
        """Test buoy with drag and added mass coefficients."""
        row = {
            "Diameter_m": "10.0",
            "Height_m": "3.5",
            "Mass_kg": "75000",
            "Cd_Normal": "0.8",
            "Cd_Axial": "1.13",
            "Ca_Normal": "1.0",
            "Ca_Axial": "0.92",
        }
        result = csv_row_to_buoy_type(row)

        assert result["Mass"] == 75  # kg converted to te (OrcaFlex SI)
        assert "Cylinders" in result
        cylinder = result["Cylinders"][0]
        assert cylinder["CylinderOuterDiameter"] == 10.0
        assert cylinder["CylinderLength"] == 3.5
        assert cylinder["DragForceCoefficient"] == [0.8, 1.13]
        assert cylinder["AddedMassForceCoefficient"] == [1.0, 0.92]

    def test_buoy_stack_base_centre(self):
        """Test buoy stack base centre calculation."""
        row = {
            "Diameter_m": "12.0",
            "Height_m": "6.0",
            "Mass_te": "100",
            "Cd_Normal": "0.8",
            "Cd_Axial": "1.13",
            "Ca_Normal": "1.0",
            "Ca_Axial": "0.92",
        }
        result = csv_row_to_buoy_type(row)

        # Stack base should be at -height/2
        assert result["StackBaseCentre"] == [0, 0, -3.0]


    @pytest.mark.parametrize("missing, match", [
        ("Mass_te", "mass"),
        ("Diameter_m", "diameter"),
        ("Height_m", "height"),
        ("Cd_Axial", "axial drag"),
        ("Ca_Normal", "normal added-mass"),
    ])
    def test_missing_buoy_data_raises(self, missing, match):
        """No invented 95 te / 12 m / 4.5 m or coefficients (#4962)."""
        row = {"BuoyID": "CALM_12m", "Diameter_m": "12.0", "Height_m": "4.5",
               "Mass_te": "95", "Cd_Normal": "0.8", "Cd_Axial": "1.13",
               "Ca_Normal": "1.0", "Ca_Axial": "0.92"}
        del row[missing]
        with pytest.raises(ValueError, match=match):
            csv_row_to_buoy_type(row)


class TestCsvRowToVesselType:
    """Tests for csv_row_to_vessel_type function."""

    def test_basic_vessel_type(self):
        """Test basic vessel type conversion."""
        row = {
            "VesselID": "FPSO_01",
            "Length_m": "300",
        }
        result = csv_row_to_vessel_type(row)

        assert result["Length"] == 300
        assert result["RAOResponseUnits"] == "degrees"
        assert result["Symmetry"] == "xz plane"

    def test_missing_length_raises(self):
        """No invented 250 m vessel length (#4962)."""
        with pytest.raises(ValueError, match="length"):
            csv_row_to_vessel_type({"VesselID": "FPSO_01"})


class TestLibraryGenerator:
    """Tests for LibraryGenerator class."""

    def test_generate_component(self, tmp_path):
        """Test generating a single component file."""
        generator = LibraryGenerator(str(tmp_path))

        props = {
            "OD": 0.2731,
            "ID": 0.2461,
            "MassPerUnitLength": 80.5,
            "EA": 785000000,
        }

        file_path = generator.generate_component(
            name="SCR_10inch_X65",
            props=props,
            category="line_types",
            description="Standard 10-inch steel catenary riser"
        )

        assert file_path.exists()
        assert file_path.name == "scr_10inch_x65.yml"

        # Verify content
        content = file_path.read_text()
        assert "SCR_10inch_X65" in content
        assert "line_types" in content
        assert "No section header" in content

        # Verify YAML is valid
        data = yaml.safe_load(content)
        assert data["OD"] == 0.2731

    def test_generate_from_csv(self, tmp_path):
        """Test generating components from CSV file."""
        # Create test CSV
        csv_content = """RiserID,RiserName,OD,ID,Mass,EA,Description
SCR_10inch,10-inch SCR,0.2731,0.2461,80.5,785000000,Test riser
SCR_12inch,12-inch SCR,0.3239,0.2909,115.8,1210000000,Large riser
"""
        csv_file = tmp_path / "test_risers.csv"
        csv_file.write_text(csv_content)

        generator = LibraryGenerator(str(tmp_path / "library"))
        generated = generator.generate_from_csv(
            str(csv_file),
            "line_types"
        )

        assert len(generated) == 2
        assert (tmp_path / "library" / "line_types" / "scr_10inch.yml").exists()
        assert (tmp_path / "library" / "line_types" / "scr_12inch.yml").exists()

        # Generated files must use OrcaFlex SI units (te/m, kN) like the
        # curated library components (chain_84mm_r3.yml convention)
        data = yaml.safe_load(
            (tmp_path / "library" / "line_types" / "scr_10inch.yml").read_text()
        )
        assert data["MassPerUnitLength"] == pytest.approx(0.0805)
        assert data["EA"] == pytest.approx(785000.0)

    def test_generate_from_csv_with_blank_optional_cells(self, tmp_path):
        """A blank Cd/Ca cell in one row must not abort CSV generation."""
        csv_content = """RiserID,OD,ID,Mass,EA,Cd,Ca
SCR_A,0.2731,0.2461,80.5,785000000,1.2,1.0
SCR_B,0.3239,0.2909,115.8,1210000000,,
"""
        csv_file = tmp_path / "test_blank.csv"
        csv_file.write_text(csv_content)

        generator = LibraryGenerator(str(tmp_path / "library"))
        generated = generator.generate_from_csv(str(csv_file), "line_types")

        assert len(generated) == 2
        data_b = yaml.safe_load(
            (tmp_path / "library" / "line_types" / "scr_b.yml").read_text()
        )
        assert "Cd" not in data_b
        assert "Ca" not in data_b

    def test_name_column_detection_riser_id(self, tmp_path):
        """Test that RiserID is used for naming over generic ID."""
        csv_content = """RiserID,RiserName,OD,ID,Mass,EA
MY_RISER,My Riser,0.2731,0.2461,80.5,785000000
"""
        csv_file = tmp_path / "test.csv"
        csv_file.write_text(csv_content)

        generator = LibraryGenerator(str(tmp_path / "library"))
        generated = generator.generate_from_csv(str(csv_file), "line_types")

        # Should use RiserID (MY_RISER), not ID (0.2461)
        assert generated[0].name == "my_riser.yml"

    def test_name_column_detection_pipeline_id(self, tmp_path):
        """Test that PipelineID is used for naming."""
        csv_content = """PipelineID,OD,ID,Mass,EA
PIPE_16inch,0.4064,0.3734,145.2,1850000000
"""
        csv_file = tmp_path / "test.csv"
        csv_file.write_text(csv_content)

        generator = LibraryGenerator(str(tmp_path / "library"))
        generated = generator.generate_from_csv(str(csv_file), "line_types")

        assert generated[0].name == "pipe_16inch.yml"

    def test_explicit_name_column(self, tmp_path):
        """Test explicit name column specification."""
        csv_content = """CustomName,OD,ID,Mass,EA
MyCustomRiser,0.2731,0.2461,80.5,785000000
"""
        csv_file = tmp_path / "test.csv"
        csv_file.write_text(csv_content)

        generator = LibraryGenerator(str(tmp_path / "library"))
        generated = generator.generate_from_csv(
            str(csv_file),
            "line_types",
            name_column="CustomName"
        )

        assert generated[0].name == "mycustomriser.yml"

    def test_generate_index(self, tmp_path):
        """Test index generation."""
        # Create some component files
        generator = LibraryGenerator(str(tmp_path))

        generator.generate_component(
            "Component1", {"prop1": 1}, "line_types"
        )
        generator.generate_component(
            "Component2", {"prop2": 2}, "buoy_types"
        )

        index = generator.generate_index()

        assert "line_types" in index
        assert "buoy_types" in index
        assert len(index["line_types"]) == 1
        assert len(index["buoy_types"]) == 1

    def test_write_index(self, tmp_path):
        """Test writing index file."""
        generator = LibraryGenerator(str(tmp_path))

        generator.generate_component(
            "TestComponent", {"prop": 1}, "line_types"
        )

        index_path = generator.write_index()

        assert index_path.exists()
        assert index_path.name == "index.yml"

        content = index_path.read_text()
        assert "OrcaFlex Library Index" in content
        assert "line_types" in content


class TestYAMLOutput:
    """Tests for YAML output formatting."""

    def test_none_represented_as_tilde(self, tmp_path):
        """Test that None is represented as ~ in YAML."""
        generator = LibraryGenerator(str(tmp_path))

        props = {
            "EI": [0, None],
            "Cd": [1.0, None, 0.4],
        }

        file_path = generator.generate_component(
            "test_line", props, "line_types"
        )

        content = file_path.read_text()
        assert "~" in content  # None should be ~

    def test_bool_represented_as_yes_no(self, tmp_path):
        """Test that booleans are Yes/No in OrcaFlex style."""
        generator = LibraryGenerator(str(tmp_path))

        props = {
            "CompressionIsLimited": True,
            "SomeOtherFlag": False,
        }

        file_path = generator.generate_component(
            "test_line", props, "line_types"
        )

        content = file_path.read_text()
        assert "Yes" in content
        assert "No" in content


class TestFileNotFound:
    """Tests for error handling."""

    def test_csv_not_found(self, tmp_path):
        """Test error when CSV file doesn't exist."""
        generator = LibraryGenerator(str(tmp_path))

        with pytest.raises(FileNotFoundError):
            generator.generate_from_csv(
                "nonexistent.csv",
                "line_types"
            )

    def test_unknown_category(self, tmp_path):
        """Test error for unknown category."""
        csv_file = tmp_path / "test.csv"
        csv_file.write_text("Name,Value\nTest,1")

        generator = LibraryGenerator(str(tmp_path))

        with pytest.raises(ValueError, match="Unknown category"):
            generator.generate_from_csv(
                str(csv_file),
                "unknown_category"
            )


def _cylinder(mass, diameter, height):
    return csv_row_to_buoy_type(dict(Mass_kg=mass, Diameter_m=diameter, Height_m=height,
                                     Cd_Normal=1, Cd_Axial=1, Ca_Normal=1, Ca_Axial=0.5))


def test_axial_projection():
    import math

    area = _cylinder(5000, 2, 3)["Cylinders"][0]["CylinderAxialDragArea"]
    assert area == pytest.approx(math.pi)  # circular end, radius 1 m


def test_small_solid_cylinder():
    # m(3r²+h²)/12 transversely, mr²/2 axially, m = 0.004 te.
    assert _cylinder(4, 0.2, 0.3)["MomentsOfInertia"] == pytest.approx([4e-5, 4e-5, 2e-5])


def test_catalogue_filename_collision_precedes_writes(tmp_path):
    source = tmp_path / "lines.csv"
    source.write_text("Name,OD,Mass,EA\nChain-84,0.084,140,100000\nChain_84,0.084,155,100000\n")
    with pytest.raises(ValueError, match="chain_84"):
        LibraryGenerator(library_path=tmp_path).generate_from_csv(str(source), "line_types")
    assert not list(tmp_path.rglob("*.yml"))
