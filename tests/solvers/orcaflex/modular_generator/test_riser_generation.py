"""Tests for riser model generation via ModularModelGenerator.

These tests verify that:
1. Riser specs are correctly validated by Pydantic schema
2. ModularModelGenerator produces correct modular output for risers
3. Pipeline-specific builders are skipped for riser models
4. Generated YAML loads in OrcFxAPI (if available)
"""

import numpy as np
import pytest
import yaml
from pydantic import ValidationError
from pathlib import Path

from digitalmodel.solvers.orcaflex.modular_generator.schema import (
    ProjectInputSpec,
    Riser,
    RiserVessel,
    RiserLineType,
    RiserLine,
    RiserLink,
    RiserSection,
    EndConnection,
    ConnectionType,
    RiserConfiguration,
    LinkConnection,
    LinkType,
)
from digitalmodel.solvers.orcaflex.modular_generator import ModularModelGenerator
from digitalmodel.solvers.orcaflex.modular_generator.builders import (
    BuilderContext,
    RiserLineTypeBuilder,
)


# Test data paths
RISER_LIBRARY = Path("docs/domains/orcaflex/library/tier2_fast")
A01_CATENARY_SPEC = RISER_LIBRARY / "a01_catenary_riser" / "spec.yml"
A01_PLIANT_SPEC = RISER_LIBRARY / "a01_pliant_wave_riser" / "spec.yml"


class TestRiserSchemaValidation:
    """Tests for riser Pydantic schema validation."""

    def test_minimal_riser_line_type(self):
        """Test minimal valid RiserLineType."""
        lt = RiserLineType(
            name="test_pipe",
            outer_diameter=0.3,
            inner_diameter=0.2,
            mass_per_length=0.1,
            bending_stiffness=100,
            axial_stiffness=500000,
        )
        assert lt.name == "test_pipe"
        assert lt.outer_diameter == 0.3
        assert lt.torsional_stiffness == 10  # default

    def test_line_type_validates_diameters(self):
        """Test that ID must be less than OD."""
        with pytest.raises(ValueError, match="inner_diameter.*must be less than.*outer_diameter"):
            RiserLineType(
                name="bad_pipe",
                outer_diameter=0.2,
                inner_diameter=0.3,  # ID > OD
                mass_per_length=0.1,
                bending_stiffness=100,
                axial_stiffness=500000,
            )

    def test_end_connection_vessel_requires_name(self):
        """Test that vessel connections require a name."""
        with pytest.raises(ValueError, match="requires 'name' field"):
            EndConnection(
                type=ConnectionType.VESSEL,
                position=[0, 0, 0],
                # Missing name
            )

    def test_end_connection_anchor_no_name(self):
        """Test that anchor connections don't require name."""
        conn = EndConnection(
            type=ConnectionType.ANCHOR,
            position=[10, 0, 0],
        )
        assert conn.type == ConnectionType.ANCHOR
        assert conn.name is None

    def test_end_connection_anchor_below_seabed_refused(self):
        """A riser anchor z is height above the seabed; -100 is a global z (#3988)."""
        with pytest.raises(ValidationError, match="below the seabed"):
            EndConnection(type=ConnectionType.ANCHOR, position=[10, 0, -100])

    @pytest.mark.parametrize("z", [float("nan"), float("inf")])
    def test_end_connection_anchor_requires_finite_height(self, z):
        with pytest.raises(ValidationError, match="finite"):
            EndConnection(type=ConnectionType.ANCHOR, position=[10, 0, z])

    def test_end_connection_anchor_at_seabed_boundary(self):
        """z = 0 (on the seabed) is accepted; just below it is refused (#3988)."""
        assert EndConnection(type=ConnectionType.ANCHOR, position=[10, 0, 0]).position[2] == 0
        with pytest.raises(ValidationError, match="below the seabed"):
            EndConnection(type=ConnectionType.ANCHOR, position=[10, 0, -1e-6])

    def test_end_connection_fixed_keeps_global_z(self):
        """A fixed end takes a global position, so a negative z is accepted (#3988)."""
        conn = EndConnection(type=ConnectionType.FIXED, position=[10, 0, -100])
        assert conn.position[2] == -100

    def test_riser_section(self):
        """Test RiserSection creation."""
        section = RiserSection(
            line_type="test_pipe",
            length=50,
            segment_length=2,
        )
        assert section.length == 50
        assert section.segment_length == 2

    def test_riser_line_total_length(self):
        """Test RiserLine.get_total_length()."""
        line = RiserLine(
            name="Test Riser",
            end_a=EndConnection(
                type=ConnectionType.VESSEL,
                name="FPSO",
                position=[0, 0, -10],
            ),
            end_b=EndConnection(
                type=ConnectionType.ANCHOR,
                position=[100, 0, 0],
            ),
            sections=[
                RiserSection(line_type="pipe", length=100, segment_length=5),
                RiserSection(line_type="pipe", length=50, segment_length=2),
            ],
        )
        assert line.get_total_length() == 150

    def test_riser_validates_line_type_references(self):
        """Test that Riser validates line type references."""
        with pytest.raises(ValueError, match="references unknown line_type"):
            Riser(
                vessel=RiserVessel(name="FPSO"),
                line_types=[
                    RiserLineType(
                        name="pipe_a",
                        outer_diameter=0.3,
                        inner_diameter=0.2,
                        mass_per_length=0.1,
                        bending_stiffness=100,
                        axial_stiffness=500000,
                    )
                ],
                lines=[
                    RiserLine(
                        name="Test",
                        end_a=EndConnection(
                            type=ConnectionType.VESSEL,
                            name="FPSO",
                            position=[0, 0, 0],
                        ),
                        end_b=EndConnection(
                            type=ConnectionType.ANCHOR,
                            position=[0, 0, 0],
                        ),
                        sections=[
                            RiserSection(
                                line_type="pipe_b",  # Unknown
                                length=100,
                                segment_length=5,
                            )
                        ],
                    )
                ],
            )


class TestRiserSpecLoading:
    """Tests for loading riser spec files."""

    @pytest.mark.skipif(
        not A01_CATENARY_SPEC.exists(),
        reason="A01 catenary riser spec not found",
    )
    def test_load_a01_catenary_spec(self):
        """Test loading A01 catenary riser spec."""
        with open(A01_CATENARY_SPEC) as f:
            data = yaml.safe_load(f)

        spec = ProjectInputSpec(**data)

        assert spec.is_riser()
        assert not spec.is_pipeline()
        assert spec.riser is not None
        assert spec.riser.vessel.name == "FPSO"
        assert len(spec.riser.line_types) >= 1
        assert len(spec.riser.lines) >= 1

    @pytest.mark.skipif(
        not A01_CATENARY_SPEC.exists(),
        reason="A01 catenary riser spec not found",
    )
    def test_spec_model_type_methods(self):
        """Test model type detection methods."""
        with open(A01_CATENARY_SPEC) as f:
            data = yaml.safe_load(f)

        spec = ProjectInputSpec(**data)

        assert spec.is_riser() is True
        assert spec.is_pipeline() is False
        assert spec.get_riser_line_names() == ["Catenary Hose"]


class TestRiserModularGeneration:
    """Tests for riser modular model generation."""

    @pytest.fixture
    def catenary_spec(self):
        """Load and validate A01 catenary riser spec."""
        if not A01_CATENARY_SPEC.exists():
            pytest.skip("A01 catenary riser spec not found")

        with open(A01_CATENARY_SPEC) as f:
            data = yaml.safe_load(f)
        return ProjectInputSpec(**data)

    @pytest.mark.parametrize("method", ["generate", "generate_with_overrides"])
    @pytest.mark.parametrize("field, value", [
        ("drag_diameter", float("nan")),
        ("drag_diameter", float("inf")),
        ("drag_diameter", 0.0),
        ("axial_added_mass_coefficient", float("nan")),
        ("axial_added_mass_coefficient", float("inf")),
        ("axial_added_mass_coefficient", -0.1),
    ])
    def test_recheck_typed_line_before_publication(
        self, catenary_spec, tmp_path, method, field, value
    ):
        assert catenary_spec.generic is None
        generator = ModularModelGenerator.from_spec(catenary_spec)
        generate = getattr(generator, method)
        line = catenary_spec.riser.line_types[0]
        setattr(line, field, value)
        output = tmp_path / "model"
        with pytest.raises(ValueError, match=field):
            generate(output)
        assert not output.exists()

        # Retry the same generator with valid edits, including the axial Ca limit.
        line.drag_diameter = np.int32(1)
        line.axial_added_mass_coefficient = np.int32(0)
        generate(output)
        include = output / "includes" / "05_riser_line_types.yml"
        row, = yaml.safe_load(include.read_text())["LineTypes"]
        assert row["NormalDragLiftDiameter"] == row["AxialDragLiftDiameter"] == 1
        assert row["Ca"] == [line.added_mass_coefficient, None, 0]
        assert isinstance(line.drag_diameter, np.int32)

    @pytest.mark.parametrize("field", ["drag_diameter", "axial_added_mass_coefficient"])
    @pytest.mark.parametrize("value", [
        True, np.bool_(False), np.ma.masked, np.timedelta64(1, "s"),
        np.datetime64("2020-01-01"), 1 + 0j, "bad", "inf",
    ])
    def test_reject_invalid_typed_scalar_edits(self, catenary_spec, field, value):
        setattr(catenary_spec.riser.line_types[0], field, value)
        with pytest.raises(ValueError, match=field):
            RiserLineTypeBuilder(catenary_spec, BuilderContext()).build()

    @pytest.mark.parametrize("index", [0, 1, 2])
    def test_revalidate_each_typed_line(self, catenary_spec, index):
        lines = catenary_spec.riser.line_types
        lines.extend(lines[0].model_copy(update={"name": name}) for name in ("a", "b"))
        lines[index].inner_diameter = lines[index].outer_diameter
        with pytest.raises(ValidationError, match="inner_diameter"):
            RiserLineTypeBuilder(catenary_spec, BuilderContext()).build()

    def test_missing_axial_coefficient_is_not_zero(self, catenary_spec):
        catenary_spec.riser.line_types[0].axial_added_mass_coefficient = None
        with pytest.raises(ValueError, match="axial_added_mass_coefficient"):
            RiserLineTypeBuilder(catenary_spec, BuilderContext()).build()

    def test_generate_riser_modular_output(self, catenary_spec, tmp_path):
        """Test that ModularModelGenerator produces correct riser output."""
        generator = ModularModelGenerator.from_spec(catenary_spec)
        generator.generate(tmp_path)

        # Verify expected files exist
        master = tmp_path / "master.yml"
        assert master.exists()

        includes = tmp_path / "includes"
        assert includes.exists()

        # Riser-specific files
        assert (includes / "05_riser_line_types.yml").exists()
        assert (includes / "06_riser_vessels.yml").exists()
        assert (includes / "07_riser_lines.yml").exists()

        # Pipeline-specific files should NOT exist
        assert not (includes / "02_var_data.yml").exists()
        assert not (includes / "05_line_types.yml").exists()
        assert not (includes / "06_vessels.yml").exists()
        assert not (includes / "07_lines.yml").exists()
        assert not (includes / "08_buoys.yml").exists()

    def test_generated_line_types_content(self, catenary_spec, tmp_path):
        """Test that generated line types have correct content."""
        generator = ModularModelGenerator.from_spec(catenary_spec)
        generator.generate(tmp_path)

        lt_file = tmp_path / "includes" / "05_riser_line_types.yml"
        with open(lt_file) as f:
            data = yaml.safe_load(f)

        assert "LineTypes" in data
        line_types = data["LineTypes"]
        assert len(line_types) == 1

        lt = line_types[0]
        assert lt["Name"] == "10in_flexible"
        assert lt["Category"] == "General"
        assert lt["OD"] == pytest.approx(0.3556)
        assert lt["EA"] == pytest.approx(711200)

    def test_generated_vessel_content(self, catenary_spec, tmp_path):
        """Test that generated vessel has correct content."""
        generator = ModularModelGenerator.from_spec(catenary_spec)
        generator.generate(tmp_path)

        v_file = tmp_path / "includes" / "06_riser_vessels.yml"
        with open(v_file) as f:
            data = yaml.safe_load(f)

        assert "Vessels" in data
        vessels = data["Vessels"]
        assert len(vessels) == 1

        v = vessels[0]
        assert v["Name"] == "FPSO"
        assert v["VesselType"] == "Vessel Type1"
        assert v["Length"] == 103

    def test_generated_lines_content(self, catenary_spec, tmp_path):
        """Test that generated lines have correct content."""
        generator = ModularModelGenerator.from_spec(catenary_spec)
        generator.generate(tmp_path)

        l_file = tmp_path / "includes" / "07_riser_lines.yml"
        with open(l_file) as f:
            data = yaml.safe_load(f)

        assert "Lines" in data
        lines = data["Lines"]
        assert len(lines) == 1

        line = lines[0]
        assert line["Name"] == "Catenary Hose"
        assert line["StaticsStep1"] == "Catenary"
        assert line["LayAzimuth"] == 180


class TestRiserLinkSchema:
    """Tests for RiserLink Pydantic schema validation."""

    def test_minimal_riser_link(self):
        """Test minimal valid RiserLink creation."""
        link = RiserLink(
            name="Test Tether",
            link_type=LinkType.TETHER,
            connections=[
                LinkConnection(object_name="Anchored", x=0, y=0, z=1),
                LinkConnection(object_name="TestLine", x=0, y=0, z=100, z_relative_to="End A"),
            ],
            unstretched_length=10.0,
            stiffness=100000,
        )
        assert link.name == "Test Tether"
        assert link.link_type == LinkType.TETHER
        assert len(link.connections) == 2
        assert link.connections[1].z_relative_to == "End A"

    def test_link_requires_two_connections(self):
        """Test that exactly 2 connections are required."""
        with pytest.raises(ValueError):
            RiserLink(
                name="Bad Link",
                connections=[
                    LinkConnection(object_name="Anchored", x=0, y=0, z=0),
                ],
                unstretched_length=10.0,
                stiffness=100000,
            )

    def test_link_stiffness_must_be_positive(self):
        """Test that stiffness must be > 0."""
        with pytest.raises(ValueError):
            RiserLink(
                name="Bad Link",
                connections=[
                    LinkConnection(object_name="Anchored", x=0, y=0, z=0),
                    LinkConnection(object_name="Line1", x=0, y=0, z=50),
                ],
                unstretched_length=10.0,
                stiffness=-1,
            )

    def test_link_spring_damper_type(self):
        """Test spring/damper link type."""
        link = RiserLink(
            name="Spring Link",
            link_type=LinkType.SPRING_DAMPER,
            connections=[
                LinkConnection(object_name="Anchored", x=0, y=0, z=0),
                LinkConnection(object_name="Line1", x=0, y=0, z=50),
            ],
            unstretched_length=5.0,
            stiffness=50000,
        )
        assert link.link_type == LinkType.SPRING_DAMPER


class TestRiserLinkBuilderGeneration:
    """Tests for riser link builder YAML generation."""

    @pytest.fixture
    def pliant_spec(self):
        """Load and validate A01 pliant wave riser spec."""
        if not A01_PLIANT_SPEC.exists():
            pytest.skip("A01 pliant wave riser spec not found")

        with open(A01_PLIANT_SPEC) as f:
            data = yaml.safe_load(f)
        return ProjectInputSpec(**data)

    def test_pliant_spec_has_links(self, pliant_spec):
        """Test that pliant wave spec has link definitions."""
        assert pliant_spec.riser is not None
        assert len(pliant_spec.riser.links) == 1
        assert pliant_spec.riser.links[0].name == "Tether Pliant Simple"
        assert pliant_spec.riser.links[0].stiffness == 367000

    def test_pliant_generates_link_file(self, pliant_spec, tmp_path):
        """Test that pliant wave model generates 08_riser_links.yml."""
        generator = ModularModelGenerator.from_spec(pliant_spec)
        generator.generate(tmp_path)

        link_file = tmp_path / "includes" / "08_riser_links.yml"
        assert link_file.exists()

        with open(link_file) as f:
            data = yaml.safe_load(f)

        assert "Links" in data
        links = data["Links"]
        assert len(links) == 1
        assert links[0]["Name"] == "Tether Pliant Simple"
        assert links[0]["LinkType"] == "Tether"
        assert links[0]["UnstretchedLength"] == 9.9
        assert links[0]["Stiffness"] == 367000

    def test_pliant_link_connections_format(self, pliant_spec, tmp_path):
        """Test that link connections match OrcaFlex multi-column format."""
        generator = ModularModelGenerator.from_spec(pliant_spec)
        generator.generate(tmp_path)

        link_file = tmp_path / "includes" / "08_riser_links.yml"
        with open(link_file) as f:
            data = yaml.safe_load(f)

        link = data["Links"][0]
        conn_key = "Connection, ConnectionX, ConnectionY, ConnectionZ, ConnectionzRelativeTo"
        assert conn_key in link

        connections = link[conn_key]
        assert len(connections) == 2
        # First connection: Anchored at seabed
        assert connections[0][0] == "Anchored"
        assert connections[0][1] == -116
        # Second connection: on the riser line
        assert connections[1][0] == "10in Pliant Simple"
        assert connections[1][4] == "End A"

    def test_catenary_has_no_link_file(self, tmp_path):
        """Test that catenary (no links) does not generate link file."""
        if not A01_CATENARY_SPEC.exists():
            pytest.skip("A01 catenary riser spec not found")

        with open(A01_CATENARY_SPEC) as f:
            data = yaml.safe_load(f)
        spec = ProjectInputSpec(**data)

        generator = ModularModelGenerator.from_spec(spec)
        generator.generate(tmp_path)

        link_file = tmp_path / "includes" / "08_riser_links.yml"
        assert not link_file.exists()


# OrcFxAPI integration test (skipped if not available)
try:
    import OrcFxAPI
    ORCAFLEX_AVAILABLE = True
except ImportError:
    ORCAFLEX_AVAILABLE = False


@pytest.mark.solver
@pytest.mark.skipif(not ORCAFLEX_AVAILABLE, reason="OrcFxAPI not available")
class TestRiserOrcaFlexLoad:
    """Tests for loading generated riser models in OrcFxAPI."""

    @pytest.fixture
    def catenary_spec(self):
        """Load and validate A01 catenary riser spec."""
        if not A01_CATENARY_SPEC.exists():
            pytest.skip("A01 catenary riser spec not found")

        with open(A01_CATENARY_SPEC) as f:
            data = yaml.safe_load(f)
        return ProjectInputSpec(**data)

    def test_generated_riser_loads_in_orcaflex(self, catenary_spec, tmp_path):
        """Test that generated riser YAML loads in OrcFxAPI."""
        generator = ModularModelGenerator.from_spec(catenary_spec)
        generator.generate(tmp_path)

        master = tmp_path / "master.yml"

        model = OrcFxAPI.Model()
        model.LoadData(str(master))

        # Verify key objects exist by accessing them directly
        vessel = model["FPSO"]
        assert vessel.Name == "FPSO"
        assert vessel.typeName == "Vessel"

        line = model["Catenary Hose"]
        assert line.Name == "Catenary Hose"
        assert line.typeName == "Line"


@pytest.mark.solver
@pytest.mark.skipif(not ORCAFLEX_AVAILABLE, reason="OrcFxAPI not available")
class TestPliantWaveOrcaFlexConvergence:
    """Tests for pliant wave riser with tether link in OrcFxAPI."""

    @pytest.fixture
    def pliant_spec(self):
        """Load and validate A01 pliant wave riser spec."""
        if not A01_PLIANT_SPEC.exists():
            pytest.skip("A01 pliant wave riser spec not found")

        with open(A01_PLIANT_SPEC) as f:
            data = yaml.safe_load(f)
        return ProjectInputSpec(**data)

    def test_pliant_with_tether_loads_in_orcaflex(self, pliant_spec, tmp_path):
        """Test that pliant wave riser with tether loads in OrcFxAPI."""
        generator = ModularModelGenerator.from_spec(pliant_spec)
        generator.generate(tmp_path)

        master = tmp_path / "master.yml"
        model = OrcFxAPI.Model()
        model.LoadData(str(master))

        # Verify tether link exists
        tether = model["Tether Pliant Simple"]
        assert tether.Name == "Tether Pliant Simple"
        assert tether.typeName == "Link"

    def test_pliant_with_tether_statics_converge(self, pliant_spec, tmp_path):
        """Test that pliant wave riser statics converge with tether."""
        generator = ModularModelGenerator.from_spec(pliant_spec)
        generator.generate(tmp_path)

        master = tmp_path / "master.yml"
        model = OrcFxAPI.Model()
        model.LoadData(str(master))

        model.CalculateStatics()

        line = model["10in Pliant Simple"]
        end_a_tension = line.StaticResult("Effective Tension", OrcFxAPI.oeEndA)
        assert end_a_tension > 0, "End A tension should be positive after statics"
