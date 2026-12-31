"""
Tests for Pipeline Schematic Visualization Module.

Tests the PipelineSchematicGenerator class for creating plan and elevation
view schematics with boundary condition markups.
"""

import pytest
import numpy as np
from pathlib import Path
import tempfile
import shutil

from digitalmodel.solvers.orcaflex.pipeline_schematic import (
    PipelineSchematicGenerator,
    BoundaryConditionType,
    BoundaryCondition,
    PipelineData,
    BC_COLORS,
)


# Test fixtures
@pytest.fixture
def sample_yaml_path():
    """Path to the sample pipeline installation model."""
    return Path(
        "docs/domains/orcaflex/pipeline/installation/floating/"
        "24in_pipeline/monolithic/basefile/vessel_end_winch.yml"
    )


@pytest.fixture
def temp_output_dir():
    """Create a temporary output directory for tests."""
    temp_dir = tempfile.mkdtemp()
    yield Path(temp_dir)
    shutil.rmtree(temp_dir, ignore_errors=True)


class TestBoundaryConditionType:
    """Tests for BoundaryConditionType enum."""

    def test_all_types_defined(self):
        """Verify all expected BC types are defined."""
        expected_types = [
            "FIXED_SEABED",
            "FREE_6DOF",
            "WINCH_TENSION",
            "FIXED_SUPPORT",
            "VERTICAL_RESTRAINT",
            "DISTRIBUTED_BUOYANCY",
        ]
        actual_types = [t.name for t in BoundaryConditionType]
        assert set(expected_types) == set(actual_types)

    def test_bc_type_values(self):
        """Verify BC type values are lowercase with underscores."""
        for bc_type in BoundaryConditionType:
            assert bc_type.value == bc_type.name.lower()


class TestBoundaryCondition:
    """Tests for BoundaryCondition dataclass."""

    def test_create_boundary_condition(self):
        """Test creating a boundary condition."""
        bc = BoundaryCondition(
            name="End A",
            bc_type=BoundaryConditionType.FIXED_SEABED,
            position=(-101, 0, 4.505),
            properties={"constraint": "All 6 DOF fixed"},
        )

        assert bc.name == "End A"
        assert bc.bc_type == BoundaryConditionType.FIXED_SEABED
        assert bc.position == (-101, 0, 4.505)
        assert bc.x == -101
        assert bc.y == 0
        assert bc.z == 4.505
        assert bc.properties["constraint"] == "All 6 DOF fixed"

    def test_position_properties(self):
        """Test position x, y, z properties."""
        bc = BoundaryCondition(
            name="Test",
            bc_type=BoundaryConditionType.FREE_6DOF,
            position=(100.5, -20.3, -5.7),
        )

        assert bc.x == pytest.approx(100.5)
        assert bc.y == pytest.approx(-20.3)
        assert bc.z == pytest.approx(-5.7)

    def test_default_properties(self):
        """Test default empty properties dict."""
        bc = BoundaryCondition(
            name="Test",
            bc_type=BoundaryConditionType.FIXED_SUPPORT,
            position=(0, 0, 0),
        )

        assert bc.properties == {}


class TestBCColors:
    """Tests for boundary condition color scheme."""

    def test_all_types_have_colors(self):
        """Verify all BC types have assigned colors."""
        for bc_type in BoundaryConditionType:
            assert bc_type in BC_COLORS
            assert BC_COLORS[bc_type].startswith("#")

    def test_color_format(self):
        """Verify colors are valid hex format."""
        import re

        hex_pattern = r"^#[0-9A-Fa-f]{6}$"
        for color in BC_COLORS.values():
            assert re.match(hex_pattern, color), f"Invalid color format: {color}"


class TestPipelineData:
    """Tests for PipelineData dataclass."""

    def test_create_pipeline_data(self):
        """Test creating pipeline data."""
        path_x = np.array([0, 100, 200])
        path_y = np.array([0, 0, 0])
        path_z = np.array([0, -5, -8])
        bcs = [
            BoundaryCondition(
                name="End A",
                bc_type=BoundaryConditionType.FIXED_SEABED,
                position=(0, 0, 0),
            )
        ]

        data = PipelineData(
            path_x=path_x,
            path_y=path_y,
            path_z=path_z,
            boundary_conditions=bcs,
            model_name="test_model",
            water_depth=8.0,
            pipeline_length=200.0,
        )

        assert len(data.path_x) == 3
        assert len(data.boundary_conditions) == 1
        assert data.model_name == "test_model"
        assert data.water_depth == 8.0


class TestPipelineSchematicGenerator:
    """Tests for PipelineSchematicGenerator class."""

    def test_init_with_valid_path(self, sample_yaml_path):
        """Test initialization with valid YAML path."""
        if not sample_yaml_path.exists():
            pytest.skip("Sample YAML file not found")

        generator = PipelineSchematicGenerator(str(sample_yaml_path))

        assert generator.yaml_file == sample_yaml_path
        assert generator.output_dir == sample_yaml_path.parent

    def test_init_with_custom_output_dir(self, sample_yaml_path, temp_output_dir):
        """Test initialization with custom output directory."""
        if not sample_yaml_path.exists():
            pytest.skip("Sample YAML file not found")

        generator = PipelineSchematicGenerator(
            str(sample_yaml_path), str(temp_output_dir)
        )

        assert generator.output_dir == temp_output_dir

    @pytest.mark.skipif(
        not Path(
            "docs/domains/orcaflex/pipeline/installation/floating/"
            "24in_pipeline/monolithic/basefile/vessel_end_winch.yml"
        ).exists(),
        reason="Sample YAML not available",
    )
    def test_parse_model(self, sample_yaml_path):
        """Test parsing the model file."""
        generator = PipelineSchematicGenerator(str(sample_yaml_path))
        data = generator.parse_model()

        assert isinstance(data, PipelineData)
        assert len(data.path_x) > 0
        assert len(data.path_y) == len(data.path_x)
        assert len(data.path_z) == len(data.path_x)
        assert len(data.boundary_conditions) > 0
        assert data.model_name == "vessel_end_winch"

    @pytest.mark.skipif(
        not Path(
            "docs/domains/orcaflex/pipeline/installation/floating/"
            "24in_pipeline/monolithic/basefile/vessel_end_winch.yml"
        ).exists(),
        reason="Sample YAML not available",
    )
    def test_parse_model_extracts_end_a(self, sample_yaml_path):
        """Test that End A boundary condition is extracted."""
        generator = PipelineSchematicGenerator(str(sample_yaml_path))
        data = generator.parse_model()

        end_a_bcs = [
            bc
            for bc in data.boundary_conditions
            if bc.bc_type == BoundaryConditionType.FIXED_SEABED
        ]
        assert len(end_a_bcs) >= 1

        # End A should be at approximately X=-101
        end_a = end_a_bcs[0]
        assert end_a.x == pytest.approx(-101, abs=1)

    @pytest.mark.skipif(
        not Path(
            "docs/domains/orcaflex/pipeline/installation/floating/"
            "24in_pipeline/monolithic/basefile/vessel_end_winch.yml"
        ).exists(),
        reason="Sample YAML not available",
    )
    def test_create_plan_view(self, sample_yaml_path):
        """Test creating plan view figure."""
        generator = PipelineSchematicGenerator(str(sample_yaml_path))
        fig = generator.create_plan_view()

        assert fig is not None
        assert len(fig.data) > 0  # Should have traces

        # Check layout
        assert "Plan View" in fig.layout.title.text
        assert fig.layout.xaxis.title.text == "Global X (m)"
        assert fig.layout.yaxis.title.text == "Global Y (m)"

    @pytest.mark.skipif(
        not Path(
            "docs/domains/orcaflex/pipeline/installation/floating/"
            "24in_pipeline/monolithic/basefile/vessel_end_winch.yml"
        ).exists(),
        reason="Sample YAML not available",
    )
    def test_create_elevation_view(self, sample_yaml_path):
        """Test creating elevation view figure."""
        generator = PipelineSchematicGenerator(str(sample_yaml_path))
        fig = generator.create_elevation_view()

        assert fig is not None
        assert len(fig.data) > 0

        # Check layout
        assert "Elevation View" in fig.layout.title.text
        assert fig.layout.xaxis.title.text == "Global X (m)"
        assert fig.layout.yaxis.title.text == "Global Z (m)"

    @pytest.mark.skipif(
        not Path(
            "docs/domains/orcaflex/pipeline/installation/floating/"
            "24in_pipeline/monolithic/basefile/vessel_end_winch.yml"
        ).exists(),
        reason="Sample YAML not available",
    )
    def test_generate_html_report(self, sample_yaml_path, temp_output_dir):
        """Test generating HTML report."""
        generator = PipelineSchematicGenerator(
            str(sample_yaml_path), str(temp_output_dir)
        )
        report_path = generator.generate_html_report()

        assert report_path.exists()
        assert report_path.suffix == ".html"

        # Verify content
        content = report_path.read_text(encoding="utf-8")
        assert "Pipeline Installation Schematic" in content
        assert "Plan View" in content
        assert "Elevation View" in content
        assert "plotly" in content.lower()

    @pytest.mark.skipif(
        not Path(
            "docs/domains/orcaflex/pipeline/installation/floating/"
            "24in_pipeline/monolithic/basefile/vessel_end_winch.yml"
        ).exists(),
        reason="Sample YAML not available",
    )
    def test_save_individual_views(self, sample_yaml_path, temp_output_dir):
        """Test saving individual view files."""
        generator = PipelineSchematicGenerator(
            str(sample_yaml_path), str(temp_output_dir)
        )
        plan_path, elevation_path = generator.save_individual_views()

        assert plan_path.exists()
        assert elevation_path.exists()
        assert "plan_view" in plan_path.name
        assert "elevation_view" in elevation_path.name

    def test_get_marker_symbol(self, sample_yaml_path):
        """Test marker symbol mapping."""
        if not sample_yaml_path.exists():
            pytest.skip("Sample YAML file not found")

        generator = PipelineSchematicGenerator(str(sample_yaml_path))

        assert generator._get_marker_symbol(BoundaryConditionType.FIXED_SEABED) == "triangle-up"
        assert generator._get_marker_symbol(BoundaryConditionType.FREE_6DOF) == "circle"
        assert generator._get_marker_symbol(BoundaryConditionType.WINCH_TENSION) == "diamond"
        assert generator._get_marker_symbol(BoundaryConditionType.FIXED_SUPPORT) == "square"

    def test_get_marker_size(self, sample_yaml_path):
        """Test marker size mapping."""
        if not sample_yaml_path.exists():
            pytest.skip("Sample YAML file not found")

        generator = PipelineSchematicGenerator(str(sample_yaml_path))

        assert generator._get_marker_size(BoundaryConditionType.FIXED_SEABED) == 20
        assert generator._get_marker_size(BoundaryConditionType.FREE_6DOF) == 18
        assert generator._get_marker_size(BoundaryConditionType.FIXED_SUPPORT) == 14

    def test_create_boundary_condition_legend(self, sample_yaml_path):
        """Test creating the BC legend figure."""
        if not sample_yaml_path.exists():
            pytest.skip("Sample YAML file not found")

        generator = PipelineSchematicGenerator(str(sample_yaml_path))
        legend_fig = generator.create_boundary_condition_legend()

        assert legend_fig is not None
        assert legend_fig.layout.title.text == "Boundary Condition Legend"


class TestPipelineLengthCalculation:
    """Tests for pipeline length calculation."""

    def test_simple_straight_line(self, sample_yaml_path):
        """Test length calculation for straight line."""
        if not sample_yaml_path.exists():
            pytest.skip("Sample YAML file not found")

        generator = PipelineSchematicGenerator(str(sample_yaml_path))

        x = np.array([0, 100, 200])
        y = np.array([0, 0, 0])
        z = np.array([0, 0, 0])

        length = generator._calculate_pipeline_length(x, y, z)
        assert length == pytest.approx(200.0)

    def test_diagonal_line(self, sample_yaml_path):
        """Test length calculation for diagonal line."""
        if not sample_yaml_path.exists():
            pytest.skip("Sample YAML file not found")

        generator = PipelineSchematicGenerator(str(sample_yaml_path))

        x = np.array([0, 3])
        y = np.array([0, 4])
        z = np.array([0, 0])

        length = generator._calculate_pipeline_length(x, y, z)
        assert length == pytest.approx(5.0)  # 3-4-5 triangle


class TestIntegration:
    """Integration tests with actual model file."""

    @pytest.mark.skipif(
        not Path(
            "docs/domains/orcaflex/pipeline/installation/floating/"
            "24in_pipeline/monolithic/basefile/vessel_end_winch.yml"
        ).exists(),
        reason="Sample YAML not available",
    )
    def test_full_workflow(self, sample_yaml_path, temp_output_dir):
        """Test complete workflow from parsing to report generation."""
        generator = PipelineSchematicGenerator(
            str(sample_yaml_path), str(temp_output_dir)
        )

        # Parse model
        data = generator.parse_model()
        assert data is not None

        # Verify boundary conditions
        bc_types = [bc.bc_type for bc in data.boundary_conditions]
        assert BoundaryConditionType.FIXED_SEABED in bc_types

        # Generate report
        report_path = generator.generate_html_report()
        assert report_path.exists()

        # Verify report content
        content = report_path.read_text(encoding="utf-8")
        assert "vessel_end_winch" in content
        assert "Pipeline Length" in content

    @pytest.mark.skipif(
        not Path(
            "docs/domains/orcaflex/pipeline/installation/floating/"
            "24in_pipeline/monolithic/basefile/vessel_end_winch.yml"
        ).exists(),
        reason="Sample YAML not available",
    )
    def test_model_coordinates_accuracy(self, sample_yaml_path):
        """Verify extracted coordinates match expected values."""
        generator = PipelineSchematicGenerator(str(sample_yaml_path))
        data = generator.parse_model()

        # End A should be at X=-101 (from plan)
        assert data.path_x[0] == pytest.approx(-101, abs=1)

        # End B should be at X~4795 (from plan)
        assert data.path_x[-1] > 4700

        # Pipeline should be roughly 4900m long
        assert data.pipeline_length > 4800
        assert data.pipeline_length < 5100


@pytest.fixture
def straight_pipe(tmp_path):
    # Orcina line attachments and object connections. Arc equals X on this straight path.
    path = tmp_path / "pipe.yml"
    path.write_text("""General: {UnitsSystem: SI}
Environment: {WaterSurfaceZ: 5, SeabedOriginDepth: 20}
Lines:
  pipeline:
    Connection, ConnectionX, ConnectionY, ConnectionZ:
      - [Free, 0, 0, -20]
      - [Fixed, 100, 0, -20]
    LineType, Length, NumberOfSegments:
      - [pipe, 100, 4]
    StartingShapeX, StartingShapeY, StartingShapeZ, StartingShapeAzm, StartingShapeDec, StartingShapeGamma:
      - [0, 0, -20, 0, 90, 0]
      - [25, 0, -20, 0, 90, 0]
      - [50, 0, -20, 0, 90, 0]
      - [75, 0, -20, 0, 90, 0]
      - [100, 0, -20, 0, 90, 0]
    Attachments:
      - AttachmentType: BM
        AttachmentPosition: [0, 0, 25, End B]
6DBuoys:
  float:
    Connection: pipeline
    InitialPosition: [0, 0, 25]
    ConnectionzRelativeTo: End A
    Volume: 1
Winches:
  pull:
    Connection, ConnectionX, ConnectionY, ConnectionZ:
      - [Fixed, 150, 10, 5]
      - [pipeline, 0, 0, 100]
""")
    return PipelineSchematicGenerator(str(path))


def test_refuse_us_schematic(straight_pipe):
    path = straight_pipe.yaml_file
    path.write_text(path.read_text().replace("UnitsSystem: SI", "UnitsSystem: US"))
    with pytest.raises(ValueError, match="UnitsSystem"):
        straight_pipe.parse_model()


def test_free_end_has_no_restraint(straight_pipe):
    end = straight_pipe.parse_model().boundary_conditions[0]
    assert end.name == "End A - Free" and end.bc_type == BoundaryConditionType.FREE_6DOF


@pytest.mark.parametrize("name, expected", [
    ("Buoyancy - float", (25, 0, -20)),
    ("Buoyancy Zone Start", (75, 0, -20)),  # 100 - 25 from End B
    ("Winch - pull", (150, 10, 5)),
])
def test_marker_in_global_coordinates(straight_pipe, name, expected):
    marker = next(b for b in straight_pipe.parse_model().boundary_conditions if b.name == name)
    assert marker.position == pytest.approx(expected)


def test_elevation_datum(straight_pipe):
    surface, bed = straight_pipe.create_elevation_view().data[:2]
    assert tuple(surface.y) == (5, 5)
    assert tuple(bed.y) == (-15, -15)  # surface - depth


def test_buoy_offsets_use_node_axes(straight_pipe):
    # For azimuth 0, declination 90 and gamma 0 the local x axis points down, y along global Y.
    path = straight_pipe.yaml_file
    path.write_text(path.read_text().replace("InitialPosition: [0, 0, 25]", "InitialPosition: [2, 3, 25]"))
    marker = next(b for b in straight_pipe.parse_model().boundary_conditions if b.name == "Buoyancy - float")
    assert marker.position == pytest.approx((25, 3, -22))


def test_fixed_position_retains_declared_rotational_stiffness(straight_pipe):
    path = straight_pipe.yaml_file
    path.write_text(path.read_text().replace("[Free,", "[Fixed,").replace(
        "    Attachments:", "    ConnectionxBendingStiffness, ConnectionyBendingStiffness: [[0, 0], [0, 0]]\n"
        "    Attachments:"))
    end = straight_pipe.parse_model().boundary_conditions[0]
    assert end.properties["ConnectionxBendingStiffness"] == 0


def _rewrite(generator, old, new):
    path = generator.yaml_file
    text = path.read_text()
    assert old in text
    path.write_text(text.replace(old, new))


def _marker(generator, name):
    return next(b for b in generator.parse_model().boundary_conditions if b.name == name)


def test_attachment_snaps_to_nearest_reference_node(straight_pipe):
    """Review round 2, point 4: 35 m from End B is reference arc 65 m; nodes at 50 and 75 m."""
    _rewrite(straight_pipe, "AttachmentPosition: [0, 0, 25, End B]", "AttachmentPosition: [0, 0, 35, End B]")
    assert _marker(straight_pipe, "Buoyancy Zone Start").position == pytest.approx((75, 0, -20))


@pytest.mark.parametrize("sections", ["[pipe, 100, 4]", "[pipe, 100, ~, 25]"])
def test_stretched_line_uses_reference_arc(straight_pipe, sections):
    """100 m reference line stretched to 102 m: reference arc 38 m is nearest node 3 (50 m), at X = 51 m."""
    text = straight_pipe.yaml_file.read_text()
    for k in range(5):
        text = text.replace(f"[{25 * k}, 0, -20, 0, 90, 0]", f"[{25.5 * k}, 0, -20, 0, 90, 0]")
    text = text.replace("Fixed, 100, 0, -20", "Fixed, 102, 0, -20").replace(
        "InitialPosition: [0, 0, 25]", "InitialPosition: [0, 0, 38]")
    text = text.replace("LineType, Length, NumberOfSegments:\n      - [pipe, 100, 4]",
                        "LineType, Length, NumberOfSegments, TargetSegmentLength:\n      - " + sections)
    straight_pipe.yaml_file.write_text(text)
    assert _marker(straight_pipe, "Buoyancy - float").position == pytest.approx((51, 0, -20))
    # End B distance 25 m is reference arc 75 m, node 4 at X = 76.5 m.
    assert _marker(straight_pipe, "Buoyancy Zone Start").position == pytest.approx((76.5, 0, -20))


@pytest.mark.parametrize("row", ["[pipe, 100, 5]", "[pipe, .nan, 4]", "[pipe, 100, true]",
                                 "[pipe, 100, 2.5]", "[pipe, ~, 4]", "[pipe, -100, 4]", "[pipe, 100, 0]"])
def test_invalid_segmentation_is_refused(straight_pipe, row):
    _rewrite(straight_pipe, "[pipe, 100, 4]", row)
    with pytest.raises((ValueError, TypeError)):
        straight_pipe.parse_model()


def test_missing_sections_are_refused(straight_pipe):
    _rewrite(straight_pipe, "    LineType, Length, NumberOfSegments:\n      - [pipe, 100, 4]\n", "")
    with pytest.raises(ValueError, match="section"):
        straight_pipe.parse_model()


@pytest.mark.parametrize("value", [np.int32(4), np.int64(4), 4.0])
def test_numpy_segment_count_is_accepted(value):
    pipeline = {"LineType, Length, NumberOfSegments": [["pipe", 100, value]]}
    arcs = PipelineSchematicGenerator._node_reference_arcs(pipeline, 5)
    assert arcs.tolist() == [0, 25, 50, 75, 100]


@pytest.mark.parametrize("value", [np.timedelta64(4, "s"), np.bool_(True), 4 + 0j, "4", None])
def test_odd_segment_count_is_refused(value):
    pipeline = {"LineType, Length, NumberOfSegments": [["pipe", 100, value]]}
    with pytest.raises((ValueError, TypeError)):
        PipelineSchematicGenerator._node_reference_arcs(pipeline, 5)


@pytest.mark.parametrize("value", [".nan", "-1", "true", "101", "~", "'25'"])
def test_invalid_attachment_distance_is_refused(straight_pipe, value):
    _rewrite(straight_pipe, "AttachmentPosition: [0, 0, 25, End B]", f"AttachmentPosition: [0, 0, {value}, End B]")
    with pytest.raises((ValueError, TypeError)):
        straight_pipe.parse_model()


SLOPED = "Environment: {WaterSurfaceZ: 5, WaterDepth: 100, SeabedOrigin: [0, 0], SeabedType: Flat, " \
         "SeabedSlope: 5, SeabedSlopeDirection: %s}"


def test_sloping_seabed_is_drawn_sloping(straight_pipe):
    """Review round 3, point 4: at X = 100 m the bed is -95 + 100 tan(5 deg) = -86.2511 m."""
    _rewrite(straight_pipe, "Environment: {WaterSurfaceZ: 5, SeabedOriginDepth: 20}", SLOPED % 0)
    view = straight_pipe.create_elevation_view()
    bed = view.data[1]
    x_range = list(bed.x)
    assert x_range == [-100, 300]  # min X - 100, max X + 200
    assert straight_pipe._seabed_elevation(100, 0) == pytest.approx(-86.2511, abs=1e-4)
    assert list(bed.y) == pytest.approx([-95 - 100 * np.tan(np.radians(5)), -95 + 300 * np.tan(np.radians(5))])
    assert bed.y[0] == pytest.approx(-103.7489, abs=1e-4)


def test_seabed_slope_direction_and_origin(straight_pipe):
    # At X = 100 m the bed is (100 - 50) tan(5°) = 4.3744 m below the shifted origin.
    _rewrite(straight_pipe, "Environment: {WaterSurfaceZ: 5, SeabedOriginDepth: 20}",
             (SLOPED % 180).replace("SeabedOrigin: [0, 0]", "SeabedOrigin: [50, 0]"))
    straight_pipe.parse_model()
    assert straight_pipe._seabed_elevation(100, 0) == pytest.approx(-95 - 50 * np.tan(np.radians(5)))
    assert straight_pipe._seabed_elevation(50, 0) == pytest.approx(-95)


def test_cross_slope_is_drawn_at_the_pipeline_y(straight_pipe):
    # Direction 90 with every node at Y = 0: the section through Y = 0 is level at -95 m.
    _rewrite(straight_pipe, "Environment: {WaterSurfaceZ: 5, SeabedOriginDepth: 20}", SLOPED % 90)
    assert list(straight_pipe.create_elevation_view().data[1].y) == pytest.approx([-95, -95])


def test_cross_slope_over_varying_y_is_refused(straight_pipe):
    _rewrite(straight_pipe, "Environment: {WaterSurfaceZ: 5, SeabedOriginDepth: 20}", SLOPED % 90)
    _rewrite(straight_pipe, "[50, 0, -20, 0, 90, 0]", "[50, 3, -20, 0, 90, 0]")
    with pytest.raises(ValueError, match="slopes across"):
        straight_pipe.create_elevation_view()


@pytest.mark.parametrize("old, new", [
    ("SeabedType: Flat", "SeabedType: Profile"),
    ("SeabedType: Flat", "SeabedType: 3D"),
    ("SeabedSlope: 5,", "SeabedSlope: 46,"),
    ("SeabedSlope: 5,", "SeabedSlope: -1,"),
    ("SeabedSlope: 5,", "SeabedSlope: .nan,"),
    ("SeabedSlope: 5,", "SeabedSlope: true,"),
    ("SeabedSlope: 5,", "SeabedSlope: ~,"),
    ("SeabedSlope: 5,", "SeabedSlope: '5',"),
    ("WaterDepth: 100", "WaterDepth: .nan"),
    ("WaterDepth: 100", "WaterDepth: 0"),
    ("WaterDepth: 100,", ""),
    ("SeabedOrigin: [0, 0]", "SeabedOrigin: [0, .nan]"),
    ("SeabedOrigin: [0, 0]", "SeabedOrigin: [0, 0, 0]"),
    ("SeabedOrigin: [0, 0]", "SeabedOrigin: [true, 0]"),
    ("SeabedSlopeDirection: 0", "SeabedSlopeDirection: .inf"),
    ("WaterSurfaceZ: 5", "WaterSurfaceZ: false"),
])
def test_unsupported_bathymetry_is_refused(straight_pipe, old, new):
    _rewrite(straight_pipe, "Environment: {WaterSurfaceZ: 5, SeabedOriginDepth: 20}", SLOPED % 0)
    _rewrite(straight_pipe, old, new)
    with pytest.raises((ValueError, TypeError)):
        straight_pipe.create_elevation_view()


@pytest.mark.parametrize("value", [np.int32(5), np.float64(5.0)])
def test_numpy_seabed_slope_is_accepted(straight_pipe, value):
    straight_pipe.parse_model()
    straight_pipe._raw_yaml["Environment"].update(SeabedSlope=value, SeabedSlopeDirection=np.int32(0))
    assert straight_pipe._seabed_elevation(100, 0) == pytest.approx(-15 + 100 * np.tan(np.radians(5)))


@pytest.mark.parametrize("value", [np.timedelta64(5, "s"), np.bool_(True), 5 + 0j, None])
def test_odd_seabed_slope_is_refused(straight_pipe, value):
    straight_pipe.parse_model()
    straight_pipe._raw_yaml["Environment"]["SeabedSlope"] = value
    with pytest.raises((ValueError, TypeError)):
        straight_pipe._seabed_elevation(100, 0)


def _bm_with_offset(generator):
    """Review round 3, point 3: BM parent at x = -1.25 m (buoyancy_builder.py, lines_builder.py)."""
    _rewrite(generator, "InitialPosition: [0, 0, 25]", "InitialPosition: [-1.25, 0, 25]")
    _rewrite(generator, "AttachmentPosition: [0, 0, 25, End B]", "AttachmentPosition: [-1.25, 0, 75, End A]")
    _rewrite(generator, "  pipeline:\n", "  pipeline:\n    IncludeTorsion: Yes\n")


def test_cloned_buoyancy_module_keeps_transverse_offset(straight_pipe):
    # Local x points down at azimuth 0, declination 90, gamma 0: -20 - (-1.25) = -18.75 m.
    _bm_with_offset(straight_pipe)
    assert _marker(straight_pipe, "Buoyancy - float").position == pytest.approx((25, 0, -18.75))
    for zone in ("Start", "Middle", "End"):
        assert _marker(straight_pipe, f"Buoyancy Zone {zone}").position == pytest.approx((75, 0, -18.75))


def test_attachment_offset_rotates_with_gamma(straight_pipe):
    # Gamma 90: x = -1.25 cos 90 = 0 along node x, y = -1.25 sin 90 = -1.25 along node y (global Y).
    _bm_with_offset(straight_pipe)
    _rewrite(straight_pipe, "[75, 0, -20, 0, 90, 0]", "[75, 0, -20, 0, 90, 90]")
    assert _marker(straight_pipe, "Buoyancy Zone Start").position == pytest.approx((75, -1.25, -20))


def test_mixed_attachment_offsets_put_middle_on_centreline(straight_pipe):
    _rewrite(straight_pipe, "        AttachmentPosition: [0, 0, 25, End B]\n",
             "        AttachmentPosition: [-1.25, 0, 25, End A]\n"
             "      - AttachmentType: BM\n        AttachmentPosition: [0, 2, 75, End A]\n")
    assert _marker(straight_pipe, "Buoyancy Zone Start").position == pytest.approx((25, 0, -18.75))
    assert _marker(straight_pipe, "Buoyancy Zone Middle").position == pytest.approx((50, 0, -20))
    assert _marker(straight_pipe, "Buoyancy Zone End").position == pytest.approx((75, 2, -20))


@pytest.mark.parametrize("value", [".nan", "true", "~", "'1'", ".inf"])
def test_invalid_attachment_offset_is_refused(straight_pipe, value):
    _rewrite(straight_pipe, "AttachmentPosition: [0, 0, 25, End B]", f"AttachmentPosition: [{value}, 0, 25, End B]")
    with pytest.raises((ValueError, TypeError)):
        straight_pipe.parse_model()


@pytest.mark.parametrize("value", [".nan", "true", "~"])
def test_invalid_buoy_offset_is_refused(straight_pipe, value):
    _rewrite(straight_pipe, "InitialPosition: [0, 0, 25]", f"InitialPosition: [0, {value}, 25]")
    with pytest.raises((ValueError, TypeError)):
        straight_pipe.parse_model()


@pytest.mark.parametrize("variation", [False, True], ids=["inline", "base-file"])
def test_indexed_length_places_all_zone_markers(straight_pipe, variation):
    # Orcina text data examples use one-based indices. Node 4 is at 3 * (120 / 4) m.
    path = straight_pipe.yaml_file
    for k in range(1, 5):
        _rewrite(straight_pipe, f"[{25 * k}, 0, -20, 0, 90, 0]", f"[{30 * k}, 0, -20, 0, 90, 0]")
    _rewrite(straight_pipe, "Fixed, 100,", "Fixed, 120,")
    _rewrite(straight_pipe, "25, End B", "90, End A")
    if variation:
        edit = path.with_name("edit.yml")
        edit.write_text("BaseFile: pipe.yml\nLines:\n  pipeline:\n    Length[1]: 120\n")
        straight_pipe = PipelineSchematicGenerator(str(edit))
    else:
        _rewrite(straight_pipe, "[pipe, 100, 4]", "[pipe, 100, 4]\n    Length[1]: 120")
    for zone in ("Start", "Middle", "End"):
        assert _marker(straight_pipe, f"Buoyancy Zone {zone}").position == pytest.approx((90, 0, -20))


@pytest.mark.parametrize("table", [
    "Length, TargetSegmentLength: [[100, 25]]",
    "Length, NumberOfSegments: [[100, 4]]",
    "Length: [100]\n    NumberOfSegments: [4]",
])
def test_sections_without_line_type(straight_pipe, table):
    _rewrite(straight_pipe, "LineType, Length, NumberOfSegments:\n      - [pipe, 100, 4]", table)
    assert _marker(straight_pipe, "Buoyancy Zone Start").x == 75  # 100 - 25 from End B


@pytest.mark.parametrize("column,value", [("NumberOfSegments", 2), ("TargetSegmentLength", 30)])
def test_second_section_edits_use_one_based_rows(column, value):
    pipeline = {
        f"LineType, Length, {column}": [["pipe", 40, 2 if column == "NumberOfSegments" else 20],
                                       ["pipe", 40, 1 if column == "NumberOfSegments" else 40]],
        "Length[2]": np.int32(60),
        f"{column}[2]": np.int32(value),
    }
    arcs = PipelineSchematicGenerator._node_reference_arcs(pipeline, np.int32(5))
    assert arcs.tolist() == [0, 20, 40, 70, 100]


@pytest.mark.parametrize("key", ["Length[0]", "Length[2]", "Length[x]", "Length[1:2]", "NumberOfSegments[-1]"])
def test_unresolved_section_edit_is_refused(key):
    pipeline = {"LineType, Length, NumberOfSegments": [["pipe", 100, 4]], key: 120}
    with pytest.raises(ValueError, match="section"):
        PipelineSchematicGenerator._node_reference_arcs(pipeline, 5)


@pytest.mark.parametrize("value", [
    True, np.bool_(True), np.ma.masked, np.nan, None, np.timedelta64(5, "s"),
    np.datetime64("2026-01-01"), 5 + 0j, "bad", -1, 0,
])
@pytest.mark.parametrize("key", ["Length[1]", "NumberOfSegments[1]", "TargetSegmentLength[1]"])
def test_invalid_indexed_section_value_is_refused(key, value):
    pipeline = {"LineType, Length, NumberOfSegments": [["pipe", 100, 4]], key: value}
    with pytest.raises((ValueError, TypeError)):
        PipelineSchematicGenerator._node_reference_arcs(pipeline, 5)


@pytest.mark.parametrize("value", [np.timedelta64(5, "s"), 5 + 0j, np.ma.masked, np.array([5])])
def test_node_count_must_be_a_real_scalar(value):
    with pytest.raises((ValueError, TypeError)):
        PipelineSchematicGenerator._node_reference_arcs({"LineType, Length, NumberOfSegments": [["pipe", 100, 4]]}, value)


@pytest.mark.parametrize("origin", ["[50, 10]", "[50]"])
def test_seabed_origin_replaces_base_pair(straight_pipe, origin):
    _rewrite(straight_pipe, "WaterSurfaceZ: 5, SeabedOriginDepth: 20",
             "WaterSurfaceZ: 0, SeabedOriginDepth: 100, SeabedOrigin: [0, 0], SeabedSlope: 0")
    edit = straight_pipe.yaml_file.with_name("edit.yml")
    edit.write_text(f"BaseFile: pipe.yml\nEnvironment:\n  SeabedOrigin: {origin}\n")
    variation = PipelineSchematicGenerator(str(edit))
    if origin == "[50]":
        with pytest.raises(ValueError, match="SeabedOrigin"):
            variation.create_elevation_view()
    else:
        assert list(variation.create_elevation_view().data[1].y) == [-100, -100]
        assert variation._seabed_origin() == (50, 10)


def test_variation_keeps_base_objects_when_replacing_coordinates(straight_pipe):
    base = {"Winches": [{"Name": "pull"}], "Environment": {"SeabedOrigin": [0, 0]}}
    edit = {"Winches": [{"Name": "lower"}], "Environment": {"SeabedOrigin": [50, 10]}}
    straight_pipe._merge_yaml(base, edit)
    assert edit["Winches"] == [{"Name": "lower"}, {"Name": "pull"}]
    assert edit["Environment"]["SeabedOrigin"] == [50, 10]


def test_missing_segmentation_and_conflicting_count_are_refused():
    for table in ({"Length, LineType": [[100, "pipe"]]},
                  {"Length, TargetSegmentLength": [[100, 25]], "NumberOfSegments[1]": 2}):
        with pytest.raises((ValueError, TypeError)):
            PipelineSchematicGenerator._node_reference_arcs(table, 5)


@pytest.mark.parametrize("edits", [
    "pipeline:\n  Length[1]: 120",
    "Lines:\n  pipeline:\n    Length[1]: 120\n  pipeline: {EndBX: 120}",
    "Lines:\n  pipeline:\n    Length[1]: 100\npipeline:\n  Length[1]: 120",
    "Lines:\n  pipeline:\n    LineType, Length, NumberOfSegments: [[pipe, 120, 4]]",
    "Lines:\n  pipeline:\n    Length[1]: 100\n    Length, NumberOfSegments: [[120, 4]]",
], ids=["named", "repeated", "mixed", "replace-base-edit", "replace-inline-edit"])
def test_pipeline_edits_follow_file_order(straight_pipe, edits):
    # Orcina Text data files, Ordering issues. Four 30 m intervals put node 4 at 90 m.
    for k in range(1, 5):
        _rewrite(straight_pipe, f"[{25 * k}, 0, -20, 0, 90, 0]", f"[{30 * k}, 0, -20, 0, 90, 0]")
    _rewrite(straight_pipe, "Fixed, 100,", "Fixed, 120,")
    _rewrite(straight_pipe, "25, End B", "90, End A")
    if "LineType, Length, NumberOfSegments" in edits:
        _rewrite(straight_pipe, "[pipe, 100, 4]", "[pipe, 90, 4]\n    Length[1]: 100")
    path = straight_pipe.yaml_file.with_name("variation.yml")
    path.write_text(f"BaseFile: pipe.yml\n{edits}\n")
    variation = PipelineSchematicGenerator(str(path))
    for zone in ("Start", "Middle", "End"):
        assert _marker(variation, f"Buoyancy Zone {zone}").position == (90, 0, -20)


@pytest.mark.parametrize("edit", [
    "Length, TargetSegmentLength, LineType: [[100, 25, pipe]]",
    "TargetSegmentLength[1]: ~\n    NumberOfSegments[1]: 4",
    "TargetSegmentLength[1]: '~'\n    NumberOfSegments[1]: 4",
], ids=["reordered", "plain-default", "quoted-default"])
def test_replacement_and_explicit_segmentation(straight_pipe, edit):
    # Orcina Line data, Structure. 100 / 25 = 4 segments, node 4 at 3 * 25 = 75 m.
    _rewrite(straight_pipe, "LineType, Length, NumberOfSegments:\n      - [pipe, 100, 4]",
             "LineType, Length, TargetSegmentLength: [[pipe, 100, 25]]")
    _rewrite(straight_pipe, "25, End B", "75, End A")
    path = straight_pipe.yaml_file.with_name("variation.yml")
    path.write_text(f"BaseFile: pipe.yml\nLines:\n  pipeline:\n    {edit}\n")
    variation = PipelineSchematicGenerator(str(path))
    for zone in ("Start", "Middle", "End"):
        assert _marker(variation, f"Buoyancy Zone {zone}").position == (75, 0, -20)


def test_explicit_segmentation_requires_a_valid_count():
    pipeline = {"Length, TargetSegmentLength": [[100, 25]], "TargetSegmentLength[1]": "~"}
    arcs = PipelineSchematicGenerator._node_reference_arcs(
        {**pipeline, "NumberOfSegments[1]": np.int32(4)}, np.int32(5)
    )
    assert arcs.tolist() == [0, 25, 50, 75, 100]
    with pytest.raises((TypeError, ValueError), match="NumberOfSegments"):
        PipelineSchematicGenerator._node_reference_arcs(pipeline, 5)
    for count in (np.nan, None, True, np.bool_(True), np.ma.masked, np.timedelta64(4, "s"),
                  np.datetime64("2026-01-01"), 4 + 0j, "4", 4.5, 0, -1):
        with pytest.raises((TypeError, ValueError), match="NumberOfSegments"):
            PipelineSchematicGenerator._node_reference_arcs({**pipeline, "NumberOfSegments[1]": count}, 5)


def _variation(generator, edits):
    path = generator.yaml_file.with_name("variation.yml")
    path.write_text(f"BaseFile: pipe.yml\n{edits}\n")
    return PipelineSchematicGenerator(str(path))


@pytest.mark.parametrize("name", ["Lines:\n  Pipeline:", "Lines:\n  PIPELINE:", "Pipeline:", "Lines:\n  - Name: PiPeLiNe"])
def test_case_insensitive_pipeline_variation(straight_pipe, name):
    # Orcina, The model. Node 4 is three intervals of 120 / 4 = 30 m from End A.
    for k in range(1, 5):
        _rewrite(straight_pipe, f"[{25*k}, 0, -20, 0, 90, 0]", f"[{30*k}, 0, -20, 0, 90, 0]")
    _rewrite(straight_pipe, "Fixed, 100,", "Fixed, 120,")
    _rewrite(straight_pipe, "25, End B", "90, End A")
    variation = _variation(straight_pipe, name + "\n    Length[1]: 120")
    for zone in ("Start", "Middle", "End"):
        assert _marker(variation, f"Buoyancy Zone {zone}").position == (90, 0, -20)


@pytest.mark.parametrize("base_edits, edits", [
    ("", "NumberOfSections: 2\n    Length[1]: 50\n    LineType[2]: pipe\n"
         "    Length[2]: 50\n    TargetSegmentLength[2]: 25"),
    ("\n    TargetSegmentLength[1]: ~\n    NumberOfSegments[1]: 4", "TargetSegmentLength[1]: 25"),
    ("", "TargetSegmentLength[1]: '~'\n    NumberOfSegments[1]: 2\n    TargetSegmentLength[1]: 25"),
], ids=["grow", "restore-in-child", "restore-inline"])
def test_sequential_section_setters(straight_pipe, base_edits, edits):
    # Orcina, Line structure and text data examples. 2 * (50 / 25) = 100 / 25 = 4.
    _rewrite(straight_pipe, "LineType, Length, NumberOfSegments:\n      - [pipe, 100, 4]",
             "LineType, Length, TargetSegmentLength: [[pipe, 100, 25]]" + base_edits)
    _rewrite(straight_pipe, "25, End B", "75, End A")
    variation = _variation(straight_pipe, "Lines:\n  pipeline:\n    " + edits)
    for zone in ("Start", "Middle", "End"):
        assert _marker(variation, f"Buoyancy Zone {zone}").position == (75, 0, -20)


def test_shrinking_sections_discards_the_tail():
    pipeline = {"Length, NumberOfSegments": [[100, 4], [50, 2]], "NumberOfSections": np.int32(1)}
    arcs = PipelineSchematicGenerator._node_reference_arcs(pipeline, np.int32(5))
    assert arcs.tolist() == [0, 25, 50, 75, 100]
    with pytest.raises(ValueError, match="section"):
        PipelineSchematicGenerator._node_reference_arcs({**pipeline, "Length[2]": 25}, 5)


@pytest.mark.parametrize("value", [
    True, np.bool_(True), np.ma.masked, np.nan, None, np.timedelta64(1, "s"),
    np.datetime64("2026-01-01"), 1 + 0j, "1", -1, 0, 1.5, 2,
])
def test_invalid_or_incomplete_resize(value):
    pipeline = {"Length, NumberOfSegments": [[100, 4]], "NumberOfSections": value}
    with pytest.raises((TypeError, ValueError)):
        PipelineSchematicGenerator._node_reference_arcs(pipeline, 5)


def test_indexed_end_connection(straight_pipe):
    variation = _variation(straight_pipe, "Lines:\n  pipeline:\n    Connection[1]: Fixed")
    end = variation.parse_model().boundary_conditions[0]
    assert end.name == "End A - Fixed"
    assert end.bc_type == BoundaryConditionType.FIXED_SEABED
    assert end.properties["constraint"] == "Position restrained"


def test_indexed_starting_shape_rotates_module(straight_pipe):
    # Orcina, Line end orientation. The local x offset rotates onto global Y.
    _bm_with_offset(straight_pipe)
    variation = _variation(straight_pipe, "Lines:\n  pipeline:\n    StartingShapeGamma[4]: 90")
    for zone in ("Start", "Middle", "End"):
        assert _marker(variation, f"Buoyancy Zone {zone}").position == pytest.approx((75, -1.25, -20))


@pytest.mark.parametrize("edit", [
    "Connection[0]: Fixed", "Connection[3]: Free", "Connection[1]: null", "Connection[1]: true",
    "StartingShapeGamma[6]: 90", "StartingShapeGamma[4]: .nan", "StartingShapeX[1]: true",
    "StartingShapeZ[1]: '0'", "StartingShapeY[bad]: 1", "StartingShapeDec[4]: null",
])
def test_invalid_marker_setters_fail_closed(straight_pipe, edit):
    with pytest.raises((TypeError, ValueError)):
        _variation(straight_pipe, "pipeline:\n  " + edit).parse_model()


def test_missing_starting_shape_column_is_refused(straight_pipe):
    _rewrite(straight_pipe, "StartingShapeY, ", "")
    with pytest.raises(ValueError, match="StartingShape"):
        straight_pipe.parse_model()


@pytest.mark.parametrize("setting", ["UnitsSystem: US", "LengthUnits: ft"])
def test_later_general_settings_keep_units(straight_pipe, setting):
    _rewrite(straight_pipe, "General: {UnitsSystem: SI}",
             "General: {" + setting + "}\nGeneral: {StageDuration: [10, 100]}")
    with pytest.raises(ValueError, match="UnitsSystem"):
        straight_pipe.parse_model()
    with pytest.raises(ValueError, match="UnitsSystem"):
        _variation(straight_pipe, "General: {StageDuration: [20]}").parse_model()


@pytest.mark.parametrize("edit", [
    "StartingShapeY, StartingShapeZ: [[0, -20]]",
    "TargetSegmentLength, LineType: [[25, pipe]]",
    "ConnectionxBendingStiffness[1]: 1",
    "StartingShapePosition[1]: [0, 0, 1]",
    "LineType[1]: false",
    "TargetSegmentLength[1]: .nan\n  TargetSegmentLength[1]: 25",
    "NumberOfSegments[1]: true\n  TargetSegmentLength[1]: 25",
])
def test_unresolved_pipeline_edit_cannot_fall_back_to_base(straight_pipe, edit):
    with pytest.raises((TypeError, ValueError)):
        _variation(straight_pipe, "Pipeline:\n  " + edit).parse_model()


@pytest.mark.parametrize("bad", [
    True, np.bool_(True), np.ma.masked, np.nan, None, np.timedelta64(5, "s"),
    np.datetime64("2026-01-01"), 5 + 0j, "5",
])
def test_marker_shape_needs_finite_coordinates(straight_pipe, bad):
    straight_pipe.parse_model()
    rows = np.array([[x, 0, -20] for x in range(0, 101, 25)], dtype=object)
    rows[1, 0] = bad
    with pytest.raises((TypeError, ValueError), match="StartingShape"):
        straight_pipe._parse_boundary_conditions(rows)
