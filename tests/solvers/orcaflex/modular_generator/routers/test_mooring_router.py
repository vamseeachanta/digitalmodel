"""Tests for MooringRouter -- TDD unit tests.

All tests are pure dict assertions, no OrcFxAPI or solver required.
"""

from __future__ import annotations

import math
from pathlib import Path

import pytest
import yaml

from digitalmodel.solvers.orcaflex.modular_generator import ModularModelGenerator
from digitalmodel.solvers.orcaflex.modular_generator.schema import ProjectInputSpec
from digitalmodel.solvers.orcaflex.modular_generator.schema.mooring import (
    ChainGrade,
    MooringEndpoint,
    MooringLine,
    MooringSegment,
    MooringSegmentType,
    MooringSystem,
)
from digitalmodel.solvers.orcaflex.modular_generator.routers.mooring_router import (
    CHAIN_DATABASE,
    MooringRouter,
)


# ---------------------------------------------------------------------------
# Fixtures
# ---------------------------------------------------------------------------


def _chain_segment(
    diameter: float = 0.084,
    length: float = 400,
    grade: ChainGrade = ChainGrade.R3,
    segment_length: float = 10.0,
) -> MooringSegment:
    return MooringSegment(
        type=MooringSegmentType.CHAIN,
        diameter=diameter,
        length=length,
        grade=grade,
        segment_length=segment_length,
    )


def _wire_segment(
    diameter: float = 0.089,
    length: float = 300,
    breaking_load: float = 5000,
    segment_length: float = 10.0,
) -> MooringSegment:
    return MooringSegment(
        type=MooringSegmentType.WIRE_ROPE,
        diameter=diameter,
        length=length,
        breaking_load=breaking_load,
        segment_length=segment_length,
    )


def _polyester_segment(
    diameter: float = 0.140,
    length: float = 500,
    breaking_load: float = 7200,
    segment_length: float = 10.0,
) -> MooringSegment:
    return MooringSegment(
        type=MooringSegmentType.POLYESTER,
        diameter=diameter,
        length=length,
        breaking_load=breaking_load,
        segment_length=segment_length,
    )


def _anchor(x: float = -500, y: float = 0, z: float = -100) -> MooringEndpoint:
    return MooringEndpoint(type="anchor", position=[x, y, z])


def _fairlead(vessel: str = "FPSO", x: float = 10, y: float = 0, z: float = -10) -> MooringEndpoint:
    return MooringEndpoint(type="fairlead", position=[x, y, z], vessel=vessel)


def _simple_mooring_line(name: str = "ML1", pretension: float | None = None) -> MooringLine:
    return MooringLine(
        name=name,
        segments=[_chain_segment()],
        anchor=_anchor(),
        fairlead=_fairlead(),
        pretension=pretension,
        line_end_position=[5, 0, -15] if pretension is not None else None,
    )


def _chain_wire_chain_line(name: str = "ML1") -> MooringLine:
    return MooringLine(
        name=name,
        segments=[
            _chain_segment(diameter=0.084, length=200, grade=ChainGrade.R3),
            _wire_segment(diameter=0.089, length=400, breaking_load=5000),
            _chain_segment(diameter=0.084, length=50, grade=ChainGrade.R3),
        ],
        anchor=_anchor(),
        fairlead=_fairlead(),
    )


# ---------------------------------------------------------------------------
# Tests
# ---------------------------------------------------------------------------


class TestMooringRouter:
    @pytest.fixture()
    def router(self) -> MooringRouter:
        return MooringRouter()

    def test_single_chain_segment_produces_one_linetype(self, router):
        """Single chain mooring line -> 1 line type."""
        system = MooringSystem(lines=[_simple_mooring_line()])
        result = router.route(system)

        assert len(result["line_types"]) == 1
        lt = result["line_types"][0]
        assert lt["name"] == "chain_84mm_R3"
        assert lt["properties"]["Category"] == "General"

    def test_chain_wire_chain_produces_three_sections(self, router):
        """Chain-wire-chain line -> 3 sections in line definition."""
        system = MooringSystem(lines=[_chain_wire_chain_line()])
        result = router.route(system)

        line = result["lines"][0]
        sections = line["properties"]["LineType, Length, NumberOfSegments"]
        assert len(sections) == 3
        assert sections[0][0] == "chain_84mm_R3"
        assert sections[1][0] == "wire_89mm"
        assert sections[2][0] == "chain_84mm_R3"

    def test_linetype_deduplication_across_lines(self, router):
        """Same segment spec on two lines -> single shared line type."""
        system = MooringSystem(
            lines=[
                _simple_mooring_line(name="ML1"),
                MooringLine(
                    name="ML2",
                    segments=[_chain_segment()],
                    anchor=MooringEndpoint(type="anchor", position=[-500, 200, -100]),
                    fairlead=_fairlead(x=10, y=200),
                ),
            ]
        )
        result = router.route(system)

        assert len(result["line_types"]) == 1
        assert len(result["lines"]) == 2

    def test_chain_grade_r3_properties_from_database(self, router):
        """R3 chain -> correct MBL and mass from CHAIN_DATABASE.

        Previously this test mirrored the buggy MBL = coeff * d^2 formula
        (no DNV-OS-E302 (44 - 0.08d) factor, coefficients shifted one
        grade); it now pins independently computed values.
        """
        seg = _chain_segment(diameter=0.084, grade=ChainGrade.R3)
        lt = router._segment_to_linetype(seg)

        d_mm = 84
        # DNV-OS-E302: MBL = 0.0223 * d^2 * (44 - 0.08d) = 5866 kN for 84mm R3
        expected_mbl = 0.0223 * d_mm ** 2 * (44 - 0.08 * d_mm)
        expected_mass = CHAIN_DATABASE["R3"]["mass_coeff"] * d_mm ** 2

        assert lt["properties"]["AllowableTension"] == pytest.approx(expected_mbl, rel=1e-6)
        assert lt["properties"]["AllowableTension"] == pytest.approx(5866, rel=1e-3)
        assert lt["properties"]["MassPerUnitLength"] == pytest.approx(expected_mass, rel=1e-6)

    def test_chain_r3_76mm_mbl_matches_dnv_os_e302(self, router):
        """76mm R3 chain MBL must be ~4884 kN per DNV-OS-E302 (not 144 kN).

        Regression for the shifted grade coefficients and missing
        (44 - 0.08d) factor: the buggy formula gave 0.0249 * 76^2 = 144 kN.
        """
        seg = _chain_segment(diameter=0.076, grade=ChainGrade.R3)
        lt = router._segment_to_linetype(seg)

        assert lt["properties"]["AllowableTension"] == pytest.approx(4884, rel=1e-3)

    def test_chain_grade_coefficients_match_dnv_os_e302(self):
        """Grade coefficients must match DNV-OS-E302 (not shifted by one)."""
        expected = {
            "R3": 0.0223,
            "R3S": 0.0249,
            "R4": 0.0274,
            "R4S": 0.0304,
            "R5": 0.0320,
        }
        actual = {g: CHAIN_DATABASE[g]["mbl_coeff"] for g in expected}
        assert actual == expected

    def test_chain_ea_matches_curated_library_component(self, router):
        """Chain EA = 0.854e8 * d^2 kN (d in m), not 10x stiffer.

        Reference: docs/domains/orcaflex/library/line_types/chain_76mm_r4.yml
        has EA = 490000 kN for 76mm chain.  The buggy formula gave 4.93e6 kN.
        """
        seg = _chain_segment(diameter=0.076, grade=ChainGrade.R4)
        lt = router._segment_to_linetype(seg)

        assert lt["properties"]["EA"] == pytest.approx(490000, rel=0.02)

    def test_wire_rope_properties_from_diameter_and_mbl(self, router):
        """Wire rope -> EA derived from diameter, MBL passed through.

        Previously this test pinned the buggy EA = 0.45 * MBL default
        (>200% elongation at break); EA is now diameter-based:
        EA = 0.78e8 * d^2 kN (d in m), calibrated to the curated
        wire_rope_*.yml library components.
        """
        seg = _wire_segment(diameter=0.089, breaking_load=5000)
        lt = router._segment_to_linetype(seg)

        assert lt["name"] == "wire_89mm"
        expected_ea = 0.78 * 89 ** 2 * 100
        assert lt["properties"]["EA"] == pytest.approx(expected_ea, rel=1e-6)
        assert lt["properties"]["AllowableTension"] == 5000

    def test_wire_ea_matches_curated_library_component(self, router):
        """76mm wire EA ~ 450000 kN per curated wire_rope_76mm.yml.

        Regression: the buggy EA = 0.45 * MBL default gave EA of the same
        order as MBL (~2 orders of magnitude too soft).
        """
        seg = _wire_segment(diameter=0.076, breaking_load=4950)
        lt = router._segment_to_linetype(seg)

        assert lt["properties"]["EA"] == pytest.approx(450000, rel=0.02)
        # Sanity: wire EA must be tens of times MBL, not a fraction of it
        assert lt["properties"]["EA"] > 10 * 4950

    def test_polyester_ea_matches_curated_library_component(self, router):
        """140mm polyester EA ~ 140000 kN per curated polyester_rope_140mm.yml.

        Regression: the buggy EA = 0.15 * MBL default gave 1080 kN for a
        7200 kN MBL rope.
        """
        seg = _polyester_segment(diameter=0.140, breaking_load=7200)
        lt = router._segment_to_linetype(seg)

        assert lt["properties"]["EA"] == pytest.approx(140000, rel=0.03)
        assert lt["properties"]["EA"] > 10 * 7200

    def test_axial_stiffness_override_still_wins(self, router):
        """Explicit axial_stiffness overrides the derived EA defaults."""
        seg = MooringSegment(
            type=MooringSegmentType.WIRE_ROPE,
            diameter=0.076,
            length=300,
            breaking_load=4950,
            axial_stiffness=555000,
        )
        lt = router._segment_to_linetype(seg)
        assert lt["properties"]["EA"] == 555000

    def test_anchor_connection_maps_to_end_a_fixed(self, router):
        """Anchor endpoint -> EndAConnection = 'Fixed'."""
        system = MooringSystem(lines=[_simple_mooring_line()])
        result = router.route(system)

        line = result["lines"][0]
        assert line["properties"]["EndAConnection"] == "Fixed"

    def test_anchor_level_is_left_to_the_project_datum(self):
        """The endpoint does not know WaterSurfaceZ; ProjectInputSpec checks z (#3988).

        test_mooring_host_objects covers the surface and seabed checks with
        shifted datums. The endpoint itself still refuses nonfinite values.
        """
        from pydantic import ValidationError

        end = MooringEndpoint(type="anchor", position=[800.0, 0.0, 5.0])
        assert end.position[2] == 5.0
        with pytest.raises(ValidationError, match="finite"):
            MooringEndpoint(type="anchor", position=[800.0, 0.0, float("nan")])

    def test_anchor_exactly_at_surface_is_refused(self):
        """z = 0 is the boundary: the mean water level is not a mooring anchor (#3988)."""
        from pydantic import ValidationError

        with pytest.raises(ValidationError, match="at or above the water surface"):
            MooringEndpoint(type="anchor", position=[800.0, 0.0, 0.0])

    def test_anchor_just_below_surface_is_accepted(self):
        end = MooringEndpoint(type="anchor", position=[800.0, 0.0, -1e-6])
        assert end.position[2] == -1e-6

    def test_generated_line_keeps_the_global_anchor_position(self, router):
        """The anchor is written as Fixed at the same global x, y, z (#3988)."""
        line = MooringLine(
            name="ML1", segments=[_chain_segment()],
            anchor=_anchor(x=-512.5, y=33.0, z=-150.0), fairlead=_fairlead(),
        )
        props = router.route(MooringSystem(lines=[line]))["lines"][0]["properties"]
        assert props["EndAConnection"] == "Fixed"
        assert (props["EndAX"], props["EndAY"], props["EndAZ"]) == (-512.5, 33.0, -150.0)

    def test_fixed_endpoint_may_sit_above_surface(self):
        """A fixed endpoint is any global point, for example on a platform (#3988)."""
        end = MooringEndpoint(type="fixed", position=[0.0, 0.0, 15.0])
        assert end.position[2] == 15.0

    def test_fairlead_connection_maps_to_vessel_reference(self, router):
        """Fairlead with vessel -> EndBConnection = vessel name."""
        system = MooringSystem(lines=[_simple_mooring_line()])
        result = router.route(system)

        line = result["lines"][0]
        assert line["properties"]["EndBConnection"] == "FPSO"

    def test_pretension_creates_winch(self, router):
        """A loaded wire spans the vessel lead and a separate, free line end."""
        system = MooringSystem(lines=[_simple_mooring_line(pretension=1500)])
        result = router.route(system)

        assert "winches" in result
        assert len(result["winches"]) == 1
        winch = result["winches"][0]
        assert winch["name"] == "Winch_ML1"
        line = result["lines"][0]
        assert line["properties"]["EndBConnection"] == "Free"
        assert [line["properties"]["EndB" + axis] for axis in "XYZ"] == [5, 0, -15]
        points = winch["properties"][
            "Connection, ConnectionX, ConnectionY, ConnectionZ, ConnectionzRelativeTo"
        ]
        assert points == [["FPSO", 10, 0, -10], ["ML1", 0, 0, 0, "End B"]]

    def test_winch_generation_requires_initial_free_end_geometry(self, router):
        line = _simple_mooring_line(pretension=1500)
        line = line.model_copy(update={"line_end_position": None})
        with pytest.raises(ValueError, match="ML1.*line_end_position"):
            router.route(MooringSystem(lines=[line]))

    def test_pretension_line_never_references_winch_object(self, router):
        """Regression: no generated line may use a winch name as a connection."""
        system = MooringSystem(
            lines=[
                _simple_mooring_line(name="ML1", pretension=500),
                _simple_mooring_line(name="ML2", pretension=800),
            ]
        )
        result = router.route(system)

        winch_names = {w["name"] for w in result["winches"]}
        for line in result["lines"]:
            props = line["properties"]
            assert props["EndAConnection"] not in winch_names
            assert props["EndBConnection"] not in winch_names

    def test_no_pretension_no_winch(self, router):
        """Line without pretension -> no winches key or empty."""
        system = MooringSystem(lines=[_simple_mooring_line(pretension=None)])
        result = router.route(system)

        assert "winches" not in result or len(result.get("winches", [])) == 0

    def test_output_dict_compatible_with_generic_model_schema(self, router):
        """Router output must have keys that GenericModel accepts."""
        from digitalmodel.solvers.orcaflex.modular_generator.schema.generic import GenericModel

        system = MooringSystem(lines=[_chain_wire_chain_line()])
        result = router.route(system)

        # Convert to GenericModel-compatible format
        gm_input = {}
        if "line_types" in result:
            gm_input["line_types"] = [
                {"name": lt["name"], "properties": lt["properties"]}
                for lt in result["line_types"]
            ]
        if "lines" in result:
            gm_input["lines"] = [
                {"name": ln["name"], "properties": ln["properties"]}
                for ln in result["lines"]
            ]
        if "winches" in result:
            gm_input["winches"] = [
                {"name": w["name"], "properties": w["properties"]}
                for w in result["winches"]
            ]

        # Should not raise validation errors
        gm = GenericModel(**gm_input)
        assert len(gm.line_types) == 2  # chain + wire
        assert len(gm.lines) == 1


# ---------------------------------------------------------------------------
# Rope mass per unit length against the curated library components (#3981)
# ---------------------------------------------------------------------------

_LIBRARY_LINE_TYPES = (
    Path(__file__).resolve().parents[5] / "docs/domains/orcaflex/library/line_types"
)


@pytest.mark.parametrize(
    ("seg_type", "library_file", "diameter", "library_mass", "relative_tolerance"),
    [
        (MooringSegmentType.WIRE_ROPE, "wire_rope_64mm.yml", 0.064, 0.018, 0.01),
        (MooringSegmentType.WIRE_ROPE, "wire_rope_76mm.yml", 0.076, 0.025, 0.01),
        (MooringSegmentType.WIRE_ROPE, "wire_rope_84mm.yml", 0.084, 0.031, 0.01),
        (MooringSegmentType.POLYESTER, "polyester_rope_120mm.yml", 0.120, 0.008, 0.02),
        (MooringSegmentType.POLYESTER, "polyester_rope_140mm.yml", 0.140, 0.011, 0.02),
        (MooringSegmentType.POLYESTER, "polyester_rope_160mm.yml", 0.160, 0.014, 0.02),
    ],
)
def test_rope_mass_matches_curated_library_component(
    seg_type, library_file, diameter, library_mass, relative_tolerance
):
    """Library mass agreement within 1 % for wire rope and 2 % for polyester.

    Regression: the wire and polyester coefficients gave 0.196 te/m for 76 mm
    wire (library 0.025 te/m) and 0.115 te/m for 120 mm polyester (library
    0.008 te/m). The pinned masses in te/m come from the library YAMLs
    cited in the router diff of fa970678f.
    """
    library = yaml.safe_load((_LIBRARY_LINE_TYPES / library_file).read_text(encoding="utf-8"))
    assert library["MassPerUnitLength"] == library_mass
    seg = MooringSegment(type=seg_type, diameter=diameter, length=100)
    lt = MooringRouter()._segment_to_linetype(seg)
    assert lt["properties"]["MassPerUnitLength"] == pytest.approx(
        library_mass, rel=relative_tolerance
    )


@pytest.fixture
def mixed_mooring_spec():
    line = MooringLine(
        name="ML1",
        segments=[_chain_segment(), _wire_segment(diameter=0.076), _polyester_segment()],
        anchor=_anchor(),
        fairlead=_fairlead(),
    )
    return ProjectInputSpec(
        metadata={
            "name": "mixed", "description": "Mixed mooring line",
            "structure": "mooring", "operation": "inplace",
        },
        environment={"water": {"depth": 100}, "seabed": {"stiffness": {"normal": 100}}},
        equipment={"vessel": {
            "name": "FPSO",
            "properties": {
                "loa": 100, "beam": 20, "draft": 6, 
                "cog": [0, 0, 0], "gyration_radii": [8, 25, 25],
            },
        }},
        mooring=MooringSystem(lines=[line]),
    )


def _generate_model(spec, directory):
    ModularModelGenerator.from_spec(spec).generate(directory)
    master = yaml.safe_load((directory / "master.yml").read_text(encoding="utf-8"))
    model = {"master.yml": master}
    for entry in master:
        path = entry["includefile"]
        model[path] = yaml.safe_load((directory / path).read_text(encoding="utf-8"))
    return model


@pytest.mark.parametrize("diameter_mm", [120, 140, 160])
def test_submerged_polyester_weight(mixed_mooring_spec, tmp_path, diameter_mm):
    nominal_od = diameter_mm / 1000
    mixed_mooring_spec.mooring.lines[0].segments[-1] = _polyester_segment(diameter=nominal_od)
    model = _generate_model(mixed_mooring_spec, tmp_path / "submerged")
    types = model["includes/20_generic_objects.yml"]["LineTypes"]
    rope = next(lt for lt in types if lt["Name"] == f"polyester_{diameter_mm}mm")
    seawater_density = model["includes/03_environment.yml"]["Environment"]["Density"]
    dry_mass = rope["MassPerUnitLength"]
    displaced_mass = seawater_density * math.pi * rope["OD"]**2 / 4

    # FAO Fisherman's Workbook, Materials and accessories, polyester (PES).
    # https://www.fao.org/4/ah827e/AH827E03.htm#3.1
    # Sinking weight / dry weight is +0.26 (nearest 0.01) at 1.026 te/m3.
    # Scale the displaced fraction to the seawater density in the model.
    expected_fraction = 1 - (1 - 0.26) * seawater_density / 1.026
    assert (dry_mass - displaced_mass) / dry_mass == pytest.approx(expected_fraction, abs=0.005)
    assert rope["ID"] == 0
    for diameter in (
        "OuterContactDiameter", "NormalDragLiftDiameter", "AxialDragLiftDiameter", "StressOD"
    ):
        assert rope[diameter] == nominal_od


@pytest.fixture
def routed_polyester(mixed_mooring_spec):
    mixed_mooring_spec.mooring.lines[0].segments[-1] = _polyester_segment(diameter=0.100)
    generic = MooringRouter().route(mixed_mooring_spec.mooring)
    spec = ProjectInputSpec(
        metadata=mixed_mooring_spec.metadata,
        environment=mixed_mooring_spec.environment,
        equipment=mixed_mooring_spec.equipment,
        generic=generic,
    )
    rope = next(lt for lt in spec.generic.line_types if lt.name == "polyester_100mm")
    return spec, rope


@pytest.mark.parametrize("typed", [True, False], ids=["typed", "properties"])
def test_polyester_mass_override_requires_displacement_od(routed_polyester, tmp_path, typed):
    spec, rope = routed_polyester
    if typed:
        rope.mass_per_length = 0.007978
    else:
        rope.properties["MassPerUnitLength"] = 0.007978
    with pytest.raises(ValueError, match="polyester_100mm.*displacement OD"):
        _generate_model(spec, tmp_path / "unpaired")


@pytest.mark.parametrize("od", [0.0, -0.086, float("nan"), ""])
def test_unusable_polyester_od_cannot_confirm_a_mass_override(routed_polyester, tmp_path, od):
    spec, rope = routed_polyester
    rope.mass_per_length = 0.007978
    rope.outer_diameter = od
    with pytest.raises(ValueError, match="polyester_100mm.*displacement OD"):
        _generate_model(spec, tmp_path / "invalid_od")


def test_explicit_confirmation_of_routed_diameter(routed_polyester, tmp_path):
    spec, rope = routed_polyester
    rope.mass_per_length = 0.007978
    rope.outer_diameter = rope.properties["OD"]
    model = _generate_model(spec, tmp_path / "confirmed")
    types = model["includes/20_generic_objects.yml"]["LineTypes"]
    emitted = next(lt for lt in types if lt["Name"] == rope.name)
    assert emitted["OD"] == rope.outer_diameter
    assert emitted["MassPerUnitLength"] == 0.007978


@pytest.mark.parametrize("typed", [True, False], ids=["typed", "properties"])
def test_polyester_displacement_for_eight_strand_reference(routed_polyester, tmp_path, typed):
    # At 100 mm, Orcina's eight-strand polyester has a dry mass of 7.978 kg/m
    # and a displacement OD of 86 mm (0.86 times nominal, to two decimals).
    # https://www.orcina.com/webhelp/OrcaFlex/Content/html/Ropewire,Massperunitlength.htm
    # https://www.orcina.com/webhelp/OrcaFlex/Content/html/Ropewire,Outer,innerandcontactdiameters.htm
    spec, rope = routed_polyester
    if typed:
        rope.mass_per_length = 0.007978
        rope.outer_diameter = 0.086
    else:
        rope.properties.update(MassPerUnitLength=0.007978, OD=0.086)
    model = _generate_model(spec, tmp_path / "eight_strand")
    types = model["includes/20_generic_objects.yml"]["LineTypes"]
    emitted = next(lt for lt in types if lt["Name"] == rope.name)
    assert emitted["MassPerUnitLength"] == 0.007978
    assert emitted["OD"] == 0.086
    assert emitted["OuterContactDiameter"] == 0.100
    density = model["includes/03_environment.yml"]["Environment"]["Density"]
    displaced_mass = density * math.pi * emitted["OD"]**2 / 4
    assert 1000 * (emitted["MassPerUnitLength"] - displaced_mass) == pytest.approx(2.1, abs=0.1)


def test_mixed_mooring_mass_coefficient_changes(mixed_mooring_spec, tmp_path):
    # Capture from the merge-base generator, including its 140 mm displacement OD.
    golden = Path(__file__).resolve().parents[1] / "goldens/typed/mixed_mooring_base"
    expected = {
        path.relative_to(golden).as_posix(): yaml.safe_load(path.read_text(encoding="utf-8"))
        for path in sorted(golden.rglob("*.yml"))
    }
    types = expected["includes/20_generic_objects.yml"]["LineTypes"]
    wire = next(lt for lt in types if lt["Name"] == "wire_76mm")
    polyester = next(lt for lt in types if lt["Name"] == "polyester_140mm")
    chain = next(lt for lt in types if lt["Name"] == "chain_84mm_R3")
    # Chain mass is unchanged by the rope fix; pin it independently of the golden capture.
    assert chain["MassPerUnitLength"] == pytest.approx(0.0219e-3 * 84**2)
    wire["MassPerUnitLength"] = pytest.approx(0.025, rel=0.01)
    polyester["MassPerUnitLength"] = pytest.approx(0.011, rel=0.02)
    # 10.878 kg/m divided by 1380 kg/m3 gives 0.007883 m2 of fibre,
    # equivalent to a circular displacement diameter of 100.2 mm.
    polyester["OD"] = pytest.approx(0.1002, abs=0.00005)
    for key in (
        "OuterContactDiameter", "NormalDragLiftDiameter", "AxialDragLiftDiameter", "StressOD"
    ):
        polyester[key] = 0.140

    assert _generate_model(mixed_mooring_spec, tmp_path / "mixed") == expected


def test_explicit_line_type_mass_overrides_computed_mass(mixed_mooring_spec, tmp_path):
    # MooringSegment supplies the computed property. GenericLineType exposes
    # the explicit mass_per_length input when a user customizes a routed model.
    generic = MooringRouter().route(mixed_mooring_spec.mooring)
    wire = next(lt for lt in generic["line_types"] if lt["name"] == "wire_76mm")
    assert wire["properties"]["MassPerUnitLength"] == pytest.approx(0.025, rel=0.01)
    wire["mass_per_length"] = 0.040
    spec = ProjectInputSpec(
        metadata=mixed_mooring_spec.metadata,
        environment=mixed_mooring_spec.environment,
        equipment=mixed_mooring_spec.equipment,
        generic=generic,
    )
    model = _generate_model(spec, tmp_path / "override")
    emitted = model["includes/20_generic_objects.yml"]["LineTypes"]
    assert next(lt for lt in emitted if lt["Name"] == "wire_76mm")["MassPerUnitLength"] == 0.040


# ---------------------------------------------------------------------------
# Line-type overrides are not merged by de-duplication (#4015)
# ---------------------------------------------------------------------------
# The comparators are the authored override values (9000 kN and 800000 kN in
# the issue reproduction) and the unoverridden grade-formula values that
# test_chain_r3_76mm_mbl_matches_dnv_os_e302 already pins for 76 mm R3.


def _leg(name: str, segment: MooringSegment, y: float = 0.0) -> MooringLine:
    return MooringLine(
        name=name,
        segments=[segment],
        anchor=_anchor(y=y),
        fairlead=_fairlead(y=y),
    )


def _row_line_type(result: dict, line_name: str) -> dict:
    """Properties of the line type referenced by a one-section line."""
    by_name = {lt["name"]: lt["properties"] for lt in result["line_types"]}
    (line,) = [ln for ln in result["lines"] if ln["name"] == line_name]
    (row,) = line["properties"]["LineType, Length, NumberOfSegments"]
    return by_name[row[0]]


@pytest.mark.parametrize("order", ["default_first", "override_first"])
def test_chain_override_on_one_leg_is_kept(order):
    """Issue reproduction: two 76 mm R3 legs, one with MBL and EA overrides.

    Before #4015 both legs referenced one ``chain_76mm_R3`` line type and the
    override was lost (later: the route raised). Each leg now references a
    line type carrying its own data, whichever leg is routed first.
    """
    default = _leg("Default", _chain_segment(diameter=0.076, grade=ChainGrade.R3))
    override = _leg(
        "Override",
        MooringSegment(
            type=MooringSegmentType.CHAIN, diameter=0.076, length=400,
            grade=ChainGrade.R3, breaking_load=9000, axial_stiffness=800000,
        ),
        y=200,
    )
    legs = [default, override] if order == "default_first" else [override, default]
    result = MooringRouter().route(MooringSystem(lines=legs))

    assert len(result["line_types"]) == 2
    ov = _row_line_type(result, "Override")
    assert ov["AllowableTension"] == 9000
    assert ov["EA"] == 800000
    df = _row_line_type(result, "Default")
    db = CHAIN_DATABASE["R3"]
    assert df["AllowableTension"] == pytest.approx(db["mbl_coeff"] * 76**2 * (44 - 0.08 * 76))
    assert df["EA"] == pytest.approx(db["ea_coeff"] * 76**2 * 100)
    # Mass, drag and geometry are not overridden and stay identical.
    for key in ("MassPerUnitLength", "OD", "Cd", "Ca"):
        assert ov[key] == df[key]


@pytest.mark.parametrize(
    ("override", "suffix"),
    [
        ({"breaking_load": 9000}, "_mbl9000.0"),
        ({"axial_stiffness": 800000}, "_ea800000.0"),
        ({"breaking_load": 9000, "axial_stiffness": 800000}, "_mbl9000.0_ea800000.0"),
    ],
)
def test_chain_override_name_suffix(override, suffix):
    seg = MooringSegment(type=MooringSegmentType.CHAIN, diameter=0.076, length=400,
                         grade=ChainGrade.R3, **override)
    assert MooringRouter._linetype_name(seg) == "chain_76mm_R3" + suffix


def test_nearby_ea_overrides_keep_distinct_line_types():
    """EA overrides that differ below six significant digits are not merged."""
    legs = [
        _leg(name, _wire_segment(diameter=0.076, breaking_load=4950).model_copy(
            update={"axial_stiffness": ea}), y=100 * i)
        for i, (name, ea) in enumerate([("A", 450000.1), ("B", 450000.2)])
    ]
    result = MooringRouter().route(MooringSystem(lines=legs))
    assert _row_line_type(result, "A")["EA"] == 450000.1
    assert _row_line_type(result, "B")["EA"] == 450000.2


@pytest.mark.parametrize("builder", [_wire_segment, _polyester_segment])
def test_rope_ea_override_on_one_leg_is_kept(builder):
    plain = builder()
    stiff = plain.model_copy(update={"axial_stiffness": 2.0e6})
    result = MooringRouter().route(MooringSystem(lines=[
        _leg("Plain", plain), _leg("Stiff", stiff, y=200),
    ]))
    assert _row_line_type(result, "Stiff")["EA"] == 2.0e6
    assert _row_line_type(result, "Plain")["EA"] != 2.0e6
    # Rope names without an EA override are unchanged by #4015.
    assert MooringRouter._linetype_name(plain) in {"wire_89mm", "polyester_140mm"}


@pytest.mark.parametrize("builder", [_wire_segment, _polyester_segment])
def test_rope_breaking_loads_sharing_a_name_are_rejected(builder):
    """Rope MBL is the primary input and is not in the name; a conflict fails closed."""
    system = MooringSystem(lines=[
        _leg("A", builder(breaking_load=5000)),
        _leg("B", builder(breaking_load=6000), y=200),
    ])
    with pytest.raises(ValueError, match=r"shared by segments.*AllowableTension"):
        MooringRouter().route(system)


def test_unoverridden_chain_names_are_unchanged():
    assert MooringRouter._linetype_name(_chain_segment()) == "chain_84mm_R3"
