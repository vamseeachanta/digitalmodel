"""Tests for the parametric spec bridge (hull_library -> DiffractionSpec).

ABOUTME: Validates the bridge module that converts HullProfile objects to
DiffractionSpec spec.yml files, including explicit inertia and
the labelled estimate opt-in (#4645), mesh generation + GDF export, and batch parametric generation.
"""

from __future__ import annotations

from pathlib import Path

import numpy as np
import pytest

from digitalmodel.hydrodynamics.diffraction.input_schemas import (
    DiffractionSpec,
)
from digitalmodel.hydrodynamics.diffraction.parametric_spec_generator import (
    SpecGeneratorConfig,
    estimate_cog,
    estimate_mass,
    estimate_radii_of_gyration,
    generate_batch_diffraction_specs,
    generate_batch_specs,
    generate_diffraction_spec,
    generate_spec_yaml,
)
from digitalmodel.hydrodynamics.hull_library.profile_schema import (
    HullProfile,
    HullStation,
    HullType,
)


# ---------------------------------------------------------------------------
# Helpers
# ---------------------------------------------------------------------------


def _estimating_config(**kwargs) -> SpecGeneratorConfig:
    """Config that opts in to the uncited inertia estimates (#4645)."""
    return SpecGeneratorConfig(estimate_inertia=True, **kwargs)


def _make_barge_profile(
    name: str = "test_barge",
    length: float = 100.0,
    beam: float = 20.0,
    draft: float = 5.0,
    depth: float = 8.0,
    cb: float = 0.85,
    displacement: float | None = None,
) -> HullProfile:
    """Create a simple rectangular barge HullProfile for testing."""
    half_beam = beam / 2.0
    stations = []
    n_stations = 5
    for i in range(n_stations):
        x = i * length / (n_stations - 1)
        stations.append(
            HullStation(
                x_position=x,
                waterline_offsets=[
                    (0.0, half_beam),
                    (draft, half_beam),
                    (depth, half_beam),
                ],
            )
        )
    return HullProfile(
        name=name,
        hull_type=HullType.BARGE,
        stations=stations,
        length_bp=length,
        beam=beam,
        draft=draft,
        depth=depth,
        source="test_fixture",
        block_coefficient=cb,
        displacement=displacement,
    )


# ---------------------------------------------------------------------------
# Mass / inertia estimation tests
# ---------------------------------------------------------------------------


class TestMassEstimation:
    """Tests for estimate_mass function."""

    def test_mass_from_displacement(self):
        """When displacement is given, mass = displacement * 1000."""
        profile = _make_barge_profile(displacement=10000.0)
        mass = estimate_mass(profile)
        assert mass == pytest.approx(10_000_000.0)

    def test_mass_from_cb(self):
        """When no displacement, mass = Cb * L * B * T * rho."""
        profile = _make_barge_profile(
            length=100.0, beam=20.0, draft=5.0, cb=0.85
        )
        expected = 0.85 * 100.0 * 20.0 * 5.0 * 1025.0
        mass = estimate_mass(profile)
        assert mass == pytest.approx(expected)

    def test_mass_fallback_cb(self):
        """When neither displacement nor Cb is given, default Cb=0.65."""
        profile = _make_barge_profile(
            length=100.0, beam=20.0, draft=5.0, cb=0.85
        )
        # Remove block_coefficient by constructing without it
        profile_no_cb = profile.model_copy(
            update={"block_coefficient": None, "displacement": None}
        )
        expected = 0.65 * 100.0 * 20.0 * 5.0 * 1025.0
        mass = estimate_mass(profile_no_cb)
        assert mass == pytest.approx(expected)

    def test_mass_custom_density(self):
        """Custom water density is respected."""
        profile = _make_barge_profile(cb=0.85)
        mass = estimate_mass(profile, rho=1000.0)
        expected = 0.85 * 100.0 * 20.0 * 5.0 * 1000.0
        assert mass == pytest.approx(expected)

    def test_mass_non_positive_displacement_falls_through_to_cb(self):
        """Back-compat: displacement<=0 means 'unknown' -> use the Cb formula.

        HullProfile refuses such a value (#4979 HL-12), so it can only come from
        an object that was changed after validation.
        """
        with pytest.raises(ValueError, match="displacement"):
            _make_barge_profile(
                length=100.0, beam=20.0, draft=5.0, cb=0.85, displacement=0.0
            )
        profile = _make_barge_profile(
            length=100.0, beam=20.0, draft=5.0, cb=0.85
        ).model_copy(update={"displacement": 0.0})
        expected = 0.85 * 100.0 * 20.0 * 5.0 * 1025.0
        mass = estimate_mass(profile)
        assert mass == pytest.approx(expected)

    def test_mass_non_positive_block_coefficient_uses_default_cb(self):
        """Back-compat: a non-positive Cb means 'unknown' -> default Cb=0.65.

        A negative block_coefficient is truthy, so the wrapper must guard on
        > 0 (not mere truthiness) to avoid raising on PrincipalDimensions(gt=0).
        """
        profile = _make_barge_profile(
            length=100.0, beam=20.0, draft=5.0, cb=0.85, displacement=None
        )
        profile_bad_cb = profile.model_copy(
            update={"block_coefficient": -0.5, "displacement": None}
        )
        expected = 0.65 * 100.0 * 20.0 * 5.0 * 1025.0
        mass = estimate_mass(profile_bad_cb)
        assert mass == pytest.approx(expected)


class TestCoGEstimation:
    """Tests for estimate_cog function."""

    def test_cog_values(self):
        profile = _make_barge_profile(length=100.0, draft=5.0)
        cog = estimate_cog(profile)
        assert len(cog) == 3
        assert cog[0] == pytest.approx(50.0)  # L/2
        assert cog[1] == pytest.approx(0.0)   # centreline
        assert cog[2] == pytest.approx(-2.5)  # -T/2


class TestRadiiEstimation:
    """Tests for estimate_radii_of_gyration function."""

    def test_radii_values(self):
        profile = _make_barge_profile(length=100.0, beam=20.0)
        radii = estimate_radii_of_gyration(profile)
        assert len(radii) == 3
        assert radii[0] == pytest.approx(0.34 * 20.0)   # Kxx = 0.34*B
        assert radii[1] == pytest.approx(0.25 * 100.0)  # Kyy = 0.25*L
        assert radii[2] == pytest.approx(0.26 * 100.0)  # Kzz = 0.26*L


# ---------------------------------------------------------------------------
# Spec generation tests
# ---------------------------------------------------------------------------


class TestGenerateDiffractionSpec:
    """Tests for generate_diffraction_spec function."""

    def test_produces_valid_spec(self, tmp_path: Path):
        """Generated spec passes Pydantic validation."""
        profile = _make_barge_profile()
        spec = generate_diffraction_spec(profile, tmp_path, _estimating_config())
        assert isinstance(spec, DiffractionSpec)

    def test_gdf_file_created(self, tmp_path: Path):
        """GDF mesh file is created on disk."""
        profile = _make_barge_profile()
        generate_diffraction_spec(profile, tmp_path, _estimating_config())
        gdf_path = tmp_path / "test_barge.gdf"
        assert gdf_path.exists()
        assert gdf_path.stat().st_size > 0

    def test_vessel_name_matches(self, tmp_path: Path):
        """Vessel name in spec matches the hull profile name."""
        profile = _make_barge_profile(name="my_hull")
        spec = generate_diffraction_spec(profile, tmp_path, _estimating_config())
        assert spec.vessel.name == "my_hull"

    def test_vessel_type_matches(self, tmp_path: Path):
        """Vessel type in spec matches the hull type."""
        profile = _make_barge_profile()
        spec = generate_diffraction_spec(profile, tmp_path, _estimating_config())
        assert spec.vessel.type == "barge"

    def test_inertia_mode_explicit(self, tmp_path: Path):
        """Inertia mode is 'explicit' so the estimated mass and full CoG reach
        the solver (previously pinned free_floating — under which the OrcaWave
        backend drops BodyMass and CoG x-y entirely)."""
        profile = _make_barge_profile()
        spec = generate_diffraction_spec(profile, tmp_path, _estimating_config())
        assert spec.vessel.inertia.mode == "explicit"

    @pytest.mark.parametrize("symmetry", [False, True])
    def test_mass_and_cog_reach_orcawave_deck(self, tmp_path: Path, symmetry):
        """mass_override and full cog_override must appear in the generated
        OrcaWave body block (BodyMass in tonnes, BodyCentreOfMass verbatim) —
        regression: free_floating mode silently dropped both."""
        import yaml

        from digitalmodel.hydrodynamics.diffraction.orcawave_backend import (
            OrcaWaveBackend,
        )

        from digitalmodel.hydrodynamics.hull_library.mesh_generator import (
            MeshGeneratorConfig,
        )

        config = SpecGeneratorConfig(
            mesh_config=MeshGeneratorConfig(symmetry=symmetry),
            mass_override=5.0e7,  # kg
            cog_override=[10.0, 0.0, -3.0],
            radii_override=[7.0, 25.0, 27.0],
        )
        profile = _make_barge_profile()
        spec = generate_diffraction_spec(profile, tmp_path, config)
        assert spec._source_dir == tmp_path.resolve()
        deck_path = OrcaWaveBackend().generate_single(spec, tmp_path)

        body = yaml.safe_load(deck_path.read_text())["Bodies"][0]
        assert body["BodyMeshSymmetry"] == ("xz plane" if symmetry else "None")
        assert body["BodyMass"] == pytest.approx(5.0e7 / 1000.0)  # kg -> t
        assert body["BodyCentreOfMass"] == pytest.approx([10.0, 0.0, -3.0])

    def test_mass_populates_correctly(self, tmp_path: Path):
        """Mass is estimated from Cb * L * B * T * rho."""
        profile = _make_barge_profile(cb=0.85)
        spec = generate_diffraction_spec(profile, tmp_path, _estimating_config())
        expected = 0.85 * 100.0 * 20.0 * 5.0 * 1025.0
        assert spec.vessel.inertia.mass == pytest.approx(expected)

    def test_radii_populates(self, tmp_path: Path):
        """Radii of gyration are populated in the spec."""
        profile = _make_barge_profile()
        spec = generate_diffraction_spec(profile, tmp_path, _estimating_config())
        radii = spec.vessel.inertia.radii_of_gyration
        assert radii is not None
        assert len(radii) == 3
        assert all(r > 0 for r in radii)

    def test_environment_defaults(self, tmp_path: Path):
        """Environment has default deep water settings."""
        profile = _make_barge_profile()
        spec = generate_diffraction_spec(profile, tmp_path, _estimating_config())
        assert spec.environment.water_depth == "infinite"
        assert spec.environment.water_density == pytest.approx(1025.0)

    def test_frequency_range(self, tmp_path: Path):
        """Frequency range has default values."""
        profile = _make_barge_profile()
        spec = generate_diffraction_spec(profile, tmp_path, _estimating_config())
        freqs = spec.frequencies.to_frequencies_rad_s()
        assert len(freqs) == 30
        assert freqs[0] == pytest.approx(0.2)
        assert freqs[-1] == pytest.approx(2.0)

    def test_heading_range(self, tmp_path: Path):
        """Heading range has default values."""
        profile = _make_barge_profile()
        spec = generate_diffraction_spec(profile, tmp_path, _estimating_config())
        headings = spec.wave_headings.to_heading_list()
        assert headings[0] == pytest.approx(0.0)
        assert headings[-1] == pytest.approx(180.0)

    def test_custom_config(self, tmp_path: Path):
        """Custom config overrides are respected."""
        config = SpecGeneratorConfig(
            water_depth=50.0,
            freq_start=0.1,
            freq_end=1.5,
            freq_count=20,
            heading_increment=30.0,
            mass_override=5_000_000.0,
            cog_override=[40.0, 0.0, -3.0],
            radii_override=[7.0, 25.0, 27.0],
        )
        profile = _make_barge_profile()
        spec = generate_diffraction_spec(profile, tmp_path, config)

        assert spec.environment.water_depth == pytest.approx(50.0)
        assert spec.vessel.inertia.mass == pytest.approx(5_000_000.0)
        assert spec.vessel.inertia.centre_of_gravity == [40.0, 0.0, -3.0]
        assert spec.vessel.inertia.radii_of_gyration == [7.0, 25.0, 27.0]
        freqs = spec.frequencies.to_frequencies_rad_s()
        assert len(freqs) == 20


class TestGenerateSpecYaml:
    """Tests for generate_spec_yaml (YAML output)."""

    def test_writes_yaml_file(self, tmp_path: Path):
        """spec.yml file is written to disk."""
        profile = _make_barge_profile()
        yaml_path = generate_spec_yaml(profile, tmp_path, _estimating_config())
        assert yaml_path.exists()
        assert yaml_path.suffix == ".yml"

    def test_yaml_roundtrip(self, tmp_path: Path):
        """Written YAML can be loaded back as a valid DiffractionSpec."""
        profile = _make_barge_profile()
        yaml_path = generate_spec_yaml(profile, tmp_path, _estimating_config())
        reloaded = DiffractionSpec.from_yaml(yaml_path)
        assert reloaded.vessel.name == profile.name


# ---------------------------------------------------------------------------
# Batch mode tests
# ---------------------------------------------------------------------------


class TestBatchGeneration:
    """Tests for batch spec generation via HullParametricSpace."""

    def test_batch_generates_multiple_specs(self, tmp_path: Path):
        """Batch generation yields one spec per parametric combination."""
        from digitalmodel.hydrodynamics.hull_library.catalog import HullCatalog
        from digitalmodel.hydrodynamics.hull_library.parametric_hull import (
            HullParametricSpace,
            ParametricRange,
        )

        profile = _make_barge_profile(name="base_barge")
        catalog = HullCatalog()
        catalog.register_hull(profile)

        space = HullParametricSpace(
            base_hull_id="base_barge",
            ranges={
                "length_scale": ParametricRange(min=0.8, max=1.2, steps=3),
                "beam_scale": ParametricRange(min=0.9, max=1.1, steps=2),
            },
        )

        results = list(
            generate_batch_specs(space, catalog, tmp_path, _estimating_config())
        )
        assert len(results) == 6  # 3 * 2 combinations
        for variation_id, yaml_path in results:
            assert yaml_path.exists()
            assert yaml_path.suffix == ".yml"
            # Each variant has its own subdirectory
            assert yaml_path.parent.name == variation_id


# ---------------------------------------------------------------------------
# Explicit inertia or a labelled estimate (#4645)
# ---------------------------------------------------------------------------

TAG = "uncited-estimate:vessel.inertia"


class TestExplicitInertia:
    """Inertia is a caller input; estimation is an opt-in that is labelled."""

    def test_no_overrides_raises_without_opt_in(self, tmp_path: Path):
        out = tmp_path / "out"
        with pytest.raises(ValueError, match="estimate_inertia=True") as err:
            generate_diffraction_spec(_make_barge_profile(), out)
        for name in ("mass_override", "cog_override", "radii_override"):
            assert name in str(err.value)
        assert not out.exists()  # refused before anything is written

    def test_partial_override_names_only_missing(self, tmp_path: Path):
        config = SpecGeneratorConfig(mass_override=5.0e6)
        with pytest.raises(ValueError, match="cog_override, radii_override") as err:
            generate_diffraction_spec(_make_barge_profile(), tmp_path, config)
        assert "mass_override" not in str(err.value)

    def test_opt_in_labels_each_estimated_field(self, tmp_path: Path):
        spec = generate_diffraction_spec(
            _make_barge_profile(), tmp_path, _estimating_config()
        )
        assert spec.metadata.tags == [
            TAG,
            f"{TAG}.mass",
            f"{TAG}.centre_of_gravity",
            f"{TAG}.radii_of_gyration",
        ]

    def test_opt_in_with_mass_override_labels_only_estimates(self, tmp_path: Path):
        spec = generate_diffraction_spec(
            _make_barge_profile(), tmp_path, _estimating_config(mass_override=5.0e6)
        )
        assert spec.vessel.inertia.mass == 5.0e6
        assert f"{TAG}.mass" not in spec.metadata.tags
        assert f"{TAG}.centre_of_gravity" in spec.metadata.tags
        assert f"{TAG}.radii_of_gyration" in spec.metadata.tags

    def test_uncited_label_survives_yaml(self, tmp_path: Path):
        path = generate_spec_yaml(
            _make_barge_profile(), tmp_path, _estimating_config()
        )
        tags = DiffractionSpec.from_yaml(path).metadata.tags
        assert TAG in tags and f"{TAG}.mass" in tags

    @pytest.mark.parametrize("estimate_inertia", [False, True])
    def test_explicit_overrides_carry_no_label(self, tmp_path: Path, estimate_inertia):
        config = SpecGeneratorConfig(
            mass_override=5.0e6,
            cog_override=[40.0, 0.0, -3.0],
            radii_override=[7.0, 25.0, 27.0],
            estimate_inertia=estimate_inertia,
        )
        spec = generate_diffraction_spec(_make_barge_profile(), tmp_path, config)
        assert spec.vessel.inertia.mass == 5.0e6
        assert spec.vessel.inertia.centre_of_gravity == [40.0, 0.0, -3.0]
        assert spec.vessel.inertia.radii_of_gyration == [7.0, 25.0, 27.0]
        assert not [t for t in spec.metadata.tags if t.startswith("uncited-estimate")]

    @pytest.mark.parametrize(
        "generate", [generate_batch_specs, generate_batch_diffraction_specs]
    )
    def test_batch_without_opt_in_raises_before_writing(self, tmp_path: Path, generate):
        from digitalmodel.hydrodynamics.hull_library.catalog import HullCatalog
        from digitalmodel.hydrodynamics.hull_library.parametric_hull import (
            HullParametricSpace,
            ParametricRange,
        )

        catalog = HullCatalog()
        catalog.register_hull(_make_barge_profile(name="base_barge"))
        space = HullParametricSpace(
            base_hull_id="base_barge",
            ranges={"length_scale": ParametricRange(min=0.8, max=1.2, steps=3)},
        )
        with pytest.raises(ValueError, match="estimate_inertia=True"):
            list(generate(space, catalog, tmp_path))
        assert list(tmp_path.iterdir()) == []


def test_estimated_radii_about_cg(tmp_path):
    spec = generate_diffraction_spec(_make_barge_profile(draft=4, cb=1), tmp_path, _estimating_config())
    inertia = spec.vessel.inertia
    assert inertia.inertia_tensor_origin == "centre_of_mass"
    assert inertia.mass / 1000 * inertia.radii_of_gyration[1] ** 2 == pytest.approx(5125000)


def test_failed_regeneration_preserves_pair(tmp_path):
    path = generate_spec_yaml(_make_barge_profile(), tmp_path, _estimating_config())
    mesh = tmp_path / "test_barge.gdf"
    before = mesh.read_bytes(), path.read_bytes()
    with pytest.raises(ValueError):
        generate_spec_yaml(_make_barge_profile(length=120), tmp_path, _estimating_config(water_depth=-5))
    assert (mesh.read_bytes(), path.read_bytes()) == before


@pytest.mark.parametrize("mass", [True, float("inf")])
def test_strict_mass_override(mass):
    with pytest.raises(ValueError):
        SpecGeneratorConfig(mass_override=mass)


def test_staged_mesh_cannot_escape_output(tmp_path):
    with pytest.raises(ValueError, match="filename"):
        generate_spec_yaml(_make_barge_profile(name="../outside"), tmp_path / "out", _estimating_config())
    assert not (tmp_path / "outside.gdf").exists()


@pytest.mark.parametrize("estimate_mass", [False, True])
def test_explicit_radii_keep_body_origin(tmp_path, estimate_mass):
    import yaml
    from digitalmodel.hydrodynamics.diffraction.orcawave_backend import OrcaWaveBackend

    config = SpecGeneratorConfig(
        estimate_inertia=estimate_mass,
        **({} if estimate_mass else {"mass_override": np.int32(100_000)}),
        cog_override=np.array([0, 0, -3], dtype=np.int32),
        radii_override=np.array([5, 10, 10], dtype=np.int32),
    )
    spec = generate_diffraction_spec(_make_barge_profile(displacement=100), tmp_path, config)
    path = OrcaWaveBackend().generate_single(spec, tmp_path)
    body = yaml.safe_load(path.read_text())["Bodies"][0]
    tensor = body["BodyInertiaTensorRx, BodyInertiaTensorRy, BodyInertiaTensorRz"]
    assert body["BodyMass"] == 100
    assert tensor[0][0] == 2_500  # 100 t * (5 m)^2 about the body origin
    assert body["BodyInertiaTensorOriginType"] == "Body origin"


@pytest.mark.parametrize("field", ["mass_override", "cog_override", "radii_override"])
@pytest.mark.parametrize("bad", [
    True, np.bool_(True), np.nan, None, np.ma.masked, np.timedelta64(1, "s"),
    np.datetime64("2020-01-01"), 1 + 0j, "bad", "1",
])
def test_inertia_override_before_coercion(field, bad):
    value = bad if field == "mass_override" else [1, bad, 1]
    with pytest.raises(ValueError, match=field):
        SpecGeneratorConfig(**{field: value}, estimate_inertia=True)


@pytest.mark.parametrize("field", [
    "water_depth", "water_density", "gravity", "freq_start", "freq_end", "freq_count",
    "heading_start", "heading_end", "heading_increment",
])
def test_generator_numeric_fields_before_coercion(field):
    with pytest.raises(ValueError, match=field):
        SpecGeneratorConfig(**{field: np.bool_(True)})
