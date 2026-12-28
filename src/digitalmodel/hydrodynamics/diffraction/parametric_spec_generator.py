"""Bridge module connecting hull_library to DiffractionSpec pipeline.

ABOUTME: Converts HullProfile objects from the hull_library into validated
DiffractionSpec spec.yml files for BEM solver input. Handles the full chain:
hull profile -> panel mesh -> GDF export -> mass/inertia selection ->
DiffractionSpec assembly -> YAML output. Supports single-hull and batch
parametric generation via HullParametricSpace.

Key gaps bridged:
- MESH FILE: in-memory PanelMesh -> on-disk .gdf via export_scaled_gdf
- MASS/INERTIA: explicit caller overrides; empirical estimates from hull
  dimensions only with ``estimate_inertia=True``, labelled as uncited (#4645)
- ENVIRONMENT/FREQUENCIES/HEADINGS: configurable with sensible defaults
"""

from __future__ import annotations

import logging
from pathlib import Path
from tempfile import TemporaryDirectory
from typing import Any, Iterator, Optional

from pydantic import BaseModel, Field, ValidationInfo, field_validator

from digitalmodel.common.validate import finite, finite_values, positive
from digitalmodel.hydrodynamics.diffraction.input_schemas import (
    DiffractionSpec,
    EnvironmentSpec,
    FrequencyInputType,
    FrequencyRangeSpec,
    FrequencySpec,
    HeadingRangeSpec,
    MeshFormatType,
    SymmetryType,
    VesselGeometry,
    VesselInertia,
    VesselSpec,
    WaveHeadingSpec,
)
from digitalmodel.hydrodynamics.hull_library.mesh_generator import (
    HullMeshGenerator,
    MeshGeneratorConfig,
)
from digitalmodel.hydrodynamics.hull_library.mesh_scaler import (
    export_scaled_gdf,
)
from digitalmodel.hydrodynamics.hull_library.profile_schema import (
    HullProfile,
)

logger = logging.getLogger(__name__)

# ---------------------------------------------------------------------------
# Constants
# ---------------------------------------------------------------------------

RHO_SEAWATER = 1025.0  # kg/m^3
GRAVITY = 9.80665  # m/s^2

# Empirical radii of gyration coefficients for ship-type hulls
KXX_COEFF = 0.34  # Kxx ~ 0.34 * B
KYY_COEFF = 0.25  # Kyy ~ 0.25 * L
KZZ_COEFF = 0.26  # Kzz ~ 0.26 * L


# ---------------------------------------------------------------------------
# Configuration model
# ---------------------------------------------------------------------------


class SpecGeneratorConfig(BaseModel):
    """Configuration for parametric spec generation.

    Controls mesh generation, environment, frequency range, and heading
    range with sensible defaults for typical ship-type diffraction analysis.
    """

    # Mesh generation
    mesh_config: MeshGeneratorConfig = Field(
        default_factory=MeshGeneratorConfig,
        description="Panel mesh generation settings",
    )

    # Environment defaults
    water_depth: float | str = Field(
        default="infinite",
        description="Water depth in metres, or 'infinite' for deep water",
    )
    water_density: float = Field(
        default=RHO_SEAWATER,
        description="Water density in kg/m^3",
    )
    gravity: float = Field(
        default=GRAVITY,
        description="Gravitational acceleration in m/s^2",
    )

    # Frequency range defaults (rad/s)
    freq_start: float = Field(
        default=0.2, gt=0, description="Start frequency in rad/s"
    )
    freq_end: float = Field(
        default=2.0, gt=0, description="End frequency in rad/s"
    )
    freq_count: int = Field(
        default=30, gt=0, description="Number of frequency steps"
    )

    # Heading range defaults (degrees)
    heading_start: float = Field(
        default=0.0, description="Start heading in degrees"
    )
    heading_end: float = Field(
        default=180.0, description="End heading in degrees"
    )
    heading_increment: float = Field(
        default=15.0, gt=0, description="Heading step in degrees"
    )

    # Omit an override to request an estimate with estimate_inertia=True.
    cog_override: Optional[list[float]] = Field(
        None, description="Override centre of gravity [x, y, z] in metres"
    )
    radii_override: Optional[list[float]] = Field(
        None, description="Radii [kxx, kyy, kzz] about the body origin in metres"
    )
    mass_override: Optional[float] = Field(
        None, strict=True, gt=0, allow_inf_nan=False, description="Override mass in kg"
    )
    estimate_inertia: bool = Field(
        default=False,
        strict=True,
        description=(
            "Estimate any missing mass, CoG or radii override from hull "
            "dimensions. The coefficients have no cited source, so estimated "
            "fields are tagged 'uncited-estimate' in the spec metadata."
        ),
    )

    @field_validator(
        "water_depth", "water_density", "gravity", "freq_start", "freq_end",
        "freq_count", "heading_start", "heading_end", "heading_increment",
        "mass_override", mode="before",
    )
    @classmethod
    def validate_scalar(cls, value: Any, info: ValidationInfo) -> float | str:
        """Accept finite headings, positive scales and counts, or deep water."""
        name = info.field_name
        if name == "water_depth" and isinstance(value, str):
            if value.lower() in ("deep", "inf", "infinite"):
                return "infinite"
        check = finite if name in ("heading_start", "heading_end") else positive
        try:
            return check(name, value)
        except TypeError as exc:
            raise ValueError(str(exc)) from exc

    @field_validator("cog_override", "radii_override", mode="before")
    @classmethod
    def validate_vector(cls, value: Any, info: ValidationInfo) -> list[float]:
        """Require three finite coordinates or three positive radii in metres."""
        name = info.field_name
        values = finite_values(name, value)
        if values.shape != (3,):
            raise ValueError(f"{name} must contain three values")
        if name == "radii_override" and (values <= 0).any():
            raise ValueError("radii_override must be positive")
        return values.tolist()


# ---------------------------------------------------------------------------
# Mass / inertia estimation
# ---------------------------------------------------------------------------


def _dimensions_from_profile(profile: HullProfile) -> Any:
    """Build resolver dimensions lazily to avoid import cycles."""
    from digitalmodel.hydrodynamics.diffraction.resolver import (
        PrincipalDimensions,
    )

    # Preserve the original estimators' falsy-guard semantics: a non-positive
    # displacement/block_coefficient meant "unknown -> use the Cb formula".
    # PrincipalDimensions enforces gt=0 on both, so map non-positive -> None
    # rather than letting a 0.0 profile raise ValidationError (back-compat).
    return PrincipalDimensions(
        length_bp=profile.length_bp,
        beam=profile.beam,
        draft=profile.draft,
        displacement_t=(
            profile.displacement
            if profile.displacement and profile.displacement > 0
            else None
        ),
        block_coefficient=(
            profile.block_coefficient
            if profile.block_coefficient and profile.block_coefficient > 0
            else None
        ),
    )


def estimate_mass_from_dimensions(
    dims: Any, rho: float = RHO_SEAWATER
) -> float:
    """Estimate vessel mass from principal dimensions.

    Uses displacement in tonnes if available on the profile; otherwise
    falls back to Cb * L * B * T * rho.  When block_coefficient is also
    missing, a default Cb of 0.65 (typical full-form vessel) is used.

    Args:
        dims: Principal dimensions with length, beam, draft, and optional
            displacement/block coefficient.
        rho: Water density in kg/m^3.

    Returns:
        Estimated mass in kg.
    """
    if dims.displacement_t is not None and dims.displacement_t > 0:
        return dims.displacement_t * 1000.0  # tonnes -> kg

    cb = dims.block_coefficient if dims.block_coefficient else 0.65
    volume = cb * dims.length * dims.beam * dims.draft
    return volume * rho


def estimate_cog_from_dimensions(dims: Any) -> list[float]:
    """Estimate centre of gravity from principal dimensions.

    Simple approximation: x at midships (L/2), y on centreline,
    z at half-draft below waterline.

    Returns:
        [x, y, z] in metres (marine convention: z=0 at waterline).
    """
    return [
        dims.length / 2.0,
        0.0,
        -dims.draft / 2.0,
    ]


def estimate_radii_of_gyration_from_dimensions(dims: Any) -> list[float]:
    """Estimate radii of gyration from principal dimensions.

    Uses standard naval architecture empirical coefficients:
    - Kxx ~ 0.34 * B  (roll)
    - Kyy ~ 0.25 * L  (pitch)
    - Kzz ~ 0.26 * L  (yaw)

    Returns:
        [kxx, kyy, kzz] in metres.
    """
    return [
        KXX_COEFF * dims.beam,
        KYY_COEFF * dims.length,
        KZZ_COEFF * dims.length,
    ]


def estimate_mass(profile: HullProfile, rho: float = RHO_SEAWATER) -> float:
    """Estimate vessel mass from hull profile."""
    return estimate_mass_from_dimensions(_dimensions_from_profile(profile), rho)


def estimate_cog(profile: HullProfile) -> list[float]:
    """Estimate centre of gravity from hull profile."""
    return estimate_cog_from_dimensions(_dimensions_from_profile(profile))


def estimate_radii_of_gyration(profile: HullProfile) -> list[float]:
    """Estimate radii of gyration from hull profile."""
    return estimate_radii_of_gyration_from_dimensions(
        _dimensions_from_profile(profile)
    )


_UNCITED_INERTIA_TAG = "uncited-estimate:vessel.inertia"


def _check_inertia_inputs(config: SpecGeneratorConfig) -> None:
    """Refuse missing inertia unless the caller opted in to estimation (#4645).

    Raises:
        ValueError: If an inertia override is missing and
            ``config.estimate_inertia`` is False.
    """
    if config.estimate_inertia:
        return
    missing = [
        name
        for name in ("mass_override", "cog_override", "radii_override")
        if not getattr(config, name)
    ]
    if missing:
        raise ValueError(
            f"Missing inertia input: {', '.join(missing)}. Inertia cannot be "
            "inferred from hull geometry. Supply each value, or set "
            "estimate_inertia=True to accept values labelled 'uncited estimate'."
        )


# ---------------------------------------------------------------------------
# Core bridge: HullProfile -> DiffractionSpec
# ---------------------------------------------------------------------------


def generate_diffraction_spec(
    profile: HullProfile,
    output_dir: Path,
    config: Optional[SpecGeneratorConfig] = None,
) -> DiffractionSpec:
    """Convert a HullProfile to a validated DiffractionSpec.

    Pipeline:
        1. Generate PanelMesh via HullMeshGenerator.
        2. Export mesh to GDF file on disk.
        3. Take mass, CoG, and radii of gyration from the config overrides.
           A missing one is estimated only with ``estimate_inertia=True``, and
           tagged ``uncited-estimate:vessel.inertia.<field>`` in the metadata.
        4. Build VesselSpec + EnvironmentSpec + FrequencySpec + WaveHeadingSpec.
        5. Assemble and return DiffractionSpec.

    Args:
        profile: Hull profile to convert.
        output_dir: Directory for mesh GDF files and spec output.
        config: Generation configuration. Supplied radii refer to the body
            origin. Only estimated radii refer to the centre of mass.

    Returns:
        Validated DiffractionSpec ready for to_yaml() serialisation.

    Raises:
        ValueError: If an inertia override is missing without the opt-in.
            Nothing is written first.
    """
    if config is None:
        config = SpecGeneratorConfig()
    _check_inertia_inputs(config)
    if Path(profile.name).name != profile.name:
        raise ValueError("Profile name must be a filename without directories")

    output_dir = Path(output_dir)
    output_dir.mkdir(parents=True, exist_ok=True)

    # 1. Generate panel mesh
    mesh_gen = HullMeshGenerator()
    mesh = mesh_gen.generate(profile, config.mesh_config)
    logger.info(
        "Generated mesh for '%s': %d panels", profile.name, mesh.n_panels
    )

    # Defer publication until the entire specification validates.
    gdf_path = output_dir / f"{profile.name}.gdf"

    # 3. Mass / inertia: overrides, or labelled estimates with the opt-in
    estimated: list[str] = []
    mass = config.mass_override
    if not mass:
        mass = estimate_mass(profile, config.water_density)
        estimated.append("mass")
    cog = config.cog_override
    if not cog:
        cog = estimate_cog(profile)
        estimated.append("centre_of_gravity")
    radii = config.radii_override
    if radii is None:
        radii = estimate_radii_of_gyration(profile)
        estimated.append("radii_of_gyration")

    # 4. Build sub-specs
    # Determine symmetry from mesh
    symmetry = SymmetryType.NONE
    if mesh.symmetry_plane and "y" in (mesh.symmetry_plane or "").lower():
        symmetry = SymmetryType.XZ

    vessel_geometry = VesselGeometry(
        mesh_file=gdf_path.name,
        mesh_format=MeshFormatType.GDF,
        symmetry=symmetry,
        reference_point=[0.0, 0.0, 0.0],
        waterline_z=0.0,
    )

    # Explicit mode: the OrcaWave backend emits BodyMass and the full
    # BodyCentreOfMass only for mode='explicit' (free_floating drops mass and
    # CoG x-y — solver derives mass from displaced volume), so explicit is
    # required for the estimated/overridden mass and CoG to reach the solver.
    vessel_inertia = VesselInertia(
        mode="explicit",
        mass=mass,
        centre_of_gravity=cog,
        radii_of_gyration=radii,
        inertia_tensor_origin=(
            "centre_of_mass" if config.radii_override is None else "body_origin"
        ),
    )

    vessel_spec = VesselSpec(
        name=profile.name,
        type=profile.hull_type.value,
        geometry=vessel_geometry,
        inertia=vessel_inertia,
    )

    environment = EnvironmentSpec(
        water_depth=config.water_depth,
        water_density=config.water_density,
        gravity=config.gravity,
    )

    frequencies = FrequencySpec(
        input_type=FrequencyInputType.FREQUENCY,
        range=FrequencyRangeSpec(
            start=config.freq_start,
            end=config.freq_end,
            count=config.freq_count,
        ),
    )

    wave_headings = WaveHeadingSpec(
        range=HeadingRangeSpec(
            start=config.heading_start,
            end=config.heading_end,
            increment=config.heading_increment,
        ),
        symmetry=True,
    )

    # 5. Assemble DiffractionSpec
    spec = DiffractionSpec(
        vessel=vessel_spec,
        environment=environment,
        frequencies=frequencies,
        wave_headings=wave_headings,
    )
    export_scaled_gdf(mesh, gdf_path)
    # Keep relative mesh names anchored to the directory that owns the GDF.
    spec._source_dir = output_dir.resolve()
    if estimated:
        spec.metadata.tags.append(_UNCITED_INERTIA_TAG)
        spec.metadata.tags.extend(
            f"{_UNCITED_INERTIA_TAG}.{field}" for field in estimated
        )
        logger.warning(
            "Inertia for '%s' is an uncited estimate: %s",
            profile.name,
            ", ".join(estimated),
        )

    logger.info(
        "Built DiffractionSpec for '%s': mass=%.0f kg, "
        "CoG=%s, radii=%s",
        profile.name,
        mass,
        cog,
        radii,
    )

    return spec


def generate_spec_yaml(
    profile: HullProfile,
    output_dir: Path,
    config: Optional[SpecGeneratorConfig] = None,
) -> Path:
    """Generate a DiffractionSpec and write it as spec.yml.

    Convenience wrapper that calls generate_diffraction_spec() then
    serialises the result to YAML.

    Args:
        profile: Hull profile to convert.
        output_dir: Directory for output files.
        config: Generation configuration.

    Returns:
        Path to the written spec.yml file.
    """
    output_dir = Path(output_dir)
    output_dir.mkdir(parents=True, exist_ok=True)
    yaml_path = output_dir / f"{profile.name}_spec.yml"
    mesh_path = output_dir / f"{profile.name}.gdf"
    with TemporaryDirectory(dir=output_dir) as folder:
        stage = Path(folder)
        spec = generate_diffraction_spec(profile, stage, config)
        spec.to_yaml(stage / yaml_path.name)
        backup = stage / "previous.gdf.bak"
        if mesh_path.is_file():
            mesh_path.replace(backup)
        try:
            (stage / mesh_path.name).replace(mesh_path)
            (stage / yaml_path.name).replace(yaml_path)
        except OSError:
            if backup.exists():
                backup.replace(mesh_path)
            elif not (stage / mesh_path.name).exists():
                mesh_path.unlink(missing_ok=True)
            raise
    logger.info("Wrote spec YAML: %s", yaml_path)
    return yaml_path


# ---------------------------------------------------------------------------
# Batch mode via HullParametricSpace
# ---------------------------------------------------------------------------


def generate_batch_specs(
    parametric_space: "HullParametricSpace",
    catalog: "HullCatalog",
    output_dir: Path,
    config: Optional[SpecGeneratorConfig] = None,
) -> Iterator[tuple[str, Path]]:
    """Generate DiffractionSpec YAML files for all parametric hull variants.

    Iterates over all combinations in the parametric space, scales the
    base hull from the catalog, and generates a spec.yml for each variant.

    Args:
        parametric_space: HullParametricSpace defining dimension ranges.
        catalog: HullCatalog containing the base hull.
        output_dir: Root output directory; each variant gets a subdirectory.
        config: Generation configuration (shared across all variants). Inertia
            overrides apply unchanged to every variant; per-variant values
            need ``estimate_inertia=True``.

    Yields:
        (variation_id, spec_yaml_path) tuples.

    Raises:
        ValueError: On first iteration, before anything is written, if an
            inertia override is missing without the opt-in.
    """
    from digitalmodel.hydrodynamics.hull_library.parametric_hull import (
        HullParametricSpace,
    )

    _check_inertia_inputs(config or SpecGeneratorConfig())
    output_dir = Path(output_dir)

    for variation_id, profile in parametric_space.generate_profiles(catalog):
        variant_dir = output_dir / variation_id
        variant_dir.mkdir(parents=True, exist_ok=True)

        yaml_path = generate_spec_yaml(profile, variant_dir, config)
        logger.info(
            "Batch spec: %s -> %s", variation_id, yaml_path
        )
        yield variation_id, yaml_path


def generate_batch_diffraction_specs(
    parametric_space: "HullParametricSpace",
    catalog: "HullCatalog",
    output_dir: Path,
    config: Optional[SpecGeneratorConfig] = None,
) -> Iterator[tuple[str, DiffractionSpec]]:
    """Generate DiffractionSpec objects (in-memory) for all parametric variants.

    Like generate_batch_specs but yields the DiffractionSpec objects
    instead of writing YAML files, useful for programmatic downstream
    processing.

    Args:
        parametric_space: HullParametricSpace defining dimension ranges.
        catalog: HullCatalog containing the base hull.
        output_dir: Root output directory for mesh GDF files.
        config: Generation configuration (shared across all variants). Inertia
            overrides apply unchanged to every variant; per-variant values
            need ``estimate_inertia=True``.

    Yields:
        (variation_id, DiffractionSpec) tuples.

    Raises:
        ValueError: On first iteration, before anything is written, if an
            inertia override is missing without the opt-in.
    """
    _check_inertia_inputs(config or SpecGeneratorConfig())
    output_dir = Path(output_dir)

    for variation_id, profile in parametric_space.generate_profiles(catalog):
        variant_dir = output_dir / variation_id
        variant_dir.mkdir(parents=True, exist_ok=True)

        spec = generate_diffraction_spec(profile, variant_dir, config)
        yield variation_id, spec


# ---------------------------------------------------------------------------
# Public API
# ---------------------------------------------------------------------------

__all__ = [
    "SpecGeneratorConfig",
    "estimate_mass_from_dimensions",
    "estimate_cog_from_dimensions",
    "estimate_radii_of_gyration_from_dimensions",
    "estimate_mass",
    "estimate_cog",
    "estimate_radii_of_gyration",
    "generate_diffraction_spec",
    "generate_spec_yaml",
    "generate_batch_specs",
    "generate_batch_diffraction_specs",
]
