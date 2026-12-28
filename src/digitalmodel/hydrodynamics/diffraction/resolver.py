"""Inverse resolver for complete, solver-agnostic diffraction specs."""

from __future__ import annotations

from enum import Enum
from pathlib import Path
from typing import Any, Optional

from pydantic import BaseModel, Field, field_validator, model_validator

from digitalmodel.common import validate

from digitalmodel.hydrodynamics.diffraction.assumption_ledger import (
    AssumptionLedger,
    AssumptionSource,
    Confidence,
)
from digitalmodel.hydrodynamics.diffraction.input_schemas import (
    DiffractionSpec,
    EnvironmentSpec,
    FrequencyInputType,
    FrequencyRangeSpec,
    FrequencySpec,
    HeadingRangeSpec,
    MeshFormatType,
    SolverOptions,
    SymmetryType,
    VesselGeometry,
    VesselInertia,
    VesselSpec,
    WaveHeadingSpec,
)

# Physical constants are mirrored locally and the estimators + HullLookup are
# imported lazily inside the functions that use them. Importing
# parametric_spec_generator or hull_library at MODULE load pulls in
# hull_library.mesh_generator -> bemrosetta -> diffraction.__init__ -> this
# resolver (which the diffraction package eagerly imports), closing a circular
# import. Keeping these edges lazy breaks the cycle without changing behaviour.
RHO_SEAWATER = 1025.0  # kg/m^3
GRAVITY = 9.80665  # m/s^2


class Outcome(str, Enum):
    """Supported user outcomes for inverse resolution.

    Each outcome maps to a distinct OrcaWave/AQWA analysis configuration. The
    QTF-family outcomes additionally select a second-order ``solve_type``.
    """

    SHIP_RAOS = "ship_raos"
    ADDED_MASS_DAMPING = "added_mass_damping"
    MEAN_DRIFT = "mean_drift"
    DIAGONAL_QTF = "diagonal_qtf"
    FULL_QTF = "full_qtf"
    QTF = "qtf"  # legacy generic QTF (kept for back-compat)


OUTCOME_DESCRIPTIONS: dict[Outcome, str] = {
    Outcome.SHIP_RAOS: (
        "First-order vessel motion RAOs (6-DOF response per wave frequency and "
        "heading) -- the default seakeeping/motions request."
    ),
    Outcome.ADDED_MASS_DAMPING: (
        "Frequency-dependent radiation coefficients (added mass and potential "
        "damping matrices); no incident-wave loading needed."
    ),
    Outcome.MEAN_DRIFT: (
        "Second-order mean wave-drift forces/moments (steady drift loads for "
        "mooring/stationkeeping screening)."
    ),
    Outcome.DIAGONAL_QTF: (
        "Diagonal (difference-frequency, omega_i == omega_j) quadratic transfer "
        "functions -- slow-drift loads at lower cost than the full matrix."
    ),
    Outcome.FULL_QTF: (
        "Full quadratic transfer function matrix (all frequency pairs) for "
        "second-order sum/difference-frequency loads."
    ),
    Outcome.QTF: ("Generic QTF request (legacy); prefer 'diagonal_qtf' or 'full_qtf'."),
}

# Outcomes that select an explicit second-order OrcaWave solve type.
OUTCOME_SOLVE_TYPE: dict[Outcome, str] = {
    Outcome.MEAN_DRIFT: "mean_drift",
    Outcome.DIAGONAL_QTF: "diagonal_qtf",
    Outcome.FULL_QTF: "full_qtf",
}

# Outcomes that compute QTF terms (need the QTF calculation switched on for
# downstream QTF-aware readers). Mean drift is a second-order *mean* force and
# is deliberately excluded.
QTF_OUTCOMES: frozenset[Outcome] = frozenset(
    {Outcome.QTF, Outcome.DIAGONAL_QTF, Outcome.FULL_QTF}
)

_BASE_REQUIREMENTS: set[str] = {
    "vessel.geometry.mesh_file",
    "vessel.inertia.mass",
    "vessel.inertia.centre_of_gravity",
    "environment.water_depth",
    "frequencies",
    "wave_headings",
}

OUTCOME_REQUIREMENTS: dict[Outcome, set[str]] = {
    Outcome.SHIP_RAOS: set(_BASE_REQUIREMENTS),
    Outcome.ADDED_MASS_DAMPING: set(_BASE_REQUIREMENTS),
    Outcome.MEAN_DRIFT: _BASE_REQUIREMENTS | {"solver_options.solve_type"},
    Outcome.DIAGONAL_QTF: _BASE_REQUIREMENTS | {"solver_options.solve_type"},
    Outcome.FULL_QTF: _BASE_REQUIREMENTS | {"solver_options.solve_type"},
    Outcome.QTF: _BASE_REQUIREMENTS | {"solver_options.qtf_calculation"},
}


ASSUMPTION_CONTROLLED_FIELDS: tuple[str, ...] = (
    "vessel.geometry.mesh_file",
    "vessel.geometry.mesh_format",
    "vessel.geometry.symmetry",
    "vessel.geometry.reference_point",
    "vessel.geometry.waterline_z",
    "vessel.geometry.length_units",
    "vessel.inertia.mass",
    "vessel.inertia.centre_of_gravity",
    "vessel.inertia.radii_of_gyration",
    "vessel.inertia.inertia_tensor",
    "vessel.inertia.cog_z",
    "environment.water_depth",
    "environment.water_density",
    "environment.gravity",
    "frequencies.range",
    "wave_headings.range",
    "solver_options.qtf_calculation",
    "solver_options.solve_type",
)


class PrincipalDimensions(BaseModel):
    """Principal vessel dimensions in metres and displacement in tonnes."""

    loa: Optional[float] = Field(default=None, gt=0)
    length_bp: Optional[float] = Field(default=None, gt=0)
    beam: float = Field(gt=0)
    draft: float = Field(gt=0)
    displacement_t: Optional[float] = Field(default=None, gt=0)
    #: Cb is a ratio of the hull volume to its L x B x T box, so 0 < Cb <= 1
    #: (as HullProfile.validate_block_coefficient). A percent typed as Cb is refused.
    block_coefficient: Optional[float] = Field(default=None, gt=0, le=1.0)

    @field_validator("loa", "length_bp", "beam", "draft", "displacement_t", mode="before")
    @classmethod
    def _check_positive(cls, value: Any, info: Any) -> Any:
        """Real, finite and > 0; None only where the field is optional.

        Booleans, NumPy booleans, masked entries, timedelta, datetime, complex
        values and text are refused (pydantic's lax float would coerce True to 1.0).
        """
        if value is None:
            return value
        try:
            return validate.positive(info.field_name, value)
        except TypeError as exc:
            raise ValueError(str(exc)) from exc

    @field_validator("block_coefficient", mode="before")
    @classmethod
    def _check_block_coefficient(cls, value: Any) -> Any:
        """Real and finite, in (0, 1]; None means not supplied."""
        if value is None:
            return value
        try:
            return validate.in_range(
                "block_coefficient", value, 0.0, 1.0, low_inclusive=False
            )
        except TypeError as exc:
            raise ValueError(str(exc)) from exc

    @model_validator(mode="after")
    def check_length_available(self) -> "PrincipalDimensions":
        if self.loa is None and self.length_bp is None:
            raise ValueError("Either loa or length_bp must be supplied")
        return self

    @property
    def length(self) -> float:
        return self.length_bp if self.length_bp is not None else self.loa


INERTIA_ESTIMATE_TAG = "uncited-estimate:vessel.inertia"


class MissingInertiaError(ValueError):
    """The mesh alone cannot establish the requested mass properties."""

    def __init__(self, missing: list[str], message: str | None = None):
        self.missing = missing
        super().__init__(
            message
            or "A mesh cannot establish " + ", ".join(missing)
            + ". Supply these inputs or set estimate_inertia=True for an uncited estimate."
        )


class ResolverInputs(BaseModel):
    """Inputs accepted by the inverse resolver."""

    dimensions: Optional[PrincipalDimensions] = None
    # A finite positive real in tonnes, including NumPy scalars; booleans,
    # NaN, text and timedelta values are refused by validate.positive.
    displacement_t: Optional[float] = None
    mesh_file: Optional[str] = None
    water_depth: Optional[float | str] = None
    partial_spec: Optional[dict[str, Any]] = None
    hull_id: Optional[str] = None
    inertia_mode: str = "free_floating"
    estimate_inertia: bool = Field(default=False, strict=True)

    @field_validator("displacement_t", mode="before")
    @classmethod
    def _positive_displacement(cls, value: Any) -> float | None:
        if value is None:
            return None
        try:
            return validate.positive("displacement_t", value)
        except TypeError as exc:  # Report through pydantic's ValidationError.
            raise ValueError(str(exc)) from exc


class ResolverConfig(BaseModel):
    """Configuration for default and lookup resolution behaviour."""

    exact_thresh: float = Field(default=0.95, ge=0.0, le=1.0)
    near_thresh: float = Field(default=0.80, ge=0.0, le=1.0)
    freq_start: float = Field(default=0.2, gt=0)
    freq_end: float = Field(default=2.0, gt=0)
    freq_count: int = Field(default=30, gt=0)
    heading_start: float = 0.0
    heading_end: float = 180.0
    heading_increment: float = Field(default=15.0, gt=0)
    water_density: float = RHO_SEAWATER
    gravity: float = GRAVITY


def resolve(
    outcome: Outcome | str,
    inputs: ResolverInputs | dict[str, Any],
    *,
    hull_lookup: Any = None,
    rao_db: Any = None,
    config: ResolverConfig | None = None,
) -> tuple[DiffractionSpec, AssumptionLedger]:
    """Resolve user outcome and sparse inputs into a complete DiffractionSpec."""
    del rao_db  # Source separation: RAODatabase may cross-check later, not write.
    outcome = Outcome(outcome)
    resolver_inputs = (
        inputs
        if isinstance(inputs, ResolverInputs)
        else ResolverInputs.model_validate(inputs)
    )
    config = config or ResolverConfig()
    data = _deep_copy(resolver_inputs.partial_spec or {})
    ledger = AssumptionLedger()

    dims = _with_displacement(resolver_inputs.dimensions, resolver_inputs.displacement_t)
    geometry_data = _nested(data, "vessel", "geometry")
    mesh_file = resolver_inputs.mesh_file or geometry_data.get("mesh_file")

    _resolve_geometry(data, resolver_inputs, geometry_data, mesh_file, ledger)
    _resolve_environment(data, resolver_inputs, config, ledger)
    _resolve_frequencies(data, config, ledger)
    _resolve_headings(data, config, ledger)
    _resolve_solver_options(data, outcome, ledger)
    _resolve_inertia(
        data,
        dims,
        resolver_inputs,
        config,
        hull_lookup,
        ledger,
    )

    spec = DiffractionSpec.model_validate(data)
    return spec, ledger


def _with_displacement(
    dims: PrincipalDimensions | None, displacement_t: float | None
) -> PrincipalDimensions | None:
    """Carry a top-level displacement into supplied dimensions; refuse a conflict."""
    if dims is None or displacement_t is None:
        return dims
    supplied = validate.positive("displacement_t", displacement_t)
    if dims.displacement_t is None:
        return dims.model_copy(update={"displacement_t": supplied})
    if validate.positive("dimensions.displacement_t", dims.displacement_t) != supplied:
        raise ValueError(
            f"displacement_t {displacement_t} t conflicts with "
            f"dimensions.displacement_t {dims.displacement_t} t"
        )
    return dims


def _resolve_geometry(
    data: dict[str, Any],
    inputs: ResolverInputs,
    geometry_data: dict[str, Any],
    mesh_file: str | None,
    ledger: AssumptionLedger,
) -> None:
    vessel = _nested(data, "vessel")
    geometry = _nested(vessel, "geometry")
    if "name" not in vessel:
        vessel["name"] = inputs.hull_id or Path(mesh_file or "resolved_hull").stem
        ledger.record(
            "vessel.name",
            vessel["name"],
            AssumptionSource.ASSUMED_DEFAULT,
            "Name derived from hull hint or mesh filename",
            Confidence.LOW,
            reference="default",
            impact=1,
        )
    if mesh_file and "mesh_file" not in geometry:
        geometry["mesh_file"] = mesh_file
    if "mesh_file" not in geometry:
        raise ValueError("mesh_file is required when partial_spec lacks geometry")
    if "mesh_format" not in geometry:
        geometry["mesh_format"] = _mesh_format_from_path(geometry["mesh_file"])
        ledger.record(
            "vessel.geometry.mesh_format",
            geometry["mesh_format"],
            AssumptionSource.ASSUMED_DEFAULT,
            "Mesh format inferred from file extension",
            Confidence.LOW,
            reference="extension",
            impact=2,
        )
    path = Path(geometry["mesh_file"])
    if path.suffix.lower() == ".gdf" and path.is_file():
        panel_data = _gdf_data(path)
        if panel_data is not None:
            from .mesh_preflight import FLAGS, validate_symmetry

            flags, _ = panel_data
            if "symmetry" in geometry:
                validate_symmetry(flags, SymmetryType(geometry["symmetry"]))
            else:
                geometry["symmetry"] = next(k for k, v in FLAGS.items() if v == flags)
                ledger.record(
                    "vessel.geometry.symmetry", geometry["symmetry"],
                    AssumptionSource.ESTIMATED_FROM_DATA, "GDF ISX and ISY",
                    Confidence.HIGH, reference=str(path), impact=2,
                )
    for field, value in (
        ("symmetry", SymmetryType.NONE.value),
        ("reference_point", [0.0, 0.0, 0.0]),
        ("waterline_z", 0.0),
        ("length_units", "m"),
    ):
        if field not in geometry:
            geometry[field] = value
            ledger.record(
                f"vessel.geometry.{field}",
                value,
                AssumptionSource.ASSUMED_DEFAULT,
                "Conservative geometry default",
                Confidence.LOW,
                reference="default",
                impact=2,
            )
    if "type" not in vessel and inputs.hull_id:
        vessel["type"] = inputs.hull_id


def _resolve_environment(
    data: dict[str, Any],
    inputs: ResolverInputs,
    config: ResolverConfig,
    ledger: AssumptionLedger,
) -> None:
    env = _nested(data, "environment")
    if inputs.water_depth is not None:
        env["water_depth"] = inputs.water_depth
    if "water_depth" not in env:
        raise ValueError("water_depth is required")
    if "water_density" not in env:
        env["water_density"] = config.water_density
        ledger.record(
            "environment.water_density",
            config.water_density,
            AssumptionSource.ASSUMED_DEFAULT,
            "Default seawater density",
            Confidence.LOW,
            reference="default",
            impact=3,
        )
    if "gravity" not in env:
        env["gravity"] = config.gravity
        ledger.record(
            "environment.gravity",
            config.gravity,
            AssumptionSource.ASSUMED_DEFAULT,
            "Standard gravity",
            Confidence.LOW,
            reference="default",
            impact=3,
        )
    EnvironmentSpec.model_validate(env)


def _resolve_frequencies(
    data: dict[str, Any],
    config: ResolverConfig,
    ledger: AssumptionLedger,
) -> None:
    if "frequencies" in data:
        return
    data["frequencies"] = FrequencySpec(
        input_type=FrequencyInputType.FREQUENCY,
        range=FrequencyRangeSpec(
            start=config.freq_start,
            end=config.freq_end,
            count=config.freq_count,
        ),
    ).model_dump(mode="json", exclude_none=True)
    ledger.record(
        "frequencies.range",
        data["frequencies"]["range"],
        AssumptionSource.ASSUMED_DEFAULT,
        "Default diffraction frequency sweep",
        Confidence.LOW,
        reference="default",
        impact=4,
    )


def _resolve_headings(
    data: dict[str, Any],
    config: ResolverConfig,
    ledger: AssumptionLedger,
) -> None:
    if "wave_headings" in data:
        return
    data["wave_headings"] = WaveHeadingSpec(
        range=HeadingRangeSpec(
            start=config.heading_start,
            end=config.heading_end,
            increment=config.heading_increment,
        ),
        symmetry=True,
    ).model_dump(mode="json", exclude_none=True)
    ledger.record(
        "wave_headings.range",
        data["wave_headings"]["range"],
        AssumptionSource.ASSUMED_DEFAULT,
        "Default heading sweep",
        Confidence.LOW,
        reference="default",
        impact=4,
    )


def _resolve_solver_options(
    data: dict[str, Any],
    outcome: Outcome,
    ledger: AssumptionLedger,
) -> None:
    solver = _nested(data, "solver_options")

    solve_type = OUTCOME_SOLVE_TYPE.get(outcome)
    if solve_type is not None and "solve_type" not in solver:
        solver["solve_type"] = solve_type
        ledger.record(
            "solver_options.solve_type",
            solve_type,
            AssumptionSource.ASSUMED_DEFAULT,
            f"{outcome.value} outcome requires solve type {solve_type!r}",
            Confidence.LOW,
            reference=f"outcome:{outcome.value}",
            impact=4,
        )

    if outcome in QTF_OUTCOMES:
        # The legacy generic QTF outcome keeps its flat flag (no QTF solve type
        # is selected, which the legacy flat path explicitly allows). The newer
        # diagonal/full QTF outcomes set a QTF solve type, so they can opt into
        # the clean nested QTF options without tripping the solve-type guard.
        nested_qtf_supported = solver.get("solve_type") in (
            "diagonal_qtf",
            "full_qtf",
        )
        if nested_qtf_supported:
            if solver.get("qtf") is None and "qtf_calculation" not in solver:
                solver["qtf"] = {"enabled": True}
                ledger.record(
                    "solver_options.qtf",
                    {"enabled": True},
                    AssumptionSource.ASSUMED_DEFAULT,
                    f"{outcome.value} outcome enables QTF calculation",
                    Confidence.LOW,
                    reference=f"outcome:{outcome.value}",
                    impact=4,
                )
        elif "qtf_calculation" not in solver and solver.get("qtf") is None:
            solver["qtf_calculation"] = True
            ledger.record(
                "solver_options.qtf_calculation",
                True,
                AssumptionSource.ASSUMED_DEFAULT,
                "QTF outcome requires QTF calculation",
                Confidence.LOW,
                reference=f"outcome:{outcome.value}",
                impact=4,
            )
    SolverOptions.model_validate(solver)


def _resolve_inertia(
    data: dict[str, Any],
    dims: PrincipalDimensions | None,
    inputs: ResolverInputs,
    config: ResolverConfig,
    hull_lookup: Any,
    ledger: AssumptionLedger,
) -> None:
    from digitalmodel.hydrodynamics.diffraction.parametric_spec_generator import (
        estimate_cog_from_dimensions,
        estimate_radii_of_gyration_from_dimensions,
    )

    vessel = _nested(data, "vessel")
    inertia = _nested(vessel, "inertia")
    # Treat YAML null the same as omission for optional template fields.
    inertia = vessel["inertia"] = {k: v for k, v in inertia.items() if v is not None}
    inertia.setdefault("mode", inputs.inertia_mode)
    missing = _missing_explicit_inertia(inertia)
    if missing and not inputs.estimate_inertia:
        raise MissingInertiaError(missing)
    if missing:
        metadata = _nested(data, "metadata")
        tags = metadata.get("tags", [])
        if not isinstance(tags, list):
            raise ValueError("metadata.tags must be a list")
        if INERTIA_ESTIMATE_TAG not in tags:
            metadata["tags"] = [*tags, INERTIA_ESTIMATE_TAG]
    if missing and dims is None:
        geometry = _nested(vessel, "geometry")
        dims = _derive_dimensions_from_mesh(
            geometry["mesh_file"], geometry, ledger, inputs.displacement_t
        )

    if "mass" not in inertia:
        # Only consult the hull lookup when mass actually needs resolving, so a
        # user-supplied mass never triggers a spurious DATABASE_LOOKUP record
        # (keeps the "detailed run -> empty ledger" contract intact even when
        # dimensions happen to also be supplied).
        # The spec's density (resolved by _resolve_environment, which runs
        # first), not the config default: a fresh-water spec must not get a
        # seawater mass. Read it through EnvironmentSpec so a density written
        # as text ("1.025e3", which PyYAML leaves as a string) is coerced the
        # same way the final spec will carry it.
        rho = validate.positive(
            "environment.water_density",
            EnvironmentSpec.model_validate(data["environment"]).water_density,
        )
        lookup_values = _lookup_values(dims, hull_lookup, config, ledger, rho)
        mass, source, confidence, reference, basis = _mass_from_sources(
            dims, lookup_values, config, rho
        )
        inertia["mass"] = mass
        ledger.record(
            "vessel.inertia.mass",
            mass,
            source,
            "uncited estimate: " + basis,
            confidence,
            reference=reference,
            impact=5,
        )
    if "centre_of_gravity" not in inertia:
        if dims is None:
            raise ValueError("dimensions are required to estimate centre_of_gravity")
        cog = estimate_cog_from_dimensions(dims)
        inertia["centre_of_gravity"] = cog
        ledger.record(
            "vessel.inertia.centre_of_gravity",
            cog,
            AssumptionSource.ESTIMATED_FROM_DATA,
            "uncited estimate: Empirical CoG from principal dimensions",
            Confidence.MEDIUM,
            reference="estimate_cog_from_dimensions",
            impact=5,
        )
    if inertia["mode"] == "free_floating" and "radii_of_gyration" not in inertia:
        if dims is None:
            raise ValueError("dimensions are required to estimate radii_of_gyration")
        radii = estimate_radii_of_gyration_from_dimensions(dims)
        inertia["radii_of_gyration"] = radii
        ledger.record(
            "vessel.inertia.radii_of_gyration",
            radii,
            AssumptionSource.ESTIMATED_FROM_DATA,
            "uncited estimate: Empirical radii from principal dimensions",
            Confidence.MEDIUM,
            reference="estimate_radii_of_gyration_from_dimensions",
            impact=5,
        )
    if (
        inertia["mode"] == "explicit"
        and "radii_of_gyration" not in inertia
        and "inertia_tensor" not in inertia
    ):
        if dims is None:
            raise ValueError("dimensions are required to estimate inertia_tensor")
        radii = estimate_radii_of_gyration_from_dimensions(dims)
        mass = inertia["mass"]
        inertia["inertia_tensor"] = {
            "Ixx": mass * radii[0] ** 2,
            "Iyy": mass * radii[1] ** 2,
            "Izz": mass * radii[2] ** 2,
            "Ixy": 0.0,
            "Ixz": 0.0,
            "Iyz": 0.0,
        }
        # Radii of gyration are defined about the centre of mass, so the
        # estimated diagonal tensor is CG-relative. Label it accordingly
        # instead of inheriting the schema default ("body_origin"), which
        # would mis-state the reference point whenever the CoG is offset.
        inertia["inertia_tensor_origin"] = "centre_of_mass"
        ledger.record(
            "vessel.inertia.inertia_tensor",
            inertia["inertia_tensor"],
            AssumptionSource.ESTIMATED_FROM_DATA,
            "uncited estimate: Diagonal inertia tensor estimated from empirical radii",
            Confidence.MEDIUM,
            reference="estimate_radii_of_gyration_from_dimensions",
            impact=5,
        )
    if inertia["mode"] == "free_floating" and "cog_z" not in inertia:
        cog = inertia["centre_of_gravity"]
        if not isinstance(cog, (tuple, list)) or len(cog) != 3:
            raise ValueError("centre_of_gravity must have three coordinates")
        inertia["cog_z"] = cog[2]
        prefix = "uncited estimate: " if "vessel.inertia.centre_of_gravity" in missing else ""
        ledger.record(
            "vessel.inertia.cog_z",
            inertia["cog_z"],
            AssumptionSource.ESTIMATED_FROM_DATA,
            prefix + "Derived from centre_of_gravity z coordinate",
            Confidence.MEDIUM,
            reference="centre_of_gravity",
            impact=3,
        )
    VesselInertia.model_validate(inertia)
    VesselSpec.model_validate(vessel)


def _missing_explicit_inertia(inertia: dict[str, Any]) -> list[str]:
    missing = [
        f"vessel.inertia.{key}" for key in ("mass", "centre_of_gravity")
        if inertia.get(key) is None
    ]
    if inertia.get("radii_of_gyration") is None:
        if inertia["mode"] == "free_floating":
            missing.append("vessel.inertia.radii_of_gyration")
        elif inertia.get("inertia_tensor") is None:
            missing.append("vessel.inertia.radii_of_gyration or inertia_tensor")
    return missing


def _lookup_values(
    dims: PrincipalDimensions | None,
    hull_lookup: Any,
    config: ResolverConfig,
    ledger: AssumptionLedger,
    rho: float,
) -> dict[str, Any] | None:
    """Mass from the nearest hull, or None to fall through to the estimate.

    ``rho`` is the spec's water density in kg/m^3 (finite, > 0); ``dims`` has
    passed PrincipalDimensions validation (finite, > 0, Cb in (0, 1]).

    Built-in hulls (source ``builtin``) carry an assumed block coefficient, so
    their mass is that Cb times rho times the *target* L x B x T; the result never
    exceeds the target's own box. A built-in without a Cb (a semi-submersible,
    whose L x B x T box encloses open water) has no mass to give: the caller must
    supply displacement_t or block_coefficient, otherwise MissingInertiaError.
    Other records give their displacement unscaled, as before.
    """
    rho = validate.positive("water_density", rho)
    if dims is None:
        return None
    from digitalmodel.hydrodynamics.hull_library.lookup import (
        HullLookup,
        HullLookupTarget,
    )

    lookup = hull_lookup or HullLookup()
    match = lookup.get_hull_form(
        HullLookupTarget(
            loa_m=dims.length,
            beam_m=dims.beam,
            draft_m=dims.draft,
            displacement_t=dims.displacement_t,
        )
    )
    if match.similarity_score < config.near_thresh:
        return None
    confidence = (
        Confidence.HIGH
        if match.similarity_score >= config.exact_thresh
        else Confidence.MEDIUM
    )
    entry = match.matched_entry
    displacement_t = _entry_value(entry, "displacement_t")
    builtin = match.source == "builtin"
    cb = _entry_value(entry, "block_coefficient") if builtin else None
    if displacement_t is None:
        if builtin and dims.displacement_t is None and dims.block_coefficient is None:
            raise MissingInertiaError(
                ["vessel.inertia.mass"],
                f"The nearest built-in hull {match.hull_id} is a semi-submersible: "
                "its L x B x T box encloses open water, so no box-based mass "
                "estimate applies. Supply dimensions.displacement_t, "
                "dimensions.block_coefficient or vessel.inertia.mass.",
            )
        return None
    ledger.record(
        "vessel.hull_lookup",
        match.hull_id,
        AssumptionSource.DATABASE_LOOKUP,
        f"Nearest hull similarity {match.similarity_score:.3f}",
        confidence,
        reference=match.hull_id,
        impact=2,
    )
    if builtin and cb is not None:
        return {
            "mass": float(cb) * rho * dims.length * dims.beam * dims.draft,
            "confidence": confidence,
            "reference": match.hull_id,
            "basis": (
                f"Mass = assumed Cb {float(cb):g} of built-in hull {match.hull_id} "
                "x water density x target L x B x T"
            ),
        }
    return {
        "mass": float(displacement_t) * 1000.0,
        "confidence": confidence,
        "reference": match.hull_id,
        "basis": "Mass from gated nearest-neighbour hull lookup",
    }


def _mass_from_sources(
    dims: PrincipalDimensions | None,
    lookup_values: dict[str, Any] | None,
    config: ResolverConfig,
    rho: float,
) -> tuple[float, AssumptionSource, Confidence, str | None, str]:
    """Mass in kg; ``rho`` is the spec's water density (kg/m^3, finite, > 0).

    The supplied-Cb route uses ``rho``; the 0.65 fallback estimate keeps the
    config density, as on main.
    """
    rho = validate.positive("water_density", rho)
    # A displacement or Cb the caller supplied wins over any hull record.
    if dims is not None and dims.displacement_t is not None:
        return (
            float(dims.displacement_t) * 1000.0,
            AssumptionSource.USER_SUPPLIED,
            Confidence.HIGH,
            "dimensions.displacement_t",
            "Mass from supplied displacement_t",
        )
    if dims is not None and dims.block_coefficient is not None:
        return (
            dims.block_coefficient * rho
            * dims.length * dims.beam * dims.draft,
            AssumptionSource.ESTIMATED_FROM_DATA,
            Confidence.MEDIUM,
            "dimensions.block_coefficient",
            "Mass = supplied Cb x water density x L x B x T",
        )
    if lookup_values is not None:
        return (
            lookup_values["mass"],
            AssumptionSource.DATABASE_LOOKUP,
            lookup_values["confidence"],
            lookup_values["reference"],
            lookup_values["basis"],
        )
    if dims is None:
        raise ValueError("dimensions are required to estimate mass")
    from digitalmodel.hydrodynamics.diffraction.parametric_spec_generator import (
        estimate_mass_from_dimensions,
    )

    return (
        estimate_mass_from_dimensions(dims, config.water_density),
        AssumptionSource.ESTIMATED_FROM_DATA,
        Confidence.MEDIUM,
        "estimate_mass_from_dimensions",
        "Empirical mass from principal dimensions",
    )


def _derive_dimensions_from_mesh(
    mesh_file: str,
    geometry: dict[str, Any],
    ledger: AssumptionLedger,
    displacement_t: float | None = None,
) -> PrincipalDimensions:
    """Derive metre dimensions from finite vertices in declared mesh units.

    Waterline is a finite height in metres. Optional displacement is a
    positive finite mass in tonnes, checked by PrincipalDimensions.
    """
    units = geometry.get("length_units", "m")
    symmetry = SymmetryType(geometry.get("symmetry", SymmetryType.NONE.value))
    waterline = validate.finite("waterline_z", geometry.get("waterline_z", 0.0))
    factor = _unit_factor(units)
    points = _read_mesh_points(Path(mesh_file))
    if not points:
        raise ValueError(f"Cannot derive dimensions: no vertices in {mesh_file}")
    coordinates = validate.finite_values("mesh vertices", points) * factor
    xs, ys, zs = (coordinates[:, axis].tolist() for axis in range(3))
    # Reflect the stored panels before taking the bounding box (WAMIT
    # manual section 6.1: ISX mirrors about x = 0, ISY about y = 0), so a
    # hull clear of the plane spans both images and the gap between them.
    if symmetry in (SymmetryType.YZ, SymmetryType.XZ_YZ):
        xs = xs + [-x for x in xs]
    if symmetry in (SymmetryType.XZ, SymmetryType.XZ_YZ):
        ys = ys + [-y for y in ys]
    loa = max(xs) - min(xs)
    beam = max(ys) - min(ys)
    submerged = [z for z in zs if z <= waterline + 1e-9]
    if not submerged:
        raise ValueError("Cannot derive draft: mesh has no vertices below waterline_z")
    draft = waterline - min(submerged)
    if loa <= 0 or beam <= 0 or draft <= 0:
        raise ValueError(
            "Cannot derive positive dimensions from mesh; supply dimensions"
        )
    dims = PrincipalDimensions(loa=loa, beam=beam, draft=draft, displacement_t=displacement_t)
    ledger.record(
        "vessel.principal_dimensions",
        dims.model_dump(mode="json", exclude_none=True),
        AssumptionSource.ESTIMATED_FROM_DATA,
        "Derived from mesh bounding box with units, symmetry, and waterline",
        Confidence.MEDIUM,
        reference=str(mesh_file),
        impact=5,
    )
    return dims


def _gdf_data(path: Path):
    """Keep the legacy XYZ point-list input distinct from a panel file."""
    from .mesh_preflight import read_gdf_panels

    with path.open(encoding="utf-8") as stream:
        if all(len(line.split()) == 3 for line in stream
               if line.strip() and not line.lstrip().startswith("#")):
            return None
    return read_gdf_panels(path)


def _read_mesh_points(path: Path) -> list[tuple[float, float, float]]:
    if not path.exists():
        raise ValueError(f"Cannot derive dimensions: mesh file not found: {path}")
    suffix = path.suffix.lower()
    if suffix == ".obj":
        return _read_obj_points(path)
    if suffix == ".gdf":
        panel_data = _gdf_data(path)
        if panel_data is not None:
            return panel_data[1].reshape(-1, 3).tolist()
    if suffix in {".gdf", ".dat", ".stl", ""}:
        return _read_numeric_triplets(path)
    raise ValueError(
        f"Cannot derive dimensions from unsupported mesh format '{suffix}'"
    )


def _read_obj_points(path: Path) -> list[tuple[float, float, float]]:
    points = []
    for line in path.read_text(encoding="utf-8").splitlines():
        parts = line.split()
        if len(parts) >= 4 and parts[0] == "v":
            points.append((float(parts[1]), float(parts[2]), float(parts[3])))
    return points


def _read_numeric_triplets(path: Path) -> list[tuple[float, float, float]]:
    points = []
    for line in path.read_text(encoding="utf-8").splitlines():
        if line.lstrip().startswith("#"):
            continue
        parts = line.replace(",", " ").split()
        if len(parts) != 3:
            continue
        try:
            points.append((float(parts[0]), float(parts[1]), float(parts[2])))
        except ValueError:
            continue
    return points


def _unit_factor(units: str) -> float:
    normalised = units.lower()
    factors = {
        "m": 1.0,
        "meter": 1.0,
        "meters": 1.0,
        "metre": 1.0,
        "metres": 1.0,
        "ft": 0.3048,
        "feet": 0.3048,
        "foot": 0.3048,
        "mm": 0.001,
        "cm": 0.01,
    }
    if normalised not in factors:
        raise ValueError(f"Cannot derive dimensions: unknown length_units '{units}'")
    return factors[normalised]


def _mesh_format_from_path(path: str) -> str:
    suffix = Path(path).suffix.lower().lstrip(".")
    try:
        return MeshFormatType(suffix).value
    except ValueError:
        return MeshFormatType.AUTO.value


def _entry_value(entry: Any, key: str) -> Any:
    if isinstance(entry, dict):
        return entry.get(key)
    return getattr(entry, key, None)


def _nested(data: dict[str, Any], *keys: str) -> dict[str, Any]:
    current = data
    for key in keys:
        value = current.setdefault(key, {})
        if not isinstance(value, dict):
            raise ValueError(f"{'.'.join(keys)} must be a mapping")
        current = value
    return current


def _deep_copy(data: dict[str, Any]) -> dict[str, Any]:
    return {
        key: _deep_copy(value) if isinstance(value, dict) else value
        for key, value in data.items()
    }


__all__ = [
    "MissingInertiaError",
    "INERTIA_ESTIMATE_TAG",
    "ASSUMPTION_CONTROLLED_FIELDS",
    "OUTCOME_DESCRIPTIONS",
    "OUTCOME_REQUIREMENTS",
    "OUTCOME_SOLVE_TYPE",
    "QTF_OUTCOMES",
    "Outcome",
    "PrincipalDimensions",
    "ResolverConfig",
    "ResolverInputs",
    "resolve",
]
