"""Environment models for marine conditions."""

from __future__ import annotations

from typing import Any

from pydantic import (
    BaseModel,
    ConfigDict,
    Field,
    SerializationInfo,
    SerializerFunctionWrapHandler,
    field_validator,
    model_serializer,
    model_validator,
)

from digitalmodel.common import validate


class Water(BaseModel):
    """
    Water properties for the marine environment.

    Attributes:
        depth: Water depth in meters. Must be positive.
        density: Seawater density in te/m3. Typical range: 1.02-1.03.
            Some OrcaFlex models use non-standard values (e.g. model-scale
            density, air density for in-air models).
    """

    depth: float = Field(..., gt=0, description="Water depth (m)")
    density: float = Field(
        default=1.025,
        gt=0,
        description="Fluid density (te/m3), typical seawater 1.025",
    )


class SeabedStiffness(BaseModel):
    """
    Seabed soil stiffness parameters.

    Attributes:
        normal: Normal (vertical) stiffness in kN/m/m2.
        shear: Shear (lateral) stiffness in kN/m/m2.
    """

    normal: float = Field(default=0, ge=0, description="Normal stiffness (kN/m/m2)")
    shear: float = Field(default=0, ge=0, description="Shear stiffness (kN/m/m2)")

    @field_validator("normal", "shear", mode="before")
    @classmethod
    def _coerce_none_to_zero(cls, v: Any) -> float:
        """Treat YAML null (~) as 0 for stiffness fields."""
        return 0 if v is None else v


NONLINEAR_MODEL = "Nonlinear soil model"
# OrcaFlex SI units: m, te, kN. NonlinearSoil holds kPa, kPa/m and te/m3.
_SI_SOIL_UNITS = {"LengthUnits": "m", "MassUnits": "te", "ForceUnits": "kN"}


def require_si_soil_units(general: Any) -> None:
    """Refuse nonlinear soil values in a model whose units are not kN, m, te.

    Accepted domain: ``None`` or an empty mapping (the generator writes SI),
    ``UnitsSystem: SI``, or ``UnitsSystem: User`` with LengthUnits ``m``,
    MassUnits ``te`` and ForceUnits ``kN`` all stated. Any other unit system,
    a missing or non-text unit, or a non-mapping input raises ValueError: no
    unit conversion is applied, so a value would otherwise be written or read
    in the wrong units (e.g. kPa read as Pa with ForceUnits N).
    """
    if general is None:
        return
    if not isinstance(general, dict):
        raise ValueError("General properties must be a mapping")
    system = general.get("UnitsSystem", "SI")
    if system == "SI":
        return
    if system != "User":
        raise ValueError(f"nonlinear_soil requires SI units (kN, m, te); UnitsSystem is {system!r}")
    for key, unit in _SI_SOIL_UNITS.items():
        if general.get(key) != unit:
            raise ValueError(
                f"nonlinear_soil requires {key} {unit!r}; the model has {general.get(key)!r} "
                "and no unit conversion is applied"
            )


class NonlinearSoil(BaseModel):
    """OrcaFlex 11.6b SI keys from docs/domains/orcaflex/risers/production/scr.yml,
    Environment, lines 156-167. Assumed SI mapping of Randolph and Quiggin
    (2009), OMAE2009-79259, Eqs (1)-(15). No solver defaults inferred.
    """

    model_config = ConfigDict(strict=True, extra="forbid", allow_inf_nan=False)
    su_mudline_kpa: float = Field(ge=0, serialization_alias="SoilShearStrengthAtMudline")
    su_gradient_kpa_per_m: float = Field(ge=0, serialization_alias="SoilShearStrengthGradient")
    density_te_m3: float = Field(gt=0, serialization_alias="SoilDensity")
    a: float = Field(gt=0, serialization_alias="SoilPenetrationResistanceParama")
    b: float = Field(gt=0, serialization_alias="SoilPenetrationResistanceParamb")
    f_b: float = Field(ge=0, serialization_alias="SoilBuoyancyFactor")
    k_max: float = Field(gt=0, serialization_alias="SoilNormalisedMaximumStiffness")
    f_suc: float = Field(ge=0, le=1, serialization_alias="SoilSuctionResistanceRatio")
    lambda_suc: float = Field(gt=0, serialization_alias="SoilNormalisedSuctionDecayDistance")
    lambda_rep: float = Field(ge=0, serialization_alias="SoilRepenetrationOffsetAfterUplift")

    @field_validator("*", mode="before")
    @classmethod
    def _scalar(cls, value: Any) -> float:
        try:
            return validate.finite("nonlinear soil parameter", value)
        except TypeError as exc:
            raise ValueError(str(exc)) from exc

    @model_validator(mode="after")
    def _strength(self) -> NonlinearSoil:
        if self.su_mudline_kpa == self.su_gradient_kpa_per_m == 0:
            raise ValueError("nonlinear soil shear strength cannot be identically zero")
        return self


class Seabed(BaseModel):
    """
    Seabed properties including slope and soil characteristics.

    Attributes:
        slope: Seabed slope in degrees. Range: [-90, 90].
        stiffness: Soil stiffness parameters (normal and shear).
        friction_coefficient: Lateral friction coefficient of the pipeline line
            types. None keeps the line-type default of 0.5. Riser and mooring
            lines have their own ``seabed_lateral_friction``.
    """

    slope: float = Field(default=0, ge=-90, le=90, description="Seabed slope (degrees)")
    stiffness: SeabedStiffness = Field(..., description="Soil stiffness parameters")
    nonlinear_soil: NonlinearSoil | None = Field(
        default=None, description="Nonlinear soil model (None: elastic seabed)",
    )
    friction_coefficient: float | None = Field(
        default=None, ge=0, le=1.5,
        description="Pipeline seabed lateral friction (None: line-type default 0.5)",
    )

    @model_validator(mode="before")
    @classmethod
    def _nonlinear_inputs(cls, data: Any) -> Any:
        if isinstance(data, dict) and "nonlinear_soil" in data:
            if data["nonlinear_soil"] is None:
                # An elastic seabed's own dump; pydantic < 2.12 writes the key.
                return {k: v for k, v in data.items() if k != "nonlinear_soil"}
            stiffness = data.get("stiffness")
            if isinstance(stiffness, SeabedStiffness):
                stiffness = stiffness.model_dump(exclude_unset=True)
            if not isinstance(stiffness, dict) or "shear" not in stiffness:
                raise ValueError("nonlinear_soil requires explicit shear stiffness")
            for key, value in (("shear", stiffness["shear"]), ("normal", stiffness.get("normal", 0)),
                               ("slope", data.get("slope", 0))):
                try:
                    validate.finite(key, value)
                except TypeError as exc:
                    raise ValueError(str(exc)) from exc
            if stiffness.get("normal", 0) != 0:
                raise ValueError("elastic normal stiffness conflicts with nonlinear_soil")
        return data

    @field_validator("slope", mode="before")
    @classmethod
    def _coerce_none_slope(cls, v: Any) -> float:
        """Treat YAML null (~) as 0 for slope."""
        return 0 if v is None else v

    @model_serializer(mode="wrap")
    def _omit_elastic_soil(self, handler: SerializerFunctionWrapHandler) -> Any:
        """Leave nonlinear_soil out of an elastic seabed's dump, as before the field existed."""
        data = handler(self)
        if isinstance(data, dict) and self.nonlinear_soil is None:
            data.pop("nonlinear_soil", None)
        return data


# Serialization context that keeps an unset JONSWAP gamma in a dump; the
# campaign override helper reads paths from this full shape.
KEEP_UNSET_GAMMA_KEY = "keep_unset_wave_gamma"
KEEP_UNSET_GAMMA = {KEEP_UNSET_GAMMA_KEY: True}

# Spec and OrcaFlex spellings of the wave types the generator writes.
WAVE_TYPE_MAP = {
    "dean_stream": "Dean stream",
    "airy": "Airy",
    "stokes_5th": "Stokes' 5th",
    "cnoidal": "Cnoidal",
    "jonswap": "JONSWAP",
    "pierson_moskowitz": "Pierson-Moskowitz",
    "user_defined": "User defined spectrum",
}

# Regular (deterministic) wave types take WaveHeight + WavePeriod.
DETERMINISTIC_WAVE_TYPES = {
    "Dean stream", "Airy", "Stokes' 5th", "Cnoidal",
    "dean_stream", "airy", "stokes_5th", "cnoidal",
}

# Spectral wave types take WaveHs + WaveTp or WaveTz.
SPECTRAL_WAVE_TYPES = {
    "JONSWAP", "Pierson-Moskowitz", "Torsethaugen", "Ochi-Hubble",
    "jonswap", "pierson_moskowitz",
}

# The spellings above, without regard to case or to "_" against a space.
_WAVE_TYPES_BY_KEY = {
    name.casefold().replace("_", " "): WAVE_TYPE_MAP.get(name, name)
    for name in (
        *WAVE_TYPE_MAP, *WAVE_TYPE_MAP.values(),
        *sorted(DETERMINISTIC_WAVE_TYPES), *sorted(SPECTRAL_WAVE_TYPES),
    )
}


def native_wave_type(name: str) -> str:
    """OrcaFlex name of a wave type; an unknown name is returned unchanged."""
    return _WAVE_TYPES_BY_KEY.get(name.strip().casefold().replace("_", " "), name)


class WaveTrain(BaseModel):
    """Single wave train specification.

    The period field depends on the wave type (#4954):

    - Regular waves (Airy, Dean stream, Stokes' 5th, cnoidal) take ``period``,
      written as ``WavePeriod``.
    - Spectral waves (JONSWAP, Pierson-Moskowitz, Torsethaugen, Ochi-Hubble)
      take exactly one of ``tp`` (spectral peak period, written as ``WaveTp``)
      or ``tz`` (mean zero-crossing period, written as ``WaveTz``). A bare
      ``period`` is refused for them: it was documented as Tp and written as
      Tz, and for a JONSWAP spectrum with gamma 3.3 Tz is 0.78 Tp.

    Attributes:
        name: Display name for this wave train.
        type: Wave theory type (dean_stream, airy, jonswap, etc.).
        height: Significant wave height Hs (m) or deterministic height.
        period: Regular-wave period (s). None: 8 s for a regular wave.
        tp: Spectral peak period Tp (s), spectral waves only.
        tz: Spectral mean zero-crossing period Tz (s), spectral waves only.
        direction: Wave direction in degrees from North, going to.
        phase: Wave phase in degrees. Must be 0 — non-zero phase is not
            emitted by the EnvironmentBuilder (there is no phase →
            WaveTimeOrigin mapping), so accepting it would silently drop it
            from the generated model. Control train phasing via
            ``environment.raw_properties['WaveTrains'][i]['WaveTimeOrigin']``.
        gamma: JONSWAP gamma parameter (default 3.3).
    """

    name: str = "Wave 1"
    type: str = Field(default="airy", description="Wave theory type")
    height: float = Field(default=0, ge=0, description="Wave height Hs (m)")
    period: float | None = Field(
        default=None, gt=0, description="Regular-wave period (s); None: 8 s"
    )
    tp: float | None = Field(
        default=None, gt=0, description="Spectral peak period Tp (s)"
    )
    tz: float | None = Field(
        default=None, gt=0, description="Spectral zero-crossing period Tz (s)"
    )
    direction: float = Field(
        default=0, description="Wave direction (deg from North)"
    )
    phase: float = Field(
        default=0, ge=0, lt=360,
        description="Wave phase (deg); must be 0 — see class docstring",
    )
    gamma: float = Field(
        default=3.3, gt=1, le=7, description="JONSWAP gamma (typically 1-7)"
    )

    @field_validator("gamma", mode="before")
    @classmethod
    def _gamma_scalar(cls, value: Any) -> float:
        """Accept a real gamma in (1, 7]; refuse text, bool, time and complex values."""
        try:
            return validate.in_range("gamma", value, 1, 7, low_inclusive=False)
        except TypeError as exc:
            raise ValueError(str(exc)) from exc

    @model_serializer(mode="wrap")
    def _preserve_gamma_override(
        self, handler: SerializerFunctionWrapHandler, info: SerializationInfo
    ) -> Any:
        """Keep the default from overriding a raw JONSWAP gamma after reload.

        A dump with ``context=KEEP_UNSET_GAMMA`` keeps the unset gamma, so
        dotted-path campaign overrides can still find ``trains.N.gamma``.
        """
        data = handler(self)
        context = info.context if isinstance(info.context, dict) else {}
        if (
            isinstance(data, dict)
            and not context.get(KEEP_UNSET_GAMMA_KEY)
            and native_wave_type(self.type) == "JONSWAP"
            and "gamma" not in self.model_fields_set
        ):
            data.pop("gamma", None)
        return data

    @property
    def is_spectral(self) -> bool:
        """True for a spectral wave type (JONSWAP, Pierson-Moskowitz, ...)."""
        return native_wave_type(self.type) in SPECTRAL_WAVE_TYPES

    @property
    def is_regular(self) -> bool:
        """True for a regular (deterministic) wave type."""
        return native_wave_type(self.type) in DETERMINISTIC_WAVE_TYPES

    @property
    def regular_period(self) -> float:
        """Period written as WavePeriod for a regular wave (default 8 s)."""
        return 8 if self.period is None else self.period

    @model_validator(mode="after")
    def _period_matches_wave_type(self) -> "WaveTrain":
        """Spectral waves take tp or tz; regular waves take period (#4954)."""
        if self.is_spectral:
            if self.period is not None:
                raise ValueError(
                    f"wave train {self.name!r}: a spectral wave ({self.type}) takes "
                    "'tp' (peak period, written as WaveTp) or 'tz' (mean "
                    "zero-crossing period, written as WaveTz), not a bare "
                    f"'period' ({self.period} s). The two differ: for JONSWAP "
                    "with gamma 3.3, Tz = 0.78 Tp. State which one the value is."
                )
            if self.tp is not None and self.tz is not None:
                raise ValueError(
                    f"wave train {self.name!r}: give 'tp' or 'tz', not both; "
                    "OrcaFlex derives one from the other and the spectrum shape"
                )
        elif self.tp is not None or self.tz is not None:
            raise ValueError(
                f"wave train {self.name!r}: 'tp' and 'tz' apply to spectral waves "
                f"only; wave type {self.type!r} takes 'period'"
            )
        return self

    @field_validator("type")
    @classmethod
    def _reject_no_waves(cls, value: str) -> str:
        """Still water uses zero-height Airy, not a native No waves enum."""
        if value.strip().casefold() == "no waves":
            raise ValueError("No waves is not a native wave type; use zero-height Airy")
        return value

    @field_validator("direction", mode="before")
    @classmethod
    def _normalize_direction(cls, v: Any) -> float:
        """Normalize direction to [0, 360)."""
        if v is None:
            return 0
        return float(v) % 360

    @model_validator(mode="after")
    def _reject_unsupported_phase(self) -> "WaveTrain":
        """Fail loud on non-zero phase instead of silently dropping it.

        EnvironmentBuilder._build_wave_trains never reads ``phase`` — the
        generated WaveTrains carry WaveTimeOrigin: 0 regardless — so a model
        built from ``phase: 90`` would be byte-identical to ``phase: 0``.
        Until a grounded phase → WaveTimeOrigin conversion is implemented,
        reject the value rather than mislead users.
        """
        if self.phase != 0:
            raise ValueError(
                f"WaveTrain.phase={self.phase} is not supported: the environment "
                "builder does not emit a phase property, so a non-zero phase "
                "would be silently ignored in the generated model. Set phase to "
                "0 and control wave-train phasing via "
                "environment.raw_properties['WaveTrains'][i]['WaveTimeOrigin']."
            )
        return self


class Waves(BaseModel):
    """Wave specification supporting single or multiple wave trains.

    Backward compatible: single-train specs using flat fields (type, height,
    period, etc.) are auto-wrapped into ``trains[0]``.  Multi-train specs
    use the ``trains`` list directly.

    Properties ``type``, ``height``, ``period``, ``direction``, ``phase``,
    and ``gamma`` delegate to ``trains[0]`` so existing code that reads
    ``waves.height`` continues to work unchanged.
    """

    trains: list[WaveTrain] = Field(
        default_factory=lambda: [WaveTrain()],
        description="Wave trains",
    )

    @model_validator(mode="before")
    @classmethod
    def _compat_single_train(cls, data: Any) -> Any:
        """If flat fields provided without trains, wrap into trains[0]."""
        if isinstance(data, dict) and "trains" not in data:
            flat_keys = {
                "type", "height", "period", "tp", "tz", "direction", "phase",
                "gamma", "name",
            }
            train_fields = {k: data.pop(k) for k in list(data) if k in flat_keys}
            if train_fields:
                data["trains"] = [train_fields]
        return data

    # ------------------------------------------------------------------
    # Backward-compat properties — delegate to trains[0]
    # ------------------------------------------------------------------
    @property
    def type(self) -> str:
        """Wave theory type of the primary train."""
        return self.trains[0].type if self.trains else "airy"

    @property
    def height(self) -> float:
        """Wave height of the primary train (m)."""
        return self.trains[0].height if self.trains else 0

    @property
    def period(self) -> float | None:
        """Regular-wave period of the primary train (s); None for spectral."""
        if not self.trains:
            return 8
        return self.trains[0].regular_period if self.trains[0].is_regular else self.trains[0].period

    @property
    def tp(self) -> float | None:
        """Spectral peak period Tp of the primary train (s), when given."""
        return self.trains[0].tp if self.trains else None

    @property
    def tz(self) -> float | None:
        """Spectral zero-crossing period Tz of the primary train (s), when given."""
        return self.trains[0].tz if self.trains else None

    @property
    def direction(self) -> float:
        """Wave direction of the primary train (deg)."""
        return self.trains[0].direction if self.trains else 0

    @property
    def phase(self) -> float:
        """Wave phase of the primary train (deg)."""
        return self.trains[0].phase if self.trains else 0

    @property
    def gamma(self) -> float:
        """JONSWAP gamma of the primary train."""
        return self.trains[0].gamma if self.trains else 3.3



class CurrentProfile(BaseModel):
    """
    Current profile point at a specific depth.

    Attributes:
        depth: Depth below water surface (m). Positive downward.
        factor: Current speed factor at this depth (fraction of surface speed).
    """

    depth: float = Field(..., ge=0, description="Depth below surface (m)")
    factor: float = Field(..., ge=0, description="Speed factor (fraction of surface speed)")


class Current(BaseModel):
    """
    Current specification for environmental loading.

    Attributes:
        speed: Surface current speed (m/s).
        direction: Current direction in degrees from North, going to.
        profile: Depth-varying current profile as [[depth, factor], ...].
    """

    speed: float = Field(default=0, ge=0, description="Surface current speed (m/s)")
    direction: float = Field(
        default=0, description="Current direction (deg from North)"
    )
    profile: list[list[float]] = Field(
        default_factory=lambda: [[0, 1.0]],
        description="Current profile [[depth, factor], ...]",
    )

    @field_validator("direction", mode="before")
    @classmethod
    def _normalize_direction(cls, v: Any) -> float:
        """Normalize direction to [0, 360)."""
        if v is None:
            return 0
        return float(v) % 360

    @field_validator("speed")
    @classmethod
    def validate_speed(cls, v: float) -> float:
        """Validate current speed is physically reasonable."""
        if v > 5:
            raise ValueError(
                f"Current speed {v} m/s exceeds maximum reasonable value of 5 m/s"
            )
        return v

    @field_validator("profile")
    @classmethod
    def validate_profile(cls, v: list[list[float]]) -> list[list[float]]:
        """Validate current profile structure and values."""
        if not v:
            return [[0, 1.0]]

        for i, point in enumerate(v):
            if len(point) != 2:
                raise ValueError(
                    f"Profile point {i} must have exactly 2 values [depth, factor], got {len(point)}"
                )
            depth, factor = point
            if depth < 0:
                raise ValueError(f"Profile depth at point {i} must be >= 0, got {depth}")
            if factor < 0:
                raise ValueError(
                    f"Profile factor at point {i} must be >= 0, got {factor}"
                )

        # Check depths are monotonically increasing
        depths = [p[0] for p in v]
        if depths != sorted(depths):
            raise ValueError("Profile depths must be monotonically increasing")

        return v


class Wind(BaseModel):
    """
    Wind specification for environmental loading.

    Attributes:
        speed: Wind speed at reference height (m/s).
        direction: Wind direction in degrees from North, going to.
        reference_height: Height at which wind speed is specified (m).
    """

    speed: float = Field(default=0, ge=0, description="Wind speed (m/s)")
    direction: float = Field(
        default=0, description="Wind direction (deg from North)"
    )
    reference_height: float = Field(
        default=10, gt=0, description="Reference height (m)"
    )

    @field_validator("direction", mode="before")
    @classmethod
    def _normalize_direction(cls, v: Any) -> float:
        """Normalize direction to [0, 360)."""
        if v is None:
            return 0
        return float(v) % 360

    @field_validator("speed")
    @classmethod
    def validate_speed(cls, v: float) -> float:
        """Validate wind speed is physically reasonable."""
        if v > 80:
            raise ValueError(
                f"Wind speed {v} m/s exceeds maximum reasonable value of 80 m/s"
            )
        return v


class Environment(BaseModel):
    """
    Complete environmental specification for the model.

    Contains all environmental parameters including water properties,
    seabed characteristics, and metocean conditions (waves, current, wind).

    The ``raw_properties`` dict captures ALL raw OrcaFlex Environment
    properties from a monolithic YAML during extraction.  The
    EnvironmentBuilder uses this as a base layer, overlaying spec-derived
    values on top.  This ensures round-trip fidelity for properties not
    captured by the typed schema fields.
    """

    water: Water = Field(..., description="Water properties")
    seabed: Seabed = Field(..., description="Seabed properties")
    waves: Waves = Field(default_factory=Waves, description="Wave specification")
    current: Current = Field(default_factory=Current, description="Current specification")
    wind: Wind = Field(default_factory=Wind, description="Wind specification")
    raw_properties: dict[str, Any] = Field(
        default_factory=dict,
        description="Pass-through raw OrcaFlex Environment properties for round-trip fidelity",
    )
