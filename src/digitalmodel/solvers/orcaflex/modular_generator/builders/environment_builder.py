# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""Builder for the Environment section of OrcaFlex models."""

from collections import Counter, defaultdict
from typing import Any

from digitalmodel.common import validate

from ...yaml_utils import model_direction
from .base import BaseBuilder
from .registry import BuilderRegistry


# The wave-type tables moved to the schema so it can tell spectral from regular
# waves (#4954).
from ..schema.environment import (
    DETERMINISTIC_WAVE_TYPES as _DETERMINISTIC_WAVE_TYPES,
    SPECTRAL_WAVE_TYPES as _SPECTRAL_WAVE_TYPES,
    NONLINEAR_MODEL,
    require_si_soil_units,
    WAVE_TYPE_MAP,  # noqa: F401  (kept importable from this module)
    native_wave_type as _native_wave_type,
)


@BuilderRegistry.register("03_environment.yml", order=30)
class EnvironmentBuilder(BaseBuilder):
    """Builds the Environment section of the OrcaFlex model.

    Uses hardcoded safe defaults as the base layer, then overlays
    spec-derived values (water depth, density, wave params, current, wind).

    Note:
        Raw pass-through of monolithic Environment properties was tested
        but causes "Change not allowed" errors due to OrcaFlex mode-dependent
        dormant properties.  The ``raw_properties`` field on the Environment
        schema is preserved for diagnostic use (semantic validation tool)
        but is NOT used by this builder.
    """

    # Default Environment dict used when no raw_properties are available.
    _DEFAULTS: dict[str, Any] = {
        "WaterSurfaceZ": 0,
        "KinematicViscosity": 1.35e-06,
        "SeaTemperature": 10,
        "ReynoldsNumberCalculation": "Flow direction",
        "HorizontalWaterDensityFactor": None,
        "VerticalDensityVariation": "Constant",
        "SeabedType": "Flat",
        "SeabedOrigin": [0, 0],
        "NominalDepth": None,
        "SeabedSlopeDirection": 0,
        "SeabedModel": "Elastic",
        "WaveKinematicsCutoffDepth": "Infinity",
        "WaveCalculationMethod": "Instantaneous position (exact)",
        "WaveCalculationTimeInterval": 0,
        "WaveCalculationSpatialInterval": 0,
        "MultipleCurrentDataCanBeDefined": "No",
        "CurrentModel": "Variation scheme",
        "CurrentRamped": "No",
        "CurrentApplyVerticalStretching": "No",
        "HorizontalCurrentFactor": None,
        "VerticalCurrentVariationMethod": "Interpolated",
        "IncludeVesselWindLoads": "Yes",
        "IncludeLineWindLoads": "Yes",
        "IncludeBuoyWindLoads": "Yes",
        "IncludeBuoyWingWindLoads": "Yes",
        "WindRamping": "From mean",
        "WindType": "Constant",
        "AirDensity": 0.00128,
        "AirSpeedOfSound": 343,
    }

    # Safe properties that can be overlaid from raw_properties without
    # triggering "Change not allowed" errors.  These are mode-independent
    # scalar or list properties that exist regardless of wind/wave type.
    # Seabed/current selectors retain their default positions before dependent fields.
    # Selector-first principle: text data files, Ordering issues:
    # https://www.orcina.com/webhelp/OrcaFlex/Content/html/Textdatafiles.htm
    _SAFE_RAW_OVERLAY_KEYS: tuple[str, ...] = (
        "WaterSurfaceZ",
        "KinematicViscosity",
        "SeaTemperature",
        "ReynoldsNumberCalculation",
        "HorizontalWaterDensityFactor",
        "VerticalDensityVariation",
        "SeabedType",
        "SeabedOrigin",
        "WaterDepth",
        "SeabedSlopeDirection",
        "SeabedSlope",
        "SeabedModel",
        "SeabedNormalStiffness",
        "SeabedShearStiffness",
        "KinematicStretchingMethod",
        "UserSpecifiedRandomWaveSeeds",
        "WaveFrequencySpectrumDiscretisationMethod",
        "WaveKinematicsCutoffDepth",
        "WaveCalculationMethod",
        "WaveCalculationTimeInterval",
        "WaveCalculationSpatialInterval",
        "MultipleCurrentDataCanBeDefined",
        "CurrentModel",
        "CurrentRamped",
        "CurrentApplyVerticalStretching",
        "HorizontalCurrentFactor",
        "VerticalCurrentVariationMethod",
        "IncludeVesselWindLoads",
        "IncludeLineWindLoads",
        "IncludeBuoyWindLoads",
        "IncludeBuoyWingWindLoads",
        "WindRamping",
        "AirDensity",
        "AirSpeedOfSound",
    )

    # Wind-type-dependent properties keyed by WindType value.
    # Only emitted when the detected wind type matches.
    # WindType retains its default position before dependent fields; the source
    # order below retains full-field format before filename. Ordering principle:
    # https://www.orcina.com/webhelp/OrcaFlex/Content/html/Textdatafiles.htm
    _WIND_TYPE_PROPS: dict[str, tuple[str, ...]] = {
        "API spectrum": (
            "VerticalWindVariationFactor",
            "WindSpectrumElevation",
            "WindSpectrumFMin",
            "WindSpectrumFMax",
            "WindTimeOrigin",
            "WindSeed",
            "NumberOfWindComponents",
        ),
        "NPD spectrum": (
            "VerticalWindVariationFactor",
            "WindSpectrumElevation",
            "WindSpectrumFMin",
            "WindSpectrumFMax",
            "WindTimeOrigin",
            "WindSeed",
            "NumberOfWindComponents",
        ),
        "ESDU spectrum": (
            "VerticalWindVariationFactor",
            "WindSpectrumElevation",
            "WindSpectrumFMin",
            "WindSpectrumFMax",
            "WindTimeOrigin",
            "WindSeed",
            "NumberOfWindComponents",
        ),
        "Full field": (
            "WindFullFieldFormat",
            "WindFullFieldTurbSimFileName",
            "WindTimeOrigin",
            "WindOrigin",
        ),
    }

    # Wind types where WindSpeed is dormant (not settable).
    _WIND_SPEED_DORMANT: set[str] = {"Full field"}

    def build(self) -> dict[str, Any]:
        """Build the Environment section from environmental settings.

        Returns:
            Dictionary with 'Environment' key containing OrcaFlex settings.

        Strategy:
            1. Start with hardcoded safe defaults.
            2. Overlay mode-independent properties from raw_properties (if
               available) using _SAFE_RAW_OVERLAY_KEYS whitelist.
            3. Detect WindType from raw_properties and emit wind-type-
               dependent properties from _WIND_TYPE_PROPS.
            4. Apply spec-derived values (always authoritative) last.
        """
        env = self.spec.environment
        raw = getattr(env, "raw_properties", {}) or {}

        environment = dict(self._DEFAULTS)

        # Step 2: Overlay safe mode-independent raw properties
        for key in self._SAFE_RAW_OVERLAY_KEYS:
            if key in raw:
                environment[key] = raw[key]

        # Step 3: Detect and apply wind type from raw_properties
        wind_type = raw.get("WindType", "Constant")
        environment["WindType"] = wind_type
        wind_dep_keys = self._WIND_TYPE_PROPS.get(wind_type, ())
        for key in wind_dep_keys:
            if key in raw:
                environment[key] = raw[key]

        # Step 4: Overlay spec-derived values (always authoritative)
        environment["Density"] = env.water.density
        # Use WaterDepth if raw has it (extracted models), else SeabedOriginDepth
        # (hand-crafted specs) for backward compatibility.
        if "WaterDepth" in raw:
            environment["WaterDepth"] = env.water.depth
            # Remove NominalDepth default when WaterDepth is used
            environment.pop("NominalDepth", None)
        else:
            environment["SeabedOriginDepth"] = env.water.depth
        environment["SeabedSlope"] = env.seabed.slope
        soil = env.seabed.nonlinear_soil
        if soil is None:
            if environment["SeabedModel"] == NONLINEAR_MODEL:
                raise ValueError("Nonlinear soil model requires typed nonlinear_soil inputs")
            environment["SeabedNormalStiffness"] = env.seabed.stiffness.normal
        else:
            if env.seabed.stiffness.normal:
                raise ValueError("elastic normal stiffness conflicts with nonlinear_soil")
            generic = getattr(self.spec, "generic", None)
            require_si_soil_units(getattr(generic, "general_properties", None))
            if soil.density_te_m3 <= env.water.density:
                raise ValueError("nonlinear soil density must exceed water density")
            environment["SeabedModel"] = NONLINEAR_MODEL
            environment.pop("SeabedNormalStiffness", None)
        environment["SeabedShearStiffness"] = env.seabed.stiffness.shear
        if soil is not None:
            environment.update(soil.model_dump(by_alias=True))

        # Wave trains
        environment["WaveTrains"] = self._build_wave_trains(env.waves, raw)

        # Current — mode depends on VerticalCurrentVariationMethod
        current_method = environment.get(
            "VerticalCurrentVariationMethod", "Interpolated"
        )
        if current_method == "Power law":
            # Power law mode: emit surface/seabed speeds and exponent.
            # These props are only valid in Power law mode (dormant in
            # Interpolated mode), so overlay them conditionally here.
            for key in ("CurrentExponent", "CurrentSpeedAtSurface",
                        "CurrentSpeedAtSeabed"):
                if key in raw:
                    environment[key] = raw[key]
            if "speed" in env.current.model_fields_set or "CurrentSpeedAtSurface" not in raw:
                environment["CurrentSpeedAtSurface"] = env.current.speed
            # Orcina, Variation scheme current data: the seabed speed cannot
            # exceed the surface speed.
            surface = validate.non_negative(
                "CurrentSpeedAtSurface", environment["CurrentSpeedAtSurface"])
            seabed = environment.get("CurrentSpeedAtSeabed")
            if seabed is not None and validate.non_negative("CurrentSpeedAtSeabed", seabed) > surface:
                raise ValueError(
                    f"Power law current: seabed speed {seabed} m/s exceeds surface speed "
                    f"{surface} m/s")
            environment["RefCurrentDirection"] = self._azimuth(env.current.direction)
            # Do NOT emit RefCurrentSpeed, CurrentDepth/Factor/Rotation
            # — they are Interpolated-mode properties and will cause
            # "Change not allowed" errors in Power law mode.
        else:
            # Interpolated mode (default): emit tabular profile
            environment["RefCurrentSpeed"] = env.current.speed
            environment["RefCurrentDirection"] = self._azimuth(env.current.direction)
            environment["CurrentDepth, CurrentFactor, CurrentRotation"] = (
                self._build_current_profile(env.current.profile, raw)
            )

        # Wind — WindSpeed is dormant for some wind types (e.g. Full field)
        if wind_type not in self._WIND_SPEED_DORMANT:
            environment["WindSpeed"] = env.wind.speed
        environment["WindDirection"] = self._azimuth(env.wind.direction)

        return {"Environment": environment}

    def _azimuth(self, bearing):
        sim = self.spec.simulation  # an omitted North takes no reflection
        return model_direction(
            bearing, sim.north_direction if "north_direction" in sim.model_fields_set else None)

    def _build_wave_trains(
        self, waves: Any, raw: dict[str, Any] | None = None
    ) -> list[dict[str, Any]]:
        """Build wave train configuration from wave settings.

        Iterates over ``waves.trains`` to support multiple simultaneous
        wave trains.  Uses the correct OrcaFlex property names based on
        wave type:

        - Deterministic (Dean stream, Airy, etc.): WaveHeight + WavePeriod
        - Spectral (JONSWAP, Pierson-Moskowitz, etc.): WaveHs + WaveTp or WaveTz
        - Other (User defined, User specified components, etc.): no height/period emitted

        When raw_properties contain WaveTrains, raw train entries are used
        as the base layer (matched by index) to preserve all original
        properties (Name, spectral discretisation params, etc.), with
        spec-derived values overlaid on top.

        Args:
            waves: Wave specification from the input spec.
            raw: Raw environment properties dict (optional).

        Returns:
            List of wave train definitions.
        """
        raw = raw or {}
        raw_trains = raw.get("WaveTrains", [])
        if not isinstance(raw_trains, list):
            raw_trains = []

        result: list[dict[str, Any]] = []
        for i, train in enumerate(waves.trains):
            # Map wave type to OrcaFlex enum value
            wave_type = _native_wave_type(train.type)

            # Use raw train as base layer if available for this index
            raw_train = (
                raw_trains[i]
                if raw_trains and i < len(raw_trains)
                and isinstance(raw_trains[i], dict)
                else None
            )
            if raw_train is not None:
                wave_train = dict(raw_train)
            else:
                wave_train = {
                    "Name": train.name,
                    "WaveOrigin": [0, 0],
                    "WaveTimeOrigin": 0,
                }

            # Always overlay spec-derived values
            wave_train["WaveType"] = wave_type
            wave_train["WaveDirection"] = self._azimuth(train.direction)

            # Emit height/period with correct property names for the wave type
            if wave_type in _DETERMINISTIC_WAVE_TYPES:
                wave_train["WaveHeight"] = train.height
                wave_train["WavePeriod"] = train.regular_period
            elif wave_type == "Ochi-Hubble":
                wave_train["WaveHs"] = train.height
                wave_train.pop("WaveTz", None)
                wave_train.pop("WaveTp", None)
            elif wave_type in _SPECTRAL_WAVE_TYPES:
                wave_train["WaveHs"] = train.height
                if train.period is not None:
                    # Reached only by an assignment that skipped validation.
                    raise ValueError(
                        f"wave train {train.name!r}: a spectral wave ({train.type}) "
                        "takes 'tp' or 'tz', not a bare 'period' (#4954)"
                    )
                # Write Tp or Tz into the OrcaFlex field that matches it, and
                # drop the other one from the raw base layer: OrcaFlex applies
                # the last period key it reads, and Tz = 0.78 Tp for JONSWAP
                # with gamma 3.3 (#4954). No conversion is made here.
                if train.tp is not None:
                    if wave_train.get("WaveJONSWAPParameters") == "Automatic":
                        # Automatic JONSWAP parameters take Tz; Tp would be an
                        # inactive data item (as in workflows/subsea_lowering.py).
                        raise ValueError(
                            f"wave train {train.name!r}: 'tp' cannot be written with "
                            "WaveJONSWAPParameters 'Automatic', which takes Tz; give 'tz' "
                            "or set 'Partially specified' in the raw train"
                        )
                    wave_train["WaveTp"] = train.tp
                    wave_train.pop("WaveTz", None)
                elif train.tz is not None:
                    wave_train["WaveTz"] = train.tz
                    wave_train.pop("WaveTp", None)
                elif not {"WaveTp", "WaveTz"} & wave_train.keys():
                    raise ValueError(
                        f"wave train {train.name!r}: a spectral wave ({train.type}) "
                        "needs 'tp' (peak period) or 'tz' (mean zero-crossing "
                        "period); neither is given and the raw train has neither"
                    )
                if wave_type in ("JONSWAP", "jonswap"):
                    # WaveGamma is dormant when WaveJONSWAPParameters is "Automatic"
                    jonswap_params = wave_train.get("WaveJONSWAPParameters", "")
                    if jonswap_params != "Automatic":
                        # Only overlay gamma when the spec set it explicitly;
                        # otherwise keep the raw train's WaveGamma (the spec
                        # default 3.3 must not clobber e.g. WaveGamma: 1.5 in
                        # docs/domains/orcaflex/structures/mudmat/
                        # SUT_MM_DZ_30deg.yml).
                        explicitly_set = getattr(train, "model_fields_set", set())
                        if "gamma" in explicitly_set or "WaveGamma" not in wave_train:
                            wave_train["WaveGamma"] = train.gamma
            elif raw_train is None and {"height", "period", "tp", "tz"} & train.model_fields_set:
                # Other wave types (User defined, User specified components,
                # etc.) take type-specific parameters from the raw train. A
                # height or period given here would be dropped (#4954).
                raise ValueError(
                    f"wave type {train.type!r} does not take a height and a period "
                    "from the spec. Give its parameters in environment."
                    "raw_properties['WaveTrains'], or correct the type; height and "
                    f"period are written for {sorted(_DETERMINISTIC_WAVE_TYPES | _SPECTRAL_WAVE_TYPES)}"
                )

            # Add wave-type specific defaults, preserving any values already
            # present from the raw base layer (e.g. a Dean stream train with
            # WaveStreamFunctionOrder: 9 must round-trip unchanged).
            if train.type == "dean_stream" or wave_type == "Dean stream":
                wave_train.setdefault("WaveStreamFunctionOrder", 5)
                wave_train.setdefault(
                    "WaveCurrentSpeedInWaveDirectionAtMeanWaterLevel", None
                )

            result.append(self._order_wave_train(wave_train))

        # Retain values of raw trains beyond the spec's train count, ordering
        # their selectors too. Extra trains the typed spec did not capture
        # are never silently dropped from the regenerated model.
        for j in range(len(waves.trains), len(raw_trains)):
            extra = raw_trains[j]
            if isinstance(extra, dict):
                result.append(self._order_wave_train(extra))

        return result

    @staticmethod
    def _order_wave_train(train: dict[str, Any]) -> dict[str, Any]:
        """Place wave selectors before properties they enable.

        Raw mappings can retain a parameter before its selector even after
        overlaying WaveType. Assignment updates values without moving keys.
        WaveJONSWAPParameters also controls whether WaveGamma is settable.
        JONSWAP trains carrying gamma explicitly select partially specified
        parameters when no selector was supplied. Set gamma before Tp because
        changing gamma holds Tz constant and updates Tp.

        Args:
            train: Wave properties after spec overlays, or an extra raw train.

        Returns:
            Active gamma with selectors first, an explicit JONSWAP selector
            when needed, and the remaining values and order retained.
        """
        if train.get("WaveType") in ("JONSWAP", "jonswap"):
            if train.get("WaveJONSWAPParameters") == "Automatic":
                # Automatic parameters calculate gamma; inactive data cannot
                # be assigned in text files. Filter a copy, including for extra
                # raw trains, so later selector edits retain the source gamma.
                # Orcina public help, online edition accessed 2026-10-19:
                # Environment: Data for JONSWAP and ISSC spectra, spectral parameters
                # https://www.orcina.com/webhelp/OrcaFlex/Content/html/Environment%2CDataforJONSWAPandISSCspectra.htm
                # Text data files, Ordering issues
                # https://www.orcina.com/webhelp/OrcaFlex/Content/html/Textdatafiles.htm
                train = {key: value for key, value in train.items() if key != "WaveGamma"}
            elif "WaveGamma" in train and "WaveJONSWAPParameters" not in train:
                train = dict(train, WaveJONSWAPParameters="Partially specified")
        selectors = ("Name", "WaveType", "WaveJONSWAPParameters", "WaveGamma")
        ordered = {key: train[key] for key in selectors if key in train}
        ordered.update((key, value) for key, value in train.items() if key not in ordered)
        return ordered

    def _build_current_profile(
        self,
        profile: list[list[float]],
        raw: dict[str, Any] | None = None,
    ) -> list[list[float | int]]:
        """Add native rotations to a nonempty, ordered depth/factor table.

        Depths (m) and factors are finite and nonnegative. The optional raw
        environment mapping holds native triples with finite signed rotations
        (degrees). Orcina, Variation scheme current data, defines rotation
        separately from the speed factor. A new depth has zero rotation.
        """
        points = validate.non_negative_values("current profile", profile)
        if points.ndim != 2 or points.shape[1] != 2 or not len(points):
            raise ValueError("Expected current profile rows of [depth, factor]")
        if (points[1:, 0] < points[:-1, 0]).any():
            raise ValueError("Current profile depths must be nondecreasing")
        key = "CurrentDepth, CurrentFactor, CurrentRotation"
        rows = []
        if raw is not None and not isinstance(raw, dict):
            raise ValueError("Raw environment properties must be a mapping")
        if raw is not None and key in raw:
            native = validate.finite_values(key, raw[key])
            if native.ndim != 2 or native.shape[1] != 3 or not len(native):
                raise ValueError(f"Expected nonempty rows of [{key}]")
            validate.non_negative_values("CurrentDepth and CurrentFactor", native[:, :2])
            rows = raw[key]

        # A factor edit leaves the complete depth sequence intact. A matching
        # depth at just one index cannot establish that after a deletion.
        depths = [depth for depth, _ in profile]
        if depths == [row[0] for row in rows]:
            result = [[*point, row[2]] for point, row in zip(profile, rows, strict=True)]
        else:
            by_depth = defaultdict(list)
            for depth, factor, rotation in rows:
                by_depth[depth].append((factor, rotation))
            counts = Counter(depths)
            result = []
            for depth, factor in profile:
                candidates = by_depth[depth]
                rotations = {rotation for _, rotation in candidates}
                if len(rotations) > 1:
                    matches = {r for f, r in candidates if f == factor}
                    if counts[depth] != 1 or len(matches) != 1:
                        raise ValueError(f"Current rotation at repeated depth {depth} m is ambiguous")
                    rotations = matches
                result.append([depth, factor, rotations.pop() if rotations else 0])

        if len(result) == 1:
            # OrcaFlex requires two levels. Extend a constant current unchanged.
            seabed = validate.positive("water depth", self.spec.environment.water.depth)
            depth, factor, rotation = result[0]
            if depth >= seabed:
                result.insert(0, [0, factor, rotation])
            else:
                result.append([seabed, factor, rotation])
        # Keep YAML integers intact for model digests. NumPy scalars need
        # conversion to Python scalars before dumping.
        return [[cell if type(cell) is int else float(cell) for cell in row] for row in result]
