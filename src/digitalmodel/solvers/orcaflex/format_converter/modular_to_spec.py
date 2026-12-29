"""Convert modular OrcaFlex format to spec.yml (best-effort).

Reverse extraction from OrcaFlex sections back to simplified
spec format. Uses an EXTRACTION_MAP to pull known fields.
"""

from __future__ import annotations

from pathlib import Path
from typing import Any

import yaml

from ..yaml_utils import model_direction, orcaflex_load
from .modular_to_single import ModularToSingleConverter
from .protocols import ConversionReport


# Maps OrcaFlex data paths to spec.yml paths.
# Format: (orcaflex_section, orcaflex_key) -> spec_path (dot-notation)
EXTRACTION_MAP: list[tuple[tuple[str, str], str]] = [
    # Environment -> environment
    (("Environment", "WaterDepth"), "environment.water.depth"),
    (("Environment", "Density"), "environment.water.density"),
    (("Environment", "SeabedSlope"), "environment.seabed.slope"),
    (("Environment", "SeabedNormalStiffness"), "environment.seabed.stiffness.normal"),
    (("Environment", "SeabedShearStiffness"), "environment.seabed.stiffness.shear"),
    # Waves — primary train extracted via _populate_wave_trains() below.
    # Legacy single-train extraction kept for confidence scoring only.
    (("_WaveTrain0", "WaveHeight"), "environment.waves.height"),
    (("_WaveTrain0", "WavePeriod"), "environment.waves.period"),
    (("_WaveTrain0", "WaveDirection"), "environment.waves.direction"),
    (("_WaveTrain0", "WaveType"), "environment.waves.type"),
    # Current
    (("Environment", "RefCurrentSpeed"), "environment.current.speed"),
    (("Environment", "RefCurrentDirection"), "environment.current.direction"),
    # Wind
    (("Environment", "WindSpeed"), "environment.wind.speed"),
    (("Environment", "WindDirection"), "environment.wind.direction"),
    # General -> simulation
    (("General", "ImplicitConstantTimeStep"), "simulation.time_step"),
    (("General", "StageDuration"), "simulation.stages"),
    (("General", "NorthDirection"), "simulation.north_direction"),
]

# Total number of extractable fields (for confidence calculation)
_TOTAL_EXTRACTABLE = len(EXTRACTION_MAP)

# OrcaFlex sections that are intentionally out of spec.yml scope.
# These represent vessel/component-level detail that the simplified spec
# format has no equivalent for.  Seeing these in unmapped_sections is
# expected and does not indicate a bug or improvable gap.
EXPECTED_UNMAPPED_SECTIONS: frozenset[str] = frozenset(
    {
        "VesselTypes",
        "Vessels",
        "Groups",
        "6DBuoys",
        "Buoys",
        "BuoyTypes",
        "Shapes",
        "Constraints",
        "Links",
        "Winches",
        "Supports",
        "SupportTypes",
        "MorisonElementTypes",
        "3DBuoys",
        "TurbineTypes",
        "Turbines",
        "DragChainTypes",
        "DragChains",
        "FlexJoints",
        "SolidFrictionCoefficients",
    }
)

# OrcaFlex sections where partial extraction already exists or further
# extraction is feasible.  Users who need more complete spec coverage
# should look here first.
ACTIONABLE_UNMAPPED_SECTIONS: frozenset[str] = frozenset(
    {
        "Lines",      # name already extracted; geometry/connections could map to spec
        "LineTypes",  # cross-section/material could map to spec pipeline section
    }
)


class ModularToSpecConverter:
    """Convert modular OrcaFlex format to spec.yml (best-effort).

    Not all OrcaFlex data maps to the simplified spec format.
    The converter reports confidence based on how many fields
    were successfully extracted.
    """

    def convert(
        self, source: Path | None = None, target: Path | None = None
    ) -> ConversionReport:
        """Convert modular format to spec.

        Args:
            source: Path to master.yml or modular directory.
            target: Path for output spec.yml.
        """
        if source is None:
            raise ValueError("No source path provided")

        src = Path(source)
        tgt = Path(target) if target else src.parent / "extracted_spec.yml"

        # Merge modular files into single dict.  The include warnings
        # (missing or empty include files) are kept: an extraction built
        # from an incomplete model is not a successful conversion (#4962).
        m2s = ModularToSingleConverter()
        if src.is_dir():
            master = src / "master.yml"
        else:
            master = src
        include_warnings: list[str] = []
        try:
            master_data, _ = orcaflex_load(master)
        except (OSError, ValueError, yaml.YAMLError) as exc:
            return self._failed(src, tgt, [f"Cannot read master {master}: {exc}"])
        merged = m2s._merge_master(master, master_data, include_warnings)

        general = merged.get("General")
        if general is None or general == "":  # a blank ``General:`` (the loader reads '')
            general = {}
        if not isinstance(general, dict):
            include_warnings.append("General must be a mapping")
            general = {}
        units = general.get("UnitsSystem", "SI")
        if units != "SI":
            include_warnings.append(f"Spec extraction requires SI units, got {units!r}")
        if include_warnings:
            return self._failed(src, tgt, include_warnings)
        try:
            return self._extract(src, tgt, merged, general, include_warnings)
        except (TypeError, ValueError) as exc:
            # Nothing is written before extraction completes: earlier output stays.
            return self._failed(src, tgt, [*include_warnings, str(exc)])

    @staticmethod
    def _failed(src: Path, tgt: Path, warnings: list[str]) -> ConversionReport:
        return ConversionReport(
            success=False,
            source_format="modular",
            target_format="spec",
            source_path=src,
            target_path=tgt,
            warnings=warnings,
        )

    def _extract(
        self, src: Path, tgt: Path, merged: dict[str, Any], general: dict[str, Any],
        include_warnings: list[str],
    ) -> ConversionReport:
        """Map the merged model to a spec and write it; raises on malformed values."""
        north = general.get("NorthDirection")

        # Prepare flat data with WaveTrain extraction
        flat: dict[str, Any] = dict(merged)
        env = flat.get("Environment", {})
        if isinstance(env, dict) and "WaveTrains" in env and env["WaveTrains"]:
            wt = env["WaveTrains"]
            if isinstance(wt, list) and len(wt) > 0 and isinstance(wt[0], dict):
                flat["_WaveTrain0"] = wt[0]

        # Extract fields using EXTRACTION_MAP
        spec: dict[str, Any] = {}
        extracted_count = 0
        unmapped_sections: list[str] = []
        warnings: list[str] = list(include_warnings)

        for (section, key), spec_path in EXTRACTION_MAP:
            value = None
            if section in flat and isinstance(flat[section], dict):
                value = flat[section].get(key)

            if value is not None:
                if spec_path.endswith(".direction"):
                    value = model_direction(value, north)
                self._set_nested(spec, spec_path, value)
                extracted_count += 1

        # Populate wave trains list when multiple trains are present
        self._populate_wave_trains(flat, spec, north)

        # Add metadata placeholder
        spec.setdefault("metadata", {})
        spec["metadata"].setdefault("name", "extracted_model")
        spec["metadata"].setdefault(
            "description", "Auto-extracted from OrcaFlex modular format"
        )
        spec["metadata"].setdefault("structure", "unknown")
        spec["metadata"].setdefault("operation", "unknown")

        # Extract pipeline info if available
        lines = merged.get("Lines", [])
        if isinstance(lines, list) and lines:
            first_line = lines[0] if isinstance(lines[0], dict) else {}
            if "Name" in first_line:
                spec.setdefault("pipeline", {})
                spec["pipeline"]["name"] = first_line["Name"]

        # Track unmapped OrcaFlex sections
        known_sections = {"General", "Environment", "VariableData"}
        for section_key in merged:
            if section_key not in known_sections:
                if section_key not in {"_WaveTrain0"}:
                    unmapped_sections.append(section_key)

        # Categorize unmapped sections as expected vs actionable (issue #520)
        expected_gaps: list[str] = []
        actionable_gaps: list[str] = []
        for section in unmapped_sections:
            if section in EXPECTED_UNMAPPED_SECTIONS:
                expected_gaps.append(section)
            else:
                # ACTIONABLE_UNMAPPED_SECTIONS or unknown — treat as actionable
                actionable_gaps.append(section)

        # Calculate confidence
        confidence = (
            extracted_count / _TOTAL_EXTRACTABLE if _TOTAL_EXTRACTABLE > 0 else 0.0
        )

        # Write spec with explicit best-effort / non-lossless header
        header = (
            f"# Auto-extracted from OrcaFlex modular format (best-effort)\n"
            f"# NOT a lossless round-trip — only Environment/General fields are mapped\n"
            f"# Confidence: {confidence:.2f} ({extracted_count}/{_TOTAL_EXTRACTABLE} fields extracted)\n"
            f"# Review before use\n"
        )
        content = yaml.dump(
            spec,
            default_flow_style=False,
            allow_unicode=True,
            sort_keys=False,
        )
        tgt.parent.mkdir(parents=True, exist_ok=True)
        tgt.write_text(f"{header}\n{content}", encoding="utf-8")

        return ConversionReport(
            success=True,
            source_format="modular",
            target_format="spec",
            source_path=src,
            target_path=tgt,
            unmapped_sections=unmapped_sections,
            confidence=round(confidence, 2),
            warnings=warnings,
            is_best_effort=True,
            expected_gaps=expected_gaps,
            actionable_gaps=actionable_gaps,
        )

    def supported_formats(self) -> tuple[str, str]:
        return ("modular", "spec")

    # Reverse mapping from OrcaFlex wave type strings to spec type keys
    _WAVE_TYPE_REVERSE: dict[str, str] = {
        "Dean stream": "dean_stream",
        "Airy": "airy",
        "Stokes' 5th": "stokes_5th",
        "Cnoidal": "cnoidal",
        "JONSWAP": "jonswap",
        "Pierson-Moskowitz": "pierson_moskowitz",
        "User defined spectrum": "user_defined",
    }

    def _populate_wave_trains(
        self, flat: dict[str, Any], spec: dict[str, Any], north: Any = None
    ) -> None:
        """Extract wave trains from OrcaFlex WaveTrains list into spec format.

        When multiple wave trains are present, populates
        ``spec["environment"]["waves"]["trains"]`` with all trains.
        For a single train the flat-field extraction from EXTRACTION_MAP
        is sufficient (backward compat), but we still populate trains
        for consistency.
        """
        env_data = flat.get("Environment", {})
        if not isinstance(env_data, dict):
            return
        raw_trains = env_data.get("WaveTrains", [])
        if not isinstance(raw_trains, list) or not raw_trains:
            return

        trains: list[dict[str, Any]] = []
        for i, wt in enumerate(raw_trains):
            if not isinstance(wt, dict):
                continue
            train: dict[str, Any] = {}
            if "Name" in wt:
                train["name"] = wt["Name"]
            raw_type = wt.get("WaveType", "Airy")
            train["type"] = self._WAVE_TYPE_REVERSE.get(raw_type, raw_type)
            if wt.get("WaveDirection") is not None:  # ~ is a missing value
                train["direction"] = model_direction(wt["WaveDirection"], north)
            # Height/period depend on wave type
            if "WaveHeight" in wt:
                train["height"] = wt["WaveHeight"]
            elif "WaveHs" in wt:
                train["height"] = wt["WaveHs"]
            # Spectral trains keep the meaning of their period (#4954):
            # WaveTz as tz, WaveTp as tp; regular trains keep WavePeriod.
            if "WavePeriod" in wt:
                train["period"] = wt["WavePeriod"]
            elif "WaveTz" in wt:
                train["tz"] = wt["WaveTz"]
            elif "WaveTp" in wt:
                train["tp"] = wt["WaveTp"]
            if "WaveGamma" in wt:
                train["gamma"] = wt["WaveGamma"]
            trains.append(train)

        if len(trains) > 1:
            # Multi-train: use trains list format
            spec.setdefault("environment", {}).setdefault("waves", {})["trains"] = trains
            # Remove flat fields that were extracted by EXTRACTION_MAP
            waves = spec.get("environment", {}).get("waves", {})
            for key in ("type", "height", "period", "tp", "tz", "direction"):
                waves.pop(key, None)
        elif len(trains) == 1:
            # Single train: merge ALL extracted train fields into the flat
            # waves dict.  EXTRACTION_MAP only reads WaveHeight/WavePeriod
            # (regular waves) and copies WaveType raw, so spectral trains
            # (WaveHs/WaveTz, e.g. JONSWAP — see modular_generator/builders/
            # environment_builder.py which emits exactly those keys) would
            # otherwise lose height/period and keep an un-reverse-mapped
            # type.  The train dict built above is authoritative: it handles
            # both key sets and reverse-maps the wave type.
            waves = spec.setdefault("environment", {}).setdefault("waves", {})
            waves.update(trains[0])

    @staticmethod
    def _set_nested(d: dict, path: str, value: Any) -> None:
        """Set a value in a nested dict using dot-notation path."""
        keys = path.split(".")
        for key in keys[:-1]:
            d = d.setdefault(key, {})
        d[keys[-1]] = value
