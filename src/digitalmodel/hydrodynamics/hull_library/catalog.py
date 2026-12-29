"""
ABOUTME: Hull catalog and analysis chain linking hull profiles to the full
hydrodynamic pipeline: hull -> mesh -> RAOs -> motion response -> accelerations.

Provides a registry of hull profiles with methods to generate meshes, compute
motion responses from RAO data, and derive point-specific accelerations using
rigid-body kinematics and spectral analysis.
"""

from __future__ import annotations

import logging
from copy import copy
from functools import partial
from pathlib import Path
from typing import Annotated, Optional

import numpy as np
import yaml
from pydantic import BaseModel, BeforeValidator, ConfigDict, Field

logger = logging.getLogger(__name__)

from digitalmodel.common import validate
from digitalmodel.hydrodynamics.hull_library.curvature_screen import (
    CurvatureSignature,
)
from digitalmodel.hydrodynamics.hull_library.mesh_generator import (
    HullMeshGenerator,
    MeshGeneratorConfig,
)
from digitalmodel.hydrodynamics.hull_library.profile_schema import (
    HullProfile,
)
from digitalmodel.hydrodynamics.models import (
    RAOData,
    WaveParameters,
    WaveSpectrumType,
)
from digitalmodel.hydrodynamics.wave_spectra import (
    RESPONSE_FREQ_MAX, RESPONSE_N_POINTS, WaveSpectra,
)

_trapezoid = getattr(np, "trapezoid", None) or np.trapz


# ---------------------------------------------------------------------------
# Numpy integration helper
# ---------------------------------------------------------------------------

# HL-03 applicability limits for spectral motion/acceleration screening.
# Fraction of the wave-spectrum zeroth moment allowed outside the RAO
# frequency range, and angular distance allowed to the nearest RAO heading.
DEFAULT_MAX_UNCOVERED_M0_FRACTION = 0.05
DEFAULT_HEADING_TOLERANCE_DEG = 22.5
# Allow a few rounding steps when wrapping a fractional turn and converting
# to radians. A phase error in radians bounds the error in a unit phasor.
_PHASE_ROUNDOFF_DEG = 4 * np.spacing(360.0)


def _trapz(y: np.ndarray, x: np.ndarray) -> float:
    """Integrate using trapezoidal rule, compatible with old and new numpy."""
    return float(_trapezoid(y, x))


# ---------------------------------------------------------------------------
# Data models
# ---------------------------------------------------------------------------


class SeaStateDefinition(BaseModel):
    """Positive finite height, period and gamma, with a finite heading in degrees."""

    model_config = ConfigDict(validate_assignment=True)

    significant_height: Annotated[
        float, BeforeValidator(partial(validate.positive, "significant_height"))
    ] = Field(
        ..., gt=0, description="Significant wave height Hs (m)"
    )
    peak_period: Annotated[
        float, BeforeValidator(partial(validate.positive, "peak_period"))
    ] = Field(
        ..., gt=0, description="Peak spectral period Tp (s)"
    )
    spectrum_type: str = Field(
        default="jonswap",
        description="Spectrum type matching WaveSpectrumType values",
    )
    gamma: Annotated[float, BeforeValidator(partial(validate.positive, "gamma"))] = Field(
        default=3.3, gt=0, description="JONSWAP peakedness parameter"
    )
    heading: Annotated[float, BeforeValidator(partial(validate.finite, "heading"))] = Field(
        default=0.0, description="Wave heading in degrees, 0 = head seas"
    )


class HullVariation(BaseModel):
    """A parametric variation of a hull."""

    variation_id: str
    scale_factors: dict[str, float] = Field(
        default_factory=lambda: {"length": 1.0, "beam": 1.0, "draft": 1.0}
    )
    mesh_config: MeshGeneratorConfig = Field(
        default_factory=MeshGeneratorConfig
    )


class MotionResponse(BaseModel):
    """Motion response for a hull in a specific sea state."""

    model_config = ConfigDict(arbitrary_types_allowed=True)

    sea_state: SeaStateDefinition
    significant_values: dict[str, float] = Field(
        default_factory=dict,
        description="Significant response per DOF (e.g. heave_sig)",
    )
    accelerations: dict[str, dict[str, float]] = Field(
        default_factory=dict,
        description=(
            "Point accelerations: "
            "{point_label: {vertical, lateral, longitudinal}}"
        ),
    )


class HullCatalogEntry(BaseModel):
    """A hull in the catalog with its profile and variations."""

    curvature_signature_brep: CurvatureSignature | None = None
    hull_id: str
    profile: HullProfile
    variations: list[HullVariation] = Field(default_factory=list)
    curvature_signature: Optional[CurvatureSignature] = Field(
        default=None,
        description=(
            "HullProd curvature signature of the generated mesh (#2170 D2); "
            "None until screen_hull() runs with the optional curvature extra"
        ),
    )


# ---------------------------------------------------------------------------
# DOF labels in standard naval architecture order
# ---------------------------------------------------------------------------

_DOF_NAMES = ["surge", "sway", "heave", "roll", "pitch", "yaw"]


# ---------------------------------------------------------------------------
# Catalog
# ---------------------------------------------------------------------------


class HullCatalog:
    """Registry linking hull profiles to the full analysis chain.

    Supports loading hull profiles from YAML, generating panel meshes,
    computing motion responses via spectral analysis, and deriving
    point-specific accelerations using rigid-body kinematics.
    """

    def __init__(self, profiles_dir: Optional[Path] = None):
        """Initialise the catalog, optionally loading profiles from disk.

        Args:
            profiles_dir: Directory containing hull profile YAML files.
                          All ``*.yaml`` files in the directory are loaded.
        """
        self._entries: dict[str, HullCatalogEntry] = {}
        self._mesh_generator = HullMeshGenerator()
        self._wave_spectra = WaveSpectra()

        if profiles_dir is not None and profiles_dir.exists():
            self._load_profiles(profiles_dir)

    # ------------------------------------------------------------------
    # Public API -- registry
    # ------------------------------------------------------------------

    def list_hulls(self) -> list[str]:
        """Return sorted list of registered hull IDs."""
        return sorted(self._entries.keys())

    def get_hull(self, hull_id: str) -> HullCatalogEntry:
        """Retrieve a catalog entry by hull ID.

        Raises:
            KeyError: If *hull_id* is not in the catalog.
        """
        if hull_id not in self._entries:
            raise KeyError(
                f"Hull '{hull_id}' not found. "
                f"Available: {self.list_hulls()}"
            )
        return self._entries[hull_id]

    def register_hull(self, profile: HullProfile) -> HullCatalogEntry:
        """Register a hull profile and return its catalog entry.

        The hull ID is derived from ``profile.name``.
        """
        entry = HullCatalogEntry(hull_id=profile.name, profile=profile)
        self._entries[profile.name] = entry
        return entry

    # ------------------------------------------------------------------
    # Public API -- mesh generation
    # ------------------------------------------------------------------

    def generate_mesh(
        self,
        hull_id: str,
        config: Optional[MeshGeneratorConfig] = None,
    ):
        """Generate a panel mesh for the given hull.

        Args:
            hull_id: Registered hull identifier.
            config: Mesh generation settings. Uses defaults when *None*.

        Returns:
            A ``PanelMesh`` instance.

        Raises:
            KeyError: If *hull_id* is not registered.
        """
        entry = self.get_hull(hull_id)
        return self._mesh_generator.generate(entry.profile, config)

    def screen_hull(
        self,
        hull_id: str,
        config: Optional[MeshGeneratorConfig] = None,
        representation: str = "mesh",
    ) -> CurvatureSignature:
        """Compute and store the HullProd curvature signature for a hull (#2170 D2).

        Generates the mesh with *config*, screens it with ``lref = length_bp`` and
        the hull type, stores the result on the catalog entry and returns it.

        Raises:
            KeyError: If *hull_id* is not registered.
            ImportError: If the optional ``hullprod`` dependency is missing.
        """
        if representation not in ("mesh", "brep", "both"):
            raise ValueError("representation must be mesh, brep or both")
        if representation != "mesh":
            from .curvature_screen import screen_profile

            entry = self.get_hull(hull_id)
            result = screen_profile(entry.profile, config, representation=representation)
            if representation == "brep":
                entry.curvature_signature_brep = result.signature
            else:
                entry.curvature_signature = result.signature
                entry.curvature_signature_brep = CurvatureSignature.model_validate(
                    result.provenance["brep_signature"]
                )
            return result.signature
        from .curvature_screen import screen_panel_mesh

        entry = self.get_hull(hull_id)
        mesh = self._mesh_generator.generate(entry.profile, config)
        result = screen_panel_mesh(
            mesh,
            lref=float(entry.profile.length_bp),
            hull_type=entry.profile.hull_type,
            keep_fields=False,
        )
        entry.curvature_signature = result.signature
        return result.signature

    # ------------------------------------------------------------------
    # Public API -- motion response
    # ------------------------------------------------------------------

    def compute_motions(
        self,
        hull_id: str,
        sea_state: SeaStateDefinition,
        rao_data: RAOData,
        *,
        max_uncovered_m0_fraction: float = DEFAULT_MAX_UNCOVERED_M0_FRACTION,
        heading_tolerance_deg: float = DEFAULT_HEADING_TOLERANCE_DEG,
    ) -> MotionResponse:
        """Compute motion response using RAO x wave spectrum.

        Algorithm:
            1. Generate wave spectrum from *sea_state*.
            2. For each DOF, find RAO amplitudes at the nearest heading.
            3. Interpolate RAOs to spectrum frequency grid.
            4. S_response(w) = |RAO(w)|^2 * S_wave(w)
            5. m0 = integral of S_response dw
            6. significant = 2 * sqrt(m0)

        Args:
            hull_id: Registered hull identifier (used for validation).
            sea_state: Environmental sea state definition.
            rao_data: RAO data for the vessel.
            max_uncovered_m0_fraction: Largest admissible fraction of the
                wave-spectrum zeroth moment lying outside the RAO frequency
                range (the RAO is not defined there).
            heading_tolerance_deg: Largest admissible angular distance
                between the sea-state heading and the nearest RAO heading.

        Returns:
            ``MotionResponse`` with significant values for each DOF.

        Raises:
            ValueError: If the RAO frequency coverage or heading match is
                outside the stated limits (HL-03).
        """
        # Validate hull exists
        self.get_hull(hull_id)

        # 1. Build wave spectrum
        max_uncovered_m0_fraction = validate.in_range(
            "max_uncovered_m0_fraction", max_uncovered_m0_fraction, 0, 1
        )
        omega, s_wave = self._response_grid(sea_state, rao_data)

        # 2. Find nearest heading direction index in RAO data
        dir_idx = self._check_rao_applicability(
            rao_data,
            sea_state,
            omega,
            s_wave,
            max_uncovered_m0_fraction,
            heading_tolerance_deg,
        )

        omega, s_wave = self._covered_grid(omega, s_wave, rao_data.frequencies)
        significant_values: dict[str, float] = {}

        for dof_idx, dof_name in enumerate(_DOF_NAMES):
            # 3. Extract RAO amplitudes for this DOF at the selected heading
            rao_amp = rao_data.amplitudes[:, dir_idx, dof_idx]

            # 4. Interpolate RAOs to spectrum frequency grid
            rao_interp = self._interpolate_rao(
                rao_data.frequencies, rao_amp, omega
            )

            # 5. Response spectrum: S_resp = |RAO|^2 * S_wave
            s_response = rao_interp**2 * s_wave

            # 6. Zeroth moment and significant value
            m0 = _trapz(s_response, omega)
            sig = 2.0 * np.sqrt(max(m0, 0.0))
            significant_values[f"{dof_name}_sig"] = float(sig)

        return MotionResponse(
            sea_state=sea_state,
            significant_values=significant_values,
        )

    # ------------------------------------------------------------------
    # Public API -- point accelerations
    # ------------------------------------------------------------------

    def compute_accelerations(
        self,
        hull_id: str,
        sea_state: SeaStateDefinition,
        rao_data: RAOData,
        point: tuple[float, float, float],
        cog: tuple[float, float, float],
        *,
        max_uncovered_m0_fraction: float = DEFAULT_MAX_UNCOVERED_M0_FRACTION,
        heading_tolerance_deg: float = DEFAULT_HEADING_TOLERANCE_DEG,
    ) -> dict[str, float]:
        """Compute point-specific accelerations via rigid-body transfer.

        Use a registered hull and a sea state with positive wave height and
        peak period. RAO frequencies and heading tolerance are non-negative,
        coverage is in [0, 1], and directions, amplitudes, phases (degrees)
        and both coordinate triples are finite real values. Input rows may
        be unordered. Repeated frequencies must agree in complex transfer
        to floating-point precision after reducing phases modulo 360 degrees.

        Algorithm:
            1. Compute lever arms dx, dy, dz from COG to point.
            2. For each translational direction, combine direct translational
               RAOs with rotational DOF contributions via cross-product
               kinematics, then convert displacement RAO to acceleration
               RAO (multiply by omega^2).
            3. Compute acceleration response spectrum and integrate for
               significant acceleration.

        Args:
            hull_id: Registered hull identifier.
            sea_state: Environmental sea state definition.
            rao_data: Vessel RAOs. Declared deg/m rotations are converted to
                rad/m for the lever arm. Unlabelled rotations retain their
                existing rad/m interpretation.
            point: (x, y, z) coordinates of the point of interest.
            cog: (x, y, z) coordinates of the centre of gravity, in the same
                axes as *point*. Required: it sets the lever arms, and an
                assumed origin gives a wrong rotational acceleration (HL-03).
            max_uncovered_m0_fraction: See :meth:`compute_motions`.
            heading_tolerance_deg: See :meth:`compute_motions`.

        Returns:
            Dict with keys ``vertical``, ``lateral``, ``longitudinal``
            and significant acceleration values in m/s^2.

        Raises:
            ValueError: If the RAO frequency coverage or heading match is
                outside the stated limits (HL-03).
        """
        self.get_hull(hull_id)

        # Use the same phase for grid selection and the complex exponential.
        rao_data = copy(rao_data)
        rao_data.amplitudes = validate.finite_values("RAO amplitudes", rao_data.amplitudes)
        phases = validate.finite_values("RAO phases", rao_data.phases) % 360.0
        # Keep a constant phase column constant even across the 0° seam.
        delta = np.abs(phases - phases[:1])
        constant = np.all(np.minimum(delta, 360.0 - delta) <= _PHASE_ROUNDOFF_DEG, axis=0)
        rao_data.phases = np.where(constant, phases[:1], phases)

        # 1. Generate wave spectrum
        max_uncovered_m0_fraction = validate.in_range(
            "max_uncovered_m0_fraction", max_uncovered_m0_fraction, 0, 1
        )
        omega, s_wave = self._response_grid(sea_state, rao_data)

        # 2. Lever arms
        point = validate.finite_values("point", point)
        cog = validate.finite_values("cog", cog)
        if point.shape != (3,) or cog.shape != (3,):
            raise ValueError("point and cog must each have three coordinates")
        dx, dy, dz = point - cog

        # 3. Heading index (with coverage and heading-tolerance checks)
        validate.finite_values("RAO directions", rao_data.directions)
        heading_tolerance_deg = validate.non_negative(
            "heading_tolerance_deg", heading_tolerance_deg
        )
        dir_idx = self._check_rao_applicability(
            rao_data,
            sea_state,
            omega,
            s_wave,
            max_uncovered_m0_fraction,
            heading_tolerance_deg,
        )

        omega, s_wave = self._covered_grid(omega, s_wave, rao_data.frequencies)

        # Interpolate complex transfers so relative phase survives the rigid-body sum.
        amplitudes = rao_data.amplitudes[:, dir_idx, :]
        phases = rao_data.phases[:, dir_idx, :]
        transfers = amplitudes * np.exp(1j * np.deg2rad(phases))
        frequencies = validate.non_negative_values("RAO frequencies", rao_data.frequencies)
        if frequencies.ndim != 1:
            raise ValueError("RAO frequencies must be a vector")
        knots, first, inverse = np.unique(frequencies, return_index=True, return_inverse=True)
        # Scale the phase allowance by gain, so zero still means zero.
        paired = transfers[first]
        if not np.allclose(
            transfers, paired[inverse.ravel()], rtol=np.deg2rad(_PHASE_ROUNDOFF_DEG), atol=0
        ):
            raise ValueError("RAO frequencies repeat with different transfers")
        transfers = paired
        unit = rao_data.rotation_unit
        if unit is not None:
            label = str(unit).strip().lower()
            if label in {"deg/m", "degree/m", "degrees/m", "°/m"}:
                transfers[:, 3:] *= np.deg2rad(1.0)
            elif label not in {"rad/m", "radian/m", "radians/m"}:
                raise ValueError(f"Unknown rotation_unit {unit!r}")
        rao_interp = np.column_stack([
            np.interp(omega, knots, transfer, left=0.0, right=0.0)
            for transfer in transfers.T
        ])

        # Name aliases for clarity
        surge_rao = rao_interp[:, 0]  # x-translation
        sway_rao = rao_interp[:, 1]   # y-translation
        heave_rao = rao_interp[:, 2]  # z-translation
        roll_rao = rao_interp[:, 3]   # rotation about x (rad/m)
        pitch_rao = rao_interp[:, 4]  # rotation about y (rad/m)
        yaw_rao = rao_interp[:, 5]    # rotation about z (rad/m)

        # 4. Acceleration RAOs at the point (displacement -> acceleration: * w^2)
        # Rigid-body transfer: translational acceleration at point =
        #   direct_translation * w^2
        #   + cross-product terms from rotational DOFs * lever arm * w^2
        #
        # Longitudinal (x): surge + pitch*dz - yaw*dy
        # Lateral (y):      sway - roll*dz + yaw*dx
        # Vertical (z):     heave - pitch*dx + roll*dy
        #
        # All multiplied by w^2 to convert displacement to acceleration.

        omega_sq = omega**2

        acc_rao_x = (surge_rao + pitch_rao * dz - yaw_rao * dy) * omega_sq
        acc_rao_y = (sway_rao - roll_rao * dz + yaw_rao * dx) * omega_sq
        acc_rao_z = (heave_rao - pitch_rao * dx + roll_rao * dy) * omega_sq

        # 5. Acceleration response spectra and significant values
        results: dict[str, float] = {}
        for label, acc_rao in [
            ("longitudinal", acc_rao_x),
            ("lateral", acc_rao_y),
            ("vertical", acc_rao_z),
        ]:
            s_acc = np.abs(acc_rao)**2 * s_wave
            m0 = _trapz(s_acc, omega)
            a_sig = 2.0 * np.sqrt(max(m0, 0.0))
            results[label] = float(a_sig)

        return results

    # ------------------------------------------------------------------
    # Private helpers
    # ------------------------------------------------------------------

    def _load_profiles(self, profiles_dir: Path) -> None:
        """Load all YAML hull profiles from *profiles_dir*."""
        for yaml_path in sorted(profiles_dir.glob("*.yaml")):
            try:
                profile = HullProfile.load_yaml(yaml_path)
                self.register_hull(profile)
            except (yaml.YAMLError, ValueError, KeyError) as exc:
                logger.warning(
                    "Skipping hull profile %s: %s", yaml_path.name, exc
                )
                continue

    def _generate_spectrum(
        self, sea_state: SeaStateDefinition
    ) -> tuple[np.ndarray, np.ndarray]:
        """Generate a wave spectrum from a ``SeaStateDefinition``."""
        spectrum_type = WaveSpectrumType(sea_state.spectrum_type)
        # Resolve the spectral slope at arbitrary RAO band boundaries.
        params = WaveParameters(
            spectrum_type=spectrum_type,
            significant_height=sea_state.significant_height,
            peak_period=sea_state.peak_period,
            gamma=sea_state.gamma,
            freq_max=RESPONSE_FREQ_MAX,
            n_frequencies=20 * (RESPONSE_N_POINTS - 1) + 1,
        )
        return self._wave_spectra.generate_spectrum(params)

    @staticmethod
    def _covered_grid(omega, energy, frequencies):
        # Avoid trapezoids across the jump to zero outside the measured band.
        if len(frequencies) == 1:
            return omega, energy
        mask = (omega >= np.min(frequencies)) & (omega <= np.max(frequencies))
        return omega[mask], energy[mask]

    def _response_grid(self, sea_state, rao_data):
        """Resolve narrow RAO peaks even between adjacent spectral samples."""
        # A NaN or infinite frequency would poison the grid and the band test.
        knots = np.unique(
            validate.non_negative_values("RAO frequencies", rao_data.frequencies)
        )
        if knots.size == 0:
            raise ValueError("RAO data has no frequencies or no directions")
        omega, energy = self._generate_spectrum(sea_state)
        # A constant transfer only needs its band endpoints.
        if len(knots) > 2 and all(np.all(a == a[:1]) for a in (rao_data.amplitudes, rao_data.phases)):
            knots = knots[[0, -1]]
        knots = np.unique(np.clip(knots, omega[0], omega[-1]))
        # For a linear gain, 128 trapezoids integrate its square to within
        # 2/128**2 relative error even when the transfer crosses zero.
        if len(knots) >= 2 and np.any((knots > omega[0]) & (knots < omega[-1])):
            knots = np.linspace(knots[:-1], knots[1:], 129).ravel()
        grid = np.union1d(omega, knots)
        return grid, np.interp(grid, omega, energy)

    @staticmethod
    def _check_rao_applicability(
        rao_data: RAOData,
        sea_state: SeaStateDefinition,
        omega: np.ndarray,
        s_wave: np.ndarray,
        max_uncovered_m0_fraction: float,
        heading_tolerance_deg: float,
    ) -> int:
        """Return the RAO heading index after HL-03 applicability checks.

        The RAO is treated as zero outside its frequency range by
        ``_interpolate_rao``; spectral energy there would be dropped from
        the response.  The check raises when the dropped fraction of the
        wave m0 exceeds *max_uncovered_m0_fraction*, or when the nearest
        RAO heading is farther than *heading_tolerance_deg*.
        """
        freqs = np.asarray(rao_data.frequencies, dtype=float)
        if freqs.size == 0 or np.size(rao_data.directions) == 0:
            raise ValueError("RAO data has no frequencies or no directions")

        distances = rao_data.direction_distances(sea_state.heading)
        dir_idx = int(np.argmin(distances))
        if not distances[dir_idx] <= heading_tolerance_deg:
            raise ValueError(
                f"Sea-state heading {sea_state.heading} deg is "
                f"{float(distances[dir_idx]):.1f} deg from the nearest RAO "
                f"heading; limit is {heading_tolerance_deg} deg"
            )

        m0_total = _trapz(s_wave, omega)
        if m0_total > 0:
            in_band = (omega >= freqs.min()) & (omega <= freqs.max())
            m0_in = _trapz(s_wave[in_band], omega[in_band])
            uncovered = 1.0 - m0_in / m0_total
            if not uncovered <= max_uncovered_m0_fraction:
                raise ValueError(
                    f"RAO frequency range [{freqs.min():.3g}, "
                    f"{freqs.max():.3g}] rad/s leaves {uncovered:.1%} of the "
                    f"wave-spectrum m0 uncovered; limit is "
                    f"{max_uncovered_m0_fraction:.1%}"
                )
        return dir_idx

    @staticmethod
    def _interpolate_rao(
        rao_frequencies: np.ndarray,
        rao_amplitudes: np.ndarray,
        target_frequencies: np.ndarray,
    ) -> np.ndarray:
        """Linearly interpolate one real transfer component, zero outside its band.

        Source and target frequencies are finite non-negative vectors in rad/s.
        Each source frequency has one finite real value, in any row order.
        Repeated frequencies must agree in amplitude for motions.
        """
        frequencies = validate.non_negative_values("RAO frequencies", rao_frequencies)
        values = validate.finite_values("RAO amplitudes", rao_amplitudes)
        targets = validate.non_negative_values("target frequencies", target_frequencies)
        if frequencies.ndim != 1 or not frequencies.size or values.shape != frequencies.shape:
            raise ValueError("RAO frequencies and amplitudes must be matching nonempty vectors")
        if targets.ndim != 1:
            raise ValueError("target frequencies must be a vector")

        # unique sorts even when there are no repeats. Always take the paired rows.
        knots, first, inverse = np.unique(frequencies, return_index=True, return_inverse=True)
        paired = values[first]
        if not np.array_equal(values, paired[inverse.ravel()]):
            raise ValueError("RAO frequencies repeat with different transfers")
        return np.interp(targets, knots, paired, left=0.0, right=0.0)


__all__ = [
    "SeaStateDefinition",
    "HullVariation",
    "MotionResponse",
    "HullCatalogEntry",
    "HullCatalog",
]
