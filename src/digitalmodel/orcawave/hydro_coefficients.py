"""
ABOUTME: Hydrodynamic coefficient handling for OrcaWave frequency-domain results.
Added mass, radiation damping, and excitation force storage with frequency-dependent
interpolation.  Format conversion helpers for WAMIT, AQWA, and Nemoh outputs.
"""

from typing import Annotated, Dict, List, Optional, Tuple

import numpy as np
from pydantic import BaseModel, BeforeValidator, ConfigDict, Field, model_validator

from digitalmodel.common import validate


# ---------------------------------------------------------------------------
# Pydantic models
# ---------------------------------------------------------------------------


_Frequency = Annotated[float, BeforeValidator(lambda v: validate.non_negative("frequency_rad_s", v))]


class HydroMatrix6x6(BaseModel):
    """A single 6x6 hydrodynamic matrix at a specific frequency."""

    frequency_rad_s: _Frequency = Field(..., description="Wave frequency in rad/s", ge=0)
    values: Annotated[
        List[List[float]], BeforeValidator(lambda v: validate.finite_values("values", v).tolist())
    ] = Field(..., description="Finite real 6x6 matrix values (row-major)")

    model_config = ConfigDict(allow_inf_nan=False, revalidate_instances="always")

    @model_validator(mode="after")
    def finite_matrix(self):
        values = np.asarray(self.values)
        if values.shape != (6, 6) or not np.all(np.isfinite(values)):
            raise ValueError("Require a finite 6 by 6 matrix")
        # Preserve solver discretisation differences for the reciprocity gate.
        return self

    def to_numpy(self) -> np.ndarray:
        """Return values as a 6x6 numpy array."""
        return np.array(self.values)


class ExcitationForceVector(BaseModel):
    """Finite real load RAOs at nonnegative rad/s with signed heading and phase in degrees.
    Per unit wave amplitude: surge, sway, heave in N/m and roll, pitch, yaw in N·m/m,
    as nonnegative amplitude × exp(+i phase_deg π / 180). Multiply by the wave amplitude
    (m) to get a load. Phase reference point and heading convention are those of the
    supplied source; this model does not record them.
    """

    model_config = ConfigDict(revalidate_instances="always")
    frequency_rad_s: _Frequency = Field(..., ge=0)
    heading_deg: Annotated[float, BeforeValidator(lambda v: validate.finite("heading_deg", v))]
    amplitudes: Annotated[
        List[float], BeforeValidator(lambda v: validate.non_negative_values("amplitudes", v).tolist())
    ] = Field(min_length=6, max_length=6)
    phases_deg: Annotated[
        List[float], BeforeValidator(lambda v: validate.finite_values("phases_deg", v).tolist())
    ] = Field(min_length=6, max_length=6)


class HydroCoefficients(BaseModel):
    """Full set of frequency-dependent hydrodynamic coefficients for one body."""

    body_name: str = Field(default="Body1")
    mass_kg: float = Field(default=0.0, description="Body mass in kg")
    cog: List[float] = Field(
        default=[0.0, 0.0, 0.0],
        description="Centre of gravity [x, y, z] in metres",
    )
    frequencies_rad_s: List[float] = Field(
        default_factory=list,
        description="Frequency vector in rad/s",
    )
    added_mass: List[HydroMatrix6x6] = Field(
        default_factory=list,
        description="Added mass matrices, one per frequency",
    )
    radiation_damping: List[HydroMatrix6x6] = Field(
        default_factory=list,
        description="Radiation damping matrices, one per frequency",
    )
    excitation_forces: List[ExcitationForceVector] = Field(
        default_factory=list,
        description="Excitation force vectors per frequency and heading",
    )
    hydrostatic_restoring: Optional[List[List[float]]] = Field(
        default=None,
        description="6x6 hydrostatic restoring matrix",
    )


# ---------------------------------------------------------------------------
# Interpolation helpers
# ---------------------------------------------------------------------------


def interpolate_matrix_at_frequency(
    matrices: List[HydroMatrix6x6],
    target_freq: float,
) -> np.ndarray:
    """Linearly interpolate a list of frequency-dependent 6x6 matrices.

    Args:
        matrices: Sorted list of HydroMatrix6x6 at increasing frequencies.
        target_freq: Desired frequency in rad/s.

    Returns:
        Interpolated 6x6 numpy array.
    """
    if not matrices:
        raise ValueError("Empty matrix list")

    freqs = np.array([m.frequency_rad_s for m in matrices])
    if target_freq <= freqs[0]:
        return matrices[0].to_numpy()
    if target_freq >= freqs[-1]:
        return matrices[-1].to_numpy()

    idx = int(np.searchsorted(freqs, target_freq)) - 1
    idx = max(0, min(idx, len(freqs) - 2))

    f0, f1 = freqs[idx], freqs[idx + 1]
    frac = (target_freq - f0) / (f1 - f0) if f1 != f0 else 0.0

    m0 = matrices[idx].to_numpy()
    m1 = matrices[idx + 1].to_numpy()
    return m0 + frac * (m1 - m0)


def interpolate_excitation_at_frequency(
    forces: List[ExcitationForceVector],
    heading_deg: float,
    target_freq: float,
) -> Tuple[np.ndarray, np.ndarray]:
    """Interpolate excitation forces at a given heading and frequency.

    Args:
        forces: List of ExcitationForceVector entries.
        heading_deg: Target heading in degrees.
        target_freq: Target frequency in rad/s.

    Returns:
        Tuple of (amplitudes_6, phases_deg_6).
    """
    # Filter to matching heading
    tol = 0.5  # degrees
    subset = [f for f in forces if abs(f.heading_deg - heading_deg) < tol]
    if not subset:
        raise ValueError(f"No excitation data for heading {heading_deg} deg")

    nearest = min(subset, key=lambda f: abs(f.heading_deg - heading_deg)).heading_deg
    subset = [f for f in subset if f.heading_deg == nearest]
    subset.sort(key=lambda f: f.frequency_rad_s)
    freqs = np.array([f.frequency_rad_s for f in subset])

    if target_freq <= freqs[0]:
        s = subset[0]
        return np.array(s.amplitudes), np.array(s.phases_deg)
    if target_freq >= freqs[-1]:
        s = subset[-1]
        return np.array(s.amplitudes), np.array(s.phases_deg)

    idx = int(np.searchsorted(freqs, target_freq)) - 1
    idx = max(0, min(idx, len(freqs) - 2))
    frac = (target_freq - freqs[idx]) / (freqs[idx + 1] - freqs[idx])

    a0 = np.array(subset[idx].amplitudes)
    a1 = np.array(subset[idx + 1].amplitudes)
    p0 = np.array(subset[idx].phases_deg)
    p1 = np.array(subset[idx + 1].phases_deg)

    # Interpolate in complex domain to handle phase wrapping
    z0 = a0 * np.exp(1j * np.deg2rad(p0))
    z1 = a1 * np.exp(1j * np.deg2rad(p1))
    z_interp = z0 + frac * (z1 - z0)

    return np.abs(z_interp), np.rad2deg(np.angle(z_interp))


# ---------------------------------------------------------------------------
# Native dimensional coefficient interchange (NOT WAMIT)
# ---------------------------------------------------------------------------


_LOAD_HEADER = (
    "omega_rad_s heading_deg surge_N_per_m sway_N_per_m heave_N_per_m "
    "roll_Nm_per_m pitch_Nm_per_m yaw_Nm_per_m "
    "surge_deg sway_deg heave_deg roll_deg pitch_deg yaw_deg"
)


def to_native_excitation(coeffs: HydroCoefficients) -> str:
    """Write the supplied HydroCoefficients excitation vectors only, in input order."""
    if not isinstance(coeffs, HydroCoefficients) or not isinstance(coeffs.excitation_forces, list):
        raise TypeError("expected HydroCoefficients with an excitation list")
    lines = [_LOAD_HEADER]
    for force in coeffs.excitation_forces:
        f = ExcitationForceVector.model_validate(force)
        row = [f.frequency_rad_s, f.heading_deg, *f.amplitudes, *f.phases_deg]
        lines.append(" ".join(map(str, row)))
    return "\n".join(lines) + "\n"


def from_native_excitation(text: str) -> List[ExcitationForceVector]:
    """Read native text with the exact axis and unit header and one complete load per row."""
    if not isinstance(text, str):
        raise TypeError("expected native excitation text")
    lines = text.splitlines()
    if not lines or lines[0].split() != _LOAD_HEADER.split():
        raise ValueError("expected native excitation header: " + _LOAD_HEADER)
    forces = []
    for number, line in enumerate(lines[1:], 2):
        try:
            if "_" in line or not line.isascii():
                raise ValueError("expected ASCII decimal numbers")
            omega, heading, *values = map(float, line.split())
            forces.append(ExcitationForceVector(
                frequency_rad_s=omega, heading_deg=heading,
                amplitudes=values[:6], phases_deg=values[6:],
            ))
        except ValueError as exc:
            raise ValueError(f"Native excitation line {number}: {exc}") from exc
    return forces


def _native_matrix_rows(matrices: List[HydroMatrix6x6]) -> str:
    """Write finite SI matrices on distinct nonnegative frequencies, including zero matrices."""
    if not isinstance(matrices, list):
        raise TypeError("expected a list of matrices")
    lines = []
    seen = set()
    for matrix in matrices:
        mat = HydroMatrix6x6.model_validate(matrix)
        omega = mat.frequency_rad_s
        if omega in seen:
            raise ValueError(f"duplicate matrix frequency {omega} rad/s")
        seen.add(omega)
        arr = mat.to_numpy()
        # A single explicit zero distinguishes a zero matrix from a missing one.
        for i, j in np.argwhere(arr != 0).tolist() or [(0, 0)]:
            lines.append(f" {omega:.16E}  {i + 1}  {j + 1}  {arr[i, j]:.16E}")
    return "\n".join(lines) + "\n"


def to_native_added_mass(coeffs: HydroCoefficients) -> str:
    """Export native dimensional rows: omega(rad/s), i, j, A(SI).
    Requires HydroCoefficients with finite matrices at distinct nonnegative frequencies.

    This is not WAMIT .1. See WAMIT 7.5 manual sections 3.2 and 5.2.
    """
    if not isinstance(coeffs, HydroCoefficients):
        raise TypeError("expected HydroCoefficients")
    return _native_matrix_rows(coeffs.added_mass)


def to_native_damping(coeffs: HydroCoefficients) -> str:
    """Export native dimensional rows: omega(rad/s), i, j, B(SI).
    Requires HydroCoefficients with finite matrices at distinct nonnegative frequencies.

    WAMIT .3 is exciting force output, not damping (manual section 5.2).
    """
    if not isinstance(coeffs, HydroCoefficients):
        raise TypeError("expected HydroCoefficients")
    return _native_matrix_rows(coeffs.radiation_damping)


def from_native_added_mass(text: str) -> List[HydroMatrix6x6]:
    """Parse native dimensional added-mass rows (omega, i, j, A).

    Args:
        text: Native dimensional text; never pass a WAMIT file.

    Returns:
        List of HydroMatrix6x6 sorted by frequency.
    """
    data: Dict[float, np.ndarray] = {}
    for line_number, line in enumerate(text.splitlines(), start=1):
        parts = line.split()
        if not parts:
            continue
        context = f"Native coefficient line {line_number}: "
        if len(parts) != 4:
            raise ValueError(context + "expected four columns: omega, i, j, value")
        try:
            omega = float(parts[0])
            i, j = int(parts[1]) - 1, int(parts[2]) - 1
            val = float(parts[3])
        except ValueError as exc:
            raise ValueError(context + "invalid numeric field") from exc
        if not np.isfinite(omega) or omega < 0 or not np.isfinite(val):
            raise ValueError(context + "finite nonnegative frequency and finite value required")
        if not (0 <= i < 6 and 0 <= j < 6):
            raise ValueError(context + "indices must be integers in 1..6")
        if omega not in data:
            data[omega] = np.zeros((6, 6))
        data[omega][i, j] = val

    matrices = []
    for omega in sorted(data.keys()):
        matrices.append(
            HydroMatrix6x6(
                frequency_rad_s=omega,
                values=data[omega].tolist(),
            )
        )
    return matrices


def to_wamit_added_mass(*args, **kwargs):
    """Removed mislabeled format. Use to_native_added_mass for native SI rows."""
    raise ValueError("Not a WAMIT writer; use to_native_added_mass for native SI rows")


def to_wamit_damping(*args, **kwargs):
    """Removed mislabeled format. Use to_native_damping for native SI rows."""
    raise ValueError("Not a WAMIT writer; use to_native_damping for native SI rows")


def from_wamit_added_mass(*args, **kwargs):
    """Refuse WAMIT data rather than silently treating period as frequency."""
    raise ValueError(
        "WAMIT import unsupported; from_native_added_mass accepts native SI rows only"
    )


def create_hydrostatic_restoring(
    displaced_volume_m3: float,
    waterplane_area_m2: float,
    gm_t: float,
    gm_l: float,
    rho: float = 1025.0,
    g: float = 9.81,
) -> List[List[float]]:
    """Build diagonal restoring about the centre of flotation, in SI units.

    WAMIT 7.5 manual 3.1: C33=rho*g*Awp; C44/55=rho*g*V*GM.
    Assumes principal horizontal axes and coincident reference/centre of
    flotation. C35/C53 and all other off-diagonal coupling are omitted;
    transform a full matrix externally for an offset reference.


    Args:
        displaced_volume_m3: Displaced volume.
        waterplane_area_m2: Waterplane area.
        gm_t: Transverse metacentric height (m).
        gm_l: Longitudinal metacentric height (m).
        rho: Water density (kg/m^3).
        g: Gravitational acceleration (m/s^2).

    Returns:
        6x6 matrix as nested lists.

    A negative GM is an unstable condition and gives a negative restoring term.
    """
    for name, value in (("displaced_volume_m3", displaced_volume_m3),
                        ("waterplane_area_m2", waterplane_area_m2), ("rho", rho), ("g", g)):
        if not np.isfinite(value) or value <= 0:
            raise ValueError(f"{name} must be finite and > 0, got {value}")
    for name, value in (("gm_t", gm_t), ("gm_l", gm_l)):
        if not np.isfinite(value):
            raise ValueError(f"{name} must be finite, got {value}")
    c = np.zeros((6, 6))
    mass = rho * displaced_volume_m3
    c[2, 2] = rho * g * waterplane_area_m2  # heave
    c[3, 3] = mass * g * gm_t  # roll
    c[4, 4] = mass * g * gm_l  # pitch
    return c.tolist()
