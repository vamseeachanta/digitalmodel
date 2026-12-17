"""Coherent first-order response at the W2W landing."""

from dataclasses import dataclass

import numpy as np

from digitalmodel.hydrodynamics.diffraction.output_schemas import DOF, RAOSet
from digitalmodel.marine_ops.envelope_numerics import finite_grid, validate_component

from .gangway_models import LandingPoint


@dataclass(frozen=True)
class RelativeMotionRAO:
    """Complex SOV tip minus target displacement [frequency, heading, xyz] in m/m."""

    omega_rad_s: np.ndarray
    headings_deg: np.ndarray
    xyz: np.ndarray
    sov_pitch_rad_per_m: np.ndarray  # rotation about the transverse gangway axis

    def __post_init__(self) -> None:
        omega = finite_grid(self.omega_rad_s, "frequencies", positive_values=True)
        headings = finite_grid(self.headings_deg, "headings")
        if len(omega) < 2 or np.any(np.diff(omega) <= 0):
            raise ValueError("relative frequencies must be strictly increasing")
        if (
            self.xyz.shape != (len(omega), len(headings), 3)
            or not np.isfinite(self.xyz).all()
        ):
            raise ValueError("expected finite xyz RAOs for each frequency and heading")
        if (
            self.sov_pitch_rad_per_m.shape != self.xyz.shape[:2]
            or not np.isfinite(self.sov_pitch_rad_per_m).all()
        ):
            raise ValueError("expected finite SOV pitch for each frequency and heading")


def _point_response(rao: RAOSet, arm, omega, headings) -> tuple[np.ndarray, np.ndarray]:
    components = []
    for dof in DOF:
        component = rao.get_component(dof)
        validate_component(component, dof.name.lower())
        if not (
            np.array_equal(component.frequencies.values, omega)
            and np.array_equal(component.headings.values, headings)
        ):
            raise ValueError("all RAOs must share frequency and heading grids")
        phase = np.asarray(component.phase, dtype=float)
        if phase.shape != np.shape(component.magnitude) or not np.isfinite(phase).all():
            raise ValueError("RAO phase must be finite and match magnitude shape")
        components.append(component.magnitude * np.exp(-1j * np.deg2rad(phase)))
    motion = np.stack(components, axis=-1)
    rotation = motion[..., 3:] * (np.pi / 180)
    return motion[..., :3] + np.cross(rotation, arm), rotation


def compute_relative_rao(
    sov_rao: RAOSet, floater_rao: RAOSet, landing_point: LandingPoint
) -> RelativeMotionRAO:
    """Transfer both six-DOF displacement RAOs before complex subtraction.

    Inputs must use common gangway axes, wave phase origin (including spatial
    phase differences), heading convention and phase lags in degrees.
    """
    omega = np.asarray(sov_rao.surge.frequencies.values, dtype=float)
    headings = np.asarray(sov_rao.surge.headings.values, dtype=float)
    tip, rotation = _point_response(sov_rao, landing_point.sov_xyz_m, omega, headings)
    target, _ = _point_response(
        floater_rao, landing_point.floater_xyz_m, omega, headings
    )
    order = np.argsort(omega)
    return RelativeMotionRAO(
        omega[order], headings.copy(), (tip - target)[order], rotation[order, :, 1]
    )
