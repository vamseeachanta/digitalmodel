"""Coherent first-order response at the W2W landing."""

from dataclasses import dataclass

import numpy as np

from digitalmodel.common.validate import finite_values
from digitalmodel.hydrodynamics.diffraction.long_wave_limits import wavenumber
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
    # Unshifted body responses are needed when evaluating spatial phase off-grid.
    _bodies: tuple = ()

    def __post_init__(self) -> None:
        omega = finite_grid(self.omega_rad_s, "frequencies", positive_values=True)
        headings = finite_grid(self.headings_deg, "headings")
        for values in (self.xyz, self.sov_pitch_rad_per_m):
            if values.dtype.kind not in "iufc" or np.ma.is_masked(values):
                raise ValueError("RAOs must be numeric and unmasked")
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

    def interpolate(self, omega, column):
        """Return tip minus target and SOV pitch on the integration grid."""
        def interpolate_columns(values):
            return np.array([np.interp(omega, self.omega_rad_s, row)
                             for row in values[:, column].T])

        if not self._bodies:
            return (*interpolate_columns(self.xyz),
                    np.interp(omega, self.omega_rad_s, self.sov_pitch_rad_per_m[:, column]))
        responses = []
        for values, depth, origin in self._bodies:
            response = interpolate_columns(values)
            if origin is not None:
                lag = _origin_phase(depth, origin, omega, [self.headings_deg[column]])
                response *= lag[:, 0, 0]
            responses.append(response)
        tip, target = responses
        return (*(tip[:3] - target), tip[3])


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
        phase = finite_values("RAO phase", component.phase)
        if phase.shape != np.shape(component.magnitude) or not np.isfinite(phase).all():
            raise ValueError("RAO phase must be finite and match magnitude shape")
        components.append(component.magnitude * np.exp(-1j * np.deg2rad(phase)))
    motion = np.stack(components, axis=-1)
    rotation = motion[..., 3:] * (np.pi / 180)
    return motion[..., :3] + np.cross(rotation, arm), rotation


def _origin_phase(depth, origin_xy_m, omega, headings) -> np.ndarray:
    """Wave lag [frequency, heading, 1] from the common origin to a body origin.

    A wave travelling towards ``heading`` (0 deg = +x, 90 deg = +y) reaches
    (x, y) later by k (x cos(heading) + y sin(heading)), with k from the linear
    dispersion relation at the water depth of the RAO set.
    """
    x, y = origin_xy_m
    if not np.isfinite([x, y]).all():
        raise ValueError("body origins must be finite")
    k = np.array([wavenumber(float(w), depth) for w in omega])
    beta = np.deg2rad(headings)
    return np.exp(-1j * np.outer(k, x * np.cos(beta) + y * np.sin(beta)))[..., None]


def compute_relative_rao(
    sov_rao: RAOSet,
    floater_rao: RAOSet,
    landing_point: LandingPoint,
    *,
    sov_origin_xy_m: tuple[float, float] | None = None,
    floater_origin_xy_m: tuple[float, float] | None = None,
) -> RelativeMotionRAO:
    """Transfer both six-DOF displacement RAOs before complex subtraction.

    Inputs must use common gangway axes, heading convention (direction of wave
    travel) and phase lags in degrees. The two sets must also share one wave
    phase origin. When a set is referenced to its own body origin, as diffraction
    output normally is, give that origin in the common horizontal frame and the
    spatial phase difference is added here.
    """
    omega = np.asarray(sov_rao.surge.frequencies.values, dtype=float)
    headings = np.asarray(sov_rao.surge.headings.values, dtype=float)
    tip, rotation = _point_response(sov_rao, landing_point.sov_xyz_m, omega, headings)
    target, _ = _point_response(
        floater_rao, landing_point.floater_xyz_m, omega, headings
    )
    order = np.argsort(omega)
    bodies = ()
    if sov_origin_xy_m is not None or floater_origin_xy_m is not None:
        bodies = (
            (np.concatenate((tip, rotation[..., 1:2]), axis=-1)[order], sov_rao.water_depth, sov_origin_xy_m),
            (target[order], floater_rao.water_depth, floater_origin_xy_m),
        )
    if sov_origin_xy_m is not None:
        lag = _origin_phase(sov_rao.water_depth, sov_origin_xy_m, omega, headings)
        tip, rotation = tip * lag, rotation * lag
    if floater_origin_xy_m is not None:
        target = target * _origin_phase(floater_rao.water_depth, floater_origin_xy_m, omega, headings)
    return RelativeMotionRAO(
        omega[order], headings.copy(), (tip - target)[order], rotation[order, :, 1], bodies
    )
