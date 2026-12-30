"""Effective axial force and elastic buckling screens for a vertical pipe (SI).

Depth is positive down, axial tension positive in extension. Supply true wall
force from the applicable end loads and axial equilibrium, including pressure
thrust at seals or closed ends. Specify the pressures on the pipe bore and on
its OD at each station. Fluid weight, drag, flow rate and transient pressures
are not calculated here. The pressure and wall-force references must agree.

Synthetic well-flow pressure case, under load control: the wall tension is
maintained at 100 kN, annulus pressure is 1 MPa, and bore pressure rises from
1 to 20 MPa. Consider a locally uniform span, separate from the end fittings.

>>> pipe = Pipe(inner_diameter_m=0.100, outer_diameter_m=0.120)
>>> low = pipe.effective_tension_n(100_000, 1e6, 1e6)
>>> high = pipe.effective_tension_n(100_000, 20e6, 1e6)
>>> round(low / 1000, 1), round(high / 1000, 1)  # kN
(103.5, -45.8)
>>> screen = buckling_screen(pipe, effective_tension_n=high, youngs_modulus_pa=200e9,
...     conduit_id_m=0.200, effective_length_m=40, helical_pitch_m=40)
>>> screen.sinusoidal_onset_reached, screen.helical_onset_reached
(True, True)
>>> round(screen.wall_contact_offset_m(0)[0] * 1000)  # mm, full contact assumed
40

The low-pressure pipe can remain straight and centered. The high-pressure load
exceeds both specified mode loads. If a developed helix contacts the wall,
the pipe axis is 40 mm from the conduit axis. A load threshold alone does not
determine the realized offset. The example prescribes flow pressure without
modeling the flow or predicting a contact transition.
"""

from __future__ import annotations

from collections.abc import Iterable
from dataclasses import dataclass
from math import cos, fsum, isfinite, pi, sin, sqrt, ulp

from digitalmodel.drilling_riser.section import cross_sectional_area, moment_of_inertia
from digitalmodel.common.limits import within_limit


@dataclass(frozen=True)
class Pipe:
    """Circular pipe with constant ID and OD in metres."""

    inner_diameter_m: float
    outer_diameter_m: float

    def __post_init__(self) -> None:
        if not 0 < self.inner_diameter_m < self.outer_diameter_m < float("inf"):
            raise ValueError("Pipe diameters must be finite with 0 < ID < OD")

    def effective_tension_n(
        self,
        true_tension_n: float,
        internal_pressure_pa: float,
        external_pressure_pa: float,
    ) -> float:
        """Sparks (1984), effective-force equation: T = T_wall - Pi*Ai + Pe*Ae.

        A = pi*D**2/4 for each enclosed disk. Equivalently the pressure
        terms are -pi*Pi*ri**2 + pi*Pe*re**2. Output is in newtons.
        """
        if not all(
            map(isfinite, (true_tension_n, internal_pressure_pa, external_pressure_pa))
        ):
            raise ValueError("Wall force and pressures must be finite")
        bore_area = cross_sectional_area(self.inner_diameter_m, 0)
        displaced_area = cross_sectional_area(self.outer_diameter_m, 0)
        terms = (true_tension_n, -internal_pressure_pa * bore_area,
                 external_pressure_pa * displaced_area)
        force = fsum(terms)
        # Allow for rounding of each pressure thrust and the supplied wall force.
        if min(terms) < 0 < max(terms) and abs(force) <= sum(map(ulp, terms)):
            return 0.0
        return force


@dataclass(frozen=True)
class Station:
    """Depth [m], true wall tension [N], bore and local annulus pressures [Pa]."""

    depth_m: float
    true_tension_n: float
    internal_pressure_pa: float
    external_pressure_pa: float


@dataclass(frozen=True)
class TensionProfile:
    """Station forces in input order and closed depth intervals where T_eff=0.

    An isolated neutral point has identical endpoints. An empty tuple means
    there is no neutral depth within the sampled string.
    """

    depths_m: tuple[float, ...]
    effective_tensions_n: tuple[float, ...]
    neutral_intervals_m: tuple[tuple[float, float], ...]


def tension_profile(pipe: Pipe, stations: Iterable[Station]) -> TensionProfile:
    """Interpolate wall force and both pressures linearly between stations.

    Constant section makes effective tension piecewise linear too. On a sign
    change the root fraction from the first endpoint is |T0|/(|T0|+|T1|).
    Supply stations at pressure-gradient or wall-force-gradient changes.
    """
    depths: list[float] = []
    forces: list[float] = []
    neutral: list[tuple[float, float]] = []
    for station in stations:
        z = station.depth_m
        if not isfinite(z) or z < 0 or (depths and z <= depths[-1]):
            raise ValueError(
                "Depths must be finite, nonnegative and strictly increasing"
            )
        force = pipe.effective_tension_n(
            station.true_tension_n,
            station.internal_pressure_pa,
            station.external_pressure_pa,
        )
        if force == 0:
            if forces and forces[-1] == 0:
                neutral[-1] = (neutral[-1][0], z)
            else:
                neutral.append((z, z))
        elif forces and (forces[-1] < 0 < force or force < 0 < forces[-1]):
            previous = abs(forces[-1])
            scale = max(previous, abs(force))
            fraction = (previous / scale) / (previous / scale + abs(force) / scale)
            root = depths[-1] + fraction * (z - depths[-1])
            neutral.append((root, root))
        depths.append(z)
        forces.append(force)
    if len(depths) < 2:
        raise ValueError("A profile needs at least two stations")
    return TensionProfile(tuple(depths), tuple(forces), tuple(neutral))


@dataclass(frozen=True)
class BucklingScreen:
    """Critical compression magnitudes [N] for two distinct boundary conditions."""

    sinusoidal_critical_n: float
    helical_critical_n: float
    sinusoidal_onset_reached: bool
    helical_onset_reached: bool
    radial_clearance_m: float
    developed_pitch_m: float | None

    def wall_contact_offset_m(self, axial_distance_m: float) -> tuple[float, float]:
        """Transverse (x, y) in metres *if* a free-pitch wall-contact helix exists.

        The arbitrary phase places the pipe axis on +x at axial distance zero.
        End transitions and the growth of an imperfection are excluded.
        """
        if self.developed_pitch_m is None:
            raise ValueError(
                "A compressive effective force is required for a developed helix"
            )
        if not isfinite(axial_distance_m):
            raise ValueError("Axial distance must be finite")
        phase = 2 * pi * (axial_distance_m / self.developed_pitch_m)
        return self.radial_clearance_m * cos(phase), self.radial_clearance_m * sin(
            phase
        )


def buckling_screen(
    pipe: Pipe,
    *,
    effective_tension_n: float,
    youngs_modulus_pa: float,
    conduit_id_m: float,
    effective_length_m: float,
    helical_pitch_m: float,
) -> BucklingScreen:
    """Screen a straight, uniform-force span with frictionless circular clearance.

    Euler: C_s = pi**2*EI/Le**2 for the pin-equivalent planar half-wave, where
    Le = K*L is the effective length [m]. For pinned ends K=1.

    Helical modal onset: prescribe an axial repeat H [m] for a periodic span,
    x=a*cos(k*z), y=a*sin(k*z), k=2*pi/H. The Euler-Bernoulli bending energy
    less the work of the compressive dead load C per unit length is
    a**2*(EI*k**4 - C*k**2)/2. Its quadratic coefficient vanishes at
    C_h=EI*k**2. This derived finite-pitch criterion requires periodic
    lateral displacement and slope. It is not a second eigenvalue of the
    pinned span or a universal sinusoidal-to-helical transition load.

    Lubinski, Althouse & Logan (1962), developed vertical helix: with full
    contact at a=(conduit ID - pipe OD)/2 and freely selected pitch, minimizing
    the same energy in k gives k**2=C/(2*EI), H_free=2*pi*sqrt(2*EI/C).
    Radial clearance bounds amplitude and cancels from linear onset. The
    prescribed modal pitch and free postbuckling pitch serve different purposes.

    Small slopes (2*pi*a/H << 1), circular isotropic pipe, elastic bending,
    straight rigid conduit, no torque or friction. The force comparison assumes
    uniform compression over the selected mode. A local force from a varying
    profile is a screening input, not a global variable-load eigenvalue.
    """
    if not isfinite(effective_tension_n):
        raise ValueError("Effective tension must be finite")
    if not all(
        0 < value < float("inf")
        for value in (youngs_modulus_pa, effective_length_m, helical_pitch_m)
    ):
        raise ValueError(
            "Young's modulus, effective length and helical pitch must be finite and positive"
        )
    if not pipe.outer_diameter_m < conduit_id_m < float("inf"):
        raise ValueError("Conduit ID must be finite and greater than pipe OD")
    ei = youngs_modulus_pa * moment_of_inertia(
        pipe.outer_diameter_m, pipe.inner_diameter_m
    )
    sinusoidal = ei * (pi / effective_length_m) ** 2
    helical = ei * (2 * pi / helical_pitch_m) ** 2
    compression = -effective_tension_n
    return BucklingScreen(
        sinusoidal_critical_n=sinusoidal,
        helical_critical_n=helical,
        sinusoidal_onset_reached=within_limit(sinusoidal, compression),
        helical_onset_reached=within_limit(helical, compression),
        radial_clearance_m=(conduit_id_m - pipe.outer_diameter_m) / 2,
        developed_pitch_m=2 * pi * sqrt(2 * ei / compression)
        if compression > 0
        else None,
    )
