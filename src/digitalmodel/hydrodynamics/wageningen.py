"""B-series open-water screening at Re=2e6; see the method note.

Oosterveld & van Oossanen (1975), Table 5, doi:10.3233/ISP-1975-2225102.
No Reynolds, cavitation, hull or four-quadrant corrections are established.
"""
from dataclasses import dataclass
import math

from ._wageningen_data import KQ_TERMS, KT_TERMS
from .propeller_rudder import kt_from_poly


def _finite(name, value, *, positive=False):
    if not math.isfinite(value) or (value <= 0 if positive else value < 0):
        raise ValueError(f"{name} must be finite and {'positive' if positive else 'nonnegative'}")


@dataclass(frozen=True)
class WageningenBSeries:
    """Geometry ratios; broad regression envelope, not a tested-geometry claim."""

    blades: int
    pitch_ratio: float
    expanded_area_ratio: float

    def __post_init__(self):
        if isinstance(self.blades, bool) or not isinstance(self.blades, int) or not 2 <= self.blades <= 7:
            raise ValueError("blades must be an integer from 2 to 7")
        if not 0.5 <= self.pitch_ratio <= 1.4:
            raise ValueError("pitch_ratio must be in [0.5, 1.4]")
        if not 0.3 <= self.expanded_area_ratio <= 1.05:
            raise ValueError("expanded_area_ratio must be in [0.3, 1.05]")

    def polynomial_coefficients(self):
        """Return KT, KQ tuples in ascending powers of J for existing workflows."""
        def reduce(terms):
            return tuple(math.fsum(
                c * self.pitch_ratio**t * self.expanded_area_ratio**u * self.blades**v
                for c, s, t, u, v in terms if s == power
            ) for power in range(4))
        return reduce(KT_TERMS), reduce(KQ_TERMS)

    def free_running_j(self):
        """First positive KT zero (zero thrust, NOT ship resistance equilibrium)."""
        c = self.polynomial_coefficients()[0]
        if c[0] <= 0:
            raise ValueError("positive bollard thrust is not established")
        # Split the cubic at stationary points, so no earlier zero is skipped.
        a, b, d = 3*c[3], 2*c[2], c[1]
        critical = []
        if a and b*b - 4*a*d >= 0:
            root = math.sqrt(b*b - 4*a*d)
            critical = [(-b-root)/(2*a), (-b+root)/(2*a)]
        elif not a and b:
            critical = [-d/b]
        degree = max(i for i, value in enumerate(c) if value)
        bound = 1 + max(abs(value/c[degree]) for value in c[:degree])
        low = 0.0
        for high in sorted(x for x in critical if 0 < x < bound) + [bound]:
            if kt_from_poly(high, c) <= 0:
                for _ in range(60):
                    mid = (low + high)/2
                    if kt_from_poly(mid, c) > 0:
                        low = mid
                    else:
                        high = mid
                return (low + high)/2
            low = high
        raise ValueError("positive zero-thrust endpoint is not established")

    def coefficients(self, J):
        """KT and KQ (not 10*KQ), limited to the positive-thrust branch."""
        _finite("J", J)
        endpoint = self.free_running_j()
        if J > endpoint + 1e-12:
            raise ValueError("J exceeds the zero-thrust free-running point")
        kt, kq = (kt_from_poly(J, c) for c in self.polynomial_coefficients())
        if kq <= 0:
            raise ValueError("positive torque is not established")
        return max(0.0, kt), kq


def momentum_rudder_inflow(advance_m_s, thrust_N, density_kg_m3, diameter_m, *, wake_development):
    """Uniform axial velocity inside the slipstream, m/s.

    wake_development is an explicit development fraction: 0 at disk, 1 in far
    wake. Intermediate placement calibration is not established. This is not
    the hull wake fraction. Momentum theory alone supplies no distance law.
    MIT Unified Engineering, Thermodynamics section 11.7.3 (actuator disk).
    """
    for name, value in (("advance", advance_m_s), ("thrust", thrust_N)):
        _finite(name, value)
    for name, value in (("density", density_kg_m3), ("diameter", diameter_m)):
        _finite(name, value, positive=True)
    if not 0 <= wake_development <= 1:
        raise ValueError("wake_development must be in [0, 1]")
    area = math.pi * diameter_m**2 / 4
    loading = 2 * thrust_N / (density_kg_m3 * area)
    far = math.hypot(advance_m_s, math.sqrt(loading))
    # Rationalized difference avoids cancellation at vanishing thrust.
    induced = loading / (2 * (far + advance_m_s)) if far else 0.0
    return advance_m_s + (1 + wake_development) * induced


@dataclass(frozen=True)
class OpenWaterPoint:
    J: float
    KT: float
    KQ: float
    thrust_N: float
    torque_Nm: float
    power_W: float
    rudder_inflow_m_s: float
    validation: str = "not established: physical validation and rudder placement calibration"


def open_water_point(series, J, *, n_rev_s, diameter_m, density_kg_m3, wake_development):
    """Turning-ahead point from bollard through zero thrust; SI dimensions."""
    for name, value in (("n_rev_s", n_rev_s), ("diameter", diameter_m), ("density", density_kg_m3)):
        _finite(name, value, positive=True)
    n_rev_s, diameter_m, density_kg_m3 = map(float, (n_rev_s, diameter_m, density_kg_m3))
    kt, kq = series.coefficients(J)
    thrust = kt * density_kg_m3 * n_rev_s**2 * diameter_m**4
    torque = kq * density_kg_m3 * n_rev_s**2 * diameter_m**5
    inflow = momentum_rudder_inflow(
        J*n_rev_s*diameter_m, thrust, density_kg_m3, diameter_m,
        wake_development=wake_development,
    )
    return OpenWaterPoint(J, kt, kq, thrust, torque, 2*math.pi*n_rev_s*torque, inflow)
