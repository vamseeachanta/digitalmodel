"""Static liquid columns and shut-in negative pressure test endpoints.

Depth increases downward. Integrating dp/dz = rho*g through homogeneous
layers gives the pressure rise H = sum(rho_i*g*h_i), where h_i is the true
vertical thickness. At a common connection, p_drill + H_drill = p_return
+ H_return. All boundary pressures use the same gauge reference.

For a negative test, trace each path from its gauge to the test side of the
barrier. Include any shared interval in both paths. For example, a displaced
path can contain seawater over a spacer over remaining mud. The model assumes
connected, liquid-filled lines, fixed interfaces and hydrostatic equilibrium.
"""

from collections.abc import Iterable
from dataclasses import dataclass
from math import fsum, isfinite

from digitalmodel.hydrostatics.fluid_column import FT_TO_M, hydrostatic_pressure


STANDARD_GRAVITY_M_S2 = 9.80665
KG_PER_LB = 0.45359237
M_PER_INCH = FT_TO_M / 12
CUBIC_INCHES_PER_US_GALLON = 231
KG_M3_PER_PPG = KG_PER_LB / (CUBIC_INCHES_PER_US_GALLON * M_PER_INCH**3)
PA_PER_PSI = KG_PER_LB * STANDARD_GRAVITY_M_S2 / M_PER_INCH**2


def _finite(value: float, name: str) -> float:
    if not isfinite(value):
        raise ValueError(f"{name} must be finite")
    return value


@dataclass(frozen=True)
class FluidLayer:
    """One constant-density interval, measured vertically downward in SI."""

    density_kg_m3: float
    vertical_length_m: float

    def __post_init__(self) -> None:
        if _finite(self.density_kg_m3, "density_kg_m3") <= 0:
            raise ValueError("density_kg_m3 must be positive")
        if _finite(self.vertical_length_m, "vertical_length_m") < 0:
            raise ValueError("vertical_length_m must be nonnegative")

    @classmethod
    def from_oilfield(
        cls, density_ppg: float, vertical_length_ft: float
    ) -> "FluidLayer":
        """Construct a layer from lb/US gal and true vertical feet."""
        return cls(density_ppg * KG_M3_PER_PPG, vertical_length_ft * FT_TO_M)


def stack_pressure_pa(layers: Iterable[FluidLayer]) -> float:
    """Return the pressure rise in Pa from top to bottom at standard gravity."""
    head = fsum(
        hydrostatic_pressure(
            layer.density_kg_m3, layer.vertical_length_m, STANDARD_GRAVITY_M_S2
        )
        for layer in layers
    )
    return _finite(head, "column pressure rise")


@dataclass(frozen=True)
class LinePressures:
    """Simultaneous drill pipe and kill line gauge readings in Pa."""

    drill_pipe_pa: float
    kill_line_pa: float


@dataclass(frozen=True)
class NegativePressureTest:
    """Expected gauge pairs and the shut-in pressure rise on either line."""

    sound: LinePressures
    leaking: LinePressures
    pressure_buildup_pa: float


class UTube:
    """Drill pipe and annulus or kill line connected at a common depth.

    Each stack spans its own gauge elevation to the same datum. Raw gauges
    should agree when the two hydrostatic heads are equal. For different
    heads, compare readings after transferring them to the same datum.
    """

    def __init__(
        self, drill_pipe: Iterable[FluidLayer], return_line: Iterable[FluidLayer]
    ):
        self._drill_head_pa = stack_pressure_pa(drill_pipe)
        self._return_head_pa = (
            self._drill_head_pa
            if return_line is drill_pipe
            else stack_pressure_pa(return_line)
        )

    def return_pressure_pa(self, drill_pipe_pa: float) -> float:
        """Return the balancing surface gauge pressure on the return line."""
        return fsum(
            (
                _finite(drill_pipe_pa, "drill_pipe_pa"),
                self._drill_head_pa,
                -self._return_head_pa,
            )
        )

    def lines_agree(
        self, drill_pipe_pa: float, return_line_pa: float, *, tolerance_pa: float
    ) -> bool:
        """Compare measured gauges after head correction with an absolute Pa tolerance."""
        if _finite(tolerance_pa, "tolerance_pa") < 0:
            raise ValueError("tolerance_pa must be nonnegative")
        expected = self.return_pressure_pa(drill_pipe_pa)
        return abs(_finite(return_line_pa, "return_line_pa") - expected) <= tolerance_pa

    def negative_pressure_test(
        self, *, formation_pressure_pa: float, initial_drill_pipe_pa: float = 0.0
    ) -> NegativePressureTest:
        """Predict sound and fully equilibrated leaking endpoints after shut-in.

        Supply formation gauge pressure at the barrier datum and drill pipe
        gauge pressure after bleed-down. A sound barrier holds the initial
        datum pressure. For a communicating leak, the final datum pressure
        equals the constant formation pressure. Each gauge therefore rises by
        formation_pressure_pa - (initial_drill_pipe_pa + drill_head_pa).

        Positive initial underbalance is required. Agreement between the lines
        is possible at both endpoints. Time to equilibrate and flow-back volume
        require additional physics.
        """
        sound = LinePressures(
            initial_drill_pipe_pa, self.return_pressure_pa(initial_drill_pipe_pa)
        )
        formation = _finite(formation_pressure_pa, "formation_pressure_pa")
        rise = fsum((formation, -self._drill_head_pa, -initial_drill_pipe_pa))
        if rise <= 0:
            raise ValueError(
                "a negative pressure test requires positive initial underbalance"
            )
        leaking = LinePressures(
            formation - self._drill_head_pa, formation - self._return_head_pa
        )
        return NegativePressureTest(sound, leaking, rise)
