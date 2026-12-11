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
from pathlib import Path
from sys import float_info

from digitalmodel.citations import Citation, CitedValue, validate_citation
from digitalmodel.hydrostatics.fluid_column import FT_TO_M, hydrostatic_pressure


# NIST SP 811 (2008), Appendix B.8: international foot/inch, notes 22
# (avoirdupois pound) and 23 (pound-force at exact standard gravity).
# https://nvlpubs.nist.gov/nistpubs/Legacy/SP/nistspecialpublication811e2008.pdf
STANDARD_GRAVITY_M_S2 = 9.80665
KG_PER_LB = 0.45359237
M_PER_INCH = FT_TO_M / 12
# NIST Handbook 44 (2026), Appendix C, section 3, Units of Liquid Volume:
# https://www.nist.gov/system/files/documents/2025/12/30/appc-26-HB44-20251222.pdf
CUBIC_INCHES_PER_US_GALLON = 231
# lb/US gal -> kg/m3; lbf/in2 -> Pa. These follow the exact definitions,
# rather than the rounded gallon and psi factors in SP 811's tables.
KG_M3_PER_PPG = KG_PER_LB / (CUBIC_INCHES_PER_US_GALLON * M_PER_INCH**3)
PA_PER_PSI = KG_PER_LB * STANDARD_GRAVITY_M_S2 / M_PER_INCH**2


# Reuse the existing packaged NIST reference without requiring a wiki overlay.
PACKAGED_CITATION_ROOT = Path(__file__).resolve().parents[1] / "drilling_riser"


@dataclass(frozen=True)
class UnitConversion(CitedValue):
    supporting_citations: tuple[Citation, ...] = ()


def unit_conversion_sidecar() -> dict[str, UnitConversion]:
    """Return conversion values with a validated Citation outside numeric payloads.

    SP 811 supplies the exact mass, length and gravity definitions. Its gallon
    entry is rounded; the exact 231 cubic inch US liquid gallon is supplied by
    NIST Handbook 44 (2026), Appendix C, section 3, Units of Liquid Volume.
    """
    sp811 = Citation(
        code_id="NIST-SP-811",
        publisher="NIST",
        revision="2008",
        section="Appendix B.8 (foot, inch, US gallon, atmosphere; notes 22 and 23)",
        wiki_path="wikis/engineering-standards/wiki/standards/nist-sp-811.md",
        source_sibling="generic",
        note=(
            "kg/m3 per ppg = kg/lb / (231 * (m/inch)**3); "
            "Pa/psi = kg/lb * standard gravity / (m/inch)**2."
        ),
    )
    hb44 = Citation(
        code_id="NIST-HB-44",
        publisher="NIST",
        revision="2026",
        section="Appendix C, section 3, Units of Liquid Volume",
        wiki_path="wikis/engineering-standards/wiki/standards/nist-hb-44.md",
        source_sibling="generic",
    )
    validate_citation(sp811, repo_root=PACKAGED_CITATION_ROOT)
    validate_citation(hb44, repo_root=PACKAGED_CITATION_ROOT)
    return {
        "STANDARD_GRAVITY_M_S2": UnitConversion(STANDARD_GRAVITY_M_S2, sp811, "m/s2"),
        "KG_PER_LB": UnitConversion(KG_PER_LB, sp811, "kg/lb"),
        "FT_TO_M": UnitConversion(FT_TO_M, sp811, "m/ft"),
        "M_PER_INCH": UnitConversion(M_PER_INCH, sp811, "m/inch"),
        "CUBIC_INCHES_PER_US_GALLON": UnitConversion(
            CUBIC_INCHES_PER_US_GALLON, hb44, "inch3/US gal"
        ),
        "KG_M3_PER_PPG": UnitConversion(
            KG_M3_PER_PPG, sp811, "(kg/m3)/(lb/US gal)", supporting_citations=(hb44,)
        ),
        "PA_PER_PSI": UnitConversion(PA_PER_PSI, sp811, "Pa/psi"),
    }


def _finite(value: float, name: str) -> float:
    if not isfinite(value):
        raise ValueError(f"{name} must be finite")
    return float(value)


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
        unit_conversion_sidecar()
        return cls(density_ppg * KG_M3_PER_PPG, vertical_length_ft * FT_TO_M)


def stack_pressure_pa(layers: Iterable[FluidLayer]) -> float:
    """Return the pressure rise in Pa from top to bottom at standard gravity."""
    unit_conversion_sidecar()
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
    citations: tuple[Citation, ...]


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
        self,
        *,
        formation_pressure_pa: float,
        initial_drill_pipe_pa: float = 0.0,
        reference_absolute_pa: float = 101325.0,
    ) -> NegativePressureTest:
        """Predict sound and fully equilibrated leaking endpoints after shut-in.

        Supply formation gauge pressure at the barrier datum and drill pipe
        gauge pressure after bleed-down. A sound barrier holds the initial
        datum pressure. For a communicating leak, the final datum pressure
        equals the constant formation pressure. Each gauge therefore rises by
        formation_pressure_pa - (initial_drill_pipe_pa + drill_head_pa).

        Positive initial underbalance must exceed a roundoff allowance of
        16 machine epsilons times the largest magnitude of the pressure operands
        (formation gauge, initial drill gauge or drill head). This numerical
        allowance is not a measurement tolerance.

        reference_absolute_pa is the absolute pressure at zero gauge for both
        lines and the formation. The default is one standard atmosphere
        (NIST SP 811, Appendix B.8); supply the actual reference when known.
        Both endpoint pairs must have strictly positive absolute pressure.
        For a calculated gauge, the margin above vacuum must exceed the
        roundoff allowance scaled to the operands for that endpoint.
        Negative gauge readings can therefore be feasible. Positive absolute
        pressure alone does not establish a liquid phase: vapor pressure and
        fluid temperature are not supplied. Agreement between the lines is
        possible at both endpoints. Time to equilibrate and flow-back volume
        require additional physics.
        """
        citations = (unit_conversion_sidecar()["PA_PER_PSI"].citation,)
        reference = _finite(reference_absolute_pa, "reference_absolute_pa")
        if reference <= 0:
            raise ValueError("reference_absolute_pa must be positive")
        initial = _finite(initial_drill_pipe_pa, "initial_drill_pipe_pa")
        sound = LinePressures(initial, self.return_pressure_pa(initial))
        formation = _finite(formation_pressure_pa, "formation_pressure_pa")
        rise = fsum((formation, -self._drill_head_pa, -initial))
        relative_roundoff = 16 * float_info.epsilon
        roundoff_pa = relative_roundoff * max(
            abs(formation), self._drill_head_pa, abs(initial)
        )
        if rise <= roundoff_pa:
            raise ValueError(
                "a negative pressure test requires positive initial underbalance "
                "greater than the roundoff allowance"
            )
        leaking = LinePressures(
            formation - self._drill_head_pa, formation - self._return_head_pa
        )
        # The sound drill gauge is supplied directly. Each calculated gauge
        # can lose precision at the scale of the heads used to obtain it.
        sound_return_scale = max(reference, abs(initial), self._drill_head_pa, self._return_head_pa)
        leaking_scale = max(reference, abs(formation))
        for label, gauge, scale in (
            ("sound", sound.drill_pipe_pa, 0.0),
            ("sound", sound.kill_line_pa, sound_return_scale),
            ("leaking", leaking.drill_pipe_pa, max(leaking_scale, self._drill_head_pa)),
            ("leaking", leaking.kill_line_pa, max(leaking_scale, self._return_head_pa)),
        ):
            absolute_pa = reference + _finite(gauge, "endpoint gauge pressure")
            if absolute_pa <= relative_roundoff * scale:
                raise ValueError(
                    f"{label} endpoint requires positive absolute pressure; "
                    "the full liquid column is infeasible"
                )
        return NegativePressureTest(sound, leaking, rise, citations)
