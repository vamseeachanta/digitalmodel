# ABOUTME: Pipeline wall thickness design checks per DNV-ST-F101 and API RP 1111
# ABOUTME: Dataclass + analyzer pattern for burst, collapse, propagation, combined loading

"""
Pipeline Wall Thickness Design Checks

Design code checks per DNV-ST-F101 (submarine pipeline systems) and
API RP 1111 (offshore hydrocarbon pipelines).

Implements:
- Pressure containment (burst) - DNV Sec 5 D401, API 4.3.1.1
- Local buckling / collapse     - DNV Sec 5 D500, API 4.3.2
- Propagation buckling          - DNV Sec 5 D600, API 4.3.3
- Combined loading (P+M+T)      - DNV Sec 5 D700

Standards: DNV-OS-F101 (October 2013), the edition the DNV factors were checked
against (DNV-ST-F101 2021 was not checked, #1588); API RP 1111 (2015)
Units: SI throughout (metres, Pascals, Newtons)
"""

from dataclasses import dataclass, field
from enum import Enum
from inspect import signature
from typing import Dict, Optional
import math
import logging

import numpy as np

from digitalmodel import codes as _codes
from digitalmodel.common import validate as _validate
from digitalmodel.subsea.pipeline.pipeline_pressure import dnv_containment_resistance_factor
from digitalmodel.common.limits import within_limit
from digitalmodel.common.validate import finite

logger = logging.getLogger(__name__)


# ---------------------------------------------------------------------------
# Enums
# ---------------------------------------------------------------------------

class DesignCode(Enum):
    DNV_ST_F101 = "DNV-ST-F101"
    DNV_ST_F201 = "DNV-ST-F201"
    API_RP_1111 = "API-RP-1111"
    API_RP_2RD = "API-RP-2RD"
    API_STD_2RD = "API-STD-2RD"
    PD_8010_2 = "PD-8010-2"
    ASME_B31_8 = "ASME-B31.8"
    ISO_13623 = "ISO-13623"
    ASME_B31_4 = "ASME-B31.4"


#: Governing code reference for each design code (used by WallThicknessResult).
_CODE_REFERENCES = {
    DesignCode.DNV_ST_F101: _codes.DNV_ST_F101,
    DesignCode.DNV_ST_F201: _codes.DNV_ST_F201,
    DesignCode.API_RP_1111: _codes.API_RP_1111,
    DesignCode.API_RP_2RD: _codes.API_RP_2RD,
    DesignCode.API_STD_2RD: _codes.API_STD_2RD,
    DesignCode.PD_8010_2: _codes.PD_8010_2,
    DesignCode.ASME_B31_8: _codes.ASME_B31_8,
    DesignCode.ISO_13623: _codes.ISO_13623,
    DesignCode.ASME_B31_4: _codes.ASME_B31_4,
}


#: Codes whose registered strategy includes a moment-tension interaction
#: check. The other strategies evaluate pressure only (#4277 items 15, 16).
MOMENT_TENSION_CODES = frozenset(
    {DesignCode.DNV_ST_F101, DesignCode.DNV_ST_F201, DesignCode.API_STD_2RD}
)


@dataclass(frozen=True)
class CodeEdition:
    """Metadata for a specific edition/revision of a design code."""

    code: DesignCode
    edition_year: int
    edition_label: str

    @property
    def display_label(self) -> str:
        return f"{self.code.value}, {self.edition_label} ({self.edition_year})"


class SafetyClass(Enum):
    LOW = "low"
    MEDIUM = "medium"
    HIGH = "high"


class FabricationType(Enum):
    """Linepipe manufacturing routes named in DNV-OS-F101 (2013) Table 5-5."""

    SEAMLESS = "seamless"
    UOE = "uoe"
    UO = "uo"
    TRB = "trb"
    ERW = "erw"


def wall_tolerance_os_f101_2005(wall_thickness, fabrication, *, assume_thick_row=False) -> float:
    """Negative wall tolerance as a fraction of the nominal wall (#5704).

    DNV-OS-F101 (January 2000, amended October 2005) Table 6-14, p. 63,
    wall thickness rows as printed:

    - t <= 15 mm: welded +-0.75 mm, seamless +-12.5 % t;
    - 15 < t < 20 mm: welded +-1.0 mm, seamless +-12.5 % t;
    - t <= 20 mm: welded +1.5 / -1.0 mm, seamless +-10 % t but max. 3 mm.

    The third row is printed t <= 20 mm (all four official prints:
    2000-01, 2002-04, 2003-10 and 2005-10). It overlaps the two rows above
    and covers no wall above 20 mm, so
    Table 6-14 prints no row for walls above 20 mm.
    Its companion Table 6-15 (supplementary requirements,
    enhanced dimensional requirements, p. 64 of the 2005-10 print) uses
    the same three wall rows and prints the third as t >= 20 mm in all
    four prints. That supports reading Table 6-14's third row as
    t >= 20 mm, but Table 6-14 itself does not print it (register
    PIPE-093/096/097). This helper therefore:

    - for t < 20 mm uses the first two rows and does not take the
      overlapping third row (which would give seamless 10 % t, welded
      1.0 mm);
    - at t = 20 mm uses the third row, the only printed row covering it;
    - above 20 mm raises ``ValueError`` unless ``assume_thick_row=True``,
      which applies the inferred t >= 20 mm reading of the third row.

    ``wall_thickness`` is the specified nominal wall in metres (int, float
    or NumPy real); ``fabrication`` a :class:`FabricationType` or its
    value, every route but ``SEAMLESS`` being welded. The result is the
    ``PipeGeometry.fabrication_tolerance`` input. That field's 0.125
    default is the seamless t <= 15 mm and 15 < t < 20 mm rows.
    """
    if (
        isinstance(wall_thickness, (bool, np.bool_))
        or not isinstance(wall_thickness, (int, float, np.integer, np.floating))
    ):
        raise ValueError(
            "Wall thickness must be a real number in metres (int, float or "
            "NumPy real; Decimal and Fraction are not accepted), got "
            f"{type(wall_thickness).__name__}"
        )
    if not isinstance(assume_thick_row, (bool, np.bool_)):
        raise ValueError("assume_thick_row must be True or False")
    t = float(wall_thickness)
    if not math.isfinite(t) or t <= 0:
        raise ValueError("Wall thickness must be finite and positive")
    try:
        route = FabricationType(fabrication)
    except (ValueError, TypeError):
        raise ValueError(f"Unknown fabrication route: {fabrication!r}") from None
    t_mm = round(t * 1000.0, 9)
    if t_mm > 20.0 and not assume_thick_row:
        raise ValueError(
            f"Wall {t * 1000.0:.12g} mm is above the rows of DNV-OS-F101 (2000/2005) "
            "Table 6-14: its third row is printed t <= 20 mm, so Table 6-14 "
            "prints no row for walls above 20 mm. Companion Table 6-15 prints "
            "the same row as t >= 20 mm, which supports that reading of "
            "Table 6-14, but Table 6-14 does not print it (register "
            "PIPE-093/096/097). Pass assume_thick_row=True to apply that "
            "reading."
        )
    if route is FabricationType.SEAMLESS:
        if t_mm < 20.0:
            return 0.125
        return min(0.10 * t_mm, 3.0) / t_mm
    if t_mm <= 0.75:
        raise ValueError("Welded wall tolerance must leave a positive wall thickness")
    if t_mm <= 15.0:
        return 0.75 / t_mm
    return 1.0 / t_mm


# ---------------------------------------------------------------------------
# Dataclasses
# ---------------------------------------------------------------------------

@dataclass
class PipeGeometry:
    """Pipe geometric properties (SI units: metres)."""

    outer_diameter: float
    wall_thickness: float
    corrosion_allowance: float = 0.0
    # 0.125: DNV-OS-F101 (2000/2005) Table 6-14, seamless,
    # t <= 15 mm and 15 < t < 20 mm rows. Other routes and walls:
    # wall_tolerance_os_f101_2005(); its docstring states the third-row conflict.
    fabrication_tolerance: float = 0.125

    def __post_init__(self):
        self.validate()

    def validate(self) -> None:
        for field_name, label in (
            ("outer_diameter", "Outer diameter"),
            ("wall_thickness", "Wall thickness"),
            ("corrosion_allowance", "Corrosion allowance"),
            ("fabrication_tolerance", "Fabrication tolerance"),
        ):
            # real() refuses bool, np.bool_, complex, text and None: True
            # would otherwise be read as a 1 m diameter, wall or allowance.
            value = _validate.real(label, getattr(self, field_name))
            if not math.isfinite(value):
                raise ValueError(f"{label} must be finite")
            setattr(self, field_name, value)
        if self.outer_diameter <= 0:
            raise ValueError("Outer diameter must be positive")
        if self.wall_thickness <= 0:
            raise ValueError("Wall thickness must be positive")
        if self.wall_thickness >= self.outer_diameter / 2:
            raise ValueError("Wall thickness must be less than half the outer diameter")
        if self.corrosion_allowance < 0:
            raise ValueError("Corrosion allowance must be non-negative")
        if not 0 <= self.fabrication_tolerance < 1:
            raise ValueError("Fabrication tolerance must be in [0, 1)")

    def validate_remaining_wall(self) -> None:
        """Require a load-bearing section before evaluating pressure capacity."""
        if self.corrosion_allowance >= self.wall_thickness:
            raise ValueError("Remaining wall thickness must be positive")

    @property
    def t1(self) -> float:
        """Corroded, fabrication-reduced wall thickness per DNV-ST-F101.

        ``t1 = t (1 - f) - c``: the fabrication tolerance ``f`` is a fraction
        of the nominal wall and the corrosion allowance ``c`` an absolute
        loss, the same basis as ``subsea.pipeline.pipeline_pressure``
        (``dnv_burst_resistance`` and its inverse ``dnv_wall_thickness``).
        """
        self.validate_remaining_wall()
        t1 = self.wall_thickness * (1 - self.fabrication_tolerance) - self.corrosion_allowance
        # Rounding the product can leave one floating-point step of nominal
        # wall when the decimal deductions consume the entire section.
        if t1 <= math.ulp(self.wall_thickness):
            raise ValueError(
                "Corroded, fabrication-reduced wall thickness t1 must be positive"
            )
        return t1

    @property
    def t2(self) -> float:
        """Corroded wall thickness (no fabrication tolerance deduction)."""
        self.validate_remaining_wall()
        return self.wall_thickness - self.corrosion_allowance

    @property
    def inner_diameter(self) -> float:
        return self.outer_diameter - 2 * self.wall_thickness

    @property
    def d_over_t(self) -> float:
        return self.outer_diameter / self.wall_thickness


@dataclass
class PipeMaterial:
    """Pipe material properties (SI units: Pascals)."""

    grade: str
    smys: float  # Specified Minimum Yield Strength (Pa)
    smts: float  # Specified Minimum Tensile Strength (Pa)
    youngs_modulus: float = 207e9  # Pa
    poissons_ratio: float = 0.3
    fabrication_type: FabricationType = FabricationType.SEAMLESS

    @classmethod
    def from_config(cls, config: dict) -> "PipeMaterial":
        """Read workflow material fields with the existing grade default."""
        fields = {"grade": "unspecified", **config}
        return cls(**fields)

    def __post_init__(self):
        self.validate()

    def validate(self) -> None:
        for field_name in ("smys", "smts", "youngs_modulus", "poissons_ratio"):
            setattr(self, field_name, finite(field_name, getattr(self, field_name)))
        self.fabrication_type = FabricationType(self.fabrication_type)
        # Isotropic elasticity needs positive shear and bulk moduli,
        # G = E/(2(1+nu)) > 0 and K = E/(3(1-2nu)) > 0, so -1 < nu < 0.5;
        # the incompressible limit nu = 0.5 is kept. Outside this range the
        # elastic collapse term 2E(t/D)^3/(1-nu^2) divides by zero or flips sign.
        if not -1 < self.poissons_ratio <= 0.5:
            raise ValueError("Poisson's ratio must be in (-1, 0.5]")
        if self.smys <= 0:
            raise ValueError("SMYS must be positive")
        if self.smts <= 0:
            raise ValueError("SMTS must be positive")
        if self.smts < self.smys:
            raise ValueError("SMTS must be >= SMYS")
        if self.youngs_modulus <= 0:
            raise ValueError("Young's modulus must be positive")

    @property
    def alpha_fab(self) -> float:
        """Maximum fabrication factor, DNV-OS-F101 (October 2013) Table 5-5."""
        return {
            FabricationType.SEAMLESS: 1.00,
            FabricationType.UO: 0.93,
            FabricationType.TRB: 0.93,
            FabricationType.ERW: 0.93,
            FabricationType.UOE: 0.85,
        }[self.fabrication_type]


@dataclass
class DesignLoads:
    """Applied design loads (SI units)."""

    internal_pressure: float = 0.0  # Pa  (local incidental pressure p_li)
    external_pressure: float = 0.0  # Pa
    bending_moment: float = 0.0     # N·m
    effective_tension: float = 0.0  # N

    def __post_init__(self):
        self.validate()

    def validate(self) -> None:
        for name in ("internal_pressure", "external_pressure", "bending_moment", "effective_tension"):
            # Subtract pressures as floats so unsigned instrument readings cannot wrap.
            setattr(self, name, finite(name, getattr(self, name)))
        # Pressures are absolute. A negative internal pressure stood for a net
        # external pressure that no collapse check saw, and the result was safe.
        for name in ("internal_pressure", "external_pressure"):
            if getattr(self, name) < 0.0:
                raise ValueError(f"{name} must not be negative, got {getattr(self, name)!r}")

    @property
    def net_internal_pressure(self) -> float:
        return max(self.internal_pressure - self.external_pressure, 0.0)


@dataclass
class DesignFactors:
    """Partial safety factors per DNV-ST-F101 Table 5-3."""

    safety_class: SafetyClass = SafetyClass.MEDIUM

    def __post_init__(self):
        self.safety_class = SafetyClass(self.safety_class)

    @property
    def gamma_sc(self) -> float:
        """Safety class resistance factor for pressure containment, Table 5-3.

        Without the system pressure test; see :attr:`gamma_sc_containment`.
        """
        return {
            SafetyClass.LOW: 1.046,
            SafetyClass.MEDIUM: 1.138,
            SafetyClass.HIGH: 1.308,
        }[self.safety_class]

    @property
    def gamma_sc_containment(self) -> float:
        """Factor on p_b / gamma_m, with the system pressure test included.

        DNV-OS-F101 (October 2013) Table 5-3 note 2: in safety class low the
        system pressure test governs and adds 3 %, 1.046 x 1.03 = 1.07738.
        Medium and high keep ``gamma_sc``. The value comes from
        ``subsea.pipeline.pipeline_pressure``, where medium is named normal.
        """
        name = "normal" if self.safety_class is SafetyClass.MEDIUM else self.safety_class.value
        return dnv_containment_resistance_factor(name)

    @property
    def gamma_sc_other(self) -> float:
        """Safety class resistance factor for the other limit states.

        DNV-OS-F101 (October 2013) Table 5-3, row "Other". It applies to
        collapse (Eq. 5.10), propagation buckling (Eq. 5.15) and combined
        loading (Eq. 5.28).
        """
        return {
            SafetyClass.LOW: 1.04,
            SafetyClass.MEDIUM: 1.14,
            SafetyClass.HIGH: 1.26,
        }[self.safety_class]

    @property
    def gamma_m(self) -> float:
        """Material resistance factor."""
        return 1.15

    @property
    def gamma_inc(self) -> float:
        """Condition load effect factor (normal operation)."""
        return 1.0


@dataclass
class WallThicknessResult:
    """Aggregated results from all wall thickness design checks."""

    checks: Dict[str, float] = field(default_factory=dict)
    is_safe: bool = True
    governing_check: Optional[str] = None
    max_utilisation: float = 0.0
    details: Dict[str, Dict[str, float]] = field(default_factory=dict)
    code_reference: str = ""   # governing design code, e.g. "DNV-OS-F101 (2013)"
    # Nonzero loads that no check of the selected code evaluated. A result
    # with unevaluated loads is never safe (#4277 items 15, 16).
    unevaluated_loads: tuple = ()


# ---------------------------------------------------------------------------
# Analyzer
# ---------------------------------------------------------------------------

class WallThicknessAnalyzer:
    """Pipeline wall thickness design checker.

    Supports DNV-ST-F101 and API RP 1111 design codes.
    """

    def __init__(
        self,
        geometry: PipeGeometry,
        material: PipeMaterial,
        loads: DesignLoads,
        factors: DesignFactors,
        code: DesignCode = DesignCode.DNV_ST_F101,
        edition: Optional[int] = None,
        zone: str = "pipeline",
    ):
        self.geometry = geometry
        self.material = material
        self.loads = loads
        self.factors = factors
        self.code = DesignCode(code)
        self.edition = edition
        # Location zone for codes whose burst factor depends on it: "pipeline"
        # or "riser" (riser and platform piping). Codes without a zone
        # parameter accept only "pipeline" (#5152).
        self.zone = zone
        edition_str = f", edition={edition}" if edition else ""
        logger.info(
            f"WallThicknessAnalyzer initialised: code={self.code.value}{edition_str}, "
            f"OD={geometry.outer_diameter:.4f} m, WT={geometry.wall_thickness:.4f} m, "
            f"grade={material.grade}"
        )

    # ------------------------------------------------------------------
    # DNV-ST-F101 checks
    # ------------------------------------------------------------------

    def _validate_inputs(self) -> None:
        # Callers can update the same section and loads between checks.
        self.geometry.validate()
        self.geometry.validate_remaining_wall()
        self.material.validate()
        self.loads.validate()

    def check_pressure_containment(self) -> tuple[float, Dict[str, float]]:
        """DNV-ST-F101 Sec 5 D401 — pressure containment (burst).

        Returns:
            (utilisation, details_dict)
        """
        self._validate_inputs()
        t1 = self.geometry.t1
        D = self.geometry.outer_diameter
        smys = self.material.smys
        smts = self.material.smts

        # Material strength factors per DNV-ST-F101 Table 5-4
        f_y = 0.96
        f_u = 0.96

        # Characteristic burst pressure — Eq 5.8 (general, thin-wall form)
        f_cb = min(f_y * smys, f_u * smts / 1.15)
        p_b = (2 * t1 / (D - t1)) * (2 / math.sqrt(3)) * f_cb

        # Design pressure resistance
        gamma_sc = self.factors.gamma_sc_containment
        gamma_m = self.factors.gamma_m
        gamma_inc = self.factors.gamma_inc
        p_b_design = p_b / (gamma_sc * gamma_m * gamma_inc)

        # Net pressure demand
        p_net = self.loads.internal_pressure - self.loads.external_pressure

        if p_b_design <= 0:
            utilisation = float("inf") if p_net > 0 else 0.0
        else:
            utilisation = p_net / p_b_design

        details = {
            "t1": t1,
            "f_cb": f_cb,
            "p_b": p_b,
            "gamma_sc": gamma_sc,
            "gamma_m": gamma_m,
            "gamma_inc": gamma_inc,
            "p_b_design": p_b_design,
            "p_net": p_net,
            "utilisation": utilisation,
        }

        logger.info(
            f"Pressure containment: p_b={p_b / 1e6:.2f} MPa, "
            f"p_b_design={p_b_design / 1e6:.2f} MPa, util={utilisation:.3f}"
        )
        return utilisation, details

    def check_collapse(self) -> tuple[float, Dict[str, float]]:
        """DNV-ST-F101 local buckling by external pressure (system collapse).

        DNV-OS-F101 (October 2013) Sec. 5 D401, on the minimum wall t1.

        Returns:
            (utilisation, details_dict)
        """
        self._validate_inputs()
        strategy = self._strategy_for(DesignCode.DNV_ST_F101)
        return strategy._check_collapse(
            self.geometry, self.material, self.loads, self.factors
        )

    @staticmethod
    def _solve_collapse_pressure(
        p_el: float, p_p: float, f_0: float, D: float, t: float,
        tol: float = 1.0, max_iter: int = 200,
    ) -> float:
        """Solve DNV-ST-F101 Eq 5.9 for characteristic collapse pressure.

        Uses bisection on:
            g(p_c) = (p_c - p_el)*(p_c^2 - p_p^2) - p_c*p_el*p_p*f_0*D/t

        Note: RHS uses p_p (not p_p^2) for dimensional consistency (Pa^3).
        """
        coeff = p_el * p_p * f_0 * D / t

        def g(pc: float) -> float:
            return (pc - p_el) * (pc**2 - p_p**2) - pc * coeff

        # Bracket: the physical (smallest positive) root always lies in
        # (0, min(p_el, p_p)) — collapse cannot exceed either the elastic or
        # the plastic limit. g(0) = p_el*p_p^2 > 0 and
        # g(min(p_el, p_p)) = -min(p_el, p_p)*coeff < 0, so this bracket is
        # always valid. The previous bracket (0, max(p_el, p_p)*1.5) converged
        # to a spurious high root of the cubic whenever p_p > p_el (deepwater,
        # thin t2/D), overstating collapse resistance ~5x (regression: tests/test_wall_thickness_collapse_solver.py).
        lo, hi = 0.0, min(p_el, p_p)

        for _ in range(max_iter):
            mid = (lo + hi) / 2
            if hi - lo < tol:
                return mid
            if g(mid) > 0:
                lo = mid
            else:
                hi = mid
        return (lo + hi) / 2

    def check_propagation_buckling(self) -> tuple[float, Dict[str, float]]:
        """DNV-ST-F101 propagation buckling.

        DNV-OS-F101 (October 2013) Sec. 5 D501, on the corroded wall t2.

        Returns:
            (utilisation, details_dict)
        """
        self._validate_inputs()
        strategy = self._strategy_for(DesignCode.DNV_ST_F101)
        return strategy._check_propagation_buckling(
            self.geometry, self.material, self.loads, self.factors
        )

    def check_combined_loading(self) -> tuple[float, Dict[str, float]]:
        """DNV-ST-F101 Sec 5 D700 — combined loading (pressure + bending + tension).

        Evaluates the interaction equation for local buckling under combined loads.

        Returns:
            (utilisation, details_dict)
        """
        self._validate_inputs()
        D = self.geometry.outer_diameter
        t2 = self.geometry.t2
        smys = self.material.smys
        alpha_fab = self.material.alpha_fab

        # Eq. 5.28: gamma_SC from the "other" row of Table 5-3 (#6112)
        gamma_sc = self.factors.gamma_sc_other
        gamma_m = self.factors.gamma_m

        # Plastic moment capacity — Eq 5.24
        M_p = smys * alpha_fab * (D - t2) ** 2 * t2

        # Plastic axial force capacity — Eq 5.25
        S_p = smys * alpha_fab * math.pi * (D - t2) * t2

        # Design moment and tension
        M_Sd = abs(self.loads.bending_moment)
        S_Sd = abs(self.loads.effective_tension)

        # The combined criterion uses the average wall t2 (Sec. 5 C401)
        p_c = self._strategy_for(DesignCode.DNV_ST_F101).characteristic_collapse(
            self.geometry, self.material, t2
        )["p_c"]

        p_e = self.loads.external_pressure
        p_i = self.loads.internal_pressure

        # Pressure term
        if p_c > 0:
            pressure_ratio = (p_i - p_e) / p_c
        else:
            pressure_ratio = 0.0

        # Interaction equation — simplified form of DNV Eq 5.21
        # {gamma_SC*gamma_m*|M_Sd|/M_p}^2 + {gamma_SC*gamma_m*S_Sd/S_p}^2 + ... <= 1
        if M_p > 0 and S_p > 0:
            moment_term = (gamma_sc * gamma_m * M_Sd / M_p) ** 2
            tension_term = (gamma_sc * gamma_m * S_Sd / S_p) ** 2
            # Pressure contribution via flow stress correction
            pressure_term = abs(pressure_ratio)
            utilisation_sq = moment_term + tension_term + pressure_term**2
            utilisation = math.sqrt(utilisation_sq)
        else:
            utilisation = float("inf") if (M_Sd > 0 or S_Sd > 0) else 0.0

        details = {
            "M_p": M_p,
            "S_p": S_p,
            "M_Sd": M_Sd,
            "S_Sd": S_Sd,
            "p_c": p_c,
            "pressure_ratio": pressure_ratio,
            "utilisation": utilisation,
        }

        logger.info(f"Combined loading: util={utilisation:.3f}")
        return utilisation, details

    # ------------------------------------------------------------------
    # API RP 1111 checks
    # ------------------------------------------------------------------

    def check_api_burst(self) -> tuple[float, Dict[str, float]]:
        """API RP 1111 Sec 4.3.1 — burst pressure.

        Delegates to the API RP 1111 strategy, which uses the wall less the
        corrosion allowance and the zone factor (#5152).

        Returns:
            (utilisation, details_dict)
        """
        self._validate_inputs()
        strategy = self._strategy_for(DesignCode.API_RP_1111)
        return strategy._check_burst(self.geometry, self.material, self.loads)

    def check_api_collapse(self) -> tuple[float, Dict[str, float]]:
        """API RP 1111 Sec 4.3.2 — collapse pressure.

        Returns:
            (utilisation, details_dict)
        """
        self._validate_inputs()
        strategy = self._strategy_for(DesignCode.API_RP_1111)
        return strategy._check_collapse(self.geometry, self.material, self.loads)

    def check_api_propagation(self) -> tuple[float, Dict[str, float]]:
        """API RP 1111 Sec 4.3.3 — propagation buckling.

        Returns:
            (utilisation, details_dict)
        """
        self._validate_inputs()
        strategy = self._strategy_for(DesignCode.API_RP_1111)
        return strategy._check_propagation(self.geometry, self.material, self.loads)

    # ------------------------------------------------------------------
    # Orchestrator
    # ------------------------------------------------------------------

    def _strategy_for(self, code: DesignCode):
        from .wall_thickness_codes import CODE_REGISTRY

        strategy_cls = CODE_REGISTRY.get(code)
        if strategy_cls is None:
            raise ValueError(f"No strategy registered for {code}")

        params = signature(strategy_cls).parameters
        kwargs = {}
        if "zone" in params:
            kwargs["zone"] = self.zone
        elif self.zone != "pipeline":
            raise ValueError(
                f"Zone {self.zone!r} is not available for {code.value}; "
                "only 'pipeline' is implemented for this code"
            )

        if self.edition is None or code != self.code:
            return strategy_cls(**kwargs)
        if "edition" in params:
            return strategy_cls(edition=self.edition, **kwargs)
        reference = _CODE_REFERENCES.get(code)
        # Accept both the F201 edition year and the existing amendment-year key.
        if code == DesignCode.DNV_ST_F201 and str(self.edition) in {"2020", "2021"}:
            return strategy_cls(**kwargs)
        if reference and reference.edition == str(self.edition):
            return strategy_cls(**kwargs)
        raise ValueError(f"Unsupported edition {self.edition} for {code.value}")

    def perform_analysis(self) -> WallThicknessResult:
        """Run all applicable design checks for the selected code."""
        self._validate_inputs()
        strategy = self._strategy_for(self.code)
        raw_results = strategy.run_checks(self.geometry, self.material, self.loads, self.factors)

        checks: Dict[str, float] = {}
        details: Dict[str, Dict[str, float]] = {}
        for check_name, (util, detail) in raw_results.items():
            # Positive infinity is the reported failure for an unbounded demand.
            if math.isnan(util) or util == -math.inf:
                raise ValueError(f"{check_name} utilisation is not a valid number: {util}")
            checks[check_name] = util
            details[check_name] = detail

        max_util = max(checks.values()) if checks else 0.0
        governing = max(checks, key=checks.get) if checks else None
        unevaluated = ()
        if self.code not in MOMENT_TENSION_CODES:
            unevaluated = tuple(
                name for name in ("bending_moment", "effective_tension")
                if getattr(self.loads, name) != 0.0
            )
            if unevaluated:
                logger.warning(
                    "%s checks do not evaluate %s; the result is not safe",
                    self.code.value, ", ".join(unevaluated),
                )

        reference = _CODE_REFERENCES.get(self.code)
        code_reference = reference.label if reference else self.code.value
        edition = getattr(strategy, "edition_info", None)
        if edition is not None:
            # F101 changed designation from DNV-OS-F101 to DNV-ST-F101.
            standard = reference.standard if reference else self.code.value
            if edition.code == DesignCode.DNV_ST_F101:
                standard = edition.edition_label
            code_reference = _codes.CodeReference(standard, str(edition.edition_year)).label
        result = WallThicknessResult(
            checks=checks,
            is_safe=within_limit(max_util, 1.0) and not unevaluated,
            governing_check=governing,
            max_utilisation=max_util,
            details=details,
            code_reference=code_reference,
            unevaluated_loads=unevaluated,
        )

        logger.info(
            "Analysis complete (%s): governing=%s, max_util=%.3f, safe=%s",
            self.code.value, governing, max_util, result.is_safe,
        )
        return result
