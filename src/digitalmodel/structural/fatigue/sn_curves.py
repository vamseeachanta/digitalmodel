"""
S-N Curve Models for Fatigue Analysis
====================================

This module provides comprehensive S-N curve implementations for structural
fatigue analysis, supporting various international standards including DNV,
API, BS, AWS, and IIW.

Key Features:
- Multi-slope S-N curves with fatigue limits
- Standard curve libraries (DNV-RP-C203, API RP 2A, BS 7608, etc.)
- Mean stress corrections (Goodman, Gerber, Soderberg)
- Thickness effects and weld classifications
- Probability-based curves with safety factors
- Curve fitting from experimental data
- Interactive plotting and visualization

Author: Digital Model Team
Version: 2.0.0
"""

import os
import numpy as np
import pandas as pd
from typing import Dict, Optional, Union, Tuple, List, Literal
from dataclasses import dataclass, field
from abc import ABC, abstractmethod
import logging
from pathlib import Path
import json

from digitalmodel.citations.schema import Citation, validate_citation
from digitalmodel.common import validate

try:
    import yaml
    _YAML_AVAILABLE = True
except ImportError:
    _YAML_AVAILABLE = False

logger = logging.getLogger(__name__)

# Type aliases for clarity
StressCycles = Union[float, np.ndarray]
CurveParameters = Dict[str, Union[float, int, str]]


@dataclass
class MaterialProperties:
    """Material properties for fatigue analysis"""
    ultimate_strength: float  # MPa
    yield_strength: float  # MPa
    elastic_modulus: float = 200000.0  # MPa
    reference_thickness: float = 25.0  # mm
    thickness_exponent: float = 0.25
    name: str = "Generic Steel"


@dataclass
class SNPoint:
    """Single point on S-N curve"""
    stress_range: float  # MPa
    cycles: float
    probability: float = 0.5  # Mean curve (50% probability)


class SNCurveBase(ABC):
    """Base class for all S-N curve implementations"""

    def __init__(self, name: str, material: Optional[MaterialProperties] = None):
        self.name = name
        self.material = material or MaterialProperties(
            ultimate_strength=400.0,
            yield_strength=250.0,
            name="Default Steel"
        )

    @abstractmethod
    def get_allowable_cycles(self, stress_range: StressCycles) -> StressCycles:
        """Calculate allowable cycles for given stress range"""
        pass

    @abstractmethod
    def get_stress_range(self, cycles: StressCycles) -> StressCycles:
        """Calculate stress range for given cycles (inverse function)"""
        pass

    def __repr__(self) -> str:
        return f"{self.__class__.__name__}(name='{self.name}')"


def _scalar(name, value, check=validate.finite) -> float:
    """Normalize NumPy scalars before arithmetic and report invalid inputs by name."""
    try:
        return check(name, value)
    except TypeError as exc:
        raise ValueError(str(exc)) from exc


def _cycle_counts(cycles: StressCycles, *, allow_missing: bool = False) -> np.ndarray:
    try:
        N = validate.finite_values("cycles", cycles)
    except ValueError as exc:
        # A cause means not real numbers; an object array may hide None.
        if exc.__cause__ is not None or np.asarray(cycles).dtype.kind not in "iuf":
            raise
        # Check +inf and missing counts separately for numeric arrays.
        N = np.asarray(cycles, dtype=float)
    if not N.size or (N <= 0).any() or (not allow_missing and np.isnan(N).any()):
        raise ValueError("cycles must contain positive counts or +inf")
    return N


def _stress_ranges(values: StressCycles) -> np.ndarray:
    """Check the original inputs before conversion can hide bytes or masks."""
    def check_container(item):
        if isinstance(item, (bytearray, memoryview)) or np.ma.is_masked(item):
            raise ValueError("stress_range must contain unmasked real numbers")
        if isinstance(item, (list, tuple)):
            for cell in item:
                check_container(cell)

    check_container(values)
    stress = validate.non_negative_values("stress_range", values)
    # Extended precision and Decimal values can round to signed zero, which
    # would silently turn a nonzero range into infinite life.
    raw = np.asarray(values)
    if raw.dtype.kind == "O" or raw.dtype.itemsize > stress.itemsize:
        if np.any((stress == 0) & (raw != 0)):
            raise ValueError("stress_range is too small to represent")
    return stress


def _segment_cycles(stress: np.ndarray, A: float, m: float, cap: float = np.inf) -> np.ndarray:
    """Evaluate A / S**m for positive ranges, preserving representable extremes.

    ``A`` and ``m`` are finite positive reals and ``cap`` is a positive real or
    infinity. They are converted to float first: an integer coefficient above
    int64 (for example 10**6 * 200**6) would otherwise give an object array.
    """
    A = validate.positive("A", A)
    m = validate.positive("m", m)
    if not (isinstance(cap, float) and cap == np.inf):
        cap = validate.positive("cutoff_cycles", cap)
    with np.errstate(over="ignore", under="ignore"):
        factor = stress ** (-m)
        cycles = A * factor
        # A can bring a subnormal or overflowing intermediate back into range.
        retry = (factor < np.finfo(float).tiny) | ~np.isfinite(factor)
        if retry.any():
            cycles[retry] = np.exp(np.log(A) - m * np.log(stress[retry]))
        cycles = np.minimum(cycles, cap)
    if np.any((cycles <= 0) | ~np.isfinite(cycles)):
        raise ValueError("stress_range gives an unrepresentable cycle count")
    return cycles


class PowerLawSNCurve(SNCurveBase):
    """
    Single-slope power law S-N curve: N = A * S^(-m)

    This is the most common form for high-cycle fatigue analysis.
    """

    # Set from the DNV class and environment row for non-tubular details.
    _dnv_thickness_exponent: Optional[float] = None
    _dnv_identity: Optional[Tuple[str, str]] = None  # Class and environment, independent of display name.

    def __init__(
        self,
        name: str,
        A: float,
        m: float,
        fatigue_limit: float = 0.0,
        cutoff_cycles: float = 1e7,
        material: Optional[MaterialProperties] = None,
        *,
        A2: Optional[float] = None,
        m2: Optional[float] = None,
        knee_cycles: Optional[float] = None,
        citations: Tuple[Citation, ...] = (),
        citation_root: Optional[Path] = None,
    ):
        """
        Initialize power law S-N curve

        Parameters
        ----------
        name : str
            Curve identifier
        A : float
            Fatigue strength coefficient
        m : float
            Fatigue strength exponent (slope)
        fatigue_limit : float, default=0.0
            Constant amplitude fatigue limit (CAFL) in MPa. With a second
            segment it is kept for reporting only and is not a cut-off.
        cutoff_cycles : float, default=1e7
            Cycle cap (single slope only): above the fatigue limit the life
            is min(A * S^(-m), cutoff_cycles). Pass ``math.inf`` for no cap.
        material : MaterialProperties, optional
            Material properties
        citations : tuple of Citation, optional
            Provenance sidecar, resolved before construction and calculation.
        citation_root : Path, optional
            Packaged reference root; omitted roots use the configured resolver.
        A2, m2, knee_cycles : float, optional
            Second segment, N = A2 * S^(-m2) below the knee stress
            (A / knee_cycles)^(1/m). Give all three or none. With a second
            segment the curve has no cut-off, as DNV-RP-C203 (2011) section
            2.4 prescribes for variable-amplitude loading (#2165).
        """
        super().__init__(name, material)
        self.A = _scalar("A", A, validate.positive)
        self.m = _scalar("m", m, validate.positive)
        self.fatigue_limit = _scalar("fatigue_limit", fatigue_limit, validate.non_negative)
        self.cutoff_cycles = _scalar("cutoff_cycles", cutoff_cycles, validate.real)
        if not self.cutoff_cycles > 0:  # +inf disables the cap.
            raise ValueError("cutoff_cycles must be positive or +inf")
        given = [v is not None for v in (A2, m2, knee_cycles)]
        if any(given) and not all(given):
            raise ValueError("A second segment needs A2, m2 and knee_cycles together")
        if all(given):
            A2 = _scalar("A2", A2, validate.positive)
            m2 = _scalar("m2", m2, validate.positive)
            knee_cycles = _scalar("knee_cycles", knee_cycles, validate.positive)
        self.A2 = A2
        self.m2 = m2
        self.knee_cycles = knee_cycles
        self.citations = tuple(citations)
        self.citation_root = citation_root
        self._validate_citations()

    def _validate_citations(self) -> None:
        """Resolve the sidecar at construction and before numeric calculation."""
        for citation in self.citations:
            validate_citation(citation, repo_root=self.citation_root)

    @property
    def knee_stress(self) -> Optional[float]:
        """Stress range at the slope change, or None for a single slope."""
        if self.m2 is None:
            return None
        return (self.A / self.knee_cycles) ** (1.0 / self.m)

    def get_allowable_cycles(self, stress_range: StressCycles) -> StressCycles:
        """Calculate allowable cycles using power law.

        ``stress_range`` is a finite, non-negative real range in MPa, scalar
        or array; zero gives infinite life. NaN, infinities, negatives,
        booleans, None, complex, masked, time and text values are refused
        (``ValueError``). The range and the resulting life above the
        fatigue limit must fit in a float after any cycle cap (#6564).
        """
        self._validate_citations()
        S = _stress_ranges(stress_range)

        # Handle scalar input
        if S.ndim == 0:
            S = np.array([S])
            scalar_input = True
        else:
            scalar_input = False

        if self.m2 is not None:
            # Two segments, no cut-off (DNV-RP-C203 variable amplitude).
            N = np.full_like(S, np.inf)
            upper = S >= self.knee_stress
            lower = (S > 0) & ~upper
            N[upper] = _segment_cycles(S[upper], self.A, self.m)
            N[lower] = _segment_cycles(S[lower], self.A2, self.m2)
            return float(N[0]) if scalar_input else N

        N = np.zeros_like(S)

        # Above fatigue limit
        above_limit = S > self.fatigue_limit
        N[above_limit] = _segment_cycles(S[above_limit], self.A, self.m, self.cutoff_cycles)

        # Below fatigue limit - infinite life
        N[S <= self.fatigue_limit] = np.inf

        return float(N[0]) if scalar_input else N

    def get_stress_range(self, cycles: StressCycles) -> StressCycles:
        """Return the largest stress range whose allowable life is at least N.

        ``cycles`` is a real scalar or array; each entry is positive and
        finite, ``+inf`` (result: ``fatigue_limit``) or NaN for a missing
        count (result: NaN). Zero, negatives, ``-inf``, booleans, complex,
        masked, time and text values are refused (``ValueError``), and so is
        an object-dtype array, even one holding only numbers and NaN: pass a
        float array for missing counts.

        A single-slope curve caps life at ``cutoff_cycles`` above the
        fatigue limit, so for N above the cap only ranges at or below the
        fatigue limit reach it: the result is ``fatigue_limit`` (#6738).
        """
        self._validate_citations()
        N = _cycle_counts(cycles, allow_missing=True)

        # Handle scalar input
        if N.ndim == 0:
            N = np.array([N])
            scalar_input = True
        else:
            scalar_input = False

        # Check for infinite cycles
        finite_mask = np.isfinite(N)

        if self.m2 is not None:
            S = np.zeros_like(N, dtype=float)
            upper = finite_mask & (N <= self.knee_cycles)
            lower = finite_mask & (N > self.knee_cycles)
            S[upper] = (self.A / N[upper]) ** (1 / self.m)
            S[lower] = (self.A2 / N[lower]) ** (1 / self.m2)
            S[np.isnan(N)] = np.nan
            return float(S[0]) if scalar_input else S

        S = np.full_like(N, self.fatigue_limit, dtype=float)
        S[finite_mask] = np.maximum(
            (self.A / N[finite_mask]) ** (1/self.m),
            self.fatigue_limit
        )
        # Above the cycle cap no range over the fatigue limit has that life.
        S[N > self.cutoff_cycles] = self.fatigue_limit
        S[np.isnan(N)] = np.nan

        return float(S[0]) if scalar_input else S


class BilinearSNCurve(SNCurveBase):
    """
    Two-slope S-N curve for low and high cycle fatigue

    Common in structural steel applications where crack initiation
    and crack propagation have different behaviors.
    """

    def __init__(self,
                 name: str,
                 A1: float,
                 m1: float,
                 A2: float,
                 m2: float,
                 transition_cycles: float,
                 fatigue_limit: float = 0.0,
                 material: Optional[MaterialProperties] = None):
        """
        Initialize bilinear S-N curve

        Parameters
        ----------
        name : str
            Curve identifier
        A1 : float
            First slope coefficient (low cycle)
        m1 : float
            First slope exponent
        A2 : float
            Second slope coefficient (high cycle)
        m2 : float
            Second slope exponent
        transition_cycles : float
            Cycle count at slope transition
        fatigue_limit : float, default=0.0
            Fatigue limit in MPa
        material : MaterialProperties, optional
            Material properties
        """
        super().__init__(name, material)
        self.A1 = _scalar("A1", A1, validate.positive)
        self.m1 = _scalar("m1", m1, validate.positive)
        self.A2 = _scalar("A2", A2, validate.positive)
        self.m2 = _scalar("m2", m2, validate.positive)
        self.transition_cycles = _scalar("transition_cycles", transition_cycles, validate.positive)
        self.fatigue_limit = _scalar("fatigue_limit", fatigue_limit, validate.non_negative)

        # Calculate transition stress for continuity
        self.transition_stress = (self.A1 / self.transition_cycles) ** (1/self.m1)
        if (self.fatigue_limit > self.transition_stress
                and not np.isclose(self.fatigue_limit, self.transition_stress, rtol=1e-12, atol=0)):
            raise ValueError("fatigue_limit must not exceed transition_stress")

        # Verify continuity
        stress_check = (self.A2 / self.transition_cycles) ** (1/self.m2)
        if abs(self.transition_stress - stress_check) > 0.01 * self.transition_stress:
            logger.warning(f"Bilinear curve {name} may not be continuous at transition")

    def get_allowable_cycles(self, stress_range: StressCycles) -> StressCycles:
        """Calculate allowable cycles using bilinear curve.

        ``stress_range`` has the domain of ``PowerLawSNCurve.get_allowable_cycles``:
        a finite, non-negative real range in MPa, else ``ValueError`` (#6564).
        """
        S = _stress_ranges(stress_range)
        N = np.zeros_like(S)

        # High stress regime (low cycle)
        high_stress = S > self.transition_stress
        N[high_stress] = _segment_cycles(S[high_stress], self.A1, self.m1)

        # Low stress regime (high cycle)
        low_stress = (S <= self.transition_stress) & (S > self.fatigue_limit)
        N[low_stress] = _segment_cycles(S[low_stress], self.A2, self.m2)

        # Below fatigue limit
        N[S <= self.fatigue_limit] = np.inf

        return N if S.ndim or isinstance(stress_range, np.ndarray) else float(N)

    def get_stress_range(self, cycles: StressCycles) -> StressCycles:
        """Invert positive cycle counts. Only +inf denotes infinite life."""
        N = _cycle_counts(cycles)
        finite_mask = np.isfinite(N)

        S = np.full_like(N, self.fatigue_limit, dtype=float)

        if np.any(finite_mask):
            # Low cycle regime
            low_cycle = finite_mask & (N <= self.transition_cycles)
            S[low_cycle] = (self.A1 / N[low_cycle]) ** (1/self.m1)

            # High cycle regime
            high_cycle = finite_mask & (N > self.transition_cycles)
            S[high_cycle] = (self.A2 / N[high_cycle]) ** (1/self.m2)

            # Ensure minimum stress is fatigue limit
            S = np.maximum(S, self.fatigue_limit)

        return S if N.ndim or isinstance(cycles, np.ndarray) else float(S)


class StandardSNCurves:
    """
    Library of standard S-N curves from various codes and standards

    Includes curves from:
    - DNV-RP-C203 (Offshore structures)
    - API RP 2A (Fixed platforms)
    - BS 7608 (Steel structures)
    - AWS D1.1 (Structural welding)
    - IIW (International Institute of Welding)

    Enhanced with multi-slope capabilities and legacy curve data integration.
    """

    # DNV-RP-C203 curves, in air: both segments (A = 10^log a1, m = m1 above
    # the 1e7 knee; A2 = 10^log a2, m2 = 5 below it) and the tabulated fatigue
    # limit at 1e7 cycles, kept for reporting. No cut-off: DNV-RP-C203 (2011)
    # section 2.4 has none for variable-amplitude loading. Filled at the end of
    # this module from digitalmodel.fatigue.c203_sn_tables, verified against
    # Table 2-1 (#2165). Other environments: get_dnv_c203_curve().
    DNV_CURVES: Dict[str, Dict[str, float]] = {}

    # User curves under their own names: standards.CUSTOM.curves in the data-dir
    # YAML, or register_custom_curve(). The DNV-RP-C203 names are reserved for
    # the verified tables.
    CUSTOM_CURVES: Dict[str, Dict[str, float]] = {}

    # Multi-slope DNV curves (based on legacy data structure)
    DNV_MULTISLOPE_CURVES = {
        'D_MULTISLOPE': {
            'slopes': [3.0, 3.5, 5.0],
            'constants': [5.73e11, 1.08e11, 2.5e10],
            'transition_cycles': [2e6, 1e7],
            'fatigue_limit': 52.63
        },
        'F_MULTISLOPE': {
            'slopes': [3.0, 4.0, 5.0],
            'constants': [1.73e11, 8.6e10, 2.15e10],
            'transition_cycles': [2e6, 1e7],
            'fatigue_limit': 36.84
        }
    }

    # API RP 2A-WSD Curves
    API_CURVES = {
        'X': {'A': 1.01e12, 'm': 3.0, 'fatigue_limit': 48.0},
        'X_prime': {'A': 1.52e11, 'm': 3.0, 'fatigue_limit': 32.7},
        'Y': {'A': 3.56e11, 'm': 3.0, 'fatigue_limit': 40.6},
        'S-N1': {'A': 6.21e11, 'm': 3.0, 'fatigue_limit': 0.0},  # Tubular joints
        'S-N2': {'A': 1.24e11, 'm': 3.0, 'fatigue_limit': 0.0},  # Tubular joints
    }

    # BS 7608:2014 (+A1:2015), clause 16.2, Table 18 design curves in air, and
    # AWS D1.1 (2020) Table 2.5 categories. Both are filled at the end of this
    # module from the shared catalogue (digitalmodel.fatigue.sn_library), with
    # the edition in each entry (#5434, PRO-118). The former hard-coded rows
    # disagreed with that catalogue: BS class B used m = 3 for the m = 4 of
    # Table 18 (life 1.56x long at 400 MPa), and every AWS A was about 10x low.
    # BS class W is the class W1 of the 2014 edition; AWS B1 and E1 are
    # categories B' and E'. AWS C1 (C') has no catalogue row and is refused.
    BS_CURVES: Dict[str, Dict[str, float]] = {}
    AWS_CURVES: Dict[str, Dict[str, float]] = {}

    # BS 7608 (revised) Curves. Class D is the BS 7608:2014 clause 16.2,
    # Table 18 design curve (mean minus two standard deviations, C2 = 1.52e12,
    # m = 3, then m = 5 beyond 5e7 cycles, clause 16.4; #5230), read from the shared catalogue
    # record BS7608:D:air at the end of this module (#4265). The former entry
    # (log A = 15.3697, m = 4) was the Table 18 class B mean line and gave
    # lives 15 times too long at 100 MPa and 27 times at 50 MPa.
    BS_7608_REVISED_CURVES: Dict[str, Dict[str, float]] = {}

    # ISO 19902 Annex O — offshore fixed steel structures
    # F_AIR:     log10(N) = 12.48 - 3.0 * log10(S)   [S in N/mm² = MPa]
    # F_SW_NOCP: seawater without cathodic protection => N * 0.5 => A * 0.5
    # F2_SW_CP:  log10(N) = 16.13 - 5.0 * log10(S)   for S < 100 MPa
    ISO_19902_CURVES = {
        'F_AIR': {'A': 10 ** 12.48, 'm': 3.0, 'fatigue_limit': 0.0,
                  'cutoff_cycles': 1e8},
        'F_SW_NOCP': {'A': 0.5 * 10 ** 12.48, 'm': 3.0, 'fatigue_limit': 0.0,
                      'cutoff_cycles': 1e8},
        'F2_SW_CP': {'A': 10 ** 16.13, 'm': 5.0, 'fatigue_limit': 0.0,
                     'cutoff_cycles': 1e8},
    }

    # Tubular joints with SCF integration: DNV-RP-C203 (October 2011) T rows
    # (#2165), both segments, no cut-off
    # (2011 section 2.4), fatigue limit at 1e7 cycles kept for reporting:
    # T_AIR   (Table 2-1): log N = 12.164 - 3 log S above the 1e7 knee,
    #                      log N = 15.606 - 5 log S below it  [S in MPa]
    # T_SW_CP (Table 2-2): log N = 11.764 - 3 log S above the 1e6 knee,
    #                      log N = 15.606 - 5 log S below it
    # The thickness exponent (0.25, or 0.30 for SCF > 10.0) is not applied.
    # S_hot = SCF * S_nominal (apply at call site before passing to get_allowable_cycles)
    DNVGL_RP_C203_CURVES = {
        "T_AIR": {
            "A": 10**12.164,
            "m": 3.0,
            "A2": 10**15.606,
            "m2": 5.0,
            "knee_cycles": 1e7,
            "fatigue_limit": 52.63,
        },
        "T_SW_CP": {
            "A": 10**11.764,
            "m": 3.0,
            "A2": 10**15.606,
            "m2": 5.0,
            "knee_cycles": 1e6,
            "fatigue_limit": 52.63,
        },
    }

    _loaded_from_yaml: bool = False

    @classmethod
    def _find_sn_data_file(cls) -> Optional[Path]:
        """Locate SN curves YAML file."""
        env_dir = os.environ.get('DIGITALMODEL_DATA_DIR')
        if env_dir:
            candidate = Path(env_dir) / "fatigue" / "sn_curves.yaml"
            if candidate.exists():
                return candidate
        repo_root = Path(__file__).parents[4]
        candidate = repo_root / "data" / "fatigue" / "sn_curves.yaml"
        if candidate.exists():
            return candidate
        return None

    @classmethod
    def _ensure_loaded(cls):
        """Lazy-load curve data from YAML on first access."""
        if cls._loaded_from_yaml:
            return
        if not _YAML_AVAILABLE:
            logger.debug("PyYAML not available, using hardcoded SN curve dicts")
            return
        yaml_path = cls._find_sn_data_file()
        if yaml_path is None:
            logger.debug("SN curves YAML not found, using hardcoded dicts")
            return
        try:
            with open(yaml_path) as f:
                data = yaml.safe_load(f)
        except Exception as e:
            logger.warning(
                "Failed to load SN curves YAML: %s, using hardcoded dicts", e
            )
            return
        standards = (data or {}).get("standards", {}) or {}
        # DNV-RP-C203 curves always come from fatigue.c203_sn_tables. A
        # 'DNV: curves' block would be discarded, so it is rejected (#2165).
        dnv_block = standards.get("DNV") or {}
        if isinstance(dnv_block, dict) and "curves" in dnv_block:
            raise ValueError(
                f"{yaml_path}: the 'standards.DNV.curves' block is not supported; "
                "DNV-RP-C203 curves come from the verified tables in "
                "digitalmodel.fatigue.c203_sn_tables and cannot be overridden. "
                "To use a modified curve, give it its own name under "
                "'standards.CUSTOM.curves' in this file, or call "
                "StandardSNCurves.register_custom_curve(), and select it with "
                "get_curve('CUSTOM', <name>)."
            )
        bs_curves = _library_block(yaml_path, "BS", standards.get("BS", {}).get("curves", {}))
        aws_curves = _library_block(yaml_path, "AWS", standards.get("AWS", {}).get("curves", {}))
        # User curves under their own names; a malformed entry raises.
        custom_block = standards.get("CUSTOM") or {}
        for curve_name, params in (custom_block.get("curves") or {}).items():
            # PyYAML can read scientific notation such as 1.0e11 as text.
            numeric = {k: float(v) if isinstance(v, str) else v for k, v in params.items()}
            cls.register_custom_curve(str(curve_name), **numeric)
        try:
            if 'API' in standards and 'curves' in standards['API']:
                cls.API_CURVES = standards['API']['curves']
            if 'BS' in standards and 'curves' in standards['BS']:
                cls.BS_CURVES = bs_curves
            if 'AWS' in standards and 'curves' in standards['AWS']:
                cls.AWS_CURVES = aws_curves
            if 'DNV' in standards and 'multislope' in standards['DNV']:
                cls.DNV_MULTISLOPE_CURVES = standards['DNV']['multislope']
            cls._loaded_from_yaml = True
            logger.debug("SN curves loaded from %s", yaml_path)
        except Exception as e:
            logger.warning("Failed to load SN curves YAML: %s, using hardcoded dicts", e)

    @classmethod
    def _all_curves_dict(cls) -> Dict[str, Dict]:
        """Return mapping of all standard names to their curve parameter dicts."""
        return {
            "DNV": cls.DNV_CURVES,
            "API": cls.API_CURVES,
            "BS": cls.BS_CURVES,
            "AWS": cls.AWS_CURVES,
            "BS_7608_REVISED": cls.BS_7608_REVISED_CURVES,
            "ISO_19902": cls.ISO_19902_CURVES,
            "DNVGL_RP_C203": cls.DNVGL_RP_C203_CURVES,
            "CUSTOM": cls.CUSTOM_CURVES,
        }

    @classmethod
    def register_custom_curve(
        cls,
        name: str,
        A: float,
        m: float,
        fatigue_limit: float = 0.0,
        cutoff_cycles: float = 1e7,
        A2: Optional[float] = None,
        m2: Optional[float] = None,
        knee_cycles: Optional[float] = None,
    ) -> None:
        """Register a user S-N curve under its own name (standard 'CUSTOM').

        The route for a deliberately modified curve, e.g. a reduced DNV class:
        the DNV-RP-C203 names stay bound to the verified tables (#2165).
        Single slope: A, m, and optionally fatigue_limit and cutoff_cycles.
        Two segments: also A2, m2 and knee_cycles (no cut-off).
        """
        if not name:
            raise ValueError("A custom S-N curve needs a name")
        # Validates the parameter set (e.g. an incomplete second segment).
        PowerLawSNCurve(
            name=f"CUSTOM-{name}",
            A=A,
            m=m,
            fatigue_limit=fatigue_limit,
            cutoff_cycles=cutoff_cycles,
            A2=A2,
            m2=m2,
            knee_cycles=knee_cycles,
        )
        params: Dict[str, float] = {
            "A": float(A),
            "m": float(m),
            "fatigue_limit": float(fatigue_limit),
            "cutoff_cycles": float(cutoff_cycles),
        }
        if m2 is not None:
            params.update(
                {"A2": float(A2), "m2": float(m2), "knee_cycles": float(knee_cycles)}
            )
        cls.CUSTOM_CURVES = {**cls.CUSTOM_CURVES, name: params}

    @classmethod
    def get_dnv_c203_curve(
        cls,
        curve_class: str,
        environment: str = "air",
        material: Optional[MaterialProperties] = None,
    ) -> PowerLawSNCurve:
        """DNV-RP-C203 (2011) curve for one class and environment, from
        digitalmodel.fatigue.c203_sn_tables (#2165).

        environment: 'air' (Table 2-1, knee at 1e7 cycles), 'seawater_cp'
        (Table 2-2, knee at 1e6 cycles, the same second segment as in air) or
        'free_corrosion' (Table 2-3, single slope m = 3, no limit). The
        bilinear curves have no cut-off; the tabulated fatigue limit at 1e7
        cycles is kept for reporting.
        """
        if not isinstance(curve_class, str):
            raise ValueError("curve_class must be a string")
        if not isinstance(environment, str):
            raise ValueError("environment must be a string")
        key = curve_class.upper()
        if key not in _c203.BILINEAR:
            raise ValueError(
                f"Unknown DNV curve class: {curve_class}. Available: {list(_c203.CLASSES)}"
            )
        env = environment.lower()
        if env == "free_corrosion":
            fc = _c203.FREE_CORROSION[key]
            curve = PowerLawSNCurve(
                name=f"DNV-{key}-free_corrosion",
                A=10.0**fc.log_a,
                m=_c203.M_FREE_CORROSION,
                fatigue_limit=0.0,
                cutoff_cycles=np.inf,
                material=material,
            )
            curve._dnv_identity = (key, env)
            curve._dnv_thickness_exponent = fc.k
            return curve
        p = _c203.BILINEAR[key]
        if env == "air":
            log_a1, knee = p.log_a1_air, _c203.N_KNEE_AIR
        elif env == "seawater_cp":
            log_a1, knee = p.log_a1_cp, _c203.N_KNEE_SEAWATER_CP
        else:
            raise ValueError(
                f"Unknown environment: {environment}. "
                "Use 'air', 'seawater_cp' or 'free_corrosion'."
            )
        curve = PowerLawSNCurve(
            name=f"DNV-{key}" if env == "air" else f"DNV-{key}-{env}",
            A=10.0**log_a1,
            m=p.m1,
            fatigue_limit=p.fatigue_limit_mpa,
            material=material,
            A2=10.0**p.log_a2,
            m2=p.m2,
            knee_cycles=knee,
        )
        curve._dnv_identity = (key, env)
        curve._dnv_thickness_exponent = p.k
        return curve

    @classmethod
    def get_curve(cls,
                  standard: str,
                  curve_class: str,
                  material: Optional[MaterialProperties] = None) -> PowerLawSNCurve:
        """
        Get standard S-N curve

        Parameters
        ----------
        standard : str
            Standard/code name.  Supported values: 'DNV', 'API', 'BS', 'AWS',
            'BS_7608_REVISED', 'ISO_19902', 'DNVGL_RP_C203', 'CUSTOM'.
            'DNV' is DNV-RP-C203 (2011) in air with both segments and no
            cut-off; other environments: get_dnv_c203_curve().
        curve_class : str
            Curve classification (e.g., 'D', 'C', 'X', 'T_AIR')
        material : MaterialProperties, optional
            Material properties

        Returns
        -------
        PowerLawSNCurve
            Standard S-N curve
        """
        cls._ensure_loaded()
        curves_dict = cls._all_curves_dict()

        if not isinstance(standard, str) or not isinstance(curve_class, str):
            raise ValueError("standard and curve_class must be strings")
        if standard not in curves_dict:
            raise ValueError(f"Unknown standard: {standard}")

        if curve_class not in curves_dict[standard]:
            available = list(curves_dict[standard].keys())
            raise ValueError(
                f"Unknown {standard} curve class: {curve_class}. Available: {available}"
            )

        params = curves_dict[standard][curve_class]
        name = f"{standard}-{curve_class}"

        curve = PowerLawSNCurve(
            name=name,
            A=params['A'],
            m=params['m'],
            fatigue_limit=params['fatigue_limit'],
            cutoff_cycles=params.get('cutoff_cycles', 1e7),
            material=material,
            A2=params.get("A2"),
            m2=params.get("m2"),
            knee_cycles=params.get("knee_cycles"),
            citations=_bs_c.get_citations() if params.get("curve_id") == _bs_c.curve_id else (),
            citation_root=BS7608_BASIS_ROOT if params.get("curve_id") == _bs_c.curve_id else None,
        )
        if params.get("standard_edition"):
            curve.standard_edition = params["standard_edition"]
            curve.curve_id = params.get("curve_id")
        if standard == "DNV":
            curve._dnv_identity = (curve_class, "air")
            curve._dnv_thickness_exponent = _c203.BILINEAR[curve_class].k
        return curve

    @classmethod
    def get_multislope_curve(cls,
                            standard: Literal['DNV'],
                            curve_class: str,
                            material: Optional[MaterialProperties] = None) -> 'MultislopeSNCurve':
        """
        Get multi-slope S-N curve

        Parameters
        ----------
        standard : {'DNV'}
            Standard/code name (currently only DNV supported)
        curve_class : str
            Multi-slope curve classification
        material : MaterialProperties, optional
            Material properties

        Returns
        -------
        MultislopeSNCurve
            Multi-slope S-N curve
        """
        # Import here to avoid circular imports
        from .analysis import MultislopeSNCurve

        cls._ensure_loaded()
        if not isinstance(standard, str) or not isinstance(curve_class, str):
            raise ValueError("standard and curve_class must be strings")
        if standard.upper() != 'DNV':
            raise ValueError("Multi-slope curves currently only available for DNV standard")

        if curve_class not in cls.DNV_MULTISLOPE_CURVES:
            available = list(cls.DNV_MULTISLOPE_CURVES.keys())
            raise ValueError(f"Unknown DNV multi-slope curve: {curve_class}. Available: {available}")

        params = cls.DNV_MULTISLOPE_CURVES[curve_class]
        name = f"DNV-{curve_class}"

        return MultislopeSNCurve(
            name=name,
            slopes=params['slopes'],
            constants=params['constants'],
            transition_cycles=params['transition_cycles'],
            fatigue_limit=params['fatigue_limit'],
            material=material
        )

    @classmethod
    def list_curves(cls, standard: Optional[str] = None) -> Dict[str, List[str]]:
        """List available curves by standard"""
        cls._ensure_loaded()
        all_curves = {
            "DNV": list(cls.DNV_CURVES.keys()),
            "API": list(cls.API_CURVES.keys()),
            "BS": list(cls.BS_CURVES.keys()),
            "AWS": list(cls.AWS_CURVES.keys()),
            "DNV_MULTISLOPE": list(cls.DNV_MULTISLOPE_CURVES.keys()),
            "BS_7608_REVISED": list(cls.BS_7608_REVISED_CURVES.keys()),
            "ISO_19902": list(cls.ISO_19902_CURVES.keys()),
            "DNVGL_RP_C203": list(cls.DNVGL_RP_C203_CURVES.keys()),
            "CUSTOM": list(cls.CUSTOM_CURVES.keys()),
        }

        if standard:
            if standard.upper() in all_curves:
                return {standard.upper(): all_curves[standard.upper()]}
            else:
                raise ValueError(f"Unknown standard: {standard}")

        return all_curves


def _correction_inputs(amplitude, mean, strength, name="ultimate_strength"):
    return (
        _scalar("stress_amplitude", amplitude, validate.non_negative),
        _scalar("mean_stress", mean),
        _scalar(name, strength, validate.positive),
    )


class MeanStressCorrection:
    """
    Mean stress correction methods for fatigue analysis

    Accounts for the effect of mean stress on fatigue life.
    """

    @staticmethod
    def goodman(stress_amplitude: float,
                mean_stress: float,
                ultimate_strength: float) -> float:
        """
        Modified Goodman correction

        Parameters
        ----------
        stress_amplitude : float
            Alternating stress amplitude
        mean_stress : float
            Mean stress
        ultimate_strength : float
            Ultimate tensile strength

        Returns
        -------
        float
            Equivalent fully reversed stress amplitude
        """
        stress_amplitude, mean_stress, ultimate_strength = _correction_inputs(
            stress_amplitude, mean_stress, ultimate_strength
        )
        if mean_stress >= ultimate_strength:
            return float('inf')

        return stress_amplitude / (1 - mean_stress / ultimate_strength)

    @staticmethod
    def gerber(stress_amplitude: float,
               mean_stress: float,
               ultimate_strength: float) -> float:
        """
        Gerber correction (parabolic)

        Parameters
        ----------
        stress_amplitude : float
            Alternating stress amplitude
        mean_stress : float
            Mean stress
        ultimate_strength : float
            Ultimate tensile strength

        Returns
        -------
        float
            Equivalent fully reversed stress amplitude
        """
        stress_amplitude, mean_stress, ultimate_strength = _correction_inputs(
            stress_amplitude, mean_stress, ultimate_strength
        )
        if abs(mean_stress) >= ultimate_strength:
            return float('inf')

        return stress_amplitude / (1 - (mean_stress / ultimate_strength) ** 2)

    @staticmethod
    def soderberg(stress_amplitude: float,
                  mean_stress: float,
                  yield_strength: float) -> float:
        """
        Soderberg correction (conservative)

        Parameters
        ----------
        stress_amplitude : float
            Alternating stress amplitude
        mean_stress : float
            Mean stress
        yield_strength : float
            Yield strength

        Returns
        -------
        float
            Equivalent fully reversed stress amplitude
        """
        stress_amplitude, mean_stress, yield_strength = _correction_inputs(
            stress_amplitude, mean_stress, yield_strength, "yield_strength"
        )
        if mean_stress >= yield_strength:
            return float('inf')

        return stress_amplitude / (1 - mean_stress / yield_strength)

    @staticmethod
    def walker(stress_amplitude: float,
               mean_stress: float,
               ultimate_strength: float,
               gamma: float = 0.5) -> float:
        """
        Walker correction

        Parameters
        ----------
        stress_amplitude : float
            Alternating stress amplitude
        mean_stress : float
            Mean stress
        ultimate_strength : float
            Ultimate tensile strength
        gamma : float, default=0.5
            Walker exponent, a finite real number in [0, 1]

        Returns
        -------
        float
            Equivalent fully reversed stress amplitude,
            ``Smax ** (1 - gamma) * Sa ** gamma`` with ``Smax = Sa + Sm``.
            At ``gamma = 0`` this is ``Smax`` for every amplitude, including
            zero. A cycle with ``Smax <= 0`` returns ``Sa`` unchanged.
        """
        stress_amplitude, mean_stress, _ = _correction_inputs(
            stress_amplitude, mean_stress, ultimate_strength
        )
        gamma = _scalar("gamma", gamma, lambda name, value: validate.in_range(name, value, 0, 1))
        stress_max = stress_amplitude + mean_stress
        if stress_max <= 0:
            return stress_amplitude
        # Sa ** 0 is 1 in the limit Sa -> 0+, so gamma = 0 keeps Smax.
        if gamma == 0:
            return stress_max
        if stress_amplitude == 0:
            return 0.0
        # Sa / Smax avoids cancellation in 1 - Sm / Smax for small amplitudes.
        return stress_amplitude * (stress_amplitude / stress_max) ** (gamma - 1)


class _DefaultThicknessExponent(float):
    """Distinguish the legacy numeric default from an explicit 0.25 override."""


_DEFAULT_THICKNESS_EXPONENT = _DefaultThicknessExponent(0.25)


def _validate_thicknesses(curve: PowerLawSNCurve, actual: float, reference: float) -> None:
    if not isinstance(curve, PowerLawSNCurve):
        raise ValueError("base_curve must be a PowerLawSNCurve")
    for thickness in (actual, reference):
        if _scalar("thickness", thickness) <= 0:
            raise ValueError("Thickness must be positive")
    if curve._dnv_thickness_exponent is not None and reference != _c203.T_REF_WELDED_MM:
        raise ValueError("Tabulated non-tubular DNV curves require a 25 mm reference thickness")


class ThicknessCorrection:
    """
    Thickness effect corrections for welded joints

    Based on various standards including DNV and IIW recommendations.
    """

    @staticmethod
    def apply_thickness_effect(base_curve: PowerLawSNCurve,
                              actual_thickness: float,
                              reference_thickness: float = 25.0,
                              thickness_exponent: float = _DEFAULT_THICKNESS_EXPONENT) -> PowerLawSNCurve:
        """
        Apply thickness correction to S-N curve

        A thickness at or below the reference leaves the curve unchanged.

        Parameters
        ----------
        base_curve : PowerLawSNCurve
            Base S-N curve at reference thickness
        actual_thickness : float
            Actual thickness in mm
        reference_thickness : float, default=25.0
            Reference thickness in mm
        thickness_exponent : float, optional
            Defaults to the DNV class exponent when available, otherwise 0.25.

        Returns
        -------
        PowerLawSNCurve
            Thickness-corrected S-N curve. Below the reference thickness the
            curve is returned unchanged (factor max(1, (t / t_ref)^k)).
        """
        _validate_thicknesses(base_curve, actual_thickness, reference_thickness)

        # Thickness correction factor
        class_exponent = base_curve._dnv_thickness_exponent
        if thickness_exponent is _DEFAULT_THICKNESS_EXPONENT and class_exponent is not None:
            thickness_exponent = class_exponent
        thickness_exponent = _scalar("thickness_exponent", thickness_exponent, validate.non_negative)
        # No credit below the reference thickness, for any curve: a thinner
        # detail uses t_ref (DNV-RP-C203 (October 2011) Sec. 2.4.3). The other
        # members of this family (fatigue.damage.thickness_correction, the
        # ANSYS post-processor and the free-span engine) already do this. A
        # non-DNV curve used to get (t_ref/t)^(k*m) times the life: 1.988 at
        # 10 mm with k = 0.25 and m = 3, 3.144 with m = 5 (#5433 D3).
        # The factor is the shared max(1, (t / t_ref)^k) helper. This is the
        # shared default: BS 7608 (combined thickness and bending) and IIW
        # (with test evidence) can give thin-section credit, but this helper
        # has no bending or evidence input.
        thickness_factor = _shared_thickness_factor(
            actual_thickness, reference_thickness, thickness_exponent
        )

        # Apply to fatigue strength coefficient
        corrected_A = base_curve.A / (thickness_factor ** base_curve.m)

        # Create corrected curve
        corrected_name = f"{base_curve.name}_t{actual_thickness}mm"

        # A second segment, if any, shifts with the same stress factor.
        m2 = getattr(base_curve, "m2", None)
        second = {}
        if m2 is not None:
            second = dict(
                A2=base_curve.A2 / (thickness_factor**m2),
                m2=m2,
                knee_cycles=base_curve.knee_cycles,
            )

        corrected = PowerLawSNCurve(
            name=corrected_name,
            A=corrected_A,
            m=base_curve.m,
            fatigue_limit=base_curve.fatigue_limit / thickness_factor,
            cutoff_cycles=base_curve.cutoff_cycles,
            material=base_curve.material,
            citations=base_curve.citations,
            citation_root=base_curve.citation_root,
            **second,
        )
        corrected._dnv_identity = base_curve._dnv_identity
        corrected._dnv_thickness_exponent = base_curve._dnv_thickness_exponent
        return corrected


class SNDataFitting:
    """
    S-N curve fitting from experimental data

    Supports various fitting methods and statistical analysis.
    """

    @staticmethod
    def fit_power_law(test_data: pd.DataFrame,
                     stress_col: str = 'stress_range',
                     cycles_col: str = 'cycles_to_failure') -> Tuple[PowerLawSNCurve, Dict]:
        """
        Fit power law S-N curve to test data

        Ordinary least squares of log10 N on log10 S. Every row is taken as
        a failure: run-outs are not recognised, so give failures only or
        use ``digitalmodel.fatigue.fatlas_benchmark.fit_sn``, which treats
        run-outs as right-censored lives. On failure-only data the two give
        the same slope and intercept (#5433 D6).

        Parameters
        ----------
        test_data : pd.DataFrame
            Test data with stress ranges and cycles to failure. Each entry
            of both numeric columns must be real, finite and above zero.
            Supply at least three failures and two stress levels separated
            by more than 1e-9 relative to the higher level. Invalid inputs,
            an ambiguous column, a flat or rising fit, or a curve outside
            floating-point range at the test stresses raise ``ValueError``.
        stress_col : str, default='stress_range'
            Column name for stress ranges
        cycles_col : str, default='cycles_to_failure'
            Column name for cycles to failure

        Returns
        -------
        curve : PowerLawSNCurve
            Fitted S-N curve, ``fatigue_limit`` 0.0: failure-only data do
            not establish an endurance limit. Life above 1e7 cycles is
            capped at the ``PowerLawSNCurve`` default ``cutoff_cycles``.
        statistics : dict
            Fitting statistics
        """
        if not isinstance(test_data, pd.DataFrame):
            raise ValueError("test_data must be a DataFrame")
        if len(test_data) < 3:
            raise ValueError("Need at least 3 data points for curve fitting")

        for col in (stress_col, cycles_col):
            if not isinstance(col, str) or col not in test_data.columns:
                raise ValueError(f"test_data has no column {col!r}")
            if not isinstance(test_data[col], pd.Series):
                raise ValueError(f"test_data column {col!r} must be unique")
            if not pd.api.types.is_numeric_dtype(test_data[col]):
                raise ValueError(f"{col} must be a numeric column, got {test_data[col].dtype}")
        S = validate.finite_values(stress_col, test_data[stress_col].to_numpy())
        N = validate.finite_values(cycles_col, test_data[cycles_col].to_numpy())
        for col, values in ((stress_col, S), (cycles_col, N)):
            if (values <= 0).any():
                raise ValueError(f"{col} entries must be above zero")
        # Stresses one rounding step apart, such as 0.1 * 3 and 0.3, are one level.
        if np.isclose(S.min(), S.max(), rtol=1e-9, atol=0.0):
            raise ValueError("Need at least 2 distinct stress ranges to fit a slope")

        # Log-log linear regression: log(N) = log(A) - m * log(S)
        log_S = np.log10(S)
        log_N = np.log10(N)

        # Centered least squares, as in scipy.stats.linregress. A flat
        # response has no inverse and constant lives also leave R² undefined.
        x = log_S - log_S.mean()
        y = log_N - log_N.mean()
        cross = np.sum(x * y)
        # Rounding log stresses can give a horizontal fit a tiny slope.
        roundoff = np.finfo(float).eps * np.max(np.abs(log_S)) * np.sum(np.abs(y))
        if np.ptp(log_N) == 0 or cross >= -roundoff:
            raise ValueError(f"Fitted {cycles_col} must decrease as {stress_col} increases")
        m = -cross / np.sum(x**2)
        log_A = log_N.mean() + m * log_S.mean()
        # Check the same product the curve evaluates before applying its cap.
        with np.errstate(over="ignore", under="ignore", invalid="ignore"):
            A = 10 ** log_A
            fitted = A * S ** (-m)
        if not (np.isfinite(fitted) & (fitted > 0)).all():
            raise ValueError("Cannot represent fitted life at the test stress ranges")

        # Calculate statistics
        log_N_predicted = log_A - m * log_S
        residuals = log_N - log_N_predicted

        r_squared = 1 - np.sum(residuals**2) / np.sum(y**2)
        rmse = np.sqrt(np.mean(residuals**2))

        # Every row failed, so no endurance limit is established. The former
        # 10th-percentile estimate gave infinite life where specimens broke.
        fatigue_limit = 0.0

        # Create fitted curve
        curve = PowerLawSNCurve(
            name="Fitted_Curve",
            A=A,
            m=m,
            fatigue_limit=fatigue_limit
        )

        statistics = {
            'r_squared': r_squared,
            'rmse_log_cycles': rmse,
            'n_points': len(S),
            'stress_range': (np.min(S), np.max(S)),
            'cycle_range': (np.min(N), np.max(N)),
            'fitted_parameters': {'A': A, 'm': m}
        }

        return curve, statistics


def plot_sn_curve(curve: SNCurveBase,
                  cycles_range: Tuple[float, float] = (1e3, 1e8),
                  n_points: int = 100,
                  log_scale: bool = True) -> Tuple[np.ndarray, np.ndarray]:
    """
    Generate data for plotting S-N curve

    Parameters
    ----------
    curve : SNCurveBase
        S-N curve to plot
    cycles_range : tuple, default=(1e3, 1e8)
        Range of cycles for plotting
    n_points : int, default=100
        Number of points to generate
    log_scale : bool, default=True
        Use logarithmic spacing

    Returns
    -------
    cycles : np.ndarray
        Cycle values
    stress : np.ndarray
        Corresponding stress range values; points with a non-finite or
        zero range are dropped from both arrays.
    """
    if not callable(getattr(curve, "get_stress_range", None)):
        raise ValueError("curve must provide get_stress_range")
    if not isinstance(log_scale, (bool, np.bool_)):
        raise ValueError("log_scale must be boolean")
    cycles_range = validate.finite_values("cycles_range", cycles_range)
    if cycles_range.shape != (2,) or (cycles_range <= 0).any():
        raise ValueError("cycles_range must contain two positive counts")
    if isinstance(n_points, bool) or not isinstance(n_points, (int, np.integer)) or n_points <= 0:
        raise ValueError("n_points must be a positive integer")
    if log_scale:
        cycles = np.logspace(np.log10(cycles_range[0]), np.log10(cycles_range[1]), n_points)
    else:
        cycles = np.linspace(cycles_range[0], cycles_range[1], n_points)

    stress = curve.get_stress_range(cycles)

    # Keep finite positive ranges; past a single-slope cycle cap with no
    # fatigue limit the range is zero (#6738), which a log axis cannot show.
    finite_mask = np.isfinite(stress) & (stress > 0)

    return cycles[finite_mask], stress[finite_mask]


# Convenience functions for common use cases
def _apply_standard_thickness(
    curve: PowerLawSNCurve, thickness: float, reference_thickness: float,
) -> PowerLawSNCurve:
    """Use the Table 2-1 exponent for DNV non-tubular welded details."""
    _validate_thicknesses(curve, thickness, reference_thickness)
    if thickness == reference_thickness:
        return curve
    if curve._dnv_thickness_exponent is not None and thickness < reference_thickness:
        return curve
    return ThicknessCorrection.apply_thickness_effect(curve, thickness, reference_thickness)


def get_dnv_curve(curve_class: str,
                  thickness: Optional[float] = None) -> PowerLawSNCurve:
    """Get a DNV-RP-C203 in-air curve with optional thickness correction.

    Both segments (m1 above the 1e7 knee, m2 = 5 below it) and no cut-off.

    The thickness correction uses the class exponent k from DNV-RP-C203
    Table 2-1 and applies only above the 25 mm reference thickness (#2165).
    """
    curve = StandardSNCurves.get_curve('DNV', curve_class)
    if thickness is None:
        return curve
    return _apply_standard_thickness(curve, thickness, _c203.T_REF_WELDED_MM)


def get_api_curve(curve_class: str) -> PowerLawSNCurve:
    """Get API RP 2A curve"""
    return StandardSNCurves.get_curve('API', curve_class)


def get_bs_curve(curve_class: str) -> PowerLawSNCurve:
    """Get BS 7608 curve"""
    return StandardSNCurves.get_curve('BS', curve_class)


# DNV-RP-C203 values come from the verified tables (#2165). Imported here, after
# every class above is defined, because digitalmodel.fatigue imports this module
# back (a top-of-module import is circular).
from digitalmodel.fatigue.sn_curve_algebra import thickness_factor as _shared_thickness_factor  # noqa: E402
from digitalmodel.fatigue import c203_sn_tables as _c203  # noqa: E402
from digitalmodel.fatigue.sn_library import BS7608_BASIS_ROOT, get_library_curve  # noqa: E402


def _dnv_curves_from_c203() -> Dict[str, Dict[str, float]]:
    """DNV-RP-C203 (2011) Table 2-1, in air: A = 10^log a1, m = m1 above the
    1e7 knee, A2 = 10^log a2, m2 below it, and the tabulated fatigue limit at
    1e7 cycles (reported, not a cut-off)."""
    return {
        name: {
            "A": 10.0**p.log_a1_air,
            "m": p.m1,
            "fatigue_limit": p.fatigue_limit_mpa,
            "A2": 10.0**p.log_a2,
            "m2": p.m2,
            "knee_cycles": _c203.N_KNEE_AIR,
        }
        for name, p in _c203.BILINEAR.items()
    }


StandardSNCurves.DNV_CURVES = _dnv_curves_from_c203()

_bs_c = get_library_curve("BS7608:C:air")
_BS_C_PARAMS = {
    "curve_id": _bs_c.curve_id, "standard_edition": _bs_c.standard_edition,
    "A": 10**_bs_c.log_a1, "m": _bs_c.m1, "fatigue_limit": _bs_c.endurance_limit,
    "A2": 10**_bs_c.log_a2, "m2": _bs_c.m2, "knee_cycles": _bs_c.n_transition,
}


def _library_params(curve_id: str) -> Dict[str, float]:
    """Curve parameters of one catalogue record, with its id and edition; a
    two-segment record carries its second segment and knee."""
    rec = get_library_curve(curve_id)
    params = {
        "curve_id": rec.curve_id, "standard_edition": rec.standard_edition,
        "A": 10.0**rec.log_a1, "m": rec.m1, "fatigue_limit": rec.endurance_limit,
    }
    if rec.m2 is not None and rec.log_a2 is not None:
        params.update(A2=10.0**rec.log_a2, m2=rec.m2, knee_cycles=rec.n_transition)
    else:
        # Single slope down to the stress-based fatigue limit, with no cap on the
        # cycle count: AWS E' at 20 MPa is 10^11.30 / 20^3 = 2.494e7 cycles,
        # which the default 1e7 cap cut to 1e7 (2.49x the damage).
        params["cutoff_cycles"] = float("inf")
    return params


# Class name in this module -> catalogue record (#5434, PRO-118).
_LIBRARY_IDS: Dict[str, Dict[str, str]] = {
    "BS": {
        **{c: f"BS7608:{c}:air" for c in ("B", "C", "D", "E", "F", "F2", "G")},
        "W": "BS7608:W1:air",  # class W of BS 7608:1993 is W1 in the 2014 edition
    },
    "AWS": {
        **{c: f"AWS-D1.1:{c}:air" for c in ("A", "B", "C", "D", "E")},
        "B1": "AWS-D1.1:B':air",
        "E1": "AWS-D1.1:E':air",
    },
}
_LIBRARY_REFUSED = {
    ("AWS", "C1"): "AWS D1.1 category C' (C1) has no row in the shared S-N "
                   "catalogue; register its Table 2.5 constants as a CUSTOM curve.",
}


def _library_curves(standard: str) -> Dict[str, Dict[str, float]]:
    return {name: _library_params(cid) for name, cid in _LIBRARY_IDS[standard].items()}


def _library_block(yaml_path, standard: str, block) -> Dict[str, Dict[str, float]]:
    """Resolve a BS or AWS 'curves' block of the data-dir YAML against the
    catalogue. Each class takes the catalogue record: as ``{curve_id: ...}``
    naming that record, or as a legacy numeric A, m, fatigue_limit entry,
    which is replaced. A class without a catalogue record is refused."""
    out = _library_curves(standard)
    for name, entry in (block or {}).items():
        name = str(name)
        if (standard, name) in _LIBRARY_REFUSED:
            raise ValueError(f"{yaml_path}: {standard} class {name!r}: "
                             f"{_LIBRARY_REFUSED[(standard, name)]}")
        expected = _LIBRARY_IDS[standard].get(name)
        if expected is None:
            raise ValueError(
                f"{yaml_path}: {standard} class {name!r} has no record in the shared "
                "S-N catalogue; give a modified curve its own name under "
                "'standards.CUSTOM.curves'.")
        if entry != {"curve_id": expected} and not _legacy_bs_class_c(entry):
            raise ValueError(f"{standard} class {name} requires curve_id {expected!r} "
                             "or the legacy numeric A, m and fatigue_limit fields")
    return out


StandardSNCurves.BS_CURVES = _library_curves("BS")
StandardSNCurves.AWS_CURVES = _library_curves("AWS")
StandardSNCurves.BS_CURVES["C"] = _BS_C_PARAMS.copy()


def _bs7608_revised_from_library(curve_class: str) -> Dict[str, float]:
    """BS 7608:2014 Table 18 design curve for one class, both segments, from
    the shared catalogue record (the segment switch is at its knee stress)."""
    rec = get_library_curve(f"BS7608:{curve_class}:air")
    return {
        "curve_id": rec.curve_id,
        "A": 10.0**rec.log_a1, "m": rec.m1, "fatigue_limit": rec.endurance_limit,
        "A2": 10.0**rec.log_a2, "m2": rec.m2, "knee_cycles": rec.n_transition,
    }


StandardSNCurves.BS_7608_REVISED_CURVES = {"D": _bs7608_revised_from_library("D")}


def _legacy_bs_class_c(entry) -> bool:
    if not isinstance(entry, dict) or entry.keys() != {"A", "m", "fatigue_limit"}:
        return False
    # PyYAML reads some scientific notation (e.g. 1.0e12) as a string.
    try:
        return all(type(v) in (int, float, str) and np.isfinite(float(v))
                   for v in entry.values())
    except (ValueError, OverflowError):
        return False


if __name__ == "__main__":
    # Example usage and testing
    import matplotlib.pyplot as plt

    # Create some standard curves
    dnv_d = get_dnv_curve('D')
    api_x = get_api_curve('X')
    bs_d = get_bs_curve('D')

    # Generate plot data
    cycles, stress_dnv = plot_sn_curve(dnv_d)
    _, stress_api = plot_sn_curve(api_x)
    _, stress_bs = plot_sn_curve(bs_d)

    # Plot comparison
    plt.figure(figsize=(10, 6))
    plt.loglog(cycles, stress_dnv, 'b-', label='DNV-D')
    plt.loglog(cycles, stress_api, 'r--', label='API-X')
    plt.loglog(cycles, stress_bs, 'g:', label='BS-D')

    plt.xlabel('Cycles to Failure')
    plt.ylabel('Stress Range (MPa)')
    plt.title('Comparison of Standard S-N Curves')
    plt.legend()
    plt.grid(True, alpha=0.3)
    plt.show()

    print("S-N Curves module test completed successfully!")
