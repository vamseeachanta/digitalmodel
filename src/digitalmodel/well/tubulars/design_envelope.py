# ABOUTME: Triaxial (von Mises) stress design envelope for casing/tubing strings (WRK-376)
# ABOUTME: API biaxial ellipse, isotropic VME, and anisotropic CRA/chrome VME envelopes

"""
Triaxial Stress Design Envelope for Casing / Tubing Strings
=============================================================
Implements three design envelope representations of the kind used in
casing/tubing string design (API TR 5C3 / ISO/TR 10400:2007).  Clause-level
conformance to that document is not established here:

1. **IsotropicVmeEnvelope**  — Von Mises equivalent (VME) ellipse for isotropic
   steel grades (J-55, N-80, L-80, P-110, Q-125).
2. **ApiEllipseEnvelope**    — rated burst and collapse pressures each
   multiplied by a root of the von Mises ellipse in axial stress.  Both
   pressure multipliers are this model's assumptions (see the class).
3. **AnisotropicVmeEnvelope** — Modified VME for CRA (corrosion resistant alloy) /
   chrome grades with different hoop and axial yield strengths (e.g. 25Cr duplex).

All envelopes produce plot-ready (axial_force_lbf, differential_pressure_psi)
coordinate pairs in numpy arrays for immediate charting or utilisation checks.

Sign conventions
----------------
- Axial force > 0 = tension;  < 0 = compression
- Differential pressure > 0 = burst (internal > external);
                          < 0 = collapse (external > internal)

Key references
--------------
- API TR 5C3 / ISO/TR 10400:2007 — Formulae and equations for casing/tubing properties
  (ISO publishes it as a Technical Report, edition 1; CEN ISO/TR 10400:2011 is the
  identical European adoption. ISO 10400:1993 is a different, earlier document.)
  Cited as background; no clause of it is verified against this code.
- Bourgoyne et al., *Applied Drilling Engineering*, SPE Textbook Vol. 2, Ch. 7
- SPE 48330 — Casing design for directional and horizontal wells
"""

from __future__ import annotations

import math
from dataclasses import dataclass, field
from typing import Optional

import numpy as np
from digitalmodel.common import validate as _v

CODE_REFERENCE = "API TR 5C3 / ISO/TR 10400:2007"


# ---------------------------------------------------------------------------
# Geometry dataclass
# ---------------------------------------------------------------------------

@dataclass
class TubularGeometry:
    """Physical and material properties of a casing or tubing string.

    Parameters
    ----------
    od_in : float
        Nominal outside diameter (inches).
    id_in : float
        Nominal inside diameter (inches).
    smys_psi : float
        Specified Minimum Yield Strength (psi).  Isotropic axial yield.
    burst_rating_psi : float
        Rated internal yield (burst) pressure from API tables (psi).
    collapse_rating_psi : float
        Rated collapse pressure from API tables (psi).  Positive value.
    """

    od_in: float
    id_in: float
    smys_psi: float
    burst_rating_psi: float
    collapse_rating_psi: float

    # Derived attributes computed after __post_init__
    wall_thickness_in: float = field(init=False)
    mean_diameter_in: float = field(init=False)
    cross_section_area_in2: float = field(init=False)
    yield_force_lbf: float = field(init=False)

    def __post_init__(self) -> None:
        for name in ("od_in", "id_in", "smys_psi"):
            _v.finite(name, getattr(self, name))
        for name in ("burst_rating_psi", "collapse_rating_psi"):
            _v.non_negative(name, getattr(self, name))
        if self.od_in <= self.id_in:
            raise ValueError(
                f"OD must exceed ID: od={self.od_in}, id={self.id_in}"
            )
        if self.smys_psi <= 0.0:
            raise ValueError(f"SMYS must be positive, got {self.smys_psi}")
        self.wall_thickness_in = (self.od_in - self.id_in) / 2.0
        self.mean_diameter_in = (self.od_in + self.id_in) / 2.0
        self.cross_section_area_in2 = (
            math.pi / 4.0 * (self.od_in**2 - self.id_in**2)
        )
        self.yield_force_lbf = self.smys_psi * self.cross_section_area_in2


# ---------------------------------------------------------------------------
# Stress helper functions
# ---------------------------------------------------------------------------

def compute_hoop_stress(
    differential_pressure_psi: float,
    od_in: float,
    id_in: float,
) -> float:
    """Thin-wall hoop (tangential) stress from differential pressure.

    Uses mean-diameter thin-wall approximation:
        sigma_t = p_diff * D_mean / (2 * t)

    Parameters
    ----------
    differential_pressure_psi : float
        Internal minus external pressure (psi).  Positive = burst direction.
    od_in, id_in : float
        Outside and inside diameter (inches).

    Returns
    -------
    float
        Hoop stress (psi).  Positive = tensile (burst load).
    """
    _v.finite("differential_pressure_psi", differential_pressure_psi)
    _v.positive("od_in", od_in)
    _v.positive("id_in", id_in)
    if id_in >= od_in:
        raise ValueError(f"id_in must be below od_in, got {id_in} >= {od_in}")
    t = (od_in - id_in) / 2.0
    d_mean = (od_in + id_in) / 2.0
    return differential_pressure_psi * d_mean / (2.0 * t)


def compute_vme_stress(
    sigma_axial_psi: float,
    sigma_hoop_psi: float,
    tau_psi: float = 0.0,
) -> float:
    """Von Mises Equivalent (VME) stress for a tubular cross-section.

    Full expression including torsional shear:
        sigma_vme = sqrt(sa^2 + st^2 - sa*st + 3*tau^2)

    Parameters
    ----------
    sigma_axial_psi : float
        Axial stress component (psi).  Positive = tensile.
    sigma_hoop_psi : float
        Hoop (tangential) stress component (psi).
    tau_psi : float, optional
        Torsional shear stress (psi).  Default 0.0.

    Returns
    -------
    float
        Von Mises equivalent stress (psi), always >= 0.
    """
    for name, value in (("sigma_axial_psi", sigma_axial_psi),
                        ("sigma_hoop_psi", sigma_hoop_psi), ("tau_psi", tau_psi)):
        if not math.isfinite(value):
            raise ValueError(f"{name} must be finite, got {value}")
    sa, st, tau = sigma_axial_psi, sigma_hoop_psi, tau_psi
    val = sa**2 + st**2 - sa * st + 3.0 * tau**2
    return math.sqrt(max(0.0, val))


def _positive_finite(name: str, value: float) -> float:
    """Return ``value`` as a float; NaN, infinity, zero and negatives raise."""
    number = _v.real(name, value)
    if not (math.isfinite(number) and number > 0.0):
        raise ValueError(f"{name} must be positive and finite, got {value!r}")
    return number


def _validate_design_factor(design_factor: float) -> float:
    """Return a finite, positive design factor (NaN and zero are rejected)."""
    return _positive_finite("design_factor", design_factor)


def _validate_n_points(n_points: int) -> int:
    """Return n_points as an int >= 4 (two points per envelope branch).

    Accepts Python int and NumPy signed/unsigned integer scalars only.
    bool and np.timedelta64 (a NumPy signedinteger subclass) are refused.
    """
    if (
        isinstance(n_points, (bool, np.bool_, np.timedelta64))
        or not isinstance(n_points, (int, np.integer))
    ):
        raise ValueError(f"n_points must be an integer, got {n_points!r}")
    if n_points < 4:
        raise ValueError(f"n_points must be at least 4, got {n_points}")
    return int(n_points)


def _closed_sweep(limit: float, n_points: int) -> tuple[np.ndarray, np.ndarray]:
    """Axial values for a closed envelope on one shared grid.

    ``n_points // 2`` grid values from -limit to +limit form the burst
    branch; the same grid reversed (+limit -> -limit) forms the collapse
    branch, so every burst row has a collapse row at the same axial value.
    For an odd count the spare last row repeats the start point (burst root
    at -limit), which closes the loop.

    Returns the axial values and a boolean mask that is True on burst rows.
    """
    half = n_points // 2
    grid = np.linspace(-limit, limit, half)
    sweep = np.concatenate([grid, grid[::-1]])
    is_burst = np.concatenate([np.ones(half, bool), np.zeros(half, bool)])
    if n_points % 2:
        sweep = np.append(sweep, grid[0])
        is_burst = np.append(is_burst, True)
    return sweep, is_burst


# ---------------------------------------------------------------------------
# Isotropic VME Envelope
# ---------------------------------------------------------------------------

class IsotropicVmeEnvelope:
    """VME design ellipse for isotropic steel grades.

    Sweeps axial force from -F_yield to +F_yield and at each step solves for
    the differential pressure that puts the VME stress exactly on the design
    limit (SMYS / design_factor).

    The VME constraint is:
        sqrt(sigma_a^2 + sigma_t^2 - sigma_a*sigma_t) = SMYS / DF

    Solving for sigma_t (quadratic in sigma_t):
        sigma_t^2 - sigma_a*sigma_t + (sigma_a^2 - S_allow^2) = 0

    where S_allow = SMYS / DF.  The two roots correspond to the burst (+)
    and collapse (-) branches of the VME ellipse.
    """

    def __init__(
        self,
        geometry: TubularGeometry,
        design_factor: float,
    ) -> None:
        self.geometry = geometry
        self.design_factor = _validate_design_factor(design_factor)

    def compute(self, n_points: int = 100) -> np.ndarray:
        """Return envelope as (n_points, 2) array of (axial_force_lbf, dp_psi).

        The points trace the closed envelope: the burst branch (upper hoop
        root) from axial compression -S_allow to tension +S_allow, then the
        collapse branch (lower hoop root) from +S_allow back to -S_allow.
        Every axial stress level therefore carries both a burst and a
        collapse limit.  The sweep is cut at |sigma_a| = S_allow (axial
        yield); the closing chords at +/-S_allow join the two roots there.

        Parameters
        ----------
        n_points : int
            Number of points along the closed envelope (>= 4).  Each branch
            holds ``n_points // 2`` points on the same axial grid; for an odd
            count the last row repeats the first (burst root at -S_allow).

        Returns
        -------
        np.ndarray, shape (n_points, 2)
            Column 0: axial force (lbf), Column 1: differential pressure (psi).
            Positive dp = burst side; negative dp = collapse side.
        """
        n_points = _validate_n_points(n_points)
        geom = self.geometry
        s_allow = geom.smys_psi / self.design_factor
        area = geom.cross_section_area_in2
        # dp_factor converts sigma_t -> dp: dp = sigma_t * (2*t / d_mean)
        dp_factor = 2.0 * geom.wall_thickness_in / geom.mean_diameter_in

        axial_stress, is_burst = _closed_sweep(s_allow, n_points)
        axial_forces = np.empty(n_points)
        dp_values = np.empty(n_points)

        for i, sa in enumerate(axial_stress):
            # Quadratic: sigma_t^2 - sa*sigma_t + (sa^2 - s_allow^2) = 0
            # discriminant = 4*s_allow^2 - 3*sa^2 (>= s_allow^2 for |sa| <= S)
            sqrt_disc = math.sqrt(max(0.0, 4.0 * s_allow**2 - 3.0 * sa**2))
            if is_burst[i]:
                st = (sa + sqrt_disc) / 2.0  # burst (upper) root
            else:
                st = (sa - sqrt_disc) / 2.0  # collapse (lower) root
            axial_forces[i] = sa * area
            dp_values[i] = st * dp_factor

        return np.column_stack([axial_forces, dp_values])


# ---------------------------------------------------------------------------
# API Biaxial Ellipse Envelope
# ---------------------------------------------------------------------------

class ApiEllipseEnvelope:
    """API biaxial correction to rated burst and collapse for axial load.

    Scales the rated burst and collapse pressures by the two roots of the
    von Mises ellipse in normalised axial stress r = sigma_a / SMYS
    (tension positive), r^2 + q^2 - r*q = 1, where q is the normalised hoop
    stress:

    Burst (upper root, q > 0):
        p_burst(sa)    = p_burst_rated    * (sqrt(1 - 0.75*r^2) + 0.5*r)

    Collapse (lower root, magnitude of q < 0):
        p_collapse(sa) = p_collapse_rated * (sqrt(1 - 0.75*r^2) - 0.5*r)

    Tension therefore raises the burst limit and lowers the collapse limit;
    compression does the reverse.  Both factors are clipped at zero and equal
    1 at r = 0.

    Both multipliers are assumptions of this model: each scales the rated
    *pressure* directly.  API practice for collapse instead reduces the
    *yield strength* for axial stress (Ypa) and recomputes collapse from the
    regime formulas (see ``casing_design.collapse_pressure_under_tension``);
    pressure scaling of that kind is a historical simplification, and the two
    differ outside the yield-collapse regime.  No API clause is verified here
    for the burst increase under tension.
    """

    def __init__(
        self,
        geometry: TubularGeometry,
        design_factor: float,
    ) -> None:
        self.geometry = geometry
        self.design_factor = _validate_design_factor(design_factor)

    @staticmethod
    def _collapse_factor(sa_ratio: float) -> float:
        """Collapse-side ellipse factor sqrt(1 - 0.75 r^2) - 0.5 r, >= 0.

        Parameters
        ----------
        sa_ratio : float
            sigma_axial / SMYS.  Positive = tension.
        """
        r = float(sa_ratio)
        return max(0.0, math.sqrt(max(0.0, 1.0 - 0.75 * r**2)) - 0.5 * r)

    @staticmethod
    def _burst_factor(sa_ratio: float) -> float:
        """Burst-side ellipse factor sqrt(1 - 0.75 r^2) + 0.5 r, >= 0.

        Parameters
        ----------
        sa_ratio : float
            sigma_axial / SMYS.  Positive = tension.
        """
        r = float(sa_ratio)
        return max(0.0, math.sqrt(max(0.0, 1.0 - 0.75 * r**2)) + 0.5 * r)

    def _biaxial_factor(self, sa_ratio: float) -> float:
        """Collapse-side factor; kept for backward compatibility.

        Use :meth:`_collapse_factor` or :meth:`_burst_factor` instead.
        """
        return self._collapse_factor(sa_ratio)

    def compute(self, n_points: int = 100) -> np.ndarray:
        """Return API ellipse envelope as (n_points, 2) array.

        The burst branch (dp > 0) runs from axial force -F_yield to
        +F_yield, then the collapse branch (dp < 0) from +F_yield back to
        -F_yield.

        Returns
        -------
        np.ndarray, shape (n_points, 2)
            Column 0: axial force (lbf), Column 1: differential pressure (psi).
        """
        n_points = _validate_n_points(n_points)
        geom = self.geometry
        df = self.design_factor
        area = geom.cross_section_area_in2
        smys = geom.smys_psi

        burst_rated = geom.burst_rating_psi / df
        collapse_rated = geom.collapse_rating_psi / df

        axial_all, is_burst = _closed_sweep(geom.yield_force_lbf, n_points)
        dp_all = np.empty(n_points)

        for i, f_ax in enumerate(axial_all):
            sa_ratio = (f_ax / area) / smys
            if is_burst[i]:
                dp_all[i] = burst_rated * self._burst_factor(sa_ratio)
            else:
                dp_all[i] = -collapse_rated * self._collapse_factor(sa_ratio)

        return np.column_stack([axial_all, dp_all])


# ---------------------------------------------------------------------------
# Anisotropic VME Envelope (CRA / chrome grades)
# ---------------------------------------------------------------------------

class AnisotropicVmeEnvelope:
    """Anisotropic VME envelope for CRA / chrome grades.

    CRA (Corrosion Resistant Alloy) and chrome grades exhibit anisotropic
    yield behaviour due to texture effects during manufacturing:
        - Axial yield: Y_a = SMYS (as specified)
        - Hoop yield:  Y_t = yield_hoop_ratio * Y_a

    The modified VME criterion is:
        (sigma_a / Y_a)^2 + (sigma_t / Y_t)^2 - sigma_a*sigma_t/(Y_a*Y_t) = 1

    Rearranging for sigma_t at a given sigma_a (quadratic in sigma_t):
        (1/Y_t^2)*sigma_t^2 - (sigma_a/(Y_a*Y_t))*sigma_t
          + ((sigma_a/Y_a)^2 - 1) = 0

    Typical values: 25Cr duplex  → yield_hoop_ratio ≈ 1.05
                    13Cr martensitic → yield_hoop_ratio ≈ 1.0
    """

    def __init__(
        self,
        geometry: TubularGeometry,
        yield_hoop_ratio: float,
        design_factor: float,
    ) -> None:
        self.geometry = geometry
        self.yield_hoop_ratio = _positive_finite("yield_hoop_ratio", yield_hoop_ratio)
        self.design_factor = _validate_design_factor(design_factor)

    def compute(self, n_points: int = 100) -> np.ndarray:
        """Return anisotropic VME envelope as (n_points, 2) array.

        Traced as a closed envelope in the same order as
        :meth:`IsotropicVmeEnvelope.compute`: burst (upper) root from axial
        -Y_a to +Y_a, then collapse (lower) root from +Y_a back to -Y_a.

        Returns
        -------
        np.ndarray, shape (n_points, 2)
            Column 0: axial force (lbf), Column 1: differential pressure (psi).
        """
        n_points = _validate_n_points(n_points)
        geom = self.geometry
        df = self.design_factor
        ya = geom.smys_psi / df           # effective axial yield with DF
        yt = ya * self.yield_hoop_ratio   # effective hoop yield

        area = geom.cross_section_area_in2
        t = geom.wall_thickness_in
        d_mean = geom.mean_diameter_in
        dp_factor = 2.0 * t / d_mean

        axial_stress_range, is_burst = _closed_sweep(ya, n_points)

        axial_forces = np.empty(n_points)
        dp_values = np.empty(n_points)

        for i, sa in enumerate(axial_stress_range):
            # Quadratic in sigma_t:
            # A*st^2 + B*st + C = 0
            # A = 1/yt^2
            # B = -sa / (ya*yt)
            # C = (sa/ya)^2 - 1
            a_coef = 1.0 / yt**2
            b_coef = -sa / (ya * yt)
            c_coef = (sa / ya) ** 2 - 1.0

            disc = b_coef**2 - 4.0 * a_coef * c_coef
            if disc < 0.0:
                disc = 0.0
            sqrt_disc = math.sqrt(disc)

            st_pos = (-b_coef + sqrt_disc) / (2.0 * a_coef)  # burst root
            st_neg = (-b_coef - sqrt_disc) / (2.0 * a_coef)  # collapse root

            st = st_pos if is_burst[i] else st_neg

            axial_forces[i] = sa * area
            dp_values[i] = st * dp_factor

        return np.column_stack([axial_forces, dp_values])


# ---------------------------------------------------------------------------
# Convenience function: all envelopes in one call
# ---------------------------------------------------------------------------

def design_envelope_points(
    geometry: TubularGeometry,
    design_factor: float = 1.0,
    n_points: int = 100,
    yield_hoop_ratio: Optional[float] = None,
) -> dict[str, np.ndarray]:
    """Compute all applicable design envelope curves for a tubular string.

    Parameters
    ----------
    geometry : TubularGeometry
        Casing or tubing physical and material properties.
    design_factor : float
        Safety / design factor to apply to all envelopes.  Default 1.0.
    n_points : int
        Number of envelope points per curve.
    yield_hoop_ratio : float, optional
        If provided (>0 and != 1.0), also compute the anisotropic VME envelope
        for CRA grades.  Must be > 0.

    Returns
    -------
    dict[str, np.ndarray]
        Keys: 'vme_isotropic', 'api_ellipse', and optionally 'vme_anisotropic'.
        Each value is an (n_points, 2) array of (axial_force_lbf, dp_psi).
    """
    results: dict[str, np.ndarray] = {}

    results["vme_isotropic"] = IsotropicVmeEnvelope(
        geometry=geometry,
        design_factor=design_factor,
    ).compute(n_points=n_points)

    results["api_ellipse"] = ApiEllipseEnvelope(
        geometry=geometry,
        design_factor=design_factor,
    ).compute(n_points=n_points)

    if yield_hoop_ratio is not None:
        results["vme_anisotropic"] = AnisotropicVmeEnvelope(
            geometry=geometry,
            yield_hoop_ratio=yield_hoop_ratio,
            design_factor=design_factor,
        ).compute(n_points=n_points)

    return results
