"""Free frequency-domain riser dynamics about static shapes of ``riser_frame``.

Implements a 2-D planar linearised finite-element tensioned beam-cable model
about an arbitrary static equilibrium geometry ``(x(s), z(s))`` with spatially
varying effective tension ``T(s)``, bending stiffness ``EI(s)``, axial
stiffness ``EA(s)``, structural + contents + added mass, linear Airy wave
kinematics, vessel top motion from a response amplitude operator (RAO) table,
and iteratively linearised Morison drag.

Reused repository components (no duplicate implementations):

* Input validation: :mod:`digitalmodel.common.validate`.
* Linear wave dispersion:
  :func:`digitalmodel.hydrodynamics.diffraction.long_wave_limits.wavenumber`.
* JONSWAP energy normalisation:
  :func:`digitalmodel._jonswap.normalising_factor`.
* Vessel RAO tables:
  :class:`digitalmodel.hydrodynamics.hull_library.rao_database.RAODatabase`
  reading ``data/rao_database.parquet``.
* Spectral fatigue moments and Dirlik (1985) damage:
  :func:`digitalmodel.fatigue.spectral_fatigue.compute_spectral_moments` and
  :func:`digitalmodel.fatigue.spectral_fatigue.dirlik_damage`, with S-N
  parameters from :mod:`digitalmodel.fatigue.c203_sn_tables`.
* Pipe wall stress terms: :mod:`digitalmodel.riser.api_2rd_pipe_checks` and
  :func:`digitalmodel.riser_frame.adapters.steel_von_mises`.
* Load cases, sea states and common result table:
  :mod:`digitalmodel.riser_frame.load_cases` and
  :mod:`digitalmodel.riser_frame.result_table`.

Linearisation limits (also attached to every result and result-table row)
-------------------------------------------------------------------------
1. **Small-displacement, small-rotation linearisation**: perturbations are
   linearised about the static equilibrium shape; geometric nonlinearity beyond
   small dynamic rotations (about 10 deg) and static shapes outside the static
   solver's small-angle limit are not valid.
2. **Linearised Morison drag**: quadratic normal drag is replaced by an
   equivalent linear damping (stochastic Gaussian Borgman linearisation with
   steady current for irregular sea states; first-harmonic Lorentz /
   Krylov-Bogoliubov energy equivalence for regular waves). Odd higher
   harmonics (3w, 5w) and non-Gaussian drag tails are omitted.
3. **Linear (Airy) wave kinematics up to MSL**: fluid velocities and
   accelerations use finite-depth linear Airy theory evaluated on the static
   submerged geometry (``z <= 0``); instantaneous free-surface stretching
   (Wheeler / variable submergence above MSL) and nonlinear wave theories are
   omitted.
4. **Fixed touchdown boundary condition**: for catenary risers (SCR, SLWR),
   the touchdown node is fixed at its static position; unilateral seabed
   contact, touchdown-point lift-off or migration, and nonlinear soil p-y
   interaction are omitted.
5. **Rayleigh most probable maximum (MPM)**: extreme dynamic amplitudes assume
   a stationary narrow-band Gaussian process with independent peaks over the
   storm duration (Longuet-Higgins, 1952); strongly non-Gaussian drag-dominated
   tails can exceed the Rayleigh MPM.
6. **Single-slope Dirlik spectral fatigue**: wave fatigue uses the single-slope
   Dirlik (1985) closed form on outer-wall axial stress range (no bilinear S-N
   knee or endurance limit, which is conservative for low-stress cycles). VIV
   and wave-current-VIV interaction are omitted.
7. **RAO table provenance**: entries loaded from ``data/rao_database.parquet``
   carry the qualification notes recorded in ``data/rao_database.manifest.json``
   (unverified coordinate/phase metadata where stated there).

Method references (no standard text is copied; unconfirmed clauses are marked
``assumed``):

* Longuet-Higgins, M. S. (1952), "On the statistical distribution of the
  heights of sea waves", *Journal of Marine Research*, 11(3), 245-266
  (publisher archive: https://elischolar.library.yale.edu/journal_of_marine_research/774).
* Irvine, H. M. & Caughey, T. K. (1974), "The linear theory of free vibrations
  of a suspended cable", *Proc. R. Soc. Lond. A*, 341(1626), 299-315
  (doi:10.1098/rspa.1974.0189; bibliographic metadata via Crossref, publisher
  HTML unconfirmed due to HTTP 403).
* Borgman, L. E. (1967), "Random Hydrodynamic Forces on Objects", *Annals of
  Mathematical Statistics*, 38(1), 37-51 (doi:10.1214/aoms/1177699057;
  publisher archive: https://projecteuclid.org/euclid.aoms/1177699057).
* Dirlik, T. (1985), as restated in Dirlik & Benasciutti, *Metals* 11(9), 1333
  (2021), doi:10.3390/met11091333 (bibliographic metadata via Crossref;
  implemented in :mod:`digitalmodel.fatigue.spectral_fatigue`).
* DNV-RP-C205 (wave spectra, Morison loading, Rayleigh MPM: specific clauses
  ``assumed``, not read from licensed PDF).
* DNV-RP-C203 (October 2011 S-N tables via :mod:`digitalmodel.fatigue.c203_sn_tables`;
  specific spectral-fatigue clause numbers ``assumed``).
"""
from __future__ import annotations

import json
import math
import multiprocessing
import os
import time
from concurrent.futures import ProcessPoolExecutor
from contextlib import nullcontext
from dataclasses import dataclass, field
from functools import lru_cache, partial
from pathlib import Path
from typing import Iterable, Mapping, Sequence

import numpy as np
from scipy.interpolate import CubicSpline
from scipy.linalg import cholesky_banded, eigh, solve_banded
from scipy.linalg.lapack import zgbsv
from scipy.sparse import csc_matrix
from scipy.sparse.linalg import eigsh
from scipy.special import erf

from digitalmodel._jonswap import normalising_factor as jonswap_normalising_factor
from digitalmodel.common import validate
from digitalmodel.fatigue import c203_sn_tables
from digitalmodel.fatigue.spectral_fatigue import (
    SpectralFatigueResult,
    compute_spectral_moments,
    dirlik_damage,
)
from digitalmodel.hydrodynamics.diffraction.long_wave_limits import wavenumber
from digitalmodel.hydrodynamics.hull_library.rao_database import RAODatabase
from digitalmodel.riser import api_2rd_pipe_checks as rd
from digitalmodel.riser_frame import adapters
from digitalmodel.riser_frame.load_cases import (
    ROOT,
    WAVE_SCATTER,
    SeaState,
    catalogue,
    check_factors,
    design_case_factor_id,
    sea_state,
)
from digitalmodel.riser_frame.result_table import (
    ADAPTER_FIELDS,
    ResultRow,
    make_row,
)
from digitalmodel.riser_frame.runner import TYPE_IDS, TYPES

_trapezoid = getattr(np, "trapezoid", None) or np.trapz

#: Standard acceleration of gravity [m/s^2] (NIST / 3rd CGPM).
G = 9.80665
#: Default storm duration for Rayleigh MPM extreme screening [s] (3 hours, assumed).
DEFAULT_STORM_DURATION_S = 10_800.0
#: Default syntactic foam density [kg/m^3] when an SLWR config omits foam mass (assumed).
ASSUMED_BUOYANCY_FOAM_DENSITY_KG_M3 = 550.0
#: Default bare-cylinder normal drag coefficient when omitted by a static config (assumed).
ASSUMED_BARE_CD_NORMAL = 1.0
#: Default circular-cylinder normal added-mass coefficient when omitted (assumed).
ASSUMED_BARE_CA_NORMAL = 1.0
#: Small-angle dynamic rotation limit [deg] matching drilling_riser.riser_response.
DYNAMIC_SMALL_ANGLE_LIMIT_DEG = 10.0
#: Default RAO database path and vessel variation.
RAO_DATABASE_PATH = ROOT / "data" / "rao_database.parquet"
DEFAULT_RAO_VARIATION = "L02_OC4_semi_sub"

#: Linearisation limits carried on every dynamic result and every result-table row.
LINEARISATION_LIMITS: tuple[str, ...] = (
    "small-displacement and small-rotation linearisation about the static equilibrium shape "
    f"(limit {DYNAMIC_SMALL_ANGLE_LIMIT_DEG:g} deg); nonlinear geometric stiffening excluded",
    "linearised Morison drag (stochastic Borgman or first-harmonic energy equivalence); "
    "higher drag harmonics and non-Gaussian drag tails excluded",
    "linear Airy wave kinematics evaluated on the static submerged profile (z <= 0); "
    "free-surface stretching above MSL and nonlinear waves excluded",
    "fixed boundary condition at static touchdown for catenary risers; "
    "unilateral seabed contact, lift-off and moving TDP excluded",
    "Rayleigh MPM assumes a stationary narrow-band Gaussian process over the storm duration",
    "single-slope Dirlik (1985) spectral fatigue on outer-wall axial stress range; "
    "bilinear S-N knee and VIV fatigue excluded",
)

# 3-point Gauss-Legendre rule on [0, 1] (exact for polynomials up to degree 5).
_GL3_XI = np.array([0.5 - math.sqrt(3.0 / 5.0) / 2.0, 0.5, 0.5 + math.sqrt(3.0 / 5.0) / 2.0])
_GL3_W = np.array([5.0 / 18.0, 8.0 / 18.0, 5.0 / 18.0])

# Half-bandwidth of a 1-D chain of 2-node, 3-DOF/node planar frame elements.
_HALF_BW = 5

# Supported boundary conditions at each end.
_VALID_BOTTOM_BC = ("pinned", "fixed", "free")
_VALID_TOP_BC = ("pinned", "fixed", "free", "lateral_pinned")


# ---------------------------------------------------------------------------
# Validation helpers (delegating exclusively to digitalmodel.common.validate)
# ---------------------------------------------------------------------------

def _unwrap_int_scalar(name: str, value: object) -> int:
    """Return a Python int from a Python or NumPy integer scalar (including 0-d array)."""
    scalar = value
    if isinstance(value, np.ndarray) and value.ndim == 0 and value.dtype.kind in "iu":
        scalar = value[()]
    if isinstance(scalar, (bool, np.bool_)) or not isinstance(scalar, (int, np.integer)):
        raise ValueError(f"{name} must be an integer, got {value!r}")
    return int(scalar)


def _positive_int(name: str, value: object, *, minimum: int = 1) -> int:
    """Validate a whole number >= minimum (accepts int and NumPy integers, refuses bool/float/NaN)."""
    validate.positive(name, value)
    out = _unwrap_int_scalar(name, value)
    if out < minimum:
        raise ValueError(f"{name} must be >= {minimum}, got {out!r}")
    return out


def _non_negative_int(name: str, value: object) -> int:
    """Validate a whole number >= 0 (accepts int and NumPy integers, refuses bool/float/NaN)."""
    validate.non_negative(name, value)
    return _unwrap_int_scalar(name, value)


def _finite_complex_1d(name: str, value: object, expected_len: int) -> np.ndarray:
    """Validate a 1-D finite complex (or real) numeric array, refusing booleans/strings/None."""
    if isinstance(value, (bool, np.bool_, str, bytes)):
        raise TypeError(f"{name} must be a numeric array, got {value!r}")
    raw = np.asarray(value)
    if raw.dtype.kind == "b":
        raise TypeError(f"{name} must not contain booleans")
    if raw.dtype == object:
        for item in raw.flat:
            if isinstance(item, (bool, np.bool_, str, bytes, type(None))):
                raise TypeError(f"{name} contains non-numeric entry {item!r}")
    if raw.dtype.kind not in "iufcO":
        raise TypeError(f"{name} must have numeric dtype, got {raw.dtype}")
    arr = np.asarray(raw, dtype=np.complex128)
    if arr.ndim != 1 or arr.size != expected_len or not np.all(np.isfinite(arr)):
        raise ValueError(f"{name} must be a finite 1-D complex array of length {expected_len}")
    return arr


def _element_array(
    name: str,
    value: object,
    n_elem: int,
    *,
    strictly_positive: bool = False,
) -> np.ndarray:
    """Accept a scalar or length-``n_elem`` 1-D array and validate every entry."""
    arr = np.asarray(value)
    if arr.ndim == 0:
        scalar = validate.positive(name, value) if strictly_positive else validate.non_negative(name, value)
        return np.full(n_elem, scalar, dtype=float)
    vals = validate.non_negative_values(name, value)
    if vals.ndim != 1 or vals.size != n_elem:
        raise ValueError(f"{name} must be a scalar or 1-D array of length {n_elem}, got shape {vals.shape}")
    if strictly_positive and np.any(vals <= 0.0):
        raise ValueError(f"{name} must be strictly positive, got min {float(vals.min())!r}")
    return vals


def _require_mapping_fields(mapping: Mapping, required: Sequence[str], label: str) -> None:
    if not isinstance(mapping, Mapping):
        raise TypeError(f"{label} must be a mapping, got {type(mapping).__name__}")
    missing = [key for key in required if key not in mapping]
    if missing:
        raise KeyError(f"{label} is missing required field(s): {', '.join(missing)}")


# ---------------------------------------------------------------------------
# Data models
# ---------------------------------------------------------------------------

@dataclass(frozen=True)
class PipeSectionProps:
    """Uniform steel tubular cross-section for axial/bending stress recovery (SI)."""

    outer_diameter_m: float
    wall_thickness_m: float
    youngs_modulus_pa: float
    yield_strength_pa: float | None = None
    scf: float = 1.0

    def __post_init__(self) -> None:
        od = validate.positive("outer_diameter_m", self.outer_diameter_m)
        t = validate.in_range(
            "wall_thickness_m", self.wall_thickness_m, 0.0, od / 2.0,
            low_inclusive=False, high_inclusive=False,
        )
        e_mod = validate.positive("youngs_modulus_pa", self.youngs_modulus_pa)
        fy = None if self.yield_strength_pa is None else validate.positive(
            "yield_strength_pa", self.yield_strength_pa
        )
        scf = validate.positive("scf", self.scf)
        object.__setattr__(self, "outer_diameter_m", od)
        object.__setattr__(self, "wall_thickness_m", t)
        object.__setattr__(self, "youngs_modulus_pa", e_mod)
        object.__setattr__(self, "yield_strength_pa", fy)
        object.__setattr__(self, "scf", scf)

    @property
    def inner_diameter_m(self) -> float:
        return self.outer_diameter_m - 2.0 * self.wall_thickness_m

    @property
    def area_m2(self) -> float:
        return math.pi / 4.0 * (self.outer_diameter_m**2 - self.inner_diameter_m**2)

    @property
    def second_moment_m4(self) -> float:
        return math.pi / 64.0 * (self.outer_diameter_m**4 - self.inner_diameter_m**4)

    @property
    def ea_n(self) -> float:
        return self.youngs_modulus_pa * self.area_m2

    @property
    def ei_nm2(self) -> float:
        return self.youngs_modulus_pa * self.second_moment_m4

    @property
    def midwall_radius_m(self) -> float:
        """Mid-wall bending radius ``(D_o - t) / 2`` matching API RP 2RD axial_stress."""
        return 0.5 * (self.outer_diameter_m - self.wall_thickness_m)

    @property
    def outer_radius_m(self) -> float:
        """Outer-surface bending radius ``D_o / 2`` for weld/outer-wall fatigue."""
        return 0.5 * self.outer_diameter_m


@dataclass(frozen=True)
class StationSpec:
    """One monitored station along the riser mesh, aligned with a static adapter station."""

    name: str
    node_index: int
    arc_m: float
    static_tension_n: float
    static_moment_nm: float
    static_angle_deg: float | None = None
    internal_pressure_pa: float = 0.0
    external_pressure_pa: float = 0.0
    static_clearance_m: float | None = None
    angle_limit_deg: float | None = None
    tension_limit_n: float | None = None
    min_bend_radius_m: float | None = None
    extra_checks: Mapping[str, float] = field(default_factory=dict)
    required_checks: tuple[str, ...] = ("von_mises",)

    def __post_init__(self) -> None:
        if not isinstance(self.name, str) or not self.name.strip():
            raise ValueError("station name must be nonblank text")
        idx = _non_negative_int("node_index", self.node_index)
        arc = validate.non_negative("arc_m", self.arc_m)
        t_st = validate.finite("static_tension_n", self.static_tension_n)
        m_st = validate.finite("static_moment_nm", self.static_moment_nm)
        p_i = validate.non_negative("internal_pressure_pa", self.internal_pressure_pa)
        p_o = validate.non_negative("external_pressure_pa", self.external_pressure_pa)
        ang = None if self.static_angle_deg is None else validate.finite(
            "static_angle_deg", self.static_angle_deg
        )
        clr = None if self.static_clearance_m is None else validate.finite(
            "static_clearance_m", self.static_clearance_m
        )
        ang_lim = None if self.angle_limit_deg is None else validate.positive(
            "angle_limit_deg", self.angle_limit_deg
        )
        t_lim = None if self.tension_limit_n is None else validate.positive(
            "tension_limit_n", self.tension_limit_n
        )
        mbr = None if self.min_bend_radius_m is None else validate.positive(
            "min_bend_radius_m", self.min_bend_radius_m
        )
        extra = {str(k): validate.non_negative(f"extra_check {k}", v) for k, v in self.extra_checks.items()}
        object.__setattr__(self, "node_index", idx)
        object.__setattr__(self, "arc_m", arc)
        object.__setattr__(self, "static_tension_n", t_st)
        object.__setattr__(self, "static_moment_nm", m_st)
        object.__setattr__(self, "static_angle_deg", ang)
        object.__setattr__(self, "internal_pressure_pa", p_i)
        object.__setattr__(self, "external_pressure_pa", p_o)
        object.__setattr__(self, "static_clearance_m", clr)
        object.__setattr__(self, "angle_limit_deg", ang_lim)
        object.__setattr__(self, "tension_limit_n", t_lim)
        object.__setattr__(self, "min_bend_radius_m", mbr)
        object.__setattr__(self, "extra_checks", extra)


@dataclass(frozen=True)
class RiserBeamModel:
    """2-D planar tensioned beam-cable finite-element model about a static shape (SI).

    Nodes run from index ``0`` (bottom / touchdown / wellhead) to ``n_nodes - 1``
    (top / hang-off / upper flex joint). Global ``x`` is horizontal in the wave
    propagation direction; global ``z`` is vertical upward from mean sea level
    (``z = 0`` at MSL, seabed at ``z = -water_depth_m`` when submerged).
    """

    x_m: np.ndarray
    z_m: np.ndarray
    tension_n: np.ndarray
    ea_n: np.ndarray | float
    ei_nm2: np.ndarray | float
    mass_axial_kg_m: np.ndarray | float
    mass_normal_kg_m: np.ndarray | float
    bottom_bc: str = "pinned"
    top_bc: str = "pinned"
    water_depth_m: float | None = None
    water_density_kg_m3: float = 1025.0
    drag_diameter_m: np.ndarray | float = 0.0
    displaced_area_m2: np.ndarray | float = 0.0
    cd_normal: np.ndarray | float = 0.0
    ca_normal: np.ndarray | float = 0.0
    bottom_rotational_stiffness_nm_per_rad: float = 0.0
    top_rotational_stiffness_nm_per_rad: float = 0.0
    top_axial_spring_n_per_m: float = 0.0
    rayleigh_alpha: float = 0.0
    rayleigh_beta: float = 0.0
    static_current_x_m_s: float = 0.0
    pipe: PipeSectionProps | None = None
    stations: tuple[StationSpec, ...] = ()
    notes: tuple[str, ...] = ()

    def __post_init__(self) -> None:
        x = validate.finite_values("x_m", self.x_m)
        z = validate.finite_values("z_m", self.z_m)
        t_node = validate.finite_values("tension_n", self.tension_n)
        if x.ndim != 1 or z.ndim != 1 or t_node.ndim != 1:
            raise ValueError("x_m, z_m and tension_n must be 1-D arrays")
        if not (x.size == z.size == t_node.size) or x.size < 3:
            raise ValueError(
                f"x_m, z_m and tension_n must have equal length >= 3; got {x.size}, {z.size}, {t_node.size}"
            )
        n_elem = x.size - 1
        lengths = np.hypot(np.diff(x), np.diff(z))
        if np.any(lengths <= 0.0):
            raise ValueError("consecutive nodes must be distinct (positive element length)")
        ea = _element_array("ea_n", self.ea_n, n_elem, strictly_positive=True)
        ei = _element_array("ei_nm2", self.ei_nm2, n_elem, strictly_positive=False)
        ma = _element_array("mass_axial_kg_m", self.mass_axial_kg_m, n_elem, strictly_positive=True)
        mn = _element_array("mass_normal_kg_m", self.mass_normal_kg_m, n_elem, strictly_positive=True)
        if self.bottom_bc not in _VALID_BOTTOM_BC:
            raise ValueError(f"bottom_bc must be one of {_VALID_BOTTOM_BC}, got {self.bottom_bc!r}")
        if self.top_bc not in _VALID_TOP_BC:
            raise ValueError(f"top_bc must be one of {_VALID_TOP_BC}, got {self.top_bc!r}")
        depth = None if self.water_depth_m is None else validate.positive("water_depth_m", self.water_depth_m)
        rho_w = validate.positive("water_density_kg_m3", self.water_density_kg_m3)
        d_drag = _element_array("drag_diameter_m", self.drag_diameter_m, n_elem)
        a_disp = _element_array("displaced_area_m2", self.displaced_area_m2, n_elem)
        cd = _element_array("cd_normal", self.cd_normal, n_elem)
        ca = _element_array("ca_normal", self.ca_normal, n_elem)
        kb_rot = validate.non_negative(
            "bottom_rotational_stiffness_nm_per_rad", self.bottom_rotational_stiffness_nm_per_rad
        )
        kt_rot = validate.non_negative(
            "top_rotational_stiffness_nm_per_rad", self.top_rotational_stiffness_nm_per_rad
        )
        kt_ax = validate.non_negative("top_axial_spring_n_per_m", self.top_axial_spring_n_per_m)
        r_a = validate.non_negative("rayleigh_alpha", self.rayleigh_alpha)
        r_b = validate.non_negative("rayleigh_beta", self.rayleigh_beta)
        s_curr = validate.finite("static_current_x_m_s", self.static_current_x_m_s)
        for st in self.stations:
            if not (0 <= st.node_index < x.size):
                raise ValueError(f"station {st.name!r} node_index {st.node_index} out of range [0, {x.size - 1}]")
        object.__setattr__(self, "x_m", x)
        object.__setattr__(self, "z_m", z)
        object.__setattr__(self, "tension_n", t_node)
        object.__setattr__(self, "ea_n", ea)
        object.__setattr__(self, "ei_nm2", ei)
        object.__setattr__(self, "mass_axial_kg_m", ma)
        object.__setattr__(self, "mass_normal_kg_m", mn)
        object.__setattr__(self, "water_depth_m", depth)
        object.__setattr__(self, "water_density_kg_m3", rho_w)
        object.__setattr__(self, "drag_diameter_m", d_drag)
        object.__setattr__(self, "displaced_area_m2", a_disp)
        object.__setattr__(self, "cd_normal", cd)
        object.__setattr__(self, "ca_normal", ca)
        object.__setattr__(self, "bottom_rotational_stiffness_nm_per_rad", kb_rot)
        object.__setattr__(self, "top_rotational_stiffness_nm_per_rad", kt_rot)
        object.__setattr__(self, "top_axial_spring_n_per_m", kt_ax)
        object.__setattr__(self, "rayleigh_alpha", r_a)
        object.__setattr__(self, "rayleigh_beta", r_b)
        object.__setattr__(self, "static_current_x_m_s", s_curr)

    @property
    def n_nodes(self) -> int:
        return int(self.x_m.size)

    @property
    def n_elements(self) -> int:
        return int(self.x_m.size - 1)

    @property
    def arc_m(self) -> np.ndarray:
        seg = np.hypot(np.diff(self.x_m), np.diff(self.z_m))
        return np.concatenate(([0.0], np.cumsum(seg)))


# ---------------------------------------------------------------------------
# RAO table (reusing data/rao_database.parquet via RAODatabase)
# ---------------------------------------------------------------------------

@dataclass(frozen=True)
class TopMotionRAO:
    """Planar top-node displacement RAO per unit wave amplitude (m/m, rad/m).

    Complex amplitudes follow ``x(t) = Re{X(omega) exp(i omega t)}`` relative to
    the wave crest ``eta(x, t) = Re{a exp(i (omega t - k x))}`` at ``x = 0``.
    """

    frequencies_rad_s: np.ndarray
    surge_m_per_m: np.ndarray
    heave_m_per_m: np.ndarray
    pitch_rad_per_m: np.ndarray
    source: str = "caller"
    phase_convention: str = "leads"
    qualification_note: str = ""

    def __post_init__(self) -> None:
        w = validate.finite_values("frequencies_rad_s", self.frequencies_rad_s)
        if w.ndim != 1 or w.size < 2 or np.any(w <= 0.0) or np.any(np.diff(w) <= 0.0):
            raise ValueError("frequencies_rad_s must be 1-D, finite, positive and strictly increasing (len >= 2)")
        if self.phase_convention not in ("leads", "lags"):
            raise ValueError(f"phase_convention must be 'leads' or 'lags', got {self.phase_convention!r}")
        for name in ("surge_m_per_m", "heave_m_per_m", "pitch_rad_per_m"):
            arr = _finite_complex_1d(name, getattr(self, name), w.size)
            object.__setattr__(self, name, arr)
        object.__setattr__(self, "frequencies_rad_s", w)

    @classmethod
    def from_amplitude_phase(
        cls,
        *,
        frequencies_rad_s: Sequence[float],
        surge_amp: Sequence[float],
        surge_phase_deg: Sequence[float],
        heave_amp: Sequence[float],
        heave_phase_deg: Sequence[float],
        pitch_amp: Sequence[float] | None = None,
        pitch_phase_deg: Sequence[float] | None = None,
        phase_convention: str = "leads",
        hangoff_offset_m: tuple[float, float] = (0.0, 0.0),
        source: str = "caller",
        qualification_note: str = "",
    ) -> "TopMotionRAO":
        """Build a planar RAO from amplitude and phase tables, checked via ``validate``."""
        w = validate.finite_values("frequencies_rad_s", frequencies_rad_s)
        s_a = validate.non_negative_values("surge_amp", surge_amp)
        s_p = validate.finite_values("surge_phase_deg", surge_phase_deg)
        h_a = validate.non_negative_values("heave_amp", heave_amp)
        h_p = validate.finite_values("heave_phase_deg", heave_phase_deg)
        if pitch_amp is None:
            p_a = np.zeros_like(w)
            p_p = np.zeros_like(w)
        else:
            p_a = validate.non_negative_values("pitch_amp", pitch_amp)
            p_p = validate.finite_values("pitch_phase_deg", pitch_phase_deg if pitch_phase_deg is not None else np.zeros_like(w))
        if phase_convention not in ("leads", "lags"):
            raise ValueError(f"phase_convention must be 'leads' or 'lags', got {phase_convention!r}")
        sign = 1.0 if phase_convention == "leads" else -1.0
        surge = s_a * np.exp(1j * sign * np.deg2rad(s_p))
        heave = h_a * np.exp(1j * sign * np.deg2rad(h_p))
        pitch = p_a * np.exp(1j * sign * np.deg2rad(p_p))
        dx = validate.finite("hangoff_offset_x_m", hangoff_offset_m[0])
        dz = validate.finite("hangoff_offset_z_m", hangoff_offset_m[1])
        # Rigid-body transfer from vessel RAO origin to hang-off (pitch positive bow-down:
        # delta_x = +dz * pitch, delta_z = -dx * pitch; planar CCW rotation = -pitch).
        top_x = surge + dz * pitch
        top_z = heave - dx * pitch
        return cls(
            frequencies_rad_s=w,
            surge_m_per_m=top_x,
            heave_m_per_m=top_z,
            pitch_rad_per_m=-pitch,
            source=source,
            phase_convention=phase_convention,
            qualification_note=qualification_note,
        )

    def evaluate(
        self,
        omegas_rad_s: np.ndarray,
        *,
        below_min: str = "constant",
        above_max: str = "zero",
    ) -> tuple[np.ndarray, np.ndarray, np.ndarray]:
        """Interpolate complex (surge, heave, rotation) RAOs onto ``omegas_rad_s``."""
        w = validate.finite_values("omegas_rad_s", omegas_rad_s)
        if below_min not in ("constant", "zero") or above_max not in ("constant", "zero"):
            raise ValueError("below_min and above_max must be 'constant' or 'zero'")

        def _interp_complex(vals: np.ndarray) -> np.ndarray:
            left_re = float(vals[0].real) if below_min == "constant" else 0.0
            left_im = float(vals[0].imag) if below_min == "constant" else 0.0
            right_re = float(vals[-1].real) if above_max == "constant" else 0.0
            right_im = float(vals[-1].imag) if above_max == "constant" else 0.0
            re = np.interp(w, self.frequencies_rad_s, vals.real, left=left_re, right=right_re)
            im = np.interp(w, self.frequencies_rad_s, vals.imag, left=left_im, right=right_im)
            return re + 1j * im

        return (
            _interp_complex(self.surge_m_per_m),
            _interp_complex(self.heave_m_per_m),
            _interp_complex(self.pitch_rad_per_m),
        )


@lru_cache(maxsize=4)
def _load_rao_db_cached(path_str: str) -> RAODatabase:
    db = RAODatabase()
    db.load_from_disk(Path(path_str))
    return db


def load_rao_from_database(
    variation_id: str = DEFAULT_RAO_VARIATION,
    heading_deg: float = 0.0,
    *,
    path: Path | None = None,
    phase_convention: str = "leads",
    hangoff_offset_m: tuple[float, float] = (0.0, 0.0),
) -> TopMotionRAO:
    """Load a planar top-motion RAO from ``data/rao_database.parquet`` via :class:`RAODatabase`.

    Heading is linearly interpolated in complex form when it lies between two
    tabulated directions. Unverified convention metadata from the database
    manifest is carried in ``qualification_note``.
    """
    if not isinstance(variation_id, str) or not variation_id.strip():
        raise ValueError("variation_id must be nonblank text")
    heading = validate.finite("heading_deg", heading_deg)
    db_path = Path(path) if path is not None else RAO_DATABASE_PATH
    db = _load_rao_db_cached(str(db_path.resolve()))
    entry = db.get_by_id(variation_id)
    rao = entry.rao_data
    freqs = np.asarray(rao.frequencies, dtype=float)
    dirs = np.asarray(rao.directions, dtype=float)
    amps = np.asarray(rao.amplitudes, dtype=float)
    phases = np.asarray(rao.phases, dtype=float)
    if freqs.size < 2:
        raise ValueError(
            f"RAO entry {variation_id!r} has only {freqs.size} frequency point(s); need >= 2"
        )
    if heading < float(dirs.min()) or heading > float(dirs.max()):
        raise ValueError(
            f"heading_deg {heading} lies outside tabulated range [{float(dirs.min())}, {float(dirs.max())}]"
        )
    sign = 1.0 if phase_convention == "leads" else -1.0
    # Interpolate across heading in complex space (real/imag) to avoid phase wrap.
    order_d = np.argsort(dirs)
    dirs_sorted = dirs[order_d]
    order_f = np.argsort(freqs)
    freqs_sorted = freqs[order_f]

    def _dof_at_heading(dof_index: int) -> np.ndarray:
        z = amps[:, :, dof_index] * np.exp(1j * sign * np.deg2rad(phases[:, :, dof_index]))
        z = z[np.ix_(order_f, order_d)]
        out = np.empty(freqs_sorted.size, dtype=np.complex128)
        for i in range(freqs_sorted.size):
            out[i] = (
                np.interp(heading, dirs_sorted, z[i].real)
                + 1j * np.interp(heading, dirs_sorted, z[i].imag)
            )
        return out

    surge = _dof_at_heading(0)
    heave = _dof_at_heading(2)
    pitch = _dof_at_heading(4)
    dx = validate.finite("hangoff_offset_x_m", hangoff_offset_m[0])
    dz = validate.finite("hangoff_offset_z_m", hangoff_offset_m[1])
    qual = str(
        entry.metadata.get(
            "stored_basis_qualification",
            "data/rao_database.parquet fixture; coordinate/phase convention metadata unverified in manifest",
        )
    )
    return TopMotionRAO(
        frequencies_rad_s=freqs_sorted,
        surge_m_per_m=surge + dz * pitch,
        heave_m_per_m=heave - dx * pitch,
        pitch_rad_per_m=-pitch,
        source=f"data/rao_database.parquet:{variation_id}@heading={heading:g}deg",
        phase_convention=phase_convention,
        qualification_note=qual,
    )


# ---------------------------------------------------------------------------
# Wave scatter table loader (reusing data/wave_scatter/data.json)
# ---------------------------------------------------------------------------

@dataclass(frozen=True)
class WaveScatterTable:
    """Counted Hs-Tp wave scatter table for spectral fatigue integration."""

    record_id: str
    hs_edges_m: np.ndarray
    tp_edges_s: np.ndarray
    counts: np.ndarray

    def __post_init__(self) -> None:
        if not isinstance(self.record_id, str) or not self.record_id.strip():
            raise ValueError("record_id must be nonblank text")
        hs = validate.non_negative_values("hs_edges_m", self.hs_edges_m)
        tp = validate.non_negative_values("tp_edges_s", self.tp_edges_s)
        cnt = validate.non_negative_values("counts", self.counts)
        if hs.ndim != 1 or hs.size < 2 or np.any(np.diff(hs) <= 0.0):
            raise ValueError("hs_edges_m must be strictly increasing with >= 2 edges")
        if tp.ndim != 1 or tp.size < 2 or np.any(tp <= 0.0) or np.any(np.diff(tp) <= 0.0):
            raise ValueError("tp_edges_s must be positive and strictly increasing with >= 2 edges")
        if cnt.shape != (hs.size - 1, tp.size - 1):
            raise ValueError(f"counts shape {cnt.shape} must match ({hs.size - 1}, {tp.size - 1})")
        if float(cnt.sum()) <= 0.0:
            raise ValueError("wave scatter counts sum must be positive")
        object.__setattr__(self, "hs_edges_m", hs)
        object.__setattr__(self, "tp_edges_s", tp)
        object.__setattr__(self, "counts", cnt)

    @classmethod
    def from_mapping(cls, record: Mapping) -> "WaveScatterTable":
        _require_mapping_fields(record, ("id", "hs_edges_m", "tp_edges_s", "counts"), "scatter record")
        return cls(
            record_id=str(record["id"]),
            hs_edges_m=record["hs_edges_m"],
            tp_edges_s=record["tp_edges_s"],
            counts=record["counts"],
        )

    def nonzero_cells(self) -> list[tuple[float, float, float]]:
        """Return ``(hs_mid_m, tp_mid_s, probability)`` for every non-empty bin."""
        total = float(self.counts.sum())
        hs_mid = 0.5 * (self.hs_edges_m[:-1] + self.hs_edges_m[1:])
        tp_mid = 0.5 * (self.tp_edges_s[:-1] + self.tp_edges_s[1:])
        out: list[tuple[float, float, float]] = []
        for i in range(hs_mid.size):
            for j in range(tp_mid.size):
                c = float(self.counts[i, j])
                if c > 0.0:
                    out.append((float(hs_mid[i]), float(tp_mid[j]), c / total))
        return out


@lru_cache(maxsize=8)
def load_scatter_table(record_id: str, path: Path | None = None) -> WaveScatterTable:
    """Load one counted scatter record from ``data/wave_scatter/data.json``."""
    src = Path(path) if path is not None else WAVE_SCATTER
    data = json.loads(src.read_text(encoding="utf-8"))
    for rec in data["records"]:
        if rec["id"] == record_id:
            return WaveScatterTable.from_mapping(rec)
    raise ValueError(f"wave scatter record {record_id!r} not found in {src}")


# ---------------------------------------------------------------------------
# Wave spectrum & linear Airy kinematics (reusing _jonswap & wavenumber)
# ---------------------------------------------------------------------------

def jonswap_spectrum(
    omegas_rad_s: np.ndarray,
    hs_m: float,
    tp_s: float,
    gamma: float = 3.3,
) -> np.ndarray:
    """One-sided JONSWAP wave elevation PSD ``S_eta(omega)`` [m^2 s / rad].

    Uses :func:`digitalmodel._jonswap.normalising_factor` so the full-spectrum
    integral equals ``Hs^2 / 16`` independent of the frequency grid.
    """
    w = validate.non_negative_values("omegas_rad_s", omegas_rad_s)
    hs = validate.non_negative("hs_m", hs_m)
    tp = validate.positive("tp_s", tp_s)
    gam = validate.in_range("gamma", gamma, 1.0, 7.0)
    if hs == 0.0:
        return np.zeros_like(w)
    wp = 2.0 * math.pi / tp
    c_gamma = jonswap_normalising_factor(gam)
    out = np.zeros_like(w)
    pos = w > 0.0
    if not np.any(pos):
        return out
    x = w[pos] / wp
    sigma = np.where(x <= 1.0, 0.07, 0.09)
    a = np.exp(-0.5 * ((x - 1.0) / sigma) ** 2)
    # Use log-form for safety at very low x where x^-4 overflows.
    inv_x4 = np.where(x > 1e-4, 1.25 / (x**4), np.inf)
    base = np.where(inv_x4 < 700.0, 5.0 * (x**-5) * np.exp(-inv_x4), 0.0)
    out[pos] = c_gamma * (hs**2 / (16.0 * wp)) * base * (gam**a)
    return out


def airy_wave_kinematics(
    omegas_rad_s: np.ndarray,
    x_m: np.ndarray,
    z_m: np.ndarray,
    water_depth_m: float,
    *,
    gravity: float = G,
) -> tuple[np.ndarray, np.ndarray, np.ndarray, np.ndarray]:
    """Linear Airy complex fluid velocities and accelerations per unit wave amplitude.

    Returns ``(u_hat, w_hat, ax_hat, az_hat)`` of shape ``(n_freq, n_pts)`` for
    ``eta(x, t) = Re{1 * exp(i (omega t - k x))}``. Points above MSL (``z > 0``)
    or at ``omega == 0`` yield zero kinematics. Wave numbers come from
    :func:`digitalmodel.hydrodynamics.diffraction.long_wave_limits.wavenumber`.
    """
    omegas = validate.non_negative_values("omegas_rad_s", omegas_rad_s)
    x = validate.finite_values("x_m", x_m)
    z = validate.finite_values("z_m", z_m)
    if x.ndim != 1 or z.ndim != 1 or x.size != z.size:
        raise ValueError("x_m and z_m must be 1-D arrays of equal length")
    d = validate.positive("water_depth_m", water_depth_m)
    g = validate.positive("gravity", gravity)

    n_f, n_p = omegas.size, x.size
    u_hat = np.zeros((n_f, n_p), dtype=np.complex128)
    w_hat = np.zeros((n_f, n_p), dtype=np.complex128)
    sub = z <= 0.0
    if np.any(sub):
        x_s = x[sub]
        z_s = np.maximum(z[sub], -d)
        for fi, om in enumerate(omegas):
            if om <= 0.0:
                continue
            k = wavenumber(float(om), d, g)
            kd = k * d
            # Overflow-safe cosh(k(z+d))/sinh(kd) and sinh(k(z+d))/sinh(kd)
            denom = -math.expm1(-2.0 * kd)
            e1 = np.exp(k * z_s)
            e2 = np.exp(-k * (z_s + 2.0 * d))
            cosh_ratio = (e1 + e2) / denom
            sinh_ratio = (e1 - e2) / denom
            phase = np.exp(-1j * k * x_s)
            u_hat[fi, sub] = om * cosh_ratio * phase
            w_hat[fi, sub] = 1j * om * sinh_ratio * phase
    ax_hat = 1j * omegas[:, None] * u_hat
    az_hat = 1j * omegas[:, None] * w_hat
    return u_hat, w_hat, ax_hat, az_hat


# ---------------------------------------------------------------------------
# Linearised Morison drag coefficients
# ---------------------------------------------------------------------------

def stochastic_drag_coefficient(
    sigma_v_m_s: np.ndarray | float,
    u_current_m_s: np.ndarray | float,
    k_d_n_s2_m3: np.ndarray | float,
) -> np.ndarray:
    """Equivalent linear drag coefficient ``c_d`` [N s / m^2] for Gaussian velocity + current.

    Borgman (1967) minimum mean-square error linearisation of
    ``k_d (v + U) |v + U|`` with ``v ~ N(0, sigma^2)``::

        c_d = 2 k_d sigma [sqrt(2/pi) exp(-r^2/2) + r erf(r/sqrt(2))],  r = |U|/sigma

    Reduces smoothly to ``sqrt(8/pi) k_d sigma`` as ``U -> 0`` and ``2 k_d |U|``
    as ``sigma -> 0``.
    """
    sig = validate.non_negative_values("sigma_v_m_s", sigma_v_m_s)
    uc = np.abs(validate.finite_values("u_current_m_s", u_current_m_s))
    kd = validate.non_negative_values("k_d_n_s2_m3", k_d_n_s2_m3)
    sig, uc, kd = np.broadcast_arrays(sig, uc, kd)
    out = np.empty_like(sig, dtype=float)
    zero_sig = sig <= 1e-15 * np.maximum(uc, 1.0)
    out[zero_sig] = 2.0 * kd[zero_sig] * uc[zero_sig]
    pos = ~zero_sig
    if np.any(pos):
        r = uc[pos] / sig[pos]
        alpha = 2.0 * sig[pos] * (
            math.sqrt(2.0 / math.pi) * np.exp(-0.5 * r * r)
            + r * erf(r / math.sqrt(2.0))
        )
        out[pos] = kd[pos] * alpha
    return out


def harmonic_drag_coefficient(
    v_amp_m_s: np.ndarray | float,
    u_current_m_s: np.ndarray | float,
    k_d_n_s2_m3: np.ndarray | float,
) -> np.ndarray:
    """Equivalent linear drag coefficient ``c_d`` [N s / m^2] for harmonic velocity + current.

    First-harmonic (Lorentz / Krylov-Bogoliubov) equal-energy-dissipation
    linearisation of ``k_d (U + V cos theta) |U + V cos theta|``:
    ``(8/(3 pi)) k_d V`` at ``U = 0``, ``2 k_d |U|`` for ``|U| >= V``, and the
    exact Fourier integral ``(4 k_d V / pi) [r arcsin r + ((2 + r^2)/3) sqrt(1 - r^2)]``
    for ``r = |U|/V < 1``.
    """
    v = validate.non_negative_values("v_amp_m_s", v_amp_m_s)
    uc = np.abs(validate.finite_values("u_current_m_s", u_current_m_s))
    kd = validate.non_negative_values("k_d_n_s2_m3", k_d_n_s2_m3)
    v, uc, kd = np.broadcast_arrays(v, uc, kd)
    out = np.empty_like(v, dtype=float)
    dom_u = uc >= v
    out[dom_u] = 2.0 * kd[dom_u] * uc[dom_u]
    pos = ~dom_u
    if np.any(pos):
        r = uc[pos] / v[pos]
        alpha = (4.0 * v[pos] / math.pi) * (
            r * np.arcsin(r) + ((2.0 + r * r) / 3.0) * np.sqrt(np.maximum(0.0, 1.0 - r * r))
        )
        out[pos] = kd[pos] * alpha
    return out


# ---------------------------------------------------------------------------
# 2-D planar tensioned beam-cable FE assembly
# ---------------------------------------------------------------------------

@dataclass(frozen=True)
class BeamMatrices:
    """Assembled global and partitioned matrices for a :class:`RiserBeamModel`."""

    n_dof: int
    free_dofs: np.ndarray
    prescribed_dofs: np.ndarray
    top_x_dof: int
    top_z_dof: int
    top_theta_dof: int
    elem_lengths: np.ndarray
    elem_cos: np.ndarray
    elem_sin: np.ndarray
    elem_dofs: np.ndarray  # (n_elem, 6)
    elem_R: np.ndarray  # (n_elem, 6, 6)
    elem_c_unit: np.ndarray  # (n_elem, 6, 6) unit normal-damping matrix in global coords
    K: np.ndarray
    M: np.ndarray
    C_struct: np.ndarray
    # Banded representation of free-DOF block (shape (2*_HALF_BW + 1, n_free))
    K_ff_band: np.ndarray
    M_ff_band: np.ndarray
    C_struct_ff_band: np.ndarray
    # Mapping from element-level 6x6 entries to banded free-DOF indices
    _free_map: np.ndarray  # length n_dof, -1 if prescribed else index in free_dofs
    _presc_map: np.ndarray  # length n_dof, -1 if free else index in prescribed_dofs
    # Precomputed vectorized assembly tables for hydro damping and consistent loads
    _band_flat: np.ndarray
    _band_e: np.ndarray
    _band_val: np.ndarray
    _fp_flat: np.ndarray
    _fp_e: np.ndarray
    _fp_val: np.ndarray
    _load_vec_g: np.ndarray  # (n_elem, 6) global unit consistent normal load per element


def _dense_to_banded(mat: np.ndarray, bw: int = _HALF_BW) -> np.ndarray:
    n = mat.shape[0]
    ab = np.zeros((2 * bw + 1, n), dtype=mat.dtype)
    for k in range(-bw, bw + 1):
        # k = i - j (positive = subdiagonal, negative = superdiagonal)
        if k >= 0:
            ab[bw + k, : n - k] = np.diagonal(mat, offset=-k)
        else:
            ab[bw + k, -k:] = np.diagonal(mat, offset=-k)
    return ab


def assemble_beam_matrices(model: RiserBeamModel) -> BeamMatrices:
    """Assemble global stiffness (elastic + linear-tension geometric), consistent mass,
    structural damping, and unit hydrodynamic damping templates."""
    n_nodes = model.n_nodes
    n_elem = model.n_elements
    n_dof = 3 * n_nodes

    K = np.zeros((n_dof, n_dof), dtype=float)
    M = np.zeros((n_dof, n_dof), dtype=float)

    dx = np.diff(model.x_m)
    dz = np.diff(model.z_m)
    lengths = np.hypot(dx, dz)
    cos_a = dx / lengths
    sin_a = dz / lengths

    elem_dofs = np.empty((n_elem, 6), dtype=np.int64)
    elem_R = np.zeros((n_elem, 6, 6), dtype=float)
    elem_c_unit = np.zeros((n_elem, 6, 6), dtype=float)

    idx = (1, 2, 4, 5)
    # Precompute Hermite derivative values at 3-pt Gauss-Legendre points (unit length)
    xi = _GL3_XI
    dN_unit = np.stack([
        -6.0 * xi + 6.0 * xi**2,
        1.0 - 4.0 * xi + 3.0 * xi**2,
        6.0 * xi - 6.0 * xi**2,
        -2.0 * xi + 3.0 * xi**2,
    ], axis=1)  # (3, 4)

    for e in range(n_elem):
        L = float(lengths[e])
        c = float(cos_a[e])
        s = float(sin_a[e])
        ea = float(model.ea_n[e])
        ei = float(model.ei_nm2[e])
        ma = float(model.mass_axial_kg_m[e])
        mn = float(model.mass_normal_kg_m[e])
        T1 = float(model.tension_n[e])
        T2 = float(model.tension_n[e + 1])

        ke = np.zeros((6, 6), dtype=float)
        k_ax = ea / L
        ke[0, 0] += k_ax
        ke[0, 3] -= k_ax
        ke[3, 0] -= k_ax
        ke[3, 3] += k_ax

        if ei > 0.0:
            c12 = 12.0 * ei / L**3
            c6 = 6.0 * ei / L**2
            c4 = 4.0 * ei / L
            c2 = 2.0 * ei / L
            kb = np.array([
                [c12, c6, -c12, c6],
                [c6, c4, -c6, c2],
                [-c12, -c6, c12, -c6],
                [c6, c2, -c6, c4],
            ])
            ke[np.ix_(idx, idx)] += kb

        # Exact linear-tension consistent geometric stiffness (degree <= 5 -> 3-pt GL exact)
        kg = np.zeros((4, 4), dtype=float)
        scale = np.array([1.0 / L, 1.0, 1.0 / L, 1.0])
        for gp_i in range(3):
            T_gp = T1 * (1.0 - float(xi[gp_i])) + T2 * float(xi[gp_i])
            dN = dN_unit[gp_i] * scale
            kg += (float(_GL3_W[gp_i]) * L * T_gp) * np.outer(dN, dN)
        ke[np.ix_(idx, idx)] += kg

        # Consistent mass + unit transverse damping template (same Hermite integral)
        h_unit = (L / 420.0) * np.array([
            [156.0, 22.0 * L, 54.0, -13.0 * L],
            [22.0 * L, 4.0 * L**2, 13.0 * L, -3.0 * L**2],
            [54.0, 13.0 * L, 156.0, -22.0 * L],
            [-13.0 * L, -3.0 * L**2, -22.0 * L, 4.0 * L**2],
        ])
        me = np.zeros((6, 6), dtype=float)
        me[0, 0] = ma * L / 3.0
        me[0, 3] = ma * L / 6.0
        me[3, 0] = ma * L / 6.0
        me[3, 3] = ma * L / 3.0
        me[np.ix_(idx, idx)] += mn * h_unit

        ce_unit_loc = np.zeros((6, 6), dtype=float)
        ce_unit_loc[np.ix_(idx, idx)] = h_unit

        R = np.array([
            [c, s, 0.0, 0.0, 0.0, 0.0],
            [-s, c, 0.0, 0.0, 0.0, 0.0],
            [0.0, 0.0, 1.0, 0.0, 0.0, 0.0],
            [0.0, 0.0, 0.0, c, s, 0.0],
            [0.0, 0.0, 0.0, -s, c, 0.0],
            [0.0, 0.0, 0.0, 0.0, 0.0, 1.0],
        ])
        dofs = np.array([3 * e, 3 * e + 1, 3 * e + 2, 3 * (e + 1), 3 * (e + 1) + 1, 3 * (e + 1) + 2])
        elem_dofs[e] = dofs
        elem_R[e] = R
        elem_c_unit[e] = R.T @ ce_unit_loc @ R
        K[np.ix_(dofs, dofs)] += R.T @ ke @ R
        M[np.ix_(dofs, dofs)] += R.T @ me @ R

    # End springs
    if model.bottom_rotational_stiffness_nm_per_rad > 0.0:
        K[2, 2] += model.bottom_rotational_stiffness_nm_per_rad
    if model.top_rotational_stiffness_nm_per_rad > 0.0:
        K[n_dof - 1, n_dof - 1] += model.top_rotational_stiffness_nm_per_rad
    if model.top_axial_spring_n_per_m > 0.0:
        # Attach along top element tangent (vertical z for vertical risers)
        c_top = float(cos_a[-1])
        s_top = float(sin_a[-1])
        k_ax_top = model.top_axial_spring_n_per_m
        top_x, top_z = n_dof - 3, n_dof - 2
        K[top_x, top_x] += k_ax_top * c_top * c_top
        K[top_x, top_z] += k_ax_top * c_top * s_top
        K[top_z, top_x] += k_ax_top * c_top * s_top
        K[top_z, top_z] += k_ax_top * s_top * s_top

    C_struct = model.rayleigh_alpha * M + model.rayleigh_beta * K

    # Boundary-condition DOF partition
    prescribed: set[int] = set()
    if model.bottom_bc == "pinned":
        prescribed.update((0, 1))
    elif model.bottom_bc == "fixed":
        prescribed.update((0, 1, 2))
    top_x_dof, top_z_dof, top_theta_dof = n_dof - 3, n_dof - 2, n_dof - 1
    if model.top_bc == "pinned":
        prescribed.update((top_x_dof, top_z_dof))
    elif model.top_bc == "fixed":
        prescribed.update((top_x_dof, top_z_dof, top_theta_dof))
    elif model.top_bc == "lateral_pinned":
        prescribed.add(top_x_dof)

    prescribed_dofs = np.array(sorted(prescribed), dtype=np.int64)
    free_dofs = np.array([i for i in range(n_dof) if i not in prescribed], dtype=np.int64)
    free_map = np.full(n_dof, -1, dtype=np.int64)
    free_map[free_dofs] = np.arange(free_dofs.size, dtype=np.int64)
    presc_map = np.full(n_dof, -1, dtype=np.int64)
    presc_map[prescribed_dofs] = np.arange(prescribed_dofs.size, dtype=np.int64)

    K_ff = K[np.ix_(free_dofs, free_dofs)]
    M_ff = M[np.ix_(free_dofs, free_dofs)]
    C_ff = C_struct[np.ix_(free_dofs, free_dofs)]

    # Precompute flat scatter indices for fast vectorized hydrodynamic damping assembly
    n_free = free_dofs.size
    n_presc = prescribed_dofs.size
    band_flat_l: list[int] = []
    band_e_l: list[int] = []
    band_val_l: list[float] = []
    fp_flat_l: list[int] = []
    fp_e_l: list[int] = []
    fp_val_l: list[float] = []
    load_vec_g = np.empty((n_elem, 6), dtype=float)
    for e in range(n_elem):
        L = float(lengths[e])
        load_vec_g[e] = elem_R[e].T @ np.array([0.0, 0.5 * L, L**2 / 12.0, 0.0, 0.5 * L, -L**2 / 12.0])
        dofs = elem_dofs[e]
        ce = elem_c_unit[e]
        for a in range(6):
            fi = int(free_map[dofs[a]])
            if fi < 0:
                continue
            for b in range(6):
                val = float(ce[a, b])
                if val == 0.0:
                    continue
                fj = int(free_map[dofs[b]])
                if fj >= 0:
                    band_flat_l.append((_HALF_BW + fi - fj) * n_free + fj)
                    band_e_l.append(e)
                    band_val_l.append(val)
                else:
                    pj = int(presc_map[dofs[b]])
                    if pj >= 0:
                        fp_flat_l.append(fi * n_presc + pj)
                        fp_e_l.append(e)
                        fp_val_l.append(val)

    return BeamMatrices(
        n_dof=n_dof,
        free_dofs=free_dofs,
        prescribed_dofs=prescribed_dofs,
        top_x_dof=top_x_dof,
        top_z_dof=top_z_dof,
        top_theta_dof=top_theta_dof,
        elem_lengths=lengths,
        elem_cos=cos_a,
        elem_sin=sin_a,
        elem_dofs=elem_dofs,
        elem_R=elem_R,
        elem_c_unit=elem_c_unit,
        K=K,
        M=M,
        C_struct=C_struct,
        K_ff_band=_dense_to_banded(K_ff),
        M_ff_band=_dense_to_banded(M_ff),
        C_struct_ff_band=_dense_to_banded(C_ff),
        _free_map=free_map,
        _presc_map=presc_map,
        _band_flat=np.array(band_flat_l, dtype=np.int64),
        _band_e=np.array(band_e_l, dtype=np.int64),
        _band_val=np.array(band_val_l, dtype=float),
        _fp_flat=np.array(fp_flat_l, dtype=np.int64),
        _fp_e=np.array(fp_e_l, dtype=np.int64),
        _fp_val=np.array(fp_val_l, dtype=float),
        _load_vec_g=load_vec_g,
    )


def _assemble_hydro_damping_band(
    mats: BeamMatrices,
    c_d_elem: np.ndarray,
) -> tuple[np.ndarray, np.ndarray]:
    """Return ``(C_hydro_ff_band, C_hydro_fp)`` directly from per-element ``c_d``."""
    n_free = mats.free_dofs.size
    n_presc = mats.prescribed_dofs.size
    band_size = (2 * _HALF_BW + 1) * n_free
    if mats._band_flat.size:
        ab = np.bincount(
            mats._band_flat, weights=c_d_elem[mats._band_e] * mats._band_val, minlength=band_size
        ).reshape(2 * _HALF_BW + 1, n_free)
    else:
        ab = np.zeros((2 * _HALF_BW + 1, n_free), dtype=float)
    if mats._fp_flat.size and n_presc > 0:
        c_fp = np.bincount(
            mats._fp_flat, weights=c_d_elem[mats._fp_e] * mats._fp_val, minlength=n_free * n_presc
        ).reshape(n_free, n_presc)
    else:
        c_fp = np.zeros((n_free, n_presc), dtype=float)
    return ab, c_fp


def _assemble_hydro_damping_full(mats: BeamMatrices, c_d_elem: np.ndarray) -> np.ndarray:
    C_h = np.zeros((mats.n_dof, mats.n_dof), dtype=float)
    for e in range(c_d_elem.size):
        cd = float(c_d_elem[e])
        if cd != 0.0:
            dofs = mats.elem_dofs[e]
            C_h[np.ix_(dofs, dofs)] += cd * mats.elem_c_unit[e]
    return C_h


# ---------------------------------------------------------------------------
# Modal analysis & static limit
# ---------------------------------------------------------------------------

@dataclass(frozen=True)
class ModalResult:
    """Undamped free-vibration natural frequencies, periods and Rayleigh energy checks."""

    omegas_rad_s: np.ndarray
    periods_s: np.ndarray
    mode_shapes: np.ndarray  # (n_dof, n_modes), mass-normalised
    rayleigh_energy_rel_errors: np.ndarray
    linearisation_limits: tuple[str, ...] = LINEARISATION_LIMITS


def modal_analysis(
    model: RiserBeamModel,
    n_modes: int = 10,
    *,
    mats: BeamMatrices | None = None,
) -> ModalResult:
    """Compute the lowest ``n_modes`` undamped natural frequencies and periods."""
    n_req = _positive_int("n_modes", n_modes, minimum=1)
    bm = mats if mats is not None else assemble_beam_matrices(model)
    K_ff = bm.K[np.ix_(bm.free_dofs, bm.free_dofs)]
    M_ff = bm.M[np.ix_(bm.free_dofs, bm.free_dofs)]
    n_free = bm.free_dofs.size
    n_take = min(n_req, n_free)
    # Fast O(n) banded Cholesky proves K_ff is strictly positive definite before sparse shift-invert.
    try:
        cholesky_banded(bm.K_ff_band[: _HALF_BW + 1, :], lower=False, check_finite=False)
    except np.linalg.LinAlgError as exc:
        raise ValueError(
            "stiffness matrix is not positive definite; check effective tension and boundary conditions"
        ) from exc
    if n_free > 60 and n_take < n_free - 2:
        try:
            evals_raw, evecs_raw = eigsh(
                csc_matrix(K_ff), k=n_take, M=csc_matrix(M_ff), sigma=0.0, which="LM", tol=1e-12
            )
            order = np.argsort(evals_raw)
            evals = np.asarray(evals_raw[order], dtype=float)
            evecs = np.asarray(evecs_raw[:, order], dtype=float)
        except Exception:
            evals, evecs = eigh(K_ff, M_ff, subset_by_index=[0, n_take - 1])
    else:
        evals, evecs = eigh(K_ff, M_ff, subset_by_index=[0, n_take - 1])
    if np.any(evals <= 0.0):
        raise ValueError(
            f"stiffness matrix is not positive definite (lowest eigenvalue {float(evals[0]):.4g}); "
            "check effective tension and boundary conditions"
        )
    omegas = np.sqrt(evals)
    periods = (2.0 * math.pi) / omegas
    modes = np.zeros((bm.n_dof, n_take), dtype=float)
    modes[bm.free_dofs, :] = evecs
    # Rayleigh energy check: 0.5 phi^T K phi == 0.5 omega^2 phi^T M phi
    rel_err = np.empty(n_take, dtype=float)
    for k in range(n_take):
        phi = modes[:, k]
        u_max = 0.5 * float(phi @ (bm.K @ phi))
        t_max = 0.5 * float(evals[k]) * float(phi @ (bm.M @ phi))
        rel_err[k] = abs(u_max - t_max) / max(abs(u_max), abs(t_max), 1e-30)
    return ModalResult(
        omegas_rad_s=omegas,
        periods_s=periods,
        mode_shapes=modes,
        rayleigh_energy_rel_errors=rel_err,
    )


@dataclass(frozen=True)
class StaticLimitResult:
    """Zero-frequency (``omega = 0``) linearised static perturbation response."""

    disp_x_m: np.ndarray
    disp_z_m: np.ndarray
    rotation_rad: np.ndarray
    dynamic_tension_n: np.ndarray  # per node (length n_nodes)
    dynamic_moment_nm: np.ndarray  # per node (length n_nodes)
    full_dof_vector: np.ndarray
    linearisation_limits: tuple[str, ...] = LINEARISATION_LIMITS


def _recover_element_forces(
    model: RiserBeamModel,
    mats: BeamMatrices,
    U_full: np.ndarray,
    F_ext: np.ndarray,
    axial_load_elem: np.ndarray | None = None,
    *,
    omegas: np.ndarray | None = None,
    c_d: np.ndarray | None = None,
) -> tuple[np.ndarray, np.ndarray]:
    """Recover nodal dynamic effective tension (N) and bending moment (N m) from U.

    ``axial_load_elem`` is the uniform distributed load along each element's
    local axis (N/m, positive from the element's first node towards its second
    node), shape ``(n_elem,)`` or ``(n_freq, n_elem)``. A linear bar element
    with consistent nodal loads gives the exact element-average axial force
    ``EA (u2 - u1) / L``; with axial equilibrium ``dN/ds = -q`` the exact end
    forces are ``N1 = N_avg + q L / 2`` and ``N2 = N_avg - q L / 2``. Each node
    takes the length-weighted mean of the adjoining element end forces (both
    are exact, so they agree). Without ``axial_load_elem`` the load is zero.

    Works for both real 1-D ``(n_dof,)`` and complex 2-D ``(n_freq, n_dof)`` arrays.
    Interior nodes use a 4th-order superconvergent curvature recovery combining
    length-weighted endpoint and Barlow-midpoint Hermite curvatures
    (``(2/3) M_end + (1/3) M_mid``), which cancels the ``O(h^2)`` curvature
    error of cubic Hermite elements and is exact for quartic deflections on
    arbitrary graded meshes. At the two ends, natural moment boundary
    conditions are enforced directly so a frictionless pin carries ``M = 0``
    (and a rotational spring carries ``M = +/- k_theta theta``); clamped
    (``fixed``) ends use the signed rotational residual of the assembled
    system. F_ext and U_full are matching solver arrays, real for statics
    or complex for harmonic loads with nonnegative frequencies and drag.
    """
    if omegas is None:
        U_full = validate.finite_values("U_full", U_full)
        F_ext = validate.finite_values("F_ext", F_ext)
    else:
        omegas = validate.non_negative_values("omegas", omegas)
        c_d = validate.non_negative_values("c_d", c_d)
        for name, array in (("U_full", U_full), ("F_ext", F_ext)):
            validate.finite_values(name, array.real)
            validate.finite_values(name, array.imag)
    if axial_load_elem is not None:
        axial_load_elem = validate.finite_values("axial_load_elem", axial_load_elem)
    is_1d = U_full.ndim == 1
    U = U_full[None, :] if is_1d else U_full
    n_f = U.shape[0]
    n_nodes = model.n_nodes

    ux = U[:, 0::3]
    uz = U[:, 1::3]
    th = U[:, 2::3]
    c = mats.elem_cos[None, :]
    s = mats.elem_sin[None, :]
    L = mats.elem_lengths[None, :]

    u1 = ux[:, :-1] * c + uz[:, :-1] * s
    u2 = ux[:, 1:] * c + uz[:, 1:] * s
    v1 = -ux[:, :-1] * s + uz[:, :-1] * c
    v2 = -ux[:, 1:] * s + uz[:, 1:] * c
    th1 = th[:, :-1]
    th2 = th[:, 1:]

    t_elem = (model.ea_n[None, :] / L) * (u2 - u1)

    ei = model.ei_nm2[None, :]
    dv = v2 - v1
    m_end_R = ei * (6.0 * dv / (L * L) - 2.0 * (2.0 * th1 + th2) / L)
    m_end_L = ei * (-6.0 * dv / (L * L) + 2.0 * (th1 + 2.0 * th2) / L)
    m_mid = ei * (th2 - th1) / L

    L_left = mats.elem_lengths[:-1]
    L_right = mats.elem_lengths[1:]
    w_L = L_right / (L_left + L_right)
    w_R = L_left / (L_left + L_right)

    # Element end axial forces from the element average plus the distributed axial load
    if axial_load_elem is None:
        t_start = t_end = t_elem
    else:
        q_half = 0.5 * np.broadcast_to(np.asarray(axial_load_elem), t_elem.shape) * L
        t_start = t_elem + q_half
        t_end = t_elem - q_half
    T_node = np.empty((n_f, n_nodes), dtype=np.result_type(U.dtype, t_start.dtype))
    T_node[:, 1:-1] = w_L[None, :] * t_end[:, :-1] + w_R[None, :] * t_start[:, 1:]
    T_node[:, 0] = t_start[:, 0]
    T_node[:, -1] = t_end[:, -1]

    M_node = np.empty((n_f, n_nodes), dtype=U.dtype)
    M_end_int = w_L[None, :] * m_end_L[:, :-1] + w_R[None, :] * m_end_R[:, 1:]
    M_mid_int = w_L[None, :] * m_mid[:, :-1] + w_R[None, :] * m_mid[:, 1:]
    M_node[:, 1:-1] = (2.0 / 3.0) * M_end_int + (1.0 / 3.0) * M_mid_int
    # A clamp carries the reaction from the single adjacent element.
    # Positive section moment has opposite signs on its two cut faces.
    for bc, node, dof, sign, e, local in (
        (model.bottom_bc, 0, 2, -1, 0, 2),
        (model.top_bc, -1, -1, 1, -1, 5),
    ):
        if bc != "fixed":
            continue
        dofs = mats.elem_dofs[e]
        u = U[:, dofs]
        residual = u @ mats.K[dof, dofs] - F_ext[..., dof]
        if omegas is not None:
            assert c_d is not None
            damping = mats.C_struct[dof, dofs] + c_d[e] * mats.elem_c_unit[e, local]
            residual += 1j * omegas * (u @ damping) - omegas**2 * (u @ mats.M[dof, dofs])
        M_node[:, node] = sign * residual

    # Enforce exact natural moment condition at non-clamped ends
    if model.bottom_bc == "free":
        M_node[:, 0] = 0.0
    elif model.bottom_bc == "pinned":
        M_node[:, 0] = model.bottom_rotational_stiffness_nm_per_rad * U[:, 2]
    if model.top_bc == "free":
        M_node[:, -1] = 0.0
    elif model.top_bc in ("pinned", "lateral_pinned"):
        M_node[:, -1] = -model.top_rotational_stiffness_nm_per_rad * U[:, -1]

    if is_1d:
        return T_node[0], M_node[0]
    return T_node, M_node


def _consistent_normal_load(mats: BeamMatrices, f_normal_elem: np.ndarray) -> np.ndarray:
    """Assemble consistent nodal force vector from per-element uniform normal load.

    ``f_normal_elem`` has shape ``(n_elem,)`` or ``(n_freq, n_elem)``.
    """
    is_1d = f_normal_elem.ndim == 1
    fn = f_normal_elem[None, :] if is_1d else f_normal_elem
    n_f, n_elem = fn.shape
    # (n_f, n_elem, 6) element nodal forces added to left node (0..2) and right node (3..5)
    contrib = fn[:, :, None] * mats._load_vec_g[None, :, :]
    F = np.zeros((n_f, mats.n_dof), dtype=fn.dtype)
    F[:, : 3 * n_elem] += contrib[:, :, :3].reshape(n_f, 3 * n_elem)
    F[:, 3:] += contrib[:, :, 3:].reshape(n_f, 3 * n_elem)
    return F[0] if is_1d else F


def solve_static_limit(
    model: RiserBeamModel,
    *,
    top_disp_x_m: float = 0.0,
    top_disp_z_m: float = 0.0,
    top_rot_rad: float = 0.0,
    distributed_load_x_n_m: np.ndarray | float = 0.0,
    distributed_load_z_n_m: np.ndarray | float = 0.0,
    mats: BeamMatrices | None = None,
) -> StaticLimitResult:
    """Solve the static limit for finite signed top translations (m) and rotation (rad).

    Loads in N/m are finite signed scalars or one value per element.
    Optional matrices must be assembled for this beam.
    """
    ux_top = validate.finite("top_disp_x_m", top_disp_x_m)
    uz_top = validate.finite("top_disp_z_m", top_disp_z_m)
    th_top = validate.finite("top_rot_rad", top_rot_rad)
    bm = mats if mats is not None else assemble_beam_matrices(model)

    def _dist_arr(name: str, val: object) -> np.ndarray:
        arr = np.asarray(val)
        if arr.ndim == 0:
            return np.full(model.n_elements, validate.finite(name, val), dtype=float)
        vals = validate.finite_values(name, val)
        if vals.ndim != 1 or vals.size != model.n_elements:
            raise ValueError(f"{name} must be scalar or length {model.n_elements}")
        return vals

    fx = _dist_arr("distributed_load_x_n_m", distributed_load_x_n_m)
    fz = _dist_arr("distributed_load_z_n_m", distributed_load_z_n_m)

    # Project global distributed load (fx, fz) onto local axial & normal directions
    F = np.zeros(bm.n_dof, dtype=float)
    ft_elem = fx * bm.elem_cos + fz * bm.elem_sin
    for e in range(model.n_elements):
        L = float(bm.elem_lengths[e])
        c, s = float(bm.elem_cos[e]), float(bm.elem_sin[e])
        ft = float(ft_elem[e])
        fn = -fx[e] * s + fz[e] * c
        vec_loc = np.array([0.5 * ft * L, 0.5 * fn * L, fn * L**2 / 12.0,
                            0.5 * ft * L, 0.5 * fn * L, -fn * L**2 / 12.0])
        F[bm.elem_dofs[e]] += bm.elem_R[e].T @ vec_loc

    U_full = np.zeros(bm.n_dof, dtype=float)
    presc_vals = np.zeros(bm.prescribed_dofs.size, dtype=float)
    for dof, val in ((bm.top_x_dof, ux_top), (bm.top_z_dof, uz_top), (bm.top_theta_dof, th_top)):
        p_idx = int(bm._presc_map[dof])
        if p_idx >= 0:
            presc_vals[p_idx] = val
            U_full[dof] = val
    # Optional top axial spring forcing when top_z is free and spring attached
    if model.top_axial_spring_n_per_m > 0.0 and bm._presc_map[bm.top_z_dof] < 0:
        c_top, s_top = float(bm.elem_cos[-1]), float(bm.elem_sin[-1])
        u_ax_top = ux_top * c_top + uz_top * s_top
        F[bm.top_x_dof] += model.top_axial_spring_n_per_m * u_ax_top * c_top
        F[bm.top_z_dof] += model.top_axial_spring_n_per_m * u_ax_top * s_top

    K_fp = bm.K[np.ix_(bm.free_dofs, bm.prescribed_dofs)]
    rhs = F[bm.free_dofs] - K_fp @ presc_vals
    U_free = solve_banded((_HALF_BW, _HALF_BW), bm.K_ff_band, rhs, overwrite_ab=False, overwrite_b=False)
    U_full[bm.free_dofs] = U_free
    t_dyn, m_dyn = _recover_element_forces(model, bm, U_full, F, ft_elem)
    return StaticLimitResult(
        disp_x_m=U_full[0::3],
        disp_z_m=U_full[1::3],
        rotation_rad=U_full[2::3],
        dynamic_tension_n=t_dyn,
        dynamic_moment_nm=m_dyn,
        full_dof_vector=U_full,
    )


# ---------------------------------------------------------------------------
# Frequency-domain solver with iterated Morison drag & energy balance check
# ---------------------------------------------------------------------------

@dataclass(frozen=True)
class FrequencyDomainResult:
    """Transfer functions (RAOs), drag linearisation status and energy balance check."""

    omegas_rad_s: np.ndarray
    disp_x_rao: np.ndarray  # (n_freq, n_nodes) complex [m/m]
    disp_z_rao: np.ndarray  # (n_freq, n_nodes) complex [m/m]
    rotation_rao: np.ndarray  # (n_freq, n_nodes) complex [rad/m]
    tension_rao_n_per_m: np.ndarray  # (n_freq, n_nodes) complex [N/m]
    moment_rao_nm_per_m: np.ndarray  # (n_freq, n_nodes) complex [N.m/m]
    # Mid-wall (+/-) and outer-wall (+/-) axial stress RAOs [Pa/m] when pipe section is present
    axial_stress_midwall_plus_rao_pa_per_m: np.ndarray | None
    axial_stress_midwall_minus_rao_pa_per_m: np.ndarray | None
    axial_stress_outer_plus_rao_pa_per_m: np.ndarray | None
    axial_stress_outer_minus_rao_pa_per_m: np.ndarray | None
    # (n_elem,); (n_freq, n_elem) for a regular wave over several frequencies (one wave each)
    linearised_drag_c_n_s_per_m2: np.ndarray
    drag_converged: bool
    drag_iterations: int
    drag_residual: float
    energy_input_w_per_m2: np.ndarray  # (n_freq,) cycle-averaged input power per unit amp^2
    energy_dissipated_w_per_m2: np.ndarray  # (n_freq,) cycle-averaged dissipated power per unit amp^2
    energy_balance_max_rel_error: float
    linearisation_limits: tuple[str, ...] = LINEARISATION_LIMITS


def _precompute_wave_excitation(
    model: RiserBeamModel,
    mats: BeamMatrices,
    omegas_rad_s: np.ndarray,
) -> tuple[np.ndarray, np.ndarray, np.ndarray]:
    """Return ``(v_f_normal, f_inertia_global, k_d_elem)`` for submerged elements."""
    n_f = omegas_rad_s.size
    n_elem = model.n_elements
    x_mid = 0.5 * (model.x_m[:-1] + model.x_m[1:])
    z_mid = 0.5 * (model.z_m[:-1] + model.z_m[1:])
    sub = z_mid <= 0.0

    k_d = np.where(sub, 0.5 * model.water_density_kg_m3 * model.cd_normal * model.drag_diameter_m, 0.0)
    if model.water_depth_m is None or not np.any(sub):
        return (
            np.zeros((n_f, n_elem), dtype=np.complex128),
            np.zeros((n_f, mats.n_dof), dtype=np.complex128),
            k_d,
        )
    u_hat, w_hat, ax_hat, az_hat = airy_wave_kinematics(omegas_rad_s, x_mid, z_mid, model.water_depth_m)
    # Normal direction n = (-sin alpha, cos alpha)
    v_fn = -u_hat * mats.elem_sin[None, :] + w_hat * mats.elem_cos[None, :]
    a_fn = -ax_hat * mats.elem_sin[None, :] + az_hat * mats.elem_cos[None, :]
    # Morison fluid inertia per metre: rho_w * A_disp * (1 + C_a) * a_fn (submerged only)
    c_m = np.where(sub, model.water_density_kg_m3 * model.displaced_area_m2 * (1.0 + model.ca_normal), 0.0)
    f_in_elem = c_m[None, :] * a_fn
    f_in_global = _consistent_normal_load(mats, f_in_elem)
    return v_fn, f_in_global, k_d


def _build_prescribed_matrix(
    model: RiserBeamModel,
    mats: BeamMatrices,
    omegas_rad_s: np.ndarray,
    rao: TopMotionRAO | None,
) -> tuple[np.ndarray, np.ndarray, np.ndarray, np.ndarray]:
    """Return ``(U_p, top_x, top_z, top_th)`` on ``omegas_rad_s``."""
    n_f = omegas_rad_s.size
    U_p = np.zeros((n_f, mats.prescribed_dofs.size), dtype=np.complex128)
    if rao is None:
        z0 = np.zeros(n_f, dtype=np.complex128)
        return U_p, z0, z0, z0
    top_x, top_z, top_th = rao.evaluate(omegas_rad_s)
    # Shift wave phase to the top node's horizontal x coordinate (when water depth given)
    x_top = float(model.x_m[-1])
    if x_top != 0.0 and model.water_depth_m is not None:
        for fi, om in enumerate(omegas_rad_s):
            if om > 0.0:
                k = wavenumber(float(om), model.water_depth_m)
                shift = np.exp(-1j * k * x_top)
                top_x[fi] *= shift
                top_z[fi] *= shift
                top_th[fi] *= shift
    for dof, arr in ((mats.top_x_dof, top_x), (mats.top_z_dof, top_z), (mats.top_theta_dof, top_th)):
        p_idx = int(mats._presc_map[dof])
        if p_idx >= 0:
            U_p[:, p_idx] = arr
    return U_p, top_x, top_z, top_th


def _solve_all_frequencies(
    model: RiserBeamModel,
    mats: BeamMatrices,
    omegas_rad_s: np.ndarray,
    c_d_elem: np.ndarray,
    v_fn: np.ndarray,
    f_in_global: np.ndarray,
    U_p: np.ndarray,
    top_x: np.ndarray,
    top_z: np.ndarray,
    K_fp: np.ndarray,
    M_fp: np.ndarray,
    C_struct_fp: np.ndarray,
    *,
    K_fp_Up: np.ndarray | None = None,
    M_fp_Up: np.ndarray | None = None,
    C_s_fp_Up: np.ndarray | None = None,
    active_indices: np.ndarray | None = None,
) -> tuple[np.ndarray, np.ndarray]:
    """Solve ``Z_ff(w) U_f(w) = F_f(w) - Z_fp(w) U_p(w)`` across frequencies.

    Uses direct LAPACK ``zgbsv`` on the banded free-DOF system for lookup-table
    speed. When ``active_indices`` is provided, only those frequency indices are
    solved (used to skip zero-energy tail bins during drag iteration).
    Returns ``(U_full, F_ext)`` each of shape ``(n_freq, n_dof)``.
    """
    n_f = omegas_rad_s.size
    n_free = mats.free_dofs.size
    C_h_band, C_h_fp = _assemble_hydro_damping_band(mats, c_d_elem)
    C_ff_band = mats.C_struct_ff_band + C_h_band

    f_drag_global = _consistent_normal_load(mats, c_d_elem[None, :] * v_fn)
    F_ext = f_in_global + f_drag_global

    # Optional top axial spring external force if top_z is free
    if model.top_axial_spring_n_per_m > 0.0 and mats._presc_map[mats.top_z_dof] < 0:
        c_top, s_top = float(mats.elem_cos[-1]), float(mats.elem_sin[-1])
        u_ax_top = top_x * c_top + top_z * s_top
        F_ext[:, mats.top_x_dof] += model.top_axial_spring_n_per_m * u_ax_top * c_top
        F_ext[:, mats.top_z_dof] += model.top_axial_spring_n_per_m * u_ax_top * s_top

    rhs_all = F_ext[:, mats.free_dofs].copy()
    if mats.prescribed_dofs.size > 0:
        k_up = K_fp_Up if K_fp_Up is not None else U_p @ K_fp.T
        m_up = M_fp_Up if M_fp_Up is not None else U_p @ M_fp.T
        cs_up = C_s_fp_Up if C_s_fp_Up is not None else U_p @ C_struct_fp.T
        ch_up = U_p @ C_h_fp.T
        rhs_all -= k_up + (1j * omegas_rad_s[:, None]) * (cs_up + ch_up) - (omegas_rad_s[:, None] ** 2) * m_up

    U_full = np.zeros((n_f, mats.n_dof), dtype=np.complex128)
    if active_indices is None:
        U_full[:, mats.prescribed_dofs] = U_p
    else:
        U_full[np.ix_(active_indices, mats.prescribed_dofs)] = U_p[active_indices]

    # Pre-allocate Fortran-ordered LAPACK banded LU workspace once across frequencies
    kl = ku = _HALF_BW
    ab_lu = np.empty((2 * kl + ku + 1, n_free), dtype=np.complex128, order="F")
    ab_body = ab_lu[kl:, :]
    ab_re = ab_body.real
    ab_im = ab_body.imag
    k_b = np.asfortranarray(mats.K_ff_band)
    m_b = np.asfortranarray(mats.M_ff_band)
    c_b = np.asfortranarray(C_ff_band)

    freq_loop = range(n_f) if active_indices is None else active_indices
    for fi in freq_loop:
        om = float(omegas_rad_s[fi])
        ab_lu[:kl, :] = 0.0
        np.multiply(m_b, -(om * om), out=ab_re)
        ab_re += k_b
        np.multiply(c_b, om, out=ab_im)
        rhs_vec = rhs_all[fi]
        _, _, sol, info = zgbsv(kl, ku, ab_lu, rhs_vec, overwrite_ab=1, overwrite_b=1)
        if info != 0:
            raise np.linalg.LinAlgError(f"banded solve failed at omega={om:g} rad/s (LAPACK info={info})")
        U_full[fi, mats.free_dofs] = sol
    return U_full, F_ext


def _normal_midpoint_velocity_rao(
    mats: BeamMatrices,
    omegas_rad_s: np.ndarray,
    U_full: np.ndarray,
) -> np.ndarray:
    """Normal structural velocity RAO ``i omega v_mid(omega)`` at each element midpoint."""
    # For cubic Hermite at xi = 0.5: v(0.5) = 0.5*(v1 + v2) + (L/8)*(th1 - th2)
    ux = U_full[:, 0::3]
    uz = U_full[:, 1::3]
    th = U_full[:, 2::3]
    s = mats.elem_sin[None, :]
    c = mats.elem_cos[None, :]
    v1 = -ux[:, :-1] * s + uz[:, :-1] * c
    v2 = -ux[:, 1:] * s + uz[:, 1:] * c
    v_mid = 0.5 * (v1 + v2) + (mats.elem_lengths[None, :] / 8.0) * (th[:, :-1] - th[:, 1:])
    return 1j * omegas_rad_s[:, None] * v_mid


def _compute_energy_balance(
    mats: BeamMatrices,
    omegas_rad_s: np.ndarray,
    c_d_elem: np.ndarray,
    U_full: np.ndarray,
    F_ext: np.ndarray,
) -> tuple[np.ndarray, np.ndarray, float]:
    """Cycle-averaged power input vs dissipation at every frequency.

    Exact identity for symmetric real ``K, M`` and damping ``C = C_struct + C_hydro``:
    ``P_in = 0.5 Re{(i w U)^H (F_ext + R_p)} == 0.5 w^2 U^H C U = P_diss``.
    """
    C_tot = mats.C_struct + _assemble_hydro_damping_full(mats, c_d_elem)
    # Vectorized sparse/BLAS batch products across all frequencies at once
    Ku = (csc_matrix(mats.K) @ U_full.T).T
    Mu = (csc_matrix(mats.M) @ U_full.T).T
    Cu = (csc_matrix(C_tot) @ U_full.T).T
    om = omegas_rad_s[:, None]
    Zu = Ku + (1j * om) * Cu - (om * om) * Mu
    F_tot = F_ext.copy()
    if mats.prescribed_dofs.size > 0:
        F_tot[:, mats.prescribed_dofs] = Zu[:, mats.prescribed_dofs]
    vel = (1j * om) * U_full
    p_in = 0.5 * np.real(np.sum(np.conj(vel) * F_tot, axis=1))
    p_diss = 0.5 * (omegas_rad_s**2) * np.real(np.sum(np.conj(U_full) * Cu, axis=1))
    zero_mask = omegas_rad_s <= 0.0
    p_in[zero_mask] = 0.0
    p_diss[zero_mask] = 0.0
    denom = np.maximum(np.abs(p_in), np.abs(p_diss))
    valid = (~zero_mask) & (denom > 1e-18)
    max_rel = float(np.max(np.abs(p_in[valid] - p_diss[valid]) / denom[valid])) if np.any(valid) else 0.0
    return p_in, p_diss, max_rel


def solve_frequency_domain(
    model: RiserBeamModel,
    omegas_rad_s: np.ndarray,
    *,
    rao: TopMotionRAO | None = None,
    wave_spectrum_m2_s: np.ndarray | None = None,
    regular_wave_amplitude_m: float | None = None,
    current_x_m_s: float = 0.0,
    drag_tol: float = 1e-4,
    max_drag_iter: int = 50,
    relaxation: float = 0.75,
    initial_c_d: np.ndarray | None = None,
    mats: BeamMatrices | None = None,
    compute_energy: bool = True,
    solve_inactive_final: bool = True,
    _precomputed: tuple | None = None,
) -> FrequencyDomainResult:
    """Solve the frequency-domain dynamic response with iteratively linearised Morison drag.

    Give at most one of ``wave_spectrum_m2_s`` (stochastic Borgman linearisation)
    or ``regular_wave_amplitude_m`` (first-harmonic Lorentz linearisation). If
    neither is given, linearised drag uses the steady current alone (``2 k_d |U_n|``).

    With ``regular_wave_amplitude_m`` every frequency is a separate regular wave:
    its drag is iterated on its own relative velocity, so a frequency's response
    does not depend on which other frequencies are solved with it, and
    ``linearised_drag_c_n_s_per_m2`` has shape ``(n_freq, n_elem)`` when more
    than one frequency is given. ``drag_converged`` is then true only if every
    frequency converged, and ``drag_iterations`` / ``drag_residual`` are the
    largest over frequencies.

    Accepted input domain: ``omegas_rad_s`` a non-empty, finite, non-negative,
    strictly increasing 1-D array [rad/s]; ``wave_spectrum_m2_s`` finite and
    non-negative of the same shape (at least two points);
    ``regular_wave_amplitude_m`` finite and non-negative; ``current_x_m_s``
    finite; ``drag_tol`` finite and positive; ``max_drag_iter`` an integer
    >= 1 (Python or NumPy integer; booleans refused); ``relaxation`` in (0, 1].
    Optional initial drag is finite and nonnegative per element. Energy and
    inactive-frequency switches are booleans. Optional RAOs and matrices
    must be TopMotionRAO and BeamMatrices for the supplied model.
    """
    if not isinstance(compute_energy, bool) or not isinstance(solve_inactive_final, bool):
        raise TypeError("compute_energy and solve_inactive_final must be boolean")
    if initial_c_d is not None:
        initial_c_d = validate.non_negative_values("initial_c_d", initial_c_d)
        if initial_c_d.shape != (model.n_elements,):
            raise ValueError(f"initial_c_d must have length {model.n_elements}")
    omegas = validate.non_negative_values("omegas_rad_s", omegas_rad_s)
    if omegas.ndim != 1 or omegas.size < 1:
        raise ValueError("omegas_rad_s must be a non-empty 1-D array")
    if omegas.size > 1 and np.any(np.diff(omegas) <= 0.0):
        raise ValueError("omegas_rad_s must be strictly increasing")
    if wave_spectrum_m2_s is not None and regular_wave_amplitude_m is not None:
        raise ValueError("give at most one of wave_spectrum_m2_s or regular_wave_amplitude_m")
    s_eta: np.ndarray | None = None
    reg_amp: float | None = None
    if wave_spectrum_m2_s is not None:
        s_eta = validate.non_negative_values("wave_spectrum_m2_s", wave_spectrum_m2_s)
        if s_eta.shape != omegas.shape:
            raise ValueError(f"wave_spectrum_m2_s shape {s_eta.shape} must match omegas_rad_s {omegas.shape}")
        if omegas.size < 2:
            raise ValueError("stochastic drag linearisation needs at least 2 frequency points")
    if regular_wave_amplitude_m is not None:
        reg_amp = validate.non_negative("regular_wave_amplitude_m", regular_wave_amplitude_m)
    u_curr = validate.finite("current_x_m_s", current_x_m_s)
    tol = validate.positive("drag_tol", drag_tol)
    max_it = _positive_int("max_drag_iter", max_drag_iter, minimum=1)
    relax = validate.in_range("relaxation", relaxation, 0.0, 1.0, low_inclusive=False, high_inclusive=True)

    bm = mats if mats is not None else assemble_beam_matrices(model)
    if _precomputed is not None:
        v_fn, f_in_global, k_d, U_p, top_x, top_z, K_fp, M_fp, C_struct_fp, k_up, m_up, cs_up = _precomputed
    else:
        v_fn, f_in_global, k_d = _precompute_wave_excitation(model, bm, omegas)
        U_p, top_x, top_z, _ = _build_prescribed_matrix(model, bm, omegas, rao)
        K_fp = bm.K[np.ix_(bm.free_dofs, bm.prescribed_dofs)]
        M_fp = bm.M[np.ix_(bm.free_dofs, bm.prescribed_dofs)]
        C_struct_fp = bm.C_struct[np.ix_(bm.free_dofs, bm.prescribed_dofs)]
        if bm.prescribed_dofs.size > 0:
            k_up = U_p @ K_fp.T
            m_up = U_p @ M_fp.T
            cs_up = U_p @ C_struct_fp.T
        else:
            k_up = m_up = cs_up = None

    # Normal projection of horizontal current (u_curr, 0) onto element normal (-sin, cos)
    u_curr_n = -u_curr * bm.elem_sin

    has_drag = bool(np.any(k_d > 0.0))
    if reg_amp is not None and has_drag and omegas.size > 1:
        # A regular wave has one frequency: each frequency is its own wave, so its drag is
        # linearised on its own relative velocity and never on another frequency's.
        per_freq = [
            solve_frequency_domain(
                model, omegas[i:i + 1], regular_wave_amplitude_m=reg_amp, current_x_m_s=u_curr,
                drag_tol=tol, max_drag_iter=max_it, relaxation=relax, initial_c_d=initial_c_d,
                mats=bm, compute_energy=compute_energy, solve_inactive_final=solve_inactive_final,
                _precomputed=(
                    v_fn[i:i + 1], f_in_global[i:i + 1], k_d, U_p[i:i + 1], top_x[i:i + 1],
                    top_z[i:i + 1], K_fp, M_fp, C_struct_fp,
                    None if k_up is None else k_up[i:i + 1],
                    None if m_up is None else m_up[i:i + 1],
                    None if cs_up is None else cs_up[i:i + 1],
                ),
            )
            for i in range(omegas.size)
        ]
        return _stack_regular_wave_results(omegas, per_freq)
    if not has_drag:
        c_d = np.zeros(model.n_elements, dtype=float)
        U_full, F_ext = _solve_all_frequencies(
            model, bm, omegas, c_d, v_fn, f_in_global, U_p, top_x, top_z, K_fp, M_fp, C_struct_fp,
            K_fp_Up=k_up, M_fp_Up=m_up, C_s_fp_Up=cs_up,
        )
        converged, iters, residual = True, 1, 0.0
    elif s_eta is None and reg_amp is None:
        c_d = 2.0 * k_d * np.abs(u_curr_n)
        U_full, F_ext = _solve_all_frequencies(
            model, bm, omegas, c_d, v_fn, f_in_global, U_p, top_x, top_z, K_fp, M_fp, C_struct_fp,
            K_fp_Up=k_up, M_fp_Up=m_up, C_s_fp_Up=cs_up,
        )
        converged, iters, residual = True, 1, 0.0
    else:
        if initial_c_d is not None:
            c_d = initial_c_d.copy()
        else:
            # Initial guess from undisturbed fluid velocity + small velocity floor
            if s_eta is not None:
                sig0 = np.sqrt(np.maximum(0.0, _trapezoid(np.abs(v_fn) ** 2 * s_eta[:, None], omegas, axis=0)))
                sig0 = np.maximum(sig0, 0.05)
                c_d = stochastic_drag_coefficient(sig0, u_curr_n, k_d)
            else:
                v0 = np.maximum(reg_amp * np.max(np.abs(v_fn), axis=0), 0.05 * reg_amp)
                c_d = harmonic_drag_coefficient(v0, u_curr_n, k_d)

        converged = False
        residual = math.inf
        prev_residual = math.inf
        step_relax = relax
        iters = 0
        U_full = np.zeros((omegas.size, bm.n_dof), dtype=np.complex128)
        F_ext = np.zeros_like(U_full)
        # During stochastic drag iteration, skip frequencies where S_eta == 0 (zero contribution to sigma_v).
        iter_active: np.ndarray | None = None
        if s_eta is not None:
            s_max = float(np.max(s_eta))
            if s_max > 0.0:
                nz = np.flatnonzero(s_eta > 1e-8 * s_max)
                if 0 < nz.size < omegas.size:
                    iter_active = nz
        c_prev: np.ndarray | None = None
        f_prev: np.ndarray | None = None
        for it in range(1, max_it + 1):
            iters = it
            U_full, F_ext = _solve_all_frequencies(
                model, bm, omegas, c_d, v_fn, f_in_global, U_p, top_x, top_z, K_fp, M_fp, C_struct_fp,
                K_fp_Up=k_up, M_fp_Up=m_up, C_s_fp_Up=cs_up, active_indices=iter_active,
            )
            v_rel = v_fn - _normal_midpoint_velocity_rao(bm, omegas, U_full)
            if s_eta is not None:
                sigma_v = np.sqrt(
                    np.maximum(0.0, _trapezoid(np.abs(v_rel) ** 2 * s_eta[:, None], omegas, axis=0))
                )
                c_new = stochastic_drag_coefficient(sigma_v, u_curr_n, k_d)
            else:
                v_amp = reg_amp * np.max(np.abs(v_rel), axis=0)
                c_new = harmonic_drag_coefficient(v_amp, u_curr_n, k_d)
            f_cur = c_new - c_d
            denom = max(float(np.max(np.abs(c_new))), 1e-12)
            residual = float(np.max(np.abs(f_cur))) / denom
            if residual <= tol:
                converged = True
                # Fill any skipped zero-energy frequencies only when caller needs full transfer functions
                if iter_active is not None and solve_inactive_final:
                    inactive = np.setdiff1d(np.arange(omegas.size), iter_active)
                    if inactive.size > 0:
                        U_in, F_in = _solve_all_frequencies(
                            model, bm, omegas, c_d, v_fn, f_in_global, U_p, top_x, top_z,
                            K_fp, M_fp, C_struct_fp,
                            K_fp_Up=k_up, M_fp_Up=m_up, C_s_fp_Up=cs_up, active_indices=inactive,
                        )
                        U_full[inactive] = U_in[inactive]
                        F_ext[inactive] = F_in[inactive]
                break
            # Safeguarded Anderson-1 acceleration (depth 1) with fallback to damped Picard
            if c_prev is not None and f_prev is not None:
                df = f_cur - f_prev
                df2 = float(np.dot(df, df))
                if df2 > 1e-30:
                    gamma_aa = max(-1.5, min(1.5, float(np.dot(df, f_cur)) / df2))
                    c_next = np.maximum(0.0, (1.0 - gamma_aa) * c_new + gamma_aa * (c_prev + f_prev))
                else:
                    c_next = (1.0 - step_relax) * c_d + step_relax * c_new
            else:
                c_next = (1.0 - step_relax) * c_d + step_relax * c_new
            if residual > prev_residual:
                step_relax = max(0.35, 0.7 * step_relax)
            prev_residual = residual
            c_prev, f_prev = c_d, f_cur
            c_d = c_next
        if not converged and iter_active is not None and solve_inactive_final:
            inactive = np.setdiff1d(np.arange(omegas.size), iter_active)
            if inactive.size > 0:
                U_in, F_in = _solve_all_frequencies(
                    model, bm, omegas, c_d, v_fn, f_in_global, U_p, top_x, top_z,
                    K_fp, M_fp, C_struct_fp,
                    K_fp_Up=k_up, M_fp_Up=m_up, C_s_fp_Up=cs_up, active_indices=inactive,
                )
                U_full[inactive] = U_in[inactive]
                F_ext[inactive] = F_in[inactive]

    t_rao, m_rao = _recover_element_forces(model, bm, U_full, F_ext, omegas=omegas, c_d=c_d)
    if model.pipe is not None:
        a = model.pipe.area_m2
        i_sec = model.pipe.second_moment_m4
        r_mid = model.pipe.midwall_radius_m
        r_out = model.pipe.outer_radius_m
        s_mid_p = t_rao / a + m_rao * (r_mid / i_sec)
        s_mid_m = t_rao / a - m_rao * (r_mid / i_sec)
        s_out_p = t_rao / a + m_rao * (r_out / i_sec)
        s_out_m = t_rao / a - m_rao * (r_out / i_sec)
    else:
        s_mid_p = s_mid_m = s_out_p = s_out_m = None

    if compute_energy:
        p_in, p_diss, max_rel = _compute_energy_balance(bm, omegas, c_d, U_full, F_ext)
    else:
        p_in = np.zeros(omegas.size, dtype=float)
        p_diss = np.zeros(omegas.size, dtype=float)
        max_rel = 0.0

    return FrequencyDomainResult(
        omegas_rad_s=omegas,
        disp_x_rao=U_full[:, 0::3],
        disp_z_rao=U_full[:, 1::3],
        rotation_rao=U_full[:, 2::3],
        tension_rao_n_per_m=t_rao,
        moment_rao_nm_per_m=m_rao,
        axial_stress_midwall_plus_rao_pa_per_m=s_mid_p,
        axial_stress_midwall_minus_rao_pa_per_m=s_mid_m,
        axial_stress_outer_plus_rao_pa_per_m=s_out_p,
        axial_stress_outer_minus_rao_pa_per_m=s_out_m,
        linearised_drag_c_n_s_per_m2=c_d,
        drag_converged=converged,
        drag_iterations=iters,
        drag_residual=residual,
        energy_input_w_per_m2=p_in,
        energy_dissipated_w_per_m2=p_diss,
        energy_balance_max_rel_error=max_rel,
    )


def _stack_regular_wave_results(
    omegas: np.ndarray, per_freq: Sequence[FrequencyDomainResult]
) -> FrequencyDomainResult:
    """Join single-frequency regular-wave results; drag damping becomes ``(n_freq, n_elem)``."""

    def _cat(attr: str) -> np.ndarray | None:
        parts = [getattr(r, attr) for r in per_freq]
        return None if parts[0] is None else np.concatenate(parts, axis=0)

    return FrequencyDomainResult(
        omegas_rad_s=omegas,
        disp_x_rao=_cat("disp_x_rao"),
        disp_z_rao=_cat("disp_z_rao"),
        rotation_rao=_cat("rotation_rao"),
        tension_rao_n_per_m=_cat("tension_rao_n_per_m"),
        moment_rao_nm_per_m=_cat("moment_rao_nm_per_m"),
        axial_stress_midwall_plus_rao_pa_per_m=_cat("axial_stress_midwall_plus_rao_pa_per_m"),
        axial_stress_midwall_minus_rao_pa_per_m=_cat("axial_stress_midwall_minus_rao_pa_per_m"),
        axial_stress_outer_plus_rao_pa_per_m=_cat("axial_stress_outer_plus_rao_pa_per_m"),
        axial_stress_outer_minus_rao_pa_per_m=_cat("axial_stress_outer_minus_rao_pa_per_m"),
        linearised_drag_c_n_s_per_m2=np.stack([r.linearised_drag_c_n_s_per_m2 for r in per_freq]),
        drag_converged=all(r.drag_converged for r in per_freq),
        drag_iterations=max(r.drag_iterations for r in per_freq),
        drag_residual=max(r.drag_residual for r in per_freq),
        energy_input_w_per_m2=_cat("energy_input_w_per_m2"),
        energy_dissipated_w_per_m2=_cat("energy_dissipated_w_per_m2"),
        energy_balance_max_rel_error=max(r.energy_balance_max_rel_error for r in per_freq),
    )


# ---------------------------------------------------------------------------
# Extremes (Rayleigh MPM) & spectral fatigue (reusing spectral_fatigue.dirlik)
# ---------------------------------------------------------------------------

@dataclass(frozen=True)
class RayleighExtreme:
    """Short-term extreme amplitude by the Rayleigh most probable maximum."""

    m0: float
    m2: float
    rms: float
    tz_s: float | None
    n_cycles: float
    mpm_amplitude: float
    duration_s: float


def rayleigh_mpm(
    omegas_rad_s: np.ndarray,
    response_psd: np.ndarray,
    duration_s: float = DEFAULT_STORM_DURATION_S,
) -> RayleighExtreme:
    """Rayleigh most probable maximum amplitude ``sigma * sqrt(2 ln N)``.

    ``response_psd`` is one-sided per angular frequency ``S_x(omega)``
    [unit^2 s / rad]; ``N = duration_s / Tz`` with ``Tz = 2 pi sqrt(m0 / m2)``.
    Require matching nonnegative finite vectors, strictly increasing frequencies
    (at least two), and positive finite duration. A DC-only signal has no
    oscillatory extreme. A zero spectrum gives zero response.
    Basis: Longuet-Higgins (1952) narrow-band Rayleigh peak distribution.
    """
    w = validate.non_negative_values("omegas_rad_s", omegas_rad_s)
    psd = validate.non_negative_values("response_psd", response_psd)
    dur = validate.positive("duration_s", duration_s)
    if w.ndim != 1 or psd.shape != w.shape or w.size < 2:
        raise ValueError("omegas_rad_s and response_psd must be 1-D arrays of equal length >= 2")
    if np.any(np.diff(w) <= 0.0):
        raise ValueError("omegas_rad_s must be strictly increasing")
    m0 = float(_trapezoid(psd, w))
    m2 = float(_trapezoid(psd * (w**2), w))
    if m0 > 0.0 and m2 == 0.0:
        raise ValueError("Rayleigh extreme requires oscillatory energy for nonzero variance")
    if m0 == 0.0:
        return RayleighExtreme(m0=max(m0, 0.0), m2=max(m2, 0.0), rms=0.0, tz_s=None,
                               n_cycles=0.0, mpm_amplitude=0.0, duration_s=dur)
    rms = math.sqrt(m0)
    tz = 2.0 * math.pi * math.sqrt(m0 / m2)
    n_cycles = dur / tz
    factor = math.sqrt(2.0 * math.log(n_cycles)) if n_cycles > 1.0 else 0.0
    return RayleighExtreme(
        m0=m0, m2=m2, rms=rms, tz_s=tz, n_cycles=n_cycles,
        mpm_amplitude=rms * factor, duration_s=dur,
    )


def resolve_sn_parameters(
    *,
    sn_slope: float | None = None,
    sn_intercept: float | None = None,
    sn_class: str = "D",
    sn_environment: str = "seawater_cp",
) -> tuple[float, float, str]:
    """Return ``(m, log10_a, basis)`` using :mod:`digitalmodel.fatigue.c203_sn_tables`."""
    if sn_slope is not None or sn_intercept is not None:
        if sn_slope is None or sn_intercept is None:
            raise ValueError("supply both sn_slope and sn_intercept, or neither")
        m = validate.in_range("sn_slope", sn_slope, 1.0, 20.0)
        log_a = validate.in_range("sn_intercept", sn_intercept, 1.0, 30.0)
        return m, log_a, f"caller S-N (m={m:g}, log10_a={log_a:g})"
    if sn_environment == "free_corrosion":
        if sn_class not in c203_sn_tables.FREE_CORROSION:
            raise ValueError(f"unknown DNV-RP-C203 class {sn_class!r}")
        row = c203_sn_tables.FREE_CORROSION[sn_class]
        return (
            c203_sn_tables.M_FREE_CORROSION,
            row.log_a,
            f"DNV-RP-C203 (2011) Table 2-3 class {sn_class} free corrosion (m={c203_sn_tables.M_FREE_CORROSION:g}, log10_a={row.log_a})",
        )
    if sn_class not in c203_sn_tables.BILINEAR:
        raise ValueError(f"unknown DNV-RP-C203 class {sn_class!r}")
    row = c203_sn_tables.BILINEAR[sn_class]
    if sn_environment == "air":
        return (
            row.m1,
            row.log_a1_air,
            f"DNV-RP-C203 (2011) Table 2-1 class {sn_class} in air, single-slope m1={row.m1:g}, log10_a1={row.log_a1_air}",
        )
    if sn_environment == "seawater_cp":
        return (
            row.m1,
            row.log_a1_cp,
            f"DNV-RP-C203 (2011) Table 2-2 class {sn_class} seawater with CP, single-slope m1={row.m1:g}, log10_a1={row.log_a1_cp}",
        )
    raise ValueError(f"sn_environment must be 'air', 'seawater_cp' or 'free_corrosion', got {sn_environment!r}")


def spectral_fatigue_dirlik(
    omegas_rad_s: np.ndarray,
    stress_rao_pa_per_m: np.ndarray,
    wave_spectrum_m2_s: np.ndarray,
    *,
    sn_slope: float,
    sn_intercept: float,
    scf: float = 1.0,
) -> SpectralFatigueResult:
    """Single-sea-state spectral fatigue via :func:`digitalmodel.fatigue.spectral_fatigue.dirlik_damage`.

    Accepted input domain: ``omegas_rad_s`` a 1-D array of at least two finite,
    non-negative, strictly increasing frequencies [rad/s]; ``wave_spectrum_m2_s``
    finite and non-negative of the same length; ``stress_rao_pa_per_m`` finite
    real or complex of the same length; ``scf`` finite and positive;
    ``sn_slope`` in [1, 20] and ``sn_intercept`` in [1, 30]. A reversed or
    unsorted grid is refused, because the trapezoidal moments would change sign.
    """
    w = validate.non_negative_values("omegas_rad_s", omegas_rad_s)
    s_eta = validate.non_negative_values("wave_spectrum_m2_s", wave_spectrum_m2_s)
    if w.ndim != 1 or s_eta.shape != w.shape or w.size < 2:
        raise ValueError("omegas_rad_s and wave_spectrum_m2_s must be 1-D arrays of equal length >= 2")
    if np.any(np.diff(w) <= 0.0):
        raise ValueError("omegas_rad_s must be strictly increasing")
    h_sig = _finite_complex_1d("stress_rao_pa_per_m", stress_rao_pa_per_m, w.size)
    scf_val = validate.positive("scf", scf)
    m = validate.in_range("sn_slope", sn_slope, 1.0, 20.0)
    log_a = validate.in_range("sn_intercept", sn_intercept, 1.0, 30.0)
    # Convert Pa -> MPa and S(omega) [MPa^2 s / rad] -> S(f) [MPa^2 / Hz] = 2*pi * S(omega)
    f_hz = w / (2.0 * math.pi)
    h_mpa = np.abs(h_sig) * (scf_val / 1.0e6)
    psd_mpa2_hz = (2.0 * math.pi) * (h_mpa**2) * s_eta
    moments = compute_spectral_moments(f_hz, psd_mpa2_hz)
    if moments.m0 <= 0.0 or moments.m1 <= 0.0 or moments.m2 <= 0.0 or moments.m4 <= 0.0:
        return SpectralFatigueResult(
            damage_rate=0.0, damage_per_year=0.0, equivalent_stress_range=0.0,
            method="Dirlik (1985) [zero-stress sea state]", bandwidth_parameter=0.0, peak_rate=0.0,
        )
    return dirlik_damage(moments, sn_slope=m, sn_intercept=log_a)


def default_wave_frequencies(
    model: RiserBeamModel,
    *,
    w_min: float = 0.15,
    w_max: float = 3.2,
    n_base: int = 55,
    mats: BeamMatrices | None = None,
    modal: ModalResult | None = None,
) -> np.ndarray:
    """Return increasing frequencies including both requested endpoints (rad/s).

    Supply a riser beam, finite bounds 0 < w_min < w_max and an integer
    n_base >= 10. Optional caches are BeamMatrices and ModalResult for that
    beam. Modal frequencies must be a nonempty positive finite vector.
    """
    if not isinstance(model, RiserBeamModel) or (mats is not None and not isinstance(mats, BeamMatrices)):
        raise TypeError("expected RiserBeamModel and optional BeamMatrices")
    if modal is not None and not isinstance(modal, ModalResult):
        raise TypeError("modal must be a ModalResult")
    lo = validate.positive("w_min", w_min)
    hi = validate.positive("w_max", w_max)
    if hi <= lo:
        raise ValueError("w_max must exceed w_min")
    nb = _positive_int("n_base", n_base, minimum=10)
    # Piecewise grid: dense over wave-energy band [w_min, min(2.0, w_max)], sparser tail above
    split = min(2.0, hi)
    if lo < split < hi:
        n1 = max(8, int(round(nb * 0.80)))
        n2 = max(4, nb - n1 + 1)
        base = np.concatenate([np.linspace(lo, split, n1), np.linspace(split, hi, n2)[1:]])
    else:
        base = np.linspace(lo, hi, nb)
    modes = modal if modal is not None else modal_analysis(model, n_modes=8, mats=mats)
    frequencies = validate.non_negative_values("modal frequencies", modes.omegas_rad_s)
    if frequencies.ndim != 1 or frequencies.size == 0 or np.any(frequencies == 0):
        raise ValueError("modal frequencies must be a nonempty positive vector")
    natural = frequencies[:8]
    extras = np.outer(natural[(natural > lo) & (natural < hi)], (0.96, 0.99, 1.0, 1.01, 1.04))
    grid = np.union1d(base, extras[(extras > lo) & (extras < hi)])
    # Thin clusters of modal samples without dropping either band edge
    # or collapsing the base grid when the requested band is narrow.
    spacing = min(2e-3, 0.5 * np.min(np.diff(base)))
    keep = [0]
    for i in range(1, grid.size - 1):
        if grid[i] - grid[keep[-1]] >= spacing and hi - grid[i] >= spacing:
            keep.append(i)
    keep.append(grid.size - 1)
    return grid[keep]


@dataclass(frozen=True)
class ScatterFatigueResult:
    """Long-term Dirlik spectral fatigue accumulated across a wave scatter table."""

    damage_per_year_by_node: Mapping[int, float]  # node_index -> governing (max +/- outer fibres)
    design_damage_by_node: Mapping[int, float]  # node_index -> damage_per_year * design_life * dff
    design_life_years: float
    dff: float
    sn_basis: str
    scatter_id: str
    cells_evaluated: int
    drag_all_converged: bool
    scf: float = 1.0
    grid_points: int = 0  # frequencies in the final integration grid
    grid_rel_change: float = math.nan  # largest nodal relative damage change at the last grid halving
    range_rel_change: float = math.nan  # largest nodal change on widening the band
    grid_converged: bool = False  # both range and spacing checks passed
    linearisation_limits: tuple[str, ...] = LINEARISATION_LIMITS


#: Halve the extreme-response spacing until all reported demands change by <= 0.5%.
EXTREME_GRID_REL_TOL = 0.005
EXTREME_GRID_REFINEMENTS = 5

#: Largest relative change of any nodal fatigue damage accepted when the frequency grid is halved.
DEFAULT_FATIGUE_GRID_REL_TOL = 0.01
#: Relative drag-linearisation tolerance of every scatter sea state.
_SCATTER_DRAG_TOL = 1e-5
#: Maximum number of frequency-grid halvings in ``scatter_fatigue_damage``.
DEFAULT_FATIGUE_GRID_REFINEMENTS = 5


# Bound the number of simultaneous banded solves and their matrix workspaces.
_SCATTER_WORKERS = 3


def _scatter_group_response(
    spectrum: np.ndarray, *, model: RiserBeamModel, mats: BeamMatrices,
    grid: np.ndarray, rao: TopMotionRAO | None, current: float, nodes: list[int],
) -> tuple[bool, np.ndarray, np.ndarray]:
    """Solve one independent drag group and return only requested outer fibres.

    Use a beam and its matrices, optional motion table, finite current and
    integer node indices in the beam. The solver checks the increasing
    nonnegative grid and matching nonnegative spectral density.
    """
    if not isinstance(model, RiserBeamModel) or model.pipe is None or not isinstance(mats, BeamMatrices):
        raise TypeError("expected a pipe beam and its matrices")
    if rao is not None and not isinstance(rao, TopMotionRAO):
        raise TypeError("rao must be a TopMotionRAO")
    if not isinstance(nodes, list):
        raise TypeError("nodes must be a list of node indices")
    indices = [_non_negative_int("node_index", n) for n in nodes]
    if not indices or max(indices) >= model.n_nodes:
        raise ValueError("expected node indices within the beam")
    fd = solve_frequency_domain(
        model, grid, rao=rao, wave_spectrum_m2_s=validate.non_negative_values("spectrum", spectrum),
        current_x_m_s=current, drag_tol=_SCATTER_DRAG_TOL, mats=mats, compute_energy=False,
        solve_inactive_final=False,
    )
    return (fd.drag_converged, fd.axial_stress_outer_plus_rao_pa_per_m[:, indices],
            fd.axial_stress_outer_minus_rao_pa_per_m[:, indices])


def scatter_fatigue_damage(
    model: RiserBeamModel,
    scatter: WaveScatterTable,
    *,
    rao: TopMotionRAO | None = None,
    sn_slope: float | None = None,
    sn_intercept: float | None = None,
    sn_class: str = "D",
    sn_environment: str = "seawater_cp",
    scf: float | None = None,
    design_life_years: float = 1.0,
    dff: float = 1.0,
    current_x_m_s: float = 0.0,
    gamma: float = 3.3,
    omegas_rad_s: np.ndarray | None = None,
    linearise_per_hs_bin: bool = True,
    node_indices: Sequence[int] | None = None,
    mats: BeamMatrices | None = None,
    grid_rel_tol: float = DEFAULT_FATIGUE_GRID_REL_TOL,
    max_grid_refinements: int = DEFAULT_FATIGUE_GRID_REFINEMENTS,
) -> ScatterFatigueResult:
    """Integrate Dirlik spectral fatigue damage over a counted wave scatter table.

    Evaluates ``node_indices`` (defaulting to the stations on ``model`` when
    present, else all nodes). Unevaluated nodes are omitted from the returned
    mappings rather than written as zero.

    Each grid and drag group starts from undisturbed wave velocities. With
    more than 16 occupied cells and ``linearise_per_hs_bin=True``, adjacent
    Hs rows up to 22% above the band's lowest Hs share drag based on their
    probability-weighted spectrum. Otherwise each cell has its own drag.
    Every cell always uses its own JONSWAP spectrum for damage. For more
    than 16 occupied cells the main process can distribute independent
    groups across up to three processes. Results are summed in input order.

    Test a wider band at both ends, retaining it when damage changes
    materially or an occupied peak lies outside. Keep motion-table breakpoints
    in each tested band. Require at least two spacing halvings to avoid
    accepting an accidentally small first change. Each
    check allows up to ``max_grid_refinements`` steps (nonnegative integer).
    Both must change yearly damage by at most the positive ``grid_rel_tol``
    relative to the new value at every requested node, with a floor of
    1e-6 of the largest damage. Zero steps uses the supplied grid unchanged
    and reports no convergence. Node indices must be nonempty integers
    within the model. Supply both S-N slope [1,20] and intercept [1,30]
    or a catalogue class and environment.

    The stress concentration factor is the model's ``pipe.scf`` unless ``scf``
    is given; a given ``scf`` replaces the model value (it is not multiplied
    by it), so the factor is applied exactly once. ``scf`` when given must be
    finite and positive; ``design_life_years`` and ``dff`` finite and positive;
    ``current_x_m_s`` finite; ``gamma`` in [1, 7]; ``omegas_rad_s`` when given
    a finite, non-negative, strictly increasing 1-D grid of at least two points.
    """
    if not isinstance(model, RiserBeamModel) or (mats is not None and not isinstance(mats, BeamMatrices)):
        raise TypeError("expected RiserBeamModel and optional BeamMatrices")
    if not isinstance(scatter, WaveScatterTable):
        raise TypeError("scatter must be a WaveScatterTable")
    if rao is not None and not isinstance(rao, TopMotionRAO):
        raise TypeError("rao must be a TopMotionRAO")
    if not isinstance(linearise_per_hs_bin, bool):
        raise TypeError("linearise_per_hs_bin must be boolean")
    if model.pipe is None:
        raise ValueError("scatter_fatigue_damage requires a PipeSectionProps on the model")
    m_sn, log_a, sn_basis = resolve_sn_parameters(
        sn_slope=sn_slope, sn_intercept=sn_intercept, sn_class=sn_class, sn_environment=sn_environment
    )
    scf_val = model.pipe.scf if scf is None else validate.positive("scf", scf)
    life = validate.positive("design_life_years", design_life_years)
    dff_val = validate.positive("dff", dff)
    u_curr = validate.finite("current_x_m_s", current_x_m_s)
    gam = validate.in_range("gamma", gamma, 1.0, 7.0)

    if node_indices is not None:
        nodes = sorted({_non_negative_int("node_index", n) for n in node_indices})
        if not nodes or any(n >= model.n_nodes for n in nodes):
            raise ValueError(f"node_indices must be in [0, {model.n_nodes - 1}]")
    elif model.stations:
        nodes = sorted({st.node_index for st in model.stations})
    else:
        nodes = list(range(model.n_nodes))

    bm = mats if mats is not None else assemble_beam_matrices(model)
    omegas = (
        default_wave_frequencies(model, mats=bm)
        if omegas_rad_s is None
        else validate.non_negative_values("omegas_rad_s", omegas_rad_s)
    )
    if omegas.ndim != 1 or omegas.size < 2 or np.any(np.diff(omegas) <= 0.0):
        raise ValueError("omegas_rad_s must be a strictly increasing 1-D array of at least 2 points")
    rel_tol = validate.positive("grid_rel_tol", grid_rel_tol)
    n_refine = _non_negative_int("max_grid_refinements", max_grid_refinements)

    cells = scatter.nonzero_cells()
    # The interpolated motion changes slope at each knot. Uniform halving
    # alone can miss a narrow peak on successive grids.
    knots = rao.frequencies_rad_s if rao is not None else np.empty(0)
    if n_refine:
        omegas = np.union1d(omegas, knots[(knots >= omegas[0]) & (knots <= omegas[-1])])

    # Group cells into Hs bands (merging adjacent upper Hs rows within 22 % relative Hs width)
    # when linearising per Hs band; every (Hs, Tp) cell is still integrated with its own JONSWAP spectrum.
    groups: list[list[tuple[float, float, float]]] = []
    if linearise_per_hs_bin and len(cells) > 16:
        by_hs: dict[float, list[tuple[float, float, float]]] = {}
        for cell in cells:
            by_hs.setdefault(cell[0], []).append(cell)
        band: list[tuple[float, float, float]] = []
        band_hs0: float | None = None
        for hs_key in sorted(by_hs):
            if band_hs0 is None:
                band = list(by_hs[hs_key])
                band_hs0 = hs_key
            elif (hs_key - band_hs0) / max(band_hs0, 1e-12) <= 0.22:
                band.extend(by_hs[hs_key])
            else:
                groups.append(band)
                band = list(by_hs[hs_key])
                band_hs0 = hs_key
        if band:
            groups.append(band)
    else:
        groups = [[cell] for cell in cells]

    scale_mpa = scf_val / 1.0e6
    two_pi = 2.0 * math.pi

    def _damage_on_grid(grid: np.ndarray) -> tuple[dict[int, float], bool]:
        grid = validate.non_negative_values("grid", grid)
        f_hz = grid / two_pi
        dmg_plus = {n: 0.0 for n in nodes}
        dmg_minus = {n: 0.0 for n in nodes}
        all_conv = True
        spectra = []
        for grp in groups:
            p_grp = sum(c[2] for c in grp)
            s_grp = np.zeros_like(grid)
            cell_spectra: list[tuple[float, np.ndarray]] = []
            for hs_c, tp_c, prob_c in grp:
                s_cell = jonswap_spectrum(grid, hs_c, tp_c, gamma=gam)
                cell_spectra.append((prob_c, s_cell))
                s_grp += (prob_c / p_grp) * s_cell
            spectra.append((s_grp, cell_spectra))
        solve = partial(_scatter_group_response, model=model, mats=bm, grid=grid,
                        rao=rao, current=u_curr, nodes=nodes)
        # Ordered map preserves the serial accumulation order for each fibre.
        ordered_map = map if pool is None else pool.map
        responses = ordered_map(solve, (s for s, _ in spectra))
        for (_, cell_spectra), (converged, plus, minus) in zip(spectra, responses, strict=True):
            all_conv = all_conv and converged
            h_p_sq = {n: two_pi * (np.abs(plus[:, i]) * scale_mpa) ** 2 for i, n in enumerate(nodes)}
            h_m_sq = {n: two_pi * (np.abs(minus[:, i]) * scale_mpa) ** 2 for i, n in enumerate(nodes)}
            for prob_c, s_cell in cell_spectra:
                if not np.any(s_cell > 0.0):
                    continue
                for n in nodes:
                    mp = compute_spectral_moments(f_hz, h_p_sq[n] * s_cell)
                    if mp.m0 > 0.0 and mp.m1 > 0.0 and mp.m2 > 0.0 and mp.m4 > 0.0:
                        dmg_plus[n] += prob_c * dirlik_damage(mp, sn_slope=m_sn, sn_intercept=log_a).damage_per_year
                    mm = compute_spectral_moments(f_hz, h_m_sq[n] * s_cell)
                    if mm.m0 > 0.0 and mm.m1 > 0.0 and mm.m2 > 0.0 and mm.m4 > 0.0:
                        dmg_minus[n] += prob_c * dirlik_damage(mm, sn_slope=m_sn, sn_intercept=log_a).damage_per_year
        return {n: max(dmg_plus[n], dmg_minus[n]) for n in nodes}, all_conv

    workers = min(_SCATTER_WORKERS, os.cpu_count() or 1, len(groups))
    parallel = (
        workers > 1 and len(cells) > 16 and linearise_per_hs_bin
        and multiprocessing.current_process().name == "MainProcess"
    )
    with (ProcessPoolExecutor(max_workers=workers) if parallel else nullcontext()) as pool:
        original_hi = omegas[-1]
        dmg_year, all_conv = _damage_on_grid(omegas)
        range_change = grid_change = math.nan
        peak_min = two_pi / max(tp for _, tp, _ in cells)
        peak_max = two_pi / min(tp for _, tp, _ in cells)
        for widen in (True, False):
            for step in range(n_refine):
                if widen:
                    # Include both flanks of every occupied spectral peak even
                    # when the starting band misses the entire sea state.
                    lo = min(omegas[0] / 2, peak_min / 2)
                    hi = max(2 * omegas[-1], 2 * peak_max)
                    left = np.linspace(lo, omegas[0], 9)[:-1] if lo < omegas[0] else []
                    right = np.linspace(omegas[-1], hi, 65)[1:]
                    trial = np.union1d(np.concatenate((left, omegas, right)), knots[(knots >= lo) & (knots <= hi)])
                else:
                    # Seed the retained high-frequency extension at its natural
                    # frequencies before halving. A uniform tail can straddle an
                    # axial resonance even when two coarse integrals agree.
                    if step == 0 and omegas[-1] > original_hi:
                        free = np.ix_(bm.free_dofs, bm.free_dofs)
                        eigenvalues = eigh(bm.K[free], bm.M[free], eigvals_only=True,
                                           subset_by_value=(original_hi**2, omegas[-1]**2))
                        offsets = np.array([0.0005, 0.001, 0.003, 0.01])
                        extra = np.outer(np.sqrt(eigenvalues), 1 + np.r_[-offsets, 0, offsets])
                        omegas = np.union1d(omegas, extra[(extra > original_hi) & (extra < omegas[-1])])
                    trial = np.union1d(omegas, 0.5 * (omegas[:-1] + omegas[1:]))
                dmg_new, conv_new = _damage_on_grid(trial)
                floor = 1e-6 * max(max(dmg_new.values()), 1e-300)
                change = max(abs(dmg_new[n] - dmg_year[n]) / max(dmg_new[n], floor) for n in nodes)
                all_conv = all_conv and conv_new
                if widen:
                    range_change = change
                    # Refine the smaller band if doubling it makes no material
                    # difference. Keep the extension whenever it changes damage.
                    if change <= rel_tol and omegas[0] < peak_min and omegas[-1] > peak_max:
                        break
                else:
                    grid_change = change
                omegas, dmg_year = trial, dmg_new
                if not widen and step >= 1 and change <= rel_tol:
                    break
    grid_converged = n_refine >= 2 and all_conv and range_change <= rel_tol and grid_change <= rel_tol

    dmg_design = {n: val * (life * dff_val) for n, val in dmg_year.items()}
    return ScatterFatigueResult(
        damage_per_year_by_node=dmg_year,
        design_damage_by_node=dmg_design,
        design_life_years=life,
        dff=dff_val,
        sn_basis=sn_basis,
        scatter_id=scatter.record_id,
        cells_evaluated=len(cells),
        drag_all_converged=all_conv,
        scf=scf_val,
        grid_points=int(omegas.size),
        grid_rel_change=float(grid_change),
        range_rel_change=float(range_change),
        grid_converged=grid_converged,
    )


# ---------------------------------------------------------------------------
# Builders from the static shapes of riser_frame adapters
# ---------------------------------------------------------------------------

def _graded_segment_nodes(
    a: float,
    b: float,
    n_elem: int,
    *,
    mode: str = "uniform",
    beta: float = 2.4,
) -> np.ndarray:
    """Hierarchical graded node coordinates on ``[a, b]`` with ``n_elem`` intervals.

    Uses smooth hyperbolic-tangent clustering so doubling ``n_elem`` strictly
    preserves every node of the coarser mesh while resolving bending boundary
    layers and free-surface Airy wave decay near the selected end(s).
    """
    u = np.linspace(0.0, 1.0, n_elem + 1)
    if mode == "both":
        g = 0.5 * (1.0 + np.tanh(beta * (2.0 * u - 1.0)) / math.tanh(beta))
    elif mode == "start":
        g = 1.0 + np.tanh(beta * (u - 1.0)) / math.tanh(beta)
    elif mode == "end":
        g = np.tanh(beta * u) / math.tanh(beta)
    else:
        g = u
    return a + (b - a) * g


def _vertical_graded_grid(length: float, peak_z: float, n_elements: int) -> tuple[np.ndarray, int]:
    """Place the peak in [0, length] on a vertical mesh of >= 4 elements (length > 0 m)."""
    length = validate.positive("length", length)
    peak_z = validate.in_range("peak_z", peak_z, 0, length)
    n_elements = _positive_int("n_elements", n_elements, minimum=4)
    if 0.0 < peak_z < length:
        n_low = max(4, int(round(0.20 * n_elements)))
        n_low = min(n_low, max(1, n_elements - 4))
        n_hi = n_elements - n_low
        s_low = _graded_segment_nodes(0.0, peak_z, n_low, mode="both", beta=1.4)
        # Resolve the rapidly decaying wave velocity near the surface.
        s_hi = _graded_segment_nodes(peak_z, length, n_hi, mode="both")
        return np.concatenate([s_low, s_hi[1:]]), n_low
    s = _graded_segment_nodes(0.0, length, n_elements, mode="both", beta=1.8)
    return s, _nearest_node(s, peak_z)


def _nearest_node(arc_m: np.ndarray, target_arc: float) -> int:
    return int(np.argmin(np.abs(arc_m - target_arc)))


def _build_drilling_model(
    ctx: SeaState,
    *,
    n_elements: int,
    cd_override: float | None,
    ca_override: float | None,
    scf: float,
    name: str = "drilling-1524m.yml",
) -> tuple[RiserBeamModel | None, str | None]:
    from digitalmodel.drilling_riser.global_model.spec import tube_section
    from digitalmodel.drilling_riser.riser_response import solve_static_response
    from digitalmodel.drilling_riser.stackup import (
        effective_tension,
        minimum_slip_ring_tension,
        top_tension_required,
    )

    if ctx.event == "one_component_lost":
        return None, "accidental event (one component lost) is not modelled by the drilling riser solver"
    doc = adapters.config(name)
    v = {k: item["value"] for k, item in doc["inputs"].items()}
    pipe_geo = adapters.yaml.safe_load((ROOT / doc["section_files"][0]).read_text(encoding="utf-8"))[
        "Outer_Pipe"
    ]["Geometry"]
    od = pipe_geo["Nominal_OD"] * adapters.INCH_M
    wall = pipe_geo["Design_WT"] * adapters.INCH_M
    g = float(v["gravity_m_s2"])
    length = float(v["length_m"])
    depth = float(v["water_depth_m"])
    section = tube_section(od_m=od, wall_m=wall, youngs_modulus_pa=v["youngs_modulus_pa"])
    bore = math.pi / 4.0 * section["id_m"] ** 2
    ws_kn = section["area_m2"] * (v["steel_density_kg_m3"] - v["seawater_density_kg_m3"]) * g * length / 1000.0

    def slip_ring(f_wt: float, f_bt: float) -> float:
        return minimum_slip_ring_tension(
            ws_kn, v["buoyancy_uplift_n"] / 1000.0, bore, v["mud_density_kg_m3"] * g / 1000.0,
            length, v["seawater_density_kg_m3"] * g / 1000.0, depth, f_wt=f_wt, f_bt=f_bt,
        )

    top_kn = top_tension_required(slip_ring(v["f_wt"], v["f_bt"]), dynamic_factor=v["base_tension_ratio"])
    apparent = slip_ring(1.0, 1.0)
    top_n = effective_tension(top_kn, apparent, 0) * 1000.0
    bottom_n = effective_tension(top_kn, apparent, 1) * 1000.0
    speed = v["current_speed_m_s"] if ctx.current_m_s is None else ctx.current_m_s
    cd = float(v["drag_coefficient"]) if cd_override is None else validate.non_negative("cd_normal", cd_override)
    ca = float(v["added_mass_coefficient"]) if ca_override is None else validate.non_negative("ca_normal", ca_override)
    load = 0.5 * v["seawater_density_kg_m3"] * cd * od * speed**2
    offset = max(v["offset_fractions"]) * depth
    r = solve_static_response(
        length_m=length, top_offset_m=offset, tension_n=top_n, ei_nm2=section["ei_nm2"],
        current_load_n_per_m=load, bottom_tension_n=bottom_n,
    )
    if r.small_angle_exceeded:
        return None, (
            f"static linear beam-column exceeds its small-angle limit {r.small_angle_limit_deg:g} deg "
            f"(lower {abs(r.angle_lower_deg):.2f} deg, upper {abs(r.angle_upper_deg):.2f} deg); "
            "linearised dynamics about an invalid static shape are not computed"
        )

    peak_z = r.peak_location_m if r.peak_location_m is not None else float(r.z_m[abs(r.bending_moment_nm).argmax()])
    z_local, peak_idx = _vertical_graded_grid(length, peak_z, n_elements)
    x_nodes = CubicSpline(r.z_m, r.deflection_m)(z_local)
    z_nodes = z_local - depth  # -depth at LFJ to 0 at MSL
    t_nodes = np.interp(z_local, r.z_m, r.tension_n)

    pipe = PipeSectionProps(
        outer_diameter_m=od, wall_thickness_m=wall, youngs_modulus_pa=v["youngs_modulus_pa"],
        yield_strength_pa=None, scf=scf,
    )
    a_disp = math.pi / 4.0 * od**2
    m_dry = v["steel_density_kg_m3"] * pipe.area_m2 + v["mud_density_kg_m3"] * bore
    m_norm = m_dry + ca * v["seawater_density_kg_m3"] * a_disp

    def _p_pair(z_loc: float) -> tuple[float, float]:
        d_sub = max(0.0, depth - z_loc)
        return v["mud_density_kg_m3"] * g * d_sub, v["seawater_density_kg_m3"] * g * d_sub

    p_top = _p_pair(length)
    p_bot = _p_pair(0.0)
    p_pk = _p_pair(float(z_local[peak_idx]))
    lim_ang = float(v["flexjoint_max_limit_deg"])
    stations = (
        StationSpec(
            "upper flex joint", n_elements, length, top_n, abs(float(r.bending_moment_nm[-1])),
            abs(r.angle_upper_deg), p_top[0], p_top[1], angle_limit_deg=lim_ang, required_checks=("von_mises",),
        ),
        StationSpec(
            "lower flex joint", 0, 0.0, bottom_n, abs(float(r.bending_moment_nm[0])),
            abs(r.angle_lower_deg), p_bot[0], p_bot[1], angle_limit_deg=lim_ang, required_checks=("von_mises",),
        ),
        StationSpec(
            "peak moment", peak_idx, float(z_local[peak_idx]), float(t_nodes[peak_idx]),
            float(r.max_bending_moment_nm), None, p_pk[0], p_pk[1], required_checks=("von_mises",),
        ),
    )
    notes = (
        f"static shape from drilling_riser.riser_response (offset {offset:g} m, current {speed:g} m/s uniform)",
        f"top axial BC: free slip joint (constant-tension tensioner approximation); Cd={cd:g}, Ca={ca:g}",
    )
    return RiserBeamModel(
        x_m=x_nodes, z_m=z_nodes, tension_n=t_nodes, ea_n=pipe.ea_n, ei_nm2=pipe.ei_nm2,
        mass_axial_kg_m=m_dry, mass_normal_kg_m=m_norm, bottom_bc="pinned", top_bc="lateral_pinned",
        water_depth_m=depth, water_density_kg_m3=v["seawater_density_kg_m3"],
        drag_diameter_m=od, displaced_area_m2=a_disp, cd_normal=cd, ca_normal=ca,
        static_current_x_m_s=float(speed),
        pipe=pipe, stations=stations, notes=notes,
    ), None


def _build_ttr_model(
    ctx: SeaState,
    *,
    n_elements: int,
    cd_override: float | None,
    ca_override: float | None,
    scf: float,
    name: str = "ttr-1500m.yml",
) -> tuple[RiserBeamModel | None, str | None]:
    from digitalmodel.subsea.riser.ttr_screening import STANDARD_GRAVITY, screen_ttr

    if ctx.event == "one_component_lost":
        return None, "accidental event (one component lost) is not modelled by the TTR solver"
    c = adapters.config(name)
    cd = ASSUMED_BARE_CD_NORMAL if cd_override is None else validate.non_negative("cd_normal", cd_override)
    ca = ASSUMED_BARE_CA_NORMAL if ca_override is None else validate.non_negative("ca_normal", ca_override)
    od, wall, length = float(c["outer_diameter_m"]), float(c["wall_thickness_m"]), float(c["length_m"])
    rho_w = float(c["seawater_density_kg_m3"])

    args = {
        k: val for k, val in c.items()
        if k not in (
            "status", "source", "top_pressure_pa", "yield_pa", "allowable_ratio",
            "tension_change_n", "joint_length_m", "wall_step_m", "trial_factors",
        )
    }
    if ctx.current_m_s is not None:
        args["current_load_n_per_m"] = 0.5 * rho_w * cd * od * (ctx.current_m_s**2)
    r = screen_ttr(**args)
    if r.response.small_angle_exceeded:
        return None, (
            f"static TTR beam-column exceeds its small-angle limit {r.response.small_angle_limit_deg:g} deg "
            f"(lower {abs(r.response.angle_lower_deg):.2f} deg); "
            "linearised dynamics about an invalid static shape are not computed"
        )

    peak_z = (
        r.response.peak_location_m
        if r.response.peak_location_m is not None
        else float(r.response.z_m[abs(r.response.bending_moment_nm).argmax()])
    )
    z_local, peak_idx = _vertical_graded_grid(length, peak_z, n_elements)
    x_nodes = CubicSpline(r.response.z_m, r.response.deflection_m)(z_local)
    z_nodes = z_local - length
    t_nodes = r.base_tension_n + r.submerged_weight_n_per_m * z_local

    pipe = PipeSectionProps(
        outer_diameter_m=od, wall_thickness_m=wall, youngs_modulus_pa=c["youngs_modulus_pa"],
        yield_strength_pa=c["yield_pa"], scf=scf,
    )
    a_disp = math.pi / 4.0 * od**2
    # Recover dry + contents mass from submerged weight: w_s = g * (m_dry - rho_w * a_disp)
    m_dry = r.submerged_weight_n_per_m / STANDARD_GRAVITY + rho_w * a_disp
    m_norm = m_dry + ca * rho_w * a_disp

    head = STANDARD_GRAVITY * length
    base_checks = {
        "tension_factor": r.minimum_tension_factor / r.tension_factor,
        "geometric_stroke": r.geometric_stroke_m / r.stroke_capacity_m,
    }
    p_i_pk = c["top_pressure_pa"] + STANDARD_GRAVITY * (length - float(z_local[peak_idx])) * c["contents_density_kg_m3"]
    p_o_pk = STANDARD_GRAVITY * (length - float(z_local[peak_idx])) * rho_w
    stations = (
        StationSpec(
            "top", n_elements, length, r.top_tension_n, 0.0,
            abs(math.degrees(r.response.angle_upper_rad)), float(c["top_pressure_pa"]), 0.0,
            extra_checks=base_checks, required_checks=("von_mises", "tension_factor"),
        ),
        StationSpec(
            "wellhead", 0, 0.0, r.base_tension_n, abs(r.base_moment_nm),
            abs(math.degrees(r.response.angle_lower_rad)),
            float(c["top_pressure_pa"]) + head * float(c["contents_density_kg_m3"]), head * rho_w,
            extra_checks=base_checks, required_checks=("von_mises", "tension_factor"),
        ),
        StationSpec(
            "peak moment", peak_idx, float(z_local[peak_idx]), float(t_nodes[peak_idx]),
            float(r.response.max_bending_moment_nm), None, p_i_pk, p_o_pk,
            required_checks=("von_mises",),
        ),
    )
    cd_note = f"Cd={cd:g} ({'assumed bare cylinder' if cd_override is None else 'caller'}), Ca={ca:g} ({'assumed' if ca_override is None else 'caller'})"
    notes = (
        "static shape from subsea.riser.ttr_screening",
        f"hydrodynamic coefficients not held in {name}: {cd_note}",
    )
    return RiserBeamModel(
        x_m=x_nodes, z_m=z_nodes, tension_n=t_nodes, ea_n=pipe.ea_n, ei_nm2=pipe.ei_nm2,
        mass_axial_kg_m=m_dry, mass_normal_kg_m=m_norm, bottom_bc="pinned", top_bc="lateral_pinned",
        water_depth_m=length, water_density_kg_m3=rho_w,
        drag_diameter_m=od, displaced_area_m2=a_disp, cd_normal=cd, ca_normal=ca,
        pipe=pipe, stations=stations, notes=notes,
    ), None


#: Minimum elements in each lazy-wave segment (so no suspended segment is dropped from the mesh).
_MIN_ELEMENTS_PER_SEGMENT = 4
#: Largest touchdown closure residual of the analytical catenary mesh clamped to the seabed [m].
_CATENARY_CLOSURE_TOL_M = 1.0e-3


def _exact_catenary_mesh(
    *,
    depth_m: float,
    horizontal_n: float,
    top_tension_n: float,
    submerged_weight_n_m: float,
    suspended_length_m: float,
    buoyed_start_m: float | None,
    buoyed_length_m: float,
    buoyancy_factor: float,
    n_elements: int,
) -> tuple[np.ndarray, np.ndarray, np.ndarray, np.ndarray, np.ndarray]:
    """Exact analytical static catenary / lazy-wave coordinates ordered bottom (TDP) to top (hang-off).

    Returns ``(x_m, z_m, tension_n, arc_from_tdp_m, is_buoyed_elem)``.
    For SLWR, segment boundaries are placed on exact mesh nodes so elements are
    homogeneous and mesh doubling splits every element cleanly in half.
    """
    H = horizontal_n
    V_top = math.sqrt(max(0.0, top_tension_n**2 - H**2))
    w = submerged_weight_n_m
    L = suspended_length_m

    # Piecewise-constant weight segments ordered from hang-off (s_top = 0) to TDP (s_top = L).
    # Free surface (hang-off) and clamped TDP receive tanh boundary-layer clustering; interior
    # buoyed arch segments stay uniform so transverse wave dispersion stays resolved cleanly.
    if buoyed_start_m is not None and buoyed_length_m > 0.0:
        s1 = buoyed_start_m
        s2 = buoyed_start_m + buoyed_length_m
        # Exact hog-bend crest where vertical force V(s) crosses zero inside the buoyed section
        w_buoy = w * (1.0 - buoyancy_factor)
        v_s1 = V_top - w * s1
        s_hog = s1 + v_s1 / w_buoy if w_buoy < 0.0 and 0.0 < v_s1 / w_buoy < buoyed_length_m else 0.5 * (s1 + s2)
        segs = [
            (0.0, s1, w, False, "start", 2.2),
            (s1, s_hog, w_buoy, True, "uniform", 0.0),
            (s_hog, s2, w_buoy, True, "uniform", 0.0),
            (s2, L, w, False, "end", 3.0),
        ]
        # Fixed fractions aligned with wave-speed travel time so doubling n_elements doubles each segment cleanly.
        fracs = (0.35, 0.225, 0.25, 0.175)
        min_total = _MIN_ELEMENTS_PER_SEGMENT * len(fracs)
        if n_elements < min_total:
            raise ValueError(
                f"n_elements must be >= {min_total} for a lazy-wave riser "
                f"({len(fracs)} segments of at least {_MIN_ELEMENTS_PER_SEGMENT} elements), got {n_elements}"
            )
        counts = [max(_MIN_ELEMENTS_PER_SEGMENT, int(round(n_elements * f))) for f in fracs]
        # Move the rounding surplus or deficit one element at a time, never below the segment minimum.
        while sum(counts) > n_elements:
            big = max((i for i in range(len(counts)) if counts[i] > _MIN_ELEMENTS_PER_SEGMENT),
                      key=lambda i: counts[i])
            counts[big] -= 1
        while sum(counts) < n_elements:
            counts[int(np.argmax(counts))] += 1
    else:
        segs = [(0.0, L, w, False, "both", 2.75)]
        counts = [n_elements]

    s_top_list = [0.0]
    x_top_list = [0.0]
    z_top_list = [0.0]  # relative to MSL (0 at hang-off, -depth at TDP)
    t_top_list = [top_tension_n]
    buoyed_flags: list[bool] = []
    hog_top_index: int | None = None

    V_cur = V_top
    for seg_i, ((s_a, s_b, w_seg, is_b, grade_mode, beta_seg), n_seg) in enumerate(zip(segs, counts, strict=True)):
        x0, z0 = x_top_list[-1], z_top_list[-1]
        ds_grid = _graded_segment_nodes(0.0, s_b - s_a, n_seg, mode=grade_mode, beta=beta_seg)[1:]
        for ds in ds_grid:
            v_end = V_cur - w_seg * float(ds)
            if abs(w_seg) < 1e-12:
                hyp = math.hypot(H, V_cur)
                x_pt = x0 + (H / hyp) * float(ds)
                z_pt = z0 - (V_cur / hyp) * float(ds)
            else:
                x_pt = x0 + (H / w_seg) * (math.asinh(V_cur / H) - math.asinh(v_end / H))
                z_pt = z0 + (math.hypot(H, v_end) - math.hypot(H, V_cur)) / w_seg
            s_top_list.append(s_a + float(ds))
            x_top_list.append(x_pt)
            z_top_list.append(z_pt)
            t_top_list.append(math.hypot(H, v_end))
            buoyed_flags.append(is_b)
        if len(segs) == 4 and seg_i == 1:
            hog_top_index = len(s_top_list) - 1
        V_cur = V_cur - w_seg * (s_b - s_a)

    # Reverse so node 0 = TDP at (x=0, z=-depth), node N = hang-off at (x=span, z=0)
    span = x_top_list[-1]
    x_bot = np.array([span - x for x in reversed(x_top_list)], dtype=float)
    z_bot = np.array(list(reversed(z_top_list)), dtype=float)
    # Clamp only a tiny numerical closure residual at TDP to -depth_m; a larger one is a mesh error.
    closure = abs(float(z_bot[0]) + depth_m)
    if closure > _CATENARY_CLOSURE_TOL_M:
        raise ValueError(
            f"catenary mesh does not close at touchdown: z={z_bot[0]:.6g} m vs -{depth_m:g} m "
            f"(residual {closure:.3g} m > {_CATENARY_CLOSURE_TOL_M:g} m)"
        )
    z_bot[0] = -depth_m
    t_bot = np.array(list(reversed(t_top_list)), dtype=float)
    arc_bot = np.array([L - s for s in reversed(s_top_list)], dtype=float)
    is_buoyed = np.array(list(reversed(buoyed_flags)), dtype=bool)
    hog_bot_index = (len(s_top_list) - 1 - hog_top_index) if hog_top_index is not None else None
    return x_bot, z_bot, t_bot, arc_bot, is_buoyed, hog_bot_index


@lru_cache(maxsize=8)
def _cached_catenary_screen(name: str) -> tuple[dict, dict, dict]:
    """Run and cache the deterministic zero-offset static screen for a worked config."""
    from digitalmodel.riser_configuration_screen.workflow import screen

    settings = adapters.config(name)["riser_configuration_screen"]
    selected = screen(settings)["ranked_candidates"][0]
    row = next(r for r in selected["offset_results"] if r["offset_m"] == 0)
    conf = {**settings, **selected["configuration"]}
    return settings, row, conf


def _build_catenary_model(
    kind: str,
    ctx: SeaState,
    *,
    n_elements: int,
    cd_override: float | None,
    ca_override: float | None,
    scf: float,
    name: str,
    foam_density_kg_m3: float = ASSUMED_BUOYANCY_FOAM_DENSITY_KG_M3,
) -> tuple[RiserBeamModel | None, str | None]:
    if ctx.event == "one_component_lost":
        return None, f"accidental event (one component lost) is not modelled by the {kind.upper()} solver"
    if ctx.current_m_s is not None and ctx.current_m_s > 0.0:
        return None, (
            f"riser_configuration_screen does not apply the {ctx.load_case} current ({ctx.current_m_s:g} m/s) "
            "to the static catenary equilibrium shape; no dynamic result is given for loads not applied in statics"
        )
    settings, row, conf = _cached_catenary_screen(name)
    pipe_cfg = settings["pipe"]
    wb = settings["weight_basis"]
    limits = settings["constraints"]

    depth = float(settings["water_depth_m"])
    od = float(pipe_cfg["outer_diameter_m"])
    wall = float(pipe_cfg["wall_thickness_m"])
    rho_s = float(wb["steel_density_kg_m3"])
    rho_c = float(wb["content_density_kg_m3"])
    rho_w = float(wb["seawater_density_kg_m3"])
    g = float(wb["gravity_m_s2"])
    w = float(conf["submerged_weight_n_m"])
    b_start = row["buoyed_start_m"]
    b_len = float(row["buoyed_length_m"])
    b_factor = float(conf["buoyancy_factor"]) if b_start is not None else 0.0

    x_nodes, z_nodes, t_nodes, arc_bot, is_buoyed, hog_bot_idx = _exact_catenary_mesh(
        depth_m=depth,
        horizontal_n=float(row["horizontal_tension_n"]),
        top_tension_n=float(row["top_tension_n"]),
        submerged_weight_n_m=w,
        suspended_length_m=float(row["suspended_length_m"]),
        buoyed_start_m=b_start,
        buoyed_length_m=b_len,
        buoyancy_factor=b_factor,
        n_elements=n_elements,
    )
    span_model = float(x_nodes[-1] - x_nodes[0])
    span_screen = float(row["horizontal_span_m"])
    if abs(span_model - span_screen) > _CATENARY_CLOSURE_TOL_M:
        raise ValueError(
            f"{kind.upper()} mesh span {span_model:.6g} m differs from the static screen span "
            f"{span_screen:.6g} m"
        )
    pipe = PipeSectionProps(
        outer_diameter_m=od, wall_thickness_m=wall,
        youngs_modulus_pa=float(pipe_cfg["youngs_modulus_pa"]),
        yield_strength_pa=float(pipe_cfg["yield_strength_pa"]),
        scf=scf,
    )
    cd = ASSUMED_BARE_CD_NORMAL if cd_override is None else validate.non_negative("cd_normal", cd_override)
    ca = ASSUMED_BARE_CA_NORMAL if ca_override is None else validate.non_negative("ca_normal", ca_override)

    a_bore = math.pi / 4.0 * pipe.inner_diameter_m**2
    a_pipe_disp = math.pi / 4.0 * od**2
    m_pipe_dry = rho_s * pipe.area_m2 + rho_c * a_bore

    d_drag = np.full(n_elements, od, dtype=float)
    a_disp = np.full(n_elements, a_pipe_disp, dtype=float)
    m_dry = np.full(n_elements, m_pipe_dry, dtype=float)
    extra_notes: list[str] = []
    if np.any(is_buoyed):
        foam_rho = validate.in_range("foam_density_kg_m3", foam_density_kg_m3, 1.0, rho_w, high_inclusive=False)
        a_foam = (b_factor * w) / ((rho_w - foam_rho) * g)
        a_tot = a_pipe_disp + a_foam
        d_eq = math.sqrt(4.0 * a_tot / math.pi)
        a_disp[is_buoyed] = a_tot
        d_drag[is_buoyed] = d_eq
        m_dry[is_buoyed] = m_pipe_dry + foam_rho * a_foam
        extra_notes.append(
            f"buoyed-section hydrodynamic diameter {d_eq:.3f} m and foam mass derived from assumed "
            f"syntactic foam density {foam_rho:g} kg/m3 (not held in {name})"
        )
    m_norm = m_dry + ca * rho_w * a_disp

    p_i = float(pipe_cfg["internal_pressure_pa"])
    p_o = float(pipe_cfg["external_pressure_pa"])
    H = float(row["horizontal_tension_n"])
    m_hang = pipe.ei_nm2 * w * H / (float(row["top_tension_n"]) ** 2)
    m_tdp = pipe.ei_nm2 * float(row["touchdown_curvature_per_m"])
    stations = [
        StationSpec(
            "hang-off", n_elements, float(arc_bot[-1]), float(row["top_tension_n"]), m_hang,
            float(row["top_angle_deg"]), p_i, p_o,
            tension_limit_n=float(limits["max_top_tension_n"]),
            required_checks=("top_tension", "von_mises"),
        ),
        StationSpec(
            "touchdown", 0, 0.0, float(row["touchdown_effective_tension_n"]), m_tdp,
            0.0, p_i, p_o,
            min_bend_radius_m=float(limits["min_bend_radius_m"]),
            required_checks=("bend_radius", "von_mises"),
        ),
    ]
    if row["hog_clearance_m"] is not None:
        # Exact hog-bend crest node placed on the mesh
        hog_node = hog_bot_idx if hog_bot_idx is not None else int(np.argmax(z_nodes[1:-1])) + 1
        t_hog = float(t_nodes[hog_node])
        m_hog = pipe.ei_nm2 * abs(w * (1.0 - b_factor)) * H / (t_hog**2)
        stations.append(
            StationSpec(
                "hog bend", hog_node, float(arc_bot[hog_node]), t_hog, m_hog,
                None, p_i, p_o, static_clearance_m=float(row["hog_clearance_m"]),
                min_bend_radius_m=float(limits["min_bend_radius_m"]),
                required_checks=("von_mises",),
            )
        )
    cd_note = f"Cd={cd:g} ({'assumed bare cylinder' if cd_override is None else 'caller'}), Ca={ca:g} ({'assumed' if ca_override is None else 'caller'})"
    notes = (
        f"static catenary shape from riser_configuration_screen ({name}, zero static offset)",
        f"hydrodynamic coefficients not held in {name}: {cd_note}",
        "touchdown node clamped (fixed tangent on seabed in the linearised fixed-TDP model); hang-off pinned (flex joint)",
        *extra_notes,
    )
    return RiserBeamModel(
        x_m=x_nodes, z_m=z_nodes, tension_n=t_nodes, ea_n=pipe.ea_n, ei_nm2=pipe.ei_nm2,
        mass_axial_kg_m=m_dry, mass_normal_kg_m=m_norm, bottom_bc="fixed", top_bc="pinned",
        water_depth_m=depth, water_density_kg_m3=rho_w,
        drag_diameter_m=d_drag, displaced_area_m2=a_disp, cd_normal=cd, ca_normal=ca,
        pipe=pipe, stations=tuple(stations), notes=notes,
    ), None


#: Explicit not-computed reasons for riser types outside the steel tensioned-beam FD solver.
UNSUPPORTED_TYPE_REASONS: Mapping[str, str] = {
    "completion_workover": (
        "landing-string worked configuration holds an axial screen only: lateral boundary condition "
        "at the payload and open-water vs in-riser wave exposure are not established"
    ),
    "flexible": (
        "unbonded flexible pipe: axial stiffness EA is not held in the worked configuration, and "
        "homogeneous steel-wall von Mises stress and girth-weld S-N fatigue do not apply to "
        "multi-layer armour wires"
    ),
    "hybrid_tower_slor": (
        "tower pipe section (OD, wall thickness, EI, EA) and coupled buoyancy-can rigid-body "
        "hydrodynamics are not held in the worked configuration"
    ),
    "buoyancy_supported": (
        "pipe section (OD, wall thickness, EI, EA) and coupled multi-body buoy-tether-SCR "
        "dynamics are not held in the worked configuration"
    ),
    "umbilical_cable": (
        "bending stiffness EI and the cable conductor/armour fatigue model are "
        "not established for the catalogue set"
    ),
    "jumper": (
        "jumper pipe section (OD, wall thickness, EI, EA) and coupled lower-end gooseneck motion "
        "are not held in the worked configuration"
    ),
}


#: Default mesh size per supported riser type (tuned for < 1 % mesh-doubling convergence and < 1 s runtime).
DEFAULT_ELEMENTS_BY_TYPE: Mapping[str, int] = {
    "drilling": 80,
    "ttr": 60,
    "scr": 80,
    "slwr": 240,
}


def build_model_from_adapter(
    riser_type: str,
    ctx: SeaState,
    *,
    n_elements: int | None = None,
    cd_normal: float | None = None,
    ca_normal: float | None = None,
    scf: float = 1.0,
) -> tuple[RiserBeamModel | None, str | None]:
    """Build a :class:`RiserBeamModel` about the static shape of one ``riser_frame`` adapter.

    Use a known type and SeaState, nonnegative current and hydrodynamic
    coefficients, positive SCF and an integer mesh count >= 4 (SLWR >= 16).
    Returns ``(model, None)`` when supported and statically valid, or
    ``(None, reason)`` when the type or load case cannot be computed honestly.
    """
    if not isinstance(ctx, SeaState):
        raise TypeError("ctx must be a SeaState")
    if not isinstance(riser_type, str) or riser_type not in TYPE_IDS:
        raise ValueError(f"unknown riser type {riser_type!r}; known: {', '.join(TYPE_IDS)}")
    default_n = DEFAULT_ELEMENTS_BY_TYPE.get(riser_type, 80)
    n_el = _positive_int("n_elements", default_n if n_elements is None else n_elements, minimum=4)
    scf_val = validate.positive("scf", scf)
    if cd_normal is not None:
        cd_normal = validate.non_negative("cd_normal", cd_normal)
    if ca_normal is not None:
        ca_normal = validate.non_negative("ca_normal", ca_normal)
    if ctx.current_gap:
        return None, ctx.current_gap
    if ctx.current_m_s is not None:
        validate.non_negative("load-case current", ctx.current_m_s)
    if riser_type in UNSUPPORTED_TYPE_REASONS:
        return None, UNSUPPORTED_TYPE_REASONS[riser_type]
    if riser_type == "drilling":
        return _build_drilling_model(
            ctx, n_elements=n_el, cd_override=cd_normal, ca_override=ca_normal, scf=scf_val
        )
    if riser_type == "ttr":
        return _build_ttr_model(
            ctx, n_elements=n_el, cd_override=cd_normal, ca_override=ca_normal, scf=scf_val
        )
    if riser_type == "scr":
        return _build_catenary_model(
            "scr", ctx, n_elements=n_el, cd_override=cd_normal, ca_override=ca_normal,
            scf=scf_val, name="scr-1500m-10in.yml",
        )
    if riser_type == "slwr":
        return _build_catenary_model(
            "slwr", ctx, n_elements=n_el, cd_override=cd_normal, ca_override=ca_normal,
            scf=scf_val, name="slwr-2000m-10in.yml",
        )
    return None, f"no frequency-domain adapter for {riser_type}"  # pragma: no cover


# ---------------------------------------------------------------------------
# End-to-end dynamic case evaluation into riser_frame ResultRow table
# ---------------------------------------------------------------------------

@dataclass(frozen=True)
class DynamicCaseOutput:
    """Complete dynamic analysis output for one ``(riser_type, load_case, site)``."""

    riser_type: str
    load_case: str
    site: str
    computed: bool
    reason: str
    rows: tuple[ResultRow, ...]
    modal: ModalResult | None
    fd_extreme: FrequencyDomainResult | None
    fatigue: ScatterFatigueResult | None
    wall_time_s: float
    station_stress_raos_pa_per_m: Mapping[str, np.ndarray] = field(default_factory=dict)
    linearisation_limits: tuple[str, ...] = LINEARISATION_LIMITS


def _gap_result_row(riser_type: str, ctx: SeaState, reason: str, extra_notes: tuple[str, ...] = ()) -> ResultRow:
    clean = " ".join(reason.split())
    return make_row(
        riser_type=riser_type,
        load_case=ctx.load_case,
        site=ctx.site,
        station="all",
        adapter="riser_frame.dynamics_fd",
        values={},
        reasons={name: clean for name in ADAPTER_FIELDS},
        environment_applied=False,
        notes=(*ctx.sources, *extra_notes, "Linearisation limits: " + "; ".join(LINEARISATION_LIMITS)),
    )


def _extreme_von_mises(
    pipe: PipeSectionProps,
    station: StationSpec,
    delta_sigma_a_mpm_pa: float,
) -> float:
    """API RP 2RD three-term von Mises stress combining static state + dynamic MPM axial stress."""
    od, t = pipe.outer_diameter_m, pipe.wall_thickness_m
    di = pipe.inner_diameter_m
    a_o, a_i = math.pi / 4.0 * od**2, math.pi / 4.0 * di**2
    true_t = rd.true_wall_tension(
        station.static_tension_n, station.internal_pressure_pa, a_i, station.external_pressure_pa, a_o
    )
    s_r = rd.radial_stress(station.internal_pressure_pa, station.external_pressure_pa, od, di)
    s_h = rd.hoop_stress(station.internal_pressure_pa, station.external_pressure_pa, od, t)
    s_a_plus = rd.axial_stress(
        true_t, pipe.area_m2, abs(station.static_moment_nm), pipe.second_moment_m4, od, t, 1
    )
    s_a_minus = rd.axial_stress(
        true_t, pipe.area_m2, abs(station.static_moment_nm), pipe.second_moment_m4, od, t, -1
    )
    candidates = (
        s_a_plus + delta_sigma_a_mpm_pa,
        s_a_plus - delta_sigma_a_mpm_pa,
        s_a_minus + delta_sigma_a_mpm_pa,
        s_a_minus - delta_sigma_a_mpm_pa,
    )
    return max(rd.von_mises_from_principal(sa, s_h, s_r) for sa in candidates)


def run_dynamic_case(
    riser_type: str,
    load_case_id: str,
    site_id: str | None = None,
    *,
    factors: Mapping[str, float] | None = None,
    rao: TopMotionRAO | None = None,
    rao_variation_id: str = DEFAULT_RAO_VARIATION,
    heading_deg: float = 0.0,
    scatter: WaveScatterTable | None = None,
    n_elements: int | None = None,
    storm_duration_s: float = DEFAULT_STORM_DURATION_S,
    design_life_years: float = 1.0,
    dff: float = 1.0,
    sn_slope: float | None = None,
    sn_intercept: float | None = None,
    sn_class: str = "D",
    sn_environment: str = "seawater_cp",
    scf: float = 1.0,
    gamma: float = 3.3,
    cd_normal: float | None = None,
    ca_normal: float | None = None,
    compute_fatigue: bool = True,
) -> DynamicCaseOutput:
    """Run frequency-domain dynamics for one riser type, load case and site.

    Writes station results into :class:`digitalmodel.riser_frame.result_table.ResultRow`
    entries. Any case that cannot be computed honestly (unsupported riser type,
    unmodelled event, invalid static small-angle shape, non-converged drag, or
    unconverged response grid or excessive dynamic rotation) returns a ``not computed`` row with the reason,
    never zero and never a pass.

    Use catalogue identifiers and positive factors, finite heading (degrees),
    positive storm duration, design life, DFF and SCF, gamma in [1,7], and
    optional nonnegative drag and added mass coefficients. Mesh counts are
    integers >= 4 (SLWR >= 16). Fatigue uses the S-N inputs described by
    scatter_fatigue_damage. Its switch is boolean.
    """
    if not isinstance(compute_fatigue, bool):
        raise TypeError("compute_fatigue must be boolean")
    for name, value in (("riser_type", riser_type), ("load_case_id", load_case_id),
                        ("rao_variation_id", rao_variation_id), ("site_id", site_id)):
        if name == "site_id" and value is None:
            continue
        if not isinstance(value, str) or not value.strip():
            raise ValueError(f"{name} must be nonblank text")
    if scatter is not None and not isinstance(scatter, WaveScatterTable):
        raise TypeError("scatter must be a WaveScatterTable")
    if rao is not None and not isinstance(rao, TopMotionRAO):
        raise TypeError("rao must be a TopMotionRAO")
    heading_deg = validate.finite("heading_deg", heading_deg)
    design_life_years = validate.positive("design_life_years", design_life_years)
    dff = validate.positive("dff", dff)
    if cd_normal is not None:
        cd_normal = validate.non_negative("cd_normal", cd_normal)
    if ca_normal is not None:
        ca_normal = validate.non_negative("ca_normal", ca_normal)
    resolve_sn_parameters(
        sn_slope=sn_slope, sn_intercept=sn_intercept, sn_class=sn_class, sn_environment=sn_environment
    )
    t0 = time.perf_counter()
    cat = catalogue()
    where = site_id or cat["sites"][0]["id"]
    supplied = check_factors(factors)
    ctx = sea_state(load_case_id, where)
    dur = validate.positive("storm_duration_s", storm_duration_s)
    gam = validate.in_range("gamma", gamma, 1.0, 7.0)
    scf_val = validate.positive("scf", scf)

    model, gap_reason = build_model_from_adapter(
        riser_type, ctx, n_elements=n_elements, cd_normal=cd_normal, ca_normal=ca_normal, scf=scf_val
    )
    if model is None:
        row = _gap_result_row(riser_type, ctx, gap_reason or "not modelled")
        return DynamicCaseOutput(
            riser_type=riser_type, load_case=ctx.load_case, site=ctx.site, computed=False,
            reason=gap_reason or "not modelled", rows=(row,), modal=None, fd_extreme=None,
            fatigue=None, wall_time_s=time.perf_counter() - t0,
        )

    if ctx.hs_m is None or ctx.tp_s is None:
        why = "wave Hs or Tp not held for this load case and site"
        row = _gap_result_row(riser_type, ctx, why)
        return DynamicCaseOutput(
            riser_type=riser_type, load_case=ctx.load_case, site=ctx.site, computed=False,
            reason=why, rows=(row,), modal=None, fd_extreme=None, fatigue=None,
            wall_time_s=time.perf_counter() - t0,
        )

    top_rao = (
        rao if rao is not None
        else load_rao_from_database(rao_variation_id, heading_deg=heading_deg)
    )
    bm = assemble_beam_matrices(model)
    try:
        modal = modal_analysis(model, n_modes=10, mats=bm)
    except ValueError as exc:
        why = f"modal stiffness check failed: {exc}"
        row = _gap_result_row(riser_type, ctx, why)
        return DynamicCaseOutput(
            riser_type=riser_type, load_case=ctx.load_case, site=ctx.site, computed=False,
            reason=why, rows=(row,), modal=None, fd_extreme=None, fatigue=None,
            wall_time_s=time.perf_counter() - t0,
        )

    assert model.pipe is not None
    base = default_wave_frequencies(model, mats=bm, modal=modal)
    peak = 2 * math.pi / validate.positive("tp_s", ctx.tp_s)
    knots = top_rao.frequencies_rad_s
    omegas = np.union1d(base, knots[(knots >= base[0]) & (knots <= base[-1])])
    omegas = np.union1d(omegas, [peak])
    u_curr = model.static_current_x_m_s if ctx.current_m_s is None else ctx.current_m_s

    # Drag residual and energy balance qualify each solve, not the quadrature.
    # Compare the actual station demands before assigning any strength status.
    previous = None
    why = ""
    for step in range(EXTREME_GRID_REFINEMENTS + 1):
        if step:
            omegas = np.union1d(omegas, 0.5 * (omegas[:-1] + omegas[1:]))
        s_eta = jonswap_spectrum(omegas, ctx.hs_m, ctx.tp_s, gamma=gam)
        fd = solve_frequency_domain(
            model, omegas, rao=top_rao, wave_spectrum_m2_s=s_eta, current_x_m_s=u_curr, mats=bm
        )
        if not fd.drag_converged:
            why = (f"Morison drag linearisation did not converge in {fd.drag_iterations} iterations "
                   f"(residual {fd.drag_residual:.3g})")
            break

        rotations = [
            math.degrees(rayleigh_mpm(omegas, np.abs(rot) ** 2 * s_eta, dur).mpm_amplitude)
            for rot in fd.rotation_rao.T
        ]
        max_dyn_rot_deg = max(rotations)
        assert fd.axial_stress_midwall_plus_rao_pa_per_m is not None
        assert fd.axial_stress_midwall_minus_rao_pa_per_m is not None
        demands = []
        for st in model.stations:
            ni = st.node_index
            tension, moment, plus, minus = (
                rayleigh_mpm(omegas, np.abs(transfer[:, ni]) ** 2 * s_eta, dur).mpm_amplitude
                for transfer in (fd.tension_rao_n_per_m, fd.moment_rao_nm_per_m,
                                 fd.axial_stress_midwall_plus_rao_pa_per_m, fd.axial_stress_midwall_minus_rao_pa_per_m)
            )
            values = {
                "tension_n": st.static_tension_n + tension,
                "bending_moment_nm": abs(st.static_moment_nm) + moment,
                "von_mises_pa": _extreme_von_mises(model.pipe, st, max(plus, minus)),
            }
            if st.static_angle_deg is not None:
                values["angle_deg"] = abs(st.static_angle_deg) + rotations[ni]
            if st.static_clearance_m is not None:
                dz = rayleigh_mpm(omegas, np.abs(fd.disp_z_rao[:, ni]) ** 2 * s_eta, dur)
                values["clearance_m"] = st.static_clearance_m - dz.mpm_amplitude
            demands.append(values)

        response = np.array([max_dyn_rot_deg, *(v for row in demands for v in row.values())])
        if previous is not None:
            change = float(np.max(np.abs(response - previous) / np.maximum(np.abs(response), 1e-12)))
            if step >= 2 and change <= EXTREME_GRID_REL_TOL:
                break
        previous = response
    else:
        why = f"extreme frequency grid did not converge at {omegas.size} frequencies"

    if not why and max_dyn_rot_deg > DYNAMIC_SMALL_ANGLE_LIMIT_DEG:
        why = (
            f"dynamic MPM rotation {max_dyn_rot_deg:.2f} deg exceeds the "
            f"{DYNAMIC_SMALL_ANGLE_LIMIT_DEG:g} deg linearisation limit; nonlinear time-domain solver required"
        )
    if why:
        row = _gap_result_row(riser_type, ctx, why)
        return DynamicCaseOutput(
            riser_type=riser_type, load_case=ctx.load_case, site=ctx.site, computed=False,
            reason=why, rows=(row,), modal=modal, fd_extreme=fd, fatigue=None,
            wall_time_s=time.perf_counter() - t0,
        )

    fat_res: ScatterFatigueResult | None = None
    fat_reason = "wave fatigue computation disabled by caller"
    if compute_fatigue and model.pipe is not None:
        site_row = next(s for s in cat["sites"] if s["id"] == where)
        scat = scatter if scatter is not None else load_scatter_table(site_row["wave_scatter_id"])
        fat_res = scatter_fatigue_damage(
            model, scat, rao=top_rao, sn_slope=sn_slope, sn_intercept=sn_intercept,
            sn_class=sn_class, sn_environment=sn_environment,
            design_life_years=design_life_years, dff=dff, current_x_m_s=u_curr,
            gamma=gam, omegas_rad_s=base, mats=bm,
        )
        if not fat_res.drag_all_converged:
            fat_reason = "Morison drag linearisation did not converge for all scatter sea states"
            fat_res = None
        elif not fat_res.grid_converged:
            fat_reason = (
                f"wave fatigue frequency grid did not converge: {fat_res.grid_points} frequencies, "
                f"range change {fat_res.range_rel_change:.3g}, spacing change {fat_res.grid_rel_change:.3g} "
                f"(limit {DEFAULT_FATIGUE_GRID_REL_TOL:g})"
            )
            fat_res = None

    factor_id = design_case_factor_id(ctx.load_case)
    limit_note = "Linearisation limits: " + "; ".join(LINEARISATION_LIMITS)
    rao_note = f"top motion RAO: {top_rao.source}" + (
        f" ({top_rao.qualification_note})" if top_rao.qualification_note else ""
    )
    sea_note = f"wave Hs={ctx.hs_m:.3g} m, Tp={ctx.tp_s:.3g} s, storm={dur:g} s, T1={modal.periods_s[0]:.3g} s"

    out_rows: list[ResultRow] = []
    for st, values in zip(model.stations, demands, strict=True):
        ni = st.node_index
        reasons: dict[str, str] = {
            "viv_fatigue_damage": "VIV fatigue is outside the wave frequency-domain solver",
        }
        checks = dict(st.extra_checks)

        if model.pipe.yield_strength_pa is None:
            reasons["von_mises_utilisation"] = "yield strength is not held in the worked configuration"
        elif factor_id not in supplied:
            reasons["von_mises_utilisation"] = f"factor {factor_id} not supplied; no citation getter holds it"
        else:
            values["von_mises_utilisation"] = values["von_mises_pa"] / rd.basic_allowable_stress(
                model.pipe.yield_strength_pa, supplied[factor_id]
            )

        if "angle_deg" not in values:
            reasons["angle_deg"] = "angle check is defined at end stations only"
        elif st.angle_limit_deg is not None:
            checks["flex_joint_max_angle"] = values["angle_deg"] / st.angle_limit_deg
        if "clearance_m" not in values:
            reasons["clearance_m"] = "no clearance model at this station"

        if st.tension_limit_n is not None:
            checks["top_tension"] = values["tension_n"] / st.tension_limit_n
        if st.min_bend_radius_m is not None:
            curvature_ext = values["bending_moment_nm"] / model.pipe.ei_nm2
            checks["bend_radius"] = st.min_bend_radius_m * curvature_ext

        if fat_res is not None:
            values["wave_fatigue_damage"] = float(fat_res.design_damage_by_node[ni])
        else:
            reasons["wave_fatigue_damage"] = fat_reason

        row_notes = (
            *ctx.sources,
            *model.notes,
            sea_note,
            f"extreme response: {omegas.size} frequencies, change on halving spacing {change:.3%}",
            rao_note,
            (
                f"wave fatigue: {fat_res.sn_basis}, scatter {fat_res.scatter_id}, "
                f"life={fat_res.design_life_years:g} yr, DFF={fat_res.dff:g}, SCF={fat_res.scf:g}, "
                f"{fat_res.grid_points} frequencies (damage change on widening "
                f"{fat_res.range_rel_change:.2%}, on halving spacing {fat_res.grid_rel_change:.2%})"
                if fat_res is not None else fat_reason
            ),
            f"energy balance max rel error={fd.energy_balance_max_rel_error:.2e}",
            limit_note,
        )
        out_rows.append(
            make_row(
                riser_type=riser_type,
                load_case=ctx.load_case,
                site=ctx.site,
                station=st.name,
                adapter="riser_frame.dynamics_fd",
                values=values,
                reasons=reasons,
                checks=checks,
                required=st.required_checks,
                environment_applied=True,
                notes=row_notes,
            )
        )

    assert fd.axial_stress_outer_plus_rao_pa_per_m is not None
    assert fd.axial_stress_outer_minus_rao_pa_per_m is not None
    station_stress_raos: dict[str, np.ndarray] = {}
    for st in model.stations:
        ni = st.node_index
        hp = fd.axial_stress_outer_plus_rao_pa_per_m[:, ni] * model.pipe.scf
        hm = fd.axial_stress_outer_minus_rao_pa_per_m[:, ni] * model.pipe.scf
        station_stress_raos[st.name] = hp if float(np.max(np.abs(hp))) >= float(np.max(np.abs(hm))) else hm

    return DynamicCaseOutput(
        riser_type=riser_type,
        load_case=ctx.load_case,
        site=ctx.site,
        computed=True,
        reason="",
        rows=tuple(out_rows),
        modal=modal,
        fd_extreme=fd,
        fatigue=fat_res,
        wall_time_s=time.perf_counter() - t0,
        station_stress_raos_pa_per_m=station_stress_raos,
    )


def run_dynamic_frame(
    types: Iterable[str] | None = None,
    load_cases: Iterable[str] | None = None,
    site: str | None = None,
    factors: Mapping[str, float] | None = None,
    **kwargs,
) -> list[ResultRow]:
    """Run frequency-domain dynamics over selected riser types and load cases, returning ``ResultRow`` list."""
    cat = catalogue()
    wanted = list(types) if types is not None else list(TYPE_IDS)
    unknown = [t for t in wanted if t not in TYPE_IDS]
    if unknown or not wanted:
        raise ValueError(f"unknown riser types {unknown or wanted}; known: {', '.join(TYPE_IDS)}")
    cases = list(load_cases) if load_cases is not None else [c["id"] for c in cat["load_cases"]]
    out: list[ResultRow] = []
    for kind in (t.id for t in TYPES if t.id in wanted):
        for case_id in cases:
            res = run_dynamic_case(kind, case_id, site_id=site, factors=factors, **kwargs)
            out.extend(res.rows)
    return out
