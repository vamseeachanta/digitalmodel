"""
Mathematical formulations for passing ship force calculations.

Implements Wang's methodology for calculating hydrodynamic interaction forces
between passing vessels, including:
- Sectional area functions (S1, S2)
- Kernel functions (F, G)
- Force calculations (surge, sway, yaw)
- Finite depth corrections
"""

import math
import warnings

import numpy as np
from scipy import integrate
from typing import Tuple, Callable, Optional

#: Absolute and relative tolerance of the force double integrals.
_QUAD_EPS = 1e-4


def _require_finite(name: str, value, *, positive: bool = False,
                    non_negative: bool = False) -> float:
    """Return ``value`` as float or raise when it is non-finite or out of range."""
    if isinstance(value, bool) or not isinstance(value, (int, float, np.integer, np.floating)):
        raise TypeError(f"{name} must be a real number, got {type(value).__name__}")
    value = float(value)
    if not math.isfinite(value):
        raise ValueError(f"{name} must be finite, got {value}")
    if positive and value <= 0.0:
        raise ValueError(f"{name} must be positive, got {value}")
    if non_negative and value < 0.0:
        raise ValueError(f"{name} must be non-negative, got {value}")
    return value


def _parabolic_midship_area(beam, draft, cb, cm=None):
    """The integral of A_mid (1 - (2x/L)^2) is 2 L A_mid / 3."""
    if cb > 1:
        raise ValueError("Cb must be in (0, 1]")
    if cm is None:
        cm = 1.5 * cb
        if cm > 1:
            raise ValueError(
                "Cb > 2/3 is incompatible with a parabolic hull. "
                "Supply midship_coefficient for an independent area model."
            )
    elif not math.isclose(cb, 2 * cm / 3):
        warnings.warn(
            "The parabolic area distribution does not reproduce the block volume. "
            "Loads use the supplied midship coefficient.", stacklevel=3,
        )
    return beam * draft * cm


def _force_geometry(L, B, T, Cb, Cm, y, L1, A1, L2, A2):
    if L2 is not None and A2 is None:
        raise ValueError("A2 is required when L2 is supplied")
    if B is not None:
        beam = _require_finite("B", B, positive=True)
        if _require_finite("y", y, positive=True) <= beam:
            raise ValueError("y must exceed the combined half-beams")
    if L1 is None:
        L1 = L
        if A1 is None:
            if Cm is not None and not 0 < _require_finite("Cm", Cm) <= 1:
                raise ValueError("Cm must be in (0, 1]")
            A1 = _parabolic_midship_area(
                _require_finite("B", B, positive=True), _require_finite("T", T, positive=True),
                _require_finite("Cb", Cb, positive=True), Cm,
            )
    return L1, A1, L1 if L2 is None else L2, A1 if A2 is None else A2


def _validate_force_inputs(U, y, x, rho, L1, A1, L2, A2) -> None:
    """Reject inputs that would make the Wang integrals meaningless (PS-02)."""
    if U is None:
        raise ValueError("U is required, including for zero speed")
    _require_finite("U", U, non_negative=True)
    _require_finite("y", y, positive=True)
    _require_finite("x", x)
    _require_finite("rho", rho, positive=True)
    for name, value in (("L1", L1), ("A1", A1), ("L2", L2), ("A2", A2)):
        _require_finite(name, value, positive=True)


def _wang_double_integral(
    integrand, L1: float, L2: float, tolerance: float = _QUAD_EPS
) -> float:
    """Integrate over both hulls; raise when quadrature does not converge.

    The previous implementation returned 0.0 on any exception, which reported
    an integration failure as zero interaction load (PS-02). Integration
    warnings are raised as errors and the returned error estimate is checked
    against the requested tolerance.
    """
    tolerance = _require_finite("tolerance", tolerance, positive=True)
    with warnings.catch_warnings():
        warnings.simplefilter("error", integrate.IntegrationWarning)
        try:
            result, error = integrate.dblquad(
                integrand,
                -L2 / 2, L2 / 2,   # outer: xi over passing vessel
                -L1 / 2, L1 / 2,   # inner: eta over moored vessel
                epsabs=tolerance,
                epsrel=tolerance,
            )
        except integrate.IntegrationWarning as exc:
            raise ArithmeticError(
                f"passing-ship force integral did not converge: {exc}"
            ) from exc
    if not (math.isfinite(result) and math.isfinite(error)):
        raise ArithmeticError(
            f"passing-ship force integral is non-finite (result={result}, error={error})"
        )
    allowed = max(tolerance, tolerance * abs(result))
    if error > allowed:
        raise ArithmeticError(
            f"passing-ship force integral error estimate {error:.3e} exceeds "
            f"tolerance {allowed:.3e}"
        )
    return result


def _check_section_inputs(x: float, L: float, name: str = "L") -> None:
    """Refuse a NaN position or a non-positive or non-finite vessel length (#5364).

    ``x`` is a signed position from midship; a vessel length must be > 0.
    Kept to plain comparisons because it runs inside the force integrands.
    """
    if x != x:
        raise ValueError(f"x must be finite, got {x}")
    if not 0.0 < L < math.inf:
        raise ValueError(f"{name} must be finite and > 0, got {L}")


# Sectional Area Functions
def s1_function(x: float, L: float) -> float:
    """
    Calculate S1 sectional area function.
    
    S1(x) represents the longitudinal distribution of sectional area
    along the vessel length, normalized to unity at midship.
    
    Args:
        x: Longitudinal position from midship (-L/2 to L/2) [m]
        L: Vessel length [m]
    
    Returns:
        S1 value (0 to 1)
    """
    _check_section_inputs(x, L)
    if abs(x) > L/2:
        return 0.0
    
    # Parabolic distribution: S1 = 1 - (2x/L)^2
    return 1.0 - (2.0 * x / L) ** 2


def s2_function(x: float, L: float) -> float:
    """
    Calculate S2 sectional area function.
    
    S2(x) represents a modified sectional area distribution
    for yaw moment calculations.
    
    Args:
        x: Longitudinal position from midship (-L/2 to L/2) [m]
        L: Vessel length [m]
    
    Returns:
        S2 value
    """
    _check_section_inputs(x, L)
    if abs(x) > L/2:
        return 0.0
    
    # Modified parabolic distribution
    s1 = s1_function(x, L)
    return s1 * (2.0 * x / L)


def ds1_dx(x: float, L: float) -> float:
    """
    Calculate derivative of S1 with respect to x.
    
    Args:
        x: Longitudinal position from midship [m]
        L: Vessel length [m]
    
    Returns:
        dS1/dx value
    """
    _check_section_inputs(x, L)
    if abs(x) > L/2:
        return 0.0
    
    # d/dx[1 - (2x/L)^2] = -8x/L^2
    return -8.0 * x / (L ** 2)


def ds2_dx(x: float, L: float) -> float:
    """
    Calculate derivative of S2 with respect to x.
    
    Args:
        x: Longitudinal position from midship [m]
        L: Vessel length [m]
    
    Returns:
        dS2/dx value
    """
    _check_section_inputs(x, L)
    if abs(x) > L/2:
        return 0.0
    
    # Product rule: d/dx[S1 * 2x/L]
    s1 = s1_function(x, L)
    ds1 = ds1_dx(x, L)
    
    return ds1 * (2.0 * x / L) + s1 * (2.0 / L)


# Kernel Functions for Force Calculations
def f_kernel(xi: float, eta: float, x: float, y: float, L1: float, L2: float = None) -> float:
    """
    Calculate F kernel function for sway/yaw force integration.

    Uses sectional area derivatives dS1/dx for both vessels with 3D
    slender-body Green function (y/r^3).  Wang (1975) formulation.

    Args:
        xi: Position on passing vessel (vessel 2) [m]
        eta: Position on moored vessel (vessel 1) [m]
        x: Stagger distance between vessels [m]
        y: Lateral separation between vessels [m]
        L1: Moored vessel length [m]
        L2: Passing vessel length [m] (defaults to L1 if not given)

    Returns:
        F kernel value
    """
    if L2 is None:
        L2 = L1
    for name, value in (("xi", xi), ("eta", eta), ("x", x), ("y", y)):
        if value != value:
            raise ValueError(f"{name} must be finite, got {value}")
    for name, value in (("L1", L1), ("L2", L2)):
        if not 0.0 < value < math.inf:
            raise ValueError(f"{name} must be finite and > 0, got {value}")

    dx = (x + xi) - eta
    r_sq = dx**2 + y**2

    if r_sq < 1e-12:
        return 0.0

    r = np.sqrt(r_sq)
    ds1_xi = ds1_dx(xi, L2)   # passing vessel derivative
    ds1_eta = ds1_dx(eta, L1)  # moored vessel derivative

    return ds1_xi * ds1_eta * y / (r**3)


def g_kernel(xi: float, eta: float, x: float, y: float, L1: float, L2: float = None) -> float:
    """
    Calculate G kernel function for surge force integration.

    Uses derivatives dS1/dx for BOTH vessels, which ensures the surge
    integral is antisymmetric in stagger (zero at abeam, sign-reversal).
    Wang (1975) formulation with 3D slender-body Green function (dx/r^3).

    Args:
        xi: Position on passing vessel (vessel 2) [m]
        eta: Position on moored vessel (vessel 1) [m]
        x: Stagger distance between vessels [m]
        y: Lateral separation between vessels [m]
        L1: Moored vessel length [m]
        L2: Passing vessel length [m] (defaults to L1 if not given)

    Returns:
        G kernel value
    """
    if L2 is None:
        L2 = L1
    for name, value in (("xi", xi), ("eta", eta), ("x", x), ("y", y)):
        if value != value:
            raise ValueError(f"{name} must be finite, got {value}")
    for name, value in (("L1", L1), ("L2", L2)):
        if not 0.0 < value < math.inf:
            raise ValueError(f"{name} must be finite and > 0, got {value}")

    dx = (x + xi) - eta
    r_sq = dx**2 + y**2

    if r_sq < 1e-12:
        return 0.0

    r = np.sqrt(r_sq)
    ds1_xi = ds1_dx(xi, L2)   # passing vessel derivative
    ds1_eta = ds1_dx(eta, L1)  # moored vessel derivative

    return ds1_xi * ds1_eta * dx / (r**3)


# Force Calculations - Infinite Depth
def calculate_surge_force_infinite(
    L: float = None, B: float = None, T: float = None, Cb: float = None,
    U: Optional[float] = None, y: float = 1.0, x: float = 0.0, rho: float = 1025.0,
    *,
    Cm: Optional[float] = None,
    L1: float = None, A1: float = None,
    L2: float = None, A2: float = None,
    tolerance: float = _QUAD_EPS,
) -> float:
    """
    Calculate surge force on moored vessel (infinite depth).

    Accepts either legacy single-vessel params (L, B, T, Cb) for backward
    compatibility, or separate two-vessel params (L1, A1, L2, A2) for the
    correct Wang formulation.

    Args:
        L, B, T, Cb: Legacy single-vessel parameters (used when L1/L2 not given)
        Cm: Independent midship coefficient for the single hull [-].
        U: Required passing vessel velocity [m/s]
        y: Lateral separation [m]
        x: Stagger distance [m]
        rho: Water density [kg/m³]
        L1: Moored vessel length [m]
        A1: Moored vessel midship area [m²]
        L2: Passing vessel length [m]
        A2: Passing vessel midship area [m²]
        tolerance: Absolute and relative quadrature tolerance

    Returns:
        Surge force [N]
    """
    L1, A1, L2, A2 = _force_geometry(L, B, T, Cb, Cm, y, L1, A1, L2, A2)

    def integrand(eta, xi):
        return g_kernel(xi, eta, x, y, L1, L2)

    _validate_force_inputs(U, y, x, rho, L1, A1, L2, A2)
    result = _wang_double_integral(integrand, L1, L2, tolerance)

    force = (1 / (2 * math.pi)) * rho * U**2 * A1 * A2 * result
    return force


def calculate_sway_force_infinite(
    L: float = None, B: float = None, T: float = None, Cb: float = None,
    U: Optional[float] = None, y: float = 1.0, x: float = 0.0, rho: float = 1025.0,
    *,
    Cm: Optional[float] = None,
    L1: float = None, A1: float = None,
    L2: float = None, A2: float = None,
    tolerance: float = _QUAD_EPS,
) -> float:
    """
    Calculate sway force on moored vessel (infinite depth).

    Args:
        L, B, T, Cb: Legacy single-vessel parameters
        Cm: Independent midship coefficient for the single hull [-].
        U: Required passing vessel velocity [m/s]
        y: Lateral separation [m]
        x: Stagger distance [m]
        rho: Water density [kg/m³]
        L1: Moored vessel length [m]
        A1: Moored vessel midship area [m²]
        L2: Passing vessel length [m]
        A2: Passing vessel midship area [m²]
        tolerance: Absolute and relative quadrature tolerance

    Returns:
        Sway force [N]
    """
    L1, A1, L2, A2 = _force_geometry(L, B, T, Cb, Cm, y, L1, A1, L2, A2)

    def integrand(eta, xi):
        return f_kernel(xi, eta, x, y, L1, L2)

    _validate_force_inputs(U, y, x, rho, L1, A1, L2, A2)
    result = _wang_double_integral(integrand, L1, L2, tolerance)

    force = (1 / math.pi) * rho * U**2 * A1 * A2 * result
    return force


def calculate_yaw_moment_infinite(
    L: float = None, B: float = None, T: float = None, Cb: float = None,
    U: Optional[float] = None, y: float = 1.0, x: float = 0.0, rho: float = 1025.0,
    *,
    Cm: Optional[float] = None,
    L1: float = None, A1: float = None,
    L2: float = None, A2: float = None,
    tolerance: float = _QUAD_EPS,
) -> float:
    """
    Calculate yaw moment on moored vessel (infinite depth).

    Args:
        L, B, T, Cb: Legacy single-vessel parameters
        Cm: Independent midship coefficient for the single hull [-].
        U: Required passing vessel velocity [m/s]
        y: Lateral separation [m]
        x: Stagger distance [m]
        rho: Water density [kg/m³]
        L1: Moored vessel length [m]
        A1: Moored vessel midship area [m²]
        L2: Passing vessel length [m]
        A2: Passing vessel midship area [m²]
        tolerance: Absolute and relative quadrature tolerance

    Returns:
        Yaw moment [N·m]
    """
    L1, A1, L2, A2 = _force_geometry(L, B, T, Cb, Cm, y, L1, A1, L2, A2)

    def integrand(eta, xi):
        # Varyani et al. (2003), Eq. 2.6: derivative of eta S1(eta).
        dx = x + xi - eta
        slope = eta * ds1_dx(eta, L1) + s1_function(eta, L1)
        return slope * ds1_dx(xi, L2) * y / (dx**2 + y**2)**1.5

    _validate_force_inputs(U, y, x, rho, L1, A1, L2, A2)
    result = _wang_double_integral(integrand, L1, L2, tolerance)

    moment = (1 / math.pi) * rho * U**2 * A1 * A2 * result
    return moment


# Finite Depth Corrections
#: Status recorded on results that include the finite-depth factor below.
FINITE_DEPTH_CORRECTION_STATUS = "placeholder_unqualified"
FINITE_DEPTH_MODES = ("surge", "sway", "yaw")


def require_placeholder_accepted(accepted: bool, option: str) -> None:
    """Refuse a finite-depth load unless the placeholder factor is accepted (PS-04).

    ``option`` names the argument or setting that accepts it.
    """
    if accepted is not True:
        raise NotImplementedError(
            "finite water depth is not evaluated: the only depth factor in "
            "passing_ship is an uncited placeholder that understates the "
            "shallow-water increase. Use digitalmodel.hydrodynamics."
            "wang_passing_ship.wang_passing_forces(depth=...), which sums "
            f"Wang's images, or set {option}=True to obtain the placeholder value"
        )


def finite_depth_correction(
    h: float, T: float, L: float, y: float, mode: str = 'surge',
    *, accept_placeholder: bool = False, n_terms: int = 10,
) -> float:
    """
    Calculate finite water depth correction factor.
    
    Args:
        h: Water depth [m]
        T: Vessel draft [m]
        L: Vessel length [m]
        y: Lateral separation [m]
        mode: Force mode ('surge', 'sway', or 'yaw')
        accept_placeholder: must be True to obtain the factor (see Note)
        n_terms: number of harmonic terms in the sum
    
    Returns:
        Correction factor (multiply infinite depth force by this)

    Raises:
        NotImplementedError: unless ``accept_placeholder`` is True.
        ValueError: for non-finite or non-positive inputs, an unknown mode, or
            a water depth that does not exceed the draft (grounded hull).

    Note:
        This factor is an uncited placeholder (PS-04): the harmonic
        coefficients and the shallow-water multiplier have no published source
        or validity range, and the factor steps to 1.0 at h/T = 5. Results
        that use it are not a qualified finite-depth prediction. For two equal
        200 m x 300 m2 hulls at 60 m separation, 50 m stagger and h/T = 1.2 the
        factor on sway is 1.10; the image sum in ``wang_passing_ship`` gives 4.26.
    """
    h = _require_finite("h (water depth)", h, positive=True)
    T = _require_finite("T (draft)", T, positive=True)
    L = _require_finite("L (length)", L, positive=True)
    y = _require_finite("y (separation)", y, positive=True)
    if mode not in FINITE_DEPTH_MODES:
        raise ValueError(f"mode must be one of {FINITE_DEPTH_MODES}, got {mode!r}")
    if h <= T:
        raise ValueError(
            f"water depth h={h} m does not exceed draft T={T} m; "
            "the finite-depth correction is not defined for a grounded hull"
        )
    require_placeholder_accepted(accept_placeholder, "accept_placeholder")
    if isinstance(n_terms, bool) or not isinstance(n_terms, int) or n_terms < 1:
        raise ValueError(f"n_terms must be an integer of at least 1, got {n_terms!r}")

    # Depth ratio
    h_T = h / T
    
    # Deep water limit (no correction needed)
    if h_T > 5.0:
        return 1.0
    
    # Froude number based on depth
    Fr_h = 1.0 / np.sqrt(h / L)
    
    # Harmonic summation for finite depth
    # Simplified implementation - actual formulation from Wang's paper needed
    correction = 1.0
    
    for n in range(1, n_terms + 1):
        k_n = n * np.pi / h  # Wave number
        
        # Depth function
        depth_func = np.cosh(k_n * (h - T)) / np.cosh(k_n * h)
        
        # Lateral decay
        lateral_decay = np.exp(-k_n * y)
        
        # Mode-specific coefficient
        if mode == 'surge':
            mode_coeff = 1.0 / n
        elif mode == 'sway':
            mode_coeff = 1.0 / n**2
        else:  # yaw (mode validated above)
            mode_coeff = 1.0 / n**3
        
        # Add harmonic contribution
        correction += mode_coeff * depth_func * lateral_decay
    
    # Shallow water amplification
    shallow_factor = 1.0 + 0.5 * (1.0 - h_T / 1.5) if h_T < 1.5 else 1.0
    correction *= shallow_factor
    
    return correction


def calculate_forces_with_depth(
    vessel_params: dict,
    passing_params: dict,
    water_depth: Optional[float] = None,
    rho: float = 1025.0,
    *, accept_placeholder: bool = False,
) -> Tuple[float, float, float]:
    """
    Calculate all forces with optional finite depth correction.
    
    Args:
        vessel_params: Dictionary with L, B, T, Cb
        passing_params: Dictionary with U, y, x
        water_depth: Water depth [m], None for infinite depth
        rho: Water density [kg/m³]
        accept_placeholder: must be True for a finite ``water_depth``; the
            factor applied there is an uncited placeholder (PS-04)
    
    Returns:
        Tuple of (surge_force, sway_force, yaw_moment)

    Raises:
        NotImplementedError: for a finite depth unless ``accept_placeholder``.
    """
    if water_depth is not None:
        require_placeholder_accepted(accept_placeholder, "accept_placeholder")

    # Calculate infinite depth forces
    surge = calculate_surge_force_infinite(**vessel_params, **passing_params, rho=rho)
    sway = calculate_sway_force_infinite(**vessel_params, **passing_params, rho=rho)
    yaw = calculate_yaw_moment_infinite(**vessel_params, **passing_params, rho=rho)
    
    # Apply finite depth corrections if needed
    if water_depth is not None:
        surge_corr = finite_depth_correction(
            h=water_depth,
            T=vessel_params['T'],
            L=vessel_params['L'],
            y=passing_params['y'],
            mode='surge',
            accept_placeholder=True,
        )
        sway_corr = finite_depth_correction(
            h=water_depth,
            T=vessel_params['T'],
            L=vessel_params['L'],
            y=passing_params['y'],
            mode='sway',
            accept_placeholder=True,
        )
        yaw_corr = finite_depth_correction(
            h=water_depth,
            T=vessel_params['T'],
            L=vessel_params['L'],
            y=passing_params['y'],
            mode='yaw',
            accept_placeholder=True,
        )
        
        surge *= surge_corr
        sway *= sway_corr
        yaw *= yaw_corr
    
    return surge, sway, yaw