"""
Buckling Analysis

Implements:
- Plate buckling per DNV-RP-C201
- Column buckling per Eurocode 3
- Johnson-Ostenfeld inelastic correction
"""

import numpy as np

from digitalmodel.common import validate as _v
from digitalmodel.common.limits import within_limit
from .models import MaterialProperties, PlateGeometry, BucklingResult
from digitalmodel.codes import DNV_RP_C201, EUROCODE_3


def _require_gamma_m(gamma_m: float) -> float:
    """Return a finite positive material factor; refuse bool, zero and negative.

    A negative gamma_m made the utilisation negative and a zero one made the
    capacity infinite: both reported a pass.
    """
    return _v.positive("gamma_m", gamma_m)


def shear_yield_stress(fy: float) -> float:
    """Shear yield stress ``tau_y = fy / sqrt(3)`` (von Mises)."""
    return fy / np.sqrt(3.0)


def johnson_ostenfeld(stress_e: float, reference: float) -> float:
    """Johnson-Ostenfeld inelastic correction against a yield ``reference``.

    Elastic when ``stress_e <= 0.5 * reference``; otherwise
    ``reference * (1 - reference / (4 * stress_e))``. Pass ``fy`` for normal
    stress and :func:`shear_yield_stress` for shear.
    """
    if stress_e <= 0.5 * reference:
        return stress_e
    return reference * (1 - reference / (4 * stress_e))


class PlateBucklingAnalyzer:
    """
    Plate buckling analysis per DNV-RP-C201.
    """

    def __init__(self, material: MaterialProperties):
        self.material = material
        self.E = material.youngs_modulus
        self.nu = material.poissons_ratio
        self.fy = material.yield_strength

    def elastic_buckling_stress(
        self,
        plate: PlateGeometry,
        boundary_conditions: str = "simply_supported"
    ) -> float:
        """
        Calculate elastic buckling stress.

        sigma_e = k pi^2 E / (12 (1 - nu^2)) (t/b)^2, simply supported, uniform
        compression parallel to the length a. k = (a/b + b/a)^2 for a/b < 1
        (one half-wave); k = 4 for a/b >= 1, the lower bound of the classical
        minimum over half-waves, exact at integer a/b and below it between
        integers (see plate_capacity.classical_elastic_buckling).

        Args:
            plate: Plate geometry
            boundary_conditions: Only "simply_supported" is supported (default).

        Returns:
            Elastic buckling stress (MPa)

        Raises:
            ValueError: If boundary_conditions is not "simply_supported".
        """
        if boundary_conditions != "simply_supported":
            raise ValueError(
                "Unsupported boundary_conditions: only 'simply_supported' is supported"
            )

        a = plate.length
        b = plate.width
        t = plate.thickness

        # Aspect ratio
        alpha = a / b

        # Buckling coefficient (simply supported, uniform compression)
        if alpha < 1:
            k = (alpha + 1/alpha)**2
        else:
            k = 4.0

        # Elastic buckling stress
        sigma_e = k * np.pi**2 * self.E / (12 * (1 - self.nu**2)) * (t / b)**2

        return sigma_e

    def reduced_slenderness(
        self,
        plate: PlateGeometry
    ) -> float:
        """
        Calculate reduced slenderness parameter.

        Args:
            plate: Plate geometry

        Returns:
            Reduced slenderness (lambda_p)
        """
        sigma_e = self.elastic_buckling_stress(plate)
        return np.sqrt(self.fy / sigma_e)

    def johnson_ostenfeld(
        self,
        sigma_e: float
    ) -> float:
        """
        Apply Johnson-Ostenfeld correction for inelastic buckling.

        Args:
            sigma_e: Elastic buckling stress

        Returns:
            Critical buckling stress
        """
        _v.finite("sigma_e", sigma_e)  # #6291: NaN returned NaN
        return johnson_ostenfeld(sigma_e, self.fy)

    def johnson_ostenfeld_shear(
        self,
        tau_e: float
    ) -> float:
        """
        Johnson-Ostenfeld correction for an elastic *shear* buckling stress.

        The reference is the shear yield stress ``tau_y = fy / sqrt(3)``
        (von Mises), not ``fy``: ABS Rules for Building and Classing Steel
        Vessels (2013), Part 3, 3-2-A4/5.3 (``tau_F = sigma_F / sqrt(3)``,
        both branches). DNV CN 30.1 (July 1995) Sec. 3 is assumed to give the
        same form; not confirmed against the publisher's text. The result never
        exceeds ``tau_y``. Every shear-buckling path uses this one helper (#5788).

        Args:
            tau_e: Elastic shear buckling stress

        Returns:
            Critical shear buckling stress
        """
        return johnson_ostenfeld(tau_e, shear_yield_stress(self.fy))

    def check_plate_buckling(
        self,
        plate: PlateGeometry,
        sigma_x: float,
        sigma_y: float = 0.0,
        tau: float = 0.0,
        gamma_m: float = 1.15
    ) -> BucklingResult:
        """
        Check plate buckling under longitudinal compression and shear.

        utilization = sigma_x / (sigma_cr_x / gamma_m) + (tau / (tau_cr / gamma_m))**2

        Transverse stress is not evaluated: no biaxial interaction is
        implemented, so ``sigma_y`` does not enter the utilization. A nonzero
        ``sigma_y`` is reported in ``BucklingResult.not_evaluated`` as
        ``("sigma_y",)``; plate buckling under that load is not established
        (#6739).

        Args:
            plate: Plate geometry
            sigma_x: Compressive stress in x (MPa, positive = compression);
                real, finite and nonnegative
            sigma_y: Transverse stress (MPa); real and finite; not evaluated
            tau: Shear stress (MPa); real and finite
            gamma_m: Material factor; real, finite and > 0

        Bool, NumPy bool, None, NaN, infinity, complex, text and masked
        values are refused for every stress input.

        Returns:
            BucklingResult with utilization and not_evaluated
        """
        sigma_x = _v.non_negative("sigma_x", sigma_x)
        sigma_y = _v.finite("sigma_y", sigma_y)
        tau = _v.finite("tau", tau)
        _require_gamma_m(gamma_m)
        # Calculate individual buckling stresses
        b = plate.width
        t = plate.thickness

        # Compressive buckling
        sigma_e_x = self.elastic_buckling_stress(plate)
        sigma_cr_x = self.johnson_ostenfeld(sigma_e_x)

        # Shear buckling: classical k_tau with both a/b branches (short side
        # rule); 5.34 + 4 (b/a)^2 alone holds only for a >= b.
        from .girder_web_frame import web_shear_buckling_coefficient

        k_tau = web_shear_buckling_coefficient(b, plate.length)
        tau_e = k_tau * np.pi**2 * self.E / (12 * (1 - self.nu**2)) * (t / b)**2
        tau_cr = self.johnson_ostenfeld_shear(tau_e)

        # Combined check (interaction formula)
        util_x = sigma_x / (sigma_cr_x / gamma_m) if sigma_cr_x > 0 else 0
        util_tau = (tau / (tau_cr / gamma_m))**2 if tau_cr > 0 else 0

        total_util = util_x + util_tau
        # Proportional loading reaches unity at a*factor + b*factor**2 = 1.
        denominator = util_x + np.hypot(util_x, 2 * np.sqrt(util_tau))

        return BucklingResult(
            critical_stress=sigma_cr_x,
            applied_stress=sigma_x,
            utilization=total_util,
            safety_factor=2 / denominator if denominator > 0 else float('inf'),
            mode="plate_buckling",
            passes=within_limit(total_util, 1.0),
            code_reference=DNV_RP_C201.label,
            not_evaluated=("sigma_y",) if sigma_y != 0 else (),
        )


class ColumnBucklingAnalyzer:
    """
    Column buckling analysis per Eurocode 3.
    """

    def __init__(self, material: MaterialProperties):
        self.material = material
        self.E = material.youngs_modulus
        self.fy = material.yield_strength

    def euler_buckling_load(
        self,
        I: float,
        L_eff: float
    ) -> float:
        """
        Calculate Euler critical buckling load.

        Args:
            I: Moment of inertia (mm⁴)
            L_eff: Effective length (mm)

        Returns:
            Critical load (N)
        """
        I = _v.positive("I", I)
        L_eff = _v.positive("L_eff", L_eff)
        return np.pi**2 * self.E * I / L_eff**2

    def slenderness_ratio(
        self,
        L_eff: float,
        r: float
    ) -> float:
        """
        Calculate slenderness ratio.

        Args:
            L_eff: Effective length (mm)
            r: Radius of gyration (mm)

        Returns:
            Slenderness ratio
        """
        return L_eff / r

    def reduction_factor(
        self,
        lambda_bar: float,
        buckling_curve: str = "b"
    ) -> float:
        """
        Calculate buckling reduction factor per EC3.

        Args:
            lambda_bar: Non-dimensional slenderness
            buckling_curve: EC3 buckling curve (a0, a, b, c, d)

        Returns:
            Reduction factor chi
        """
        # Imperfection factors
        alpha_dict = {
            "a0": 0.13,
            "a": 0.21,
            "b": 0.34,
            "c": 0.49,
            "d": 0.76
        }
        if buckling_curve not in alpha_dict:
            # An unknown key used to fall back to curve "b" silently.
            raise ValueError(
                f"buckling_curve must be one of {', '.join(alpha_dict)}, got {buckling_curve!r}"
            )
        alpha = alpha_dict[buckling_curve]
        _v.finite("lambda_bar", lambda_bar)  # #6291: NaN returned NaN

        # Calculate reduction factor
        phi = 0.5 * (1 + alpha * (lambda_bar - 0.2) + lambda_bar**2)

        # Avoid taking sqrt of negative number
        if phi**2 < lambda_bar**2:
            return 0.0

        chi = 1 / (phi + np.sqrt(phi**2 - lambda_bar**2))

        return min(chi, 1.0)

    def check_column_buckling(
        self,
        axial_force: float,
        area: float,
        I_min: float,
        L_eff: float,
        buckling_curve: str = "b",
        gamma_m: float = 1.0
    ) -> BucklingResult:
        """
        Check column buckling capacity.

        Args:
            axial_force: Applied axial force (N)
            area: Cross-sectional area (mm²)
            I_min: Minimum moment of inertia (mm⁴)
            L_eff: Effective length (mm)
            buckling_curve: EC3 curve
            gamma_m: Material factor

        Returns:
            BucklingResult
        """
        axial_force = _v.finite("axial_force", axial_force)
        area = _v.positive("area", area)
        _v.positive("I_min", I_min)
        # Zero is a stub column at the squash load; negative made lambda_bar
        # negative and reported a pass.
        _v.non_negative("L_eff", L_eff)
        _require_gamma_m(gamma_m)

        # Calculate slenderness
        r = np.sqrt(I_min / area)
        lambda_1 = np.pi * np.sqrt(self.E / self.fy)
        lambda_bar = (L_eff / r) / lambda_1

        # Get reduction factor
        chi = self.reduction_factor(lambda_bar, buckling_curve)

        # Design capacity
        N_cr = chi * area * self.fy / gamma_m

        # Utilization
        util = axial_force / N_cr if N_cr > 0 else float('inf')

        return BucklingResult(
            critical_stress=chi * self.fy / gamma_m,
            applied_stress=axial_force / area,
            utilization=util,
            safety_factor=1 / util if util > 0 else float('inf'),
            mode="column_buckling",
            passes=within_limit(util, 1.0),
            code_reference=EUROCODE_3.label,
        )
