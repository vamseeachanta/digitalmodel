"""
Capacity Verification

Member capacity checks for combined loading including:
- Tension capacity
- Combined axial and bending: a linear screen, or opt-in EC3 6.3.3 Annex B
"""

from sys import float_info
from typing import Optional

from digitalmodel.common import validate as _v
from digitalmodel.common.limits import within_limit
from .models import MaterialProperties, CapacityResult
from .stress_calculator import StressCalculator
from .buckling import PlateBucklingAnalyzer, ColumnBucklingAnalyzer
from digitalmodel.codes import EUROCODE_3

# #6564: check_combined_loading uses chi = min(N_cr/N_Rk, 1) and a linear sum,
# not the EN 1993-1-1 buckling curves (6.3.1.2) or interaction factors (6.3.3).
COMBINED_SCREEN_REFERENCE = (
    f"Simplified screen after {EUROCODE_3.label}; "
    "not clauses 6.3.1.2 and 6.3.3"
)
# #6740: with buckling curves given, chi follows 6.3.1.2; the sum stays linear.
COMBINED_CURVE_REFERENCE = (
    f"Screen after {EUROCODE_3.label}: chi per clause 6.3.1.2, "
    "linear sum, not the clause 6.3.3 interaction"
)
# #6740: interaction="annex_b" applies 6.3.3 Eqs. 6.61 and 6.62 with Annex B
# Table B.1 factors (class 1 and 2, chi_LT = 1) and the 6.2.1(7) linear
# cross-section sum. Clause numbers are assumed.
COMBINED_INTERACTION_REFERENCE = (
    f"{EUROCODE_3.label}: chi per clause 6.3.1.2, clause 6.3.3 Eqs. 6.61 "
    "and 6.62 with Annex B Table B.1 factors (chi_LT = 1, class 1 and 2), "
    "and the clause 6.2.1(7) linear cross-section sum"
)
_SECTIONS = ("I", "RHS")


class MemberCapacityChecker:
    """
    Check member capacity for combined loading.
    """

    def __init__(self, material: MaterialProperties):
        self.material = material
        self.stress_calc = StressCalculator(material)
        self.plate_buckling = PlateBucklingAnalyzer(material)
        self.column_buckling = ColumnBucklingAnalyzer(material)

    def check_tension_member(
        self,
        axial_force: float,
        area_gross: float,
        area_net: float,
        gamma_m0: float = 1.0,
        gamma_m2: float = 1.25
    ) -> CapacityResult:
        """
        Check tension capacity per EC3.

        Args:
            axial_force: Applied tension (N)
            area_gross: Gross area (mm²)
            area_net: Net area at connections (mm²)
            gamma_m0: Material factor (yield)
            gamma_m2: Material factor (ultimate)

        Returns:
            CapacityResult
        """
        axial_force = _v.non_negative("axial_force", axial_force)
        area_gross = _v.positive("area_gross", area_gross)
        area_net = _v.positive("area_net", area_net)
        if area_net > area_gross:
            raise ValueError("area_net cannot exceed area_gross")
        gamma_m0 = _v.positive("gamma_m0", gamma_m0)
        gamma_m2 = _v.positive("gamma_m2", gamma_m2)

        # Plastic capacity
        N_pl = area_gross * self.material.yield_strength / gamma_m0

        # Ultimate capacity at net section
        N_u = 0.9 * area_net * self.material.ultimate_strength / gamma_m2

        # Governing capacity
        N_Rd = min(N_pl, N_u)
        governing = "plastic" if N_pl <= N_u else "net_section"

        util = axial_force / N_Rd if N_Rd > 0 else float('inf')

        return CapacityResult(
            capacity=N_Rd,
            demand=axial_force,
            utilization=util,
            governing_mode=governing,
            passes=within_limit(util, 1.0),
            details={'N_pl': N_pl, 'N_u': N_u},
            code_reference=EUROCODE_3.label,
        )

    def check_combined_loading(
        self,
        N: float,
        M_y: float,
        M_z: float,
        area: float,
        W_pl_y: float,
        W_pl_z: float,
        N_cr_y: float,
        N_cr_z: float,
        gamma_m1: float = 1.0,
        *,
        buckling_curve_y: Optional[str] = None,
        buckling_curve_z: Optional[str] = None,
        interaction: Optional[str] = None,
        section: str = "I",
        C_my: float = 1.0,
        C_mz: float = 1.0,
        gamma_m0: float = 1.0,
    ) -> CapacityResult:
        """
        Screen a member under combined axial and bending (simplified).

        With interaction=None and both buckling curves (EN 1993-1-1 Table 6.2
        curve per axis: "a0", "a", "b", "c" or "d") chi is the 6.3.1.2
        reduction min(chi_y, chi_z), lambda_bar = sqrt(N_Rk / N_cr), and the
        result carries COMBINED_CURVE_REFERENCE. No slenderness or N / N_cr
        waiver of buckling is applied (assumed: EN 1993-1-1 6.3.1.2(4) lets
        buckling be ignored for N / N_cr <= 0.04; that paragraph and threshold
        are not checked against a published copy). The sum stays linear,
        without the 6.3.3 interaction factors. Without the curves the Euler screen below
        is used.

        With interaction="annex_b" (needs both curves), evaluate 6.3.3
        Eqs. 6.61 and 6.62 with the Annex B Table B.1 factors
        for class 1 and 2 members not susceptible to torsional deformation
        (chi_LT = 1, delta M = 0): n_i = N / (chi_i N_Rk / gamma_m1),
        k_yy = C_my (1 + min(lambda_bar_y - 0.2, 0.8) n_y), k_zz = C_mz (1 +
        min(2 lambda_bar_z - 0.6, 1.4) n_z) for section "I" or C_mz (1 +
        min(lambda_bar_z - 0.2, 0.8) n_z) for "RHS", k_yz = 0.6 k_zz and
        k_zy = 0.6 k_yy. C_my and C_mz (Table B.3) are given by the caller,
        in [0.4, 1.0]. The result also carries the 6.2.1(7) cross-section
        sum N / N_pl,Rd + |M_y| / M_pl,y,Rd + |M_z| / M_pl,z,Rd with
        resistances A f_y / gamma_m0 and W_pl f_y / gamma_m0
        (details["cross_section_6_2"]), and the utilization is the largest
        of Eq. 6.61, Eq. 6.62, that sum and the axial buckling ratio.
        The axial check prevents a negative interaction term from masking
        overload. Shear is not an input.
        Clause, equation and table numbers are assumed: not checked against
        a published copy.

        Without curves this is not the EN 1993-1-1 member check. chi is the Euler ratio
        min(N_cr / N_Rk, 1), not a 6.3.1.2 buckling curve, and the three
        ratios are summed linearly without the 6.3.3 interaction factors.
        At a relative slenderness of 1.8134 the screen's chi is 0.3041 where
        curve b gives 0.2488, so it is not a bound on the code check.
        The result carries COMBINED_SCREEN_REFERENCE, not the EC3 label.

        Args:
            N: Axial force (N, positive = compression)
            M_y: Moment about y-axis (N·mm)
            M_z: Moment about z-axis (N·mm)
            area: Cross-sectional area (mm²)
            W_pl_y: Plastic section modulus y (mm³)
            W_pl_z: Plastic section modulus z (mm³)
            N_cr_y: Critical buckling load y (N)
            N_cr_z: Critical buckling load z (N)
            gamma_m1: Material factor
            buckling_curve_y, buckling_curve_z: Buckling curves (text); give
                both or neither.
            interaction: None (linear sum) or "annex_b".
            section: "I" (I or H section) or "RHS" (hollow section).
            C_my, C_mz: Equivalent uniform moment factors, in [0.4, 1.0].
            gamma_m0: Cross-section material factor, finite and > 0.
            section, C_my, C_mz and gamma_m0 act only with
            interaction="annex_b"; a value other than the default on another
            route is refused (ValueError).

        Accepted inputs: N finite and >= 0 (compression or zero; N = 0 is
        pure bending); M_y and M_z finite, either sign; area, W_pl_y,
        W_pl_z, N_cr_y, N_cr_z and gamma_m1 finite and > 0. Python or NumPy
        real scalars; a Decimal is also accepted. The design resistances
        chi N_Rk / gamma_m1 and W_pl fy / gamma_m1 must come out finite
        and > 0. Subnormal resistances are refused because rounding can
        mask overload. Annex B also requires finite per-axis resistances,
        interaction results and cross-section utilization.

        Tension (N < 0) is refused: the screen has no tension-plus-bending
        check. Use check_tension_member, which takes tension as a positive
        force.

        Returns:
            CapacityResult

        Raises:
            TypeError: an input is not a real scalar (None, bool, complex,
                text, timedelta, masked).
            ValueError: an input is NaN, infinite or out of range; N < 0
                (tension: this screen has no tension-plus-bending check, use
                check_tension_member); a design resistance is zero or
                infinite; only one buckling curve is given; or a curve is not
                one of a0, a, b, c, d (a non-text curve is a TypeError, also
                when the other curve is None).
        """
        raw_N = N
        N = _v.finite("N", N)
        M_y = _v.finite("M_y", M_y)
        M_z = _v.finite("M_z", M_z)
        area = _v.positive("area", area)
        W_pl_y = _v.positive("W_pl_y", W_pl_y)
        W_pl_z = _v.positive("W_pl_z", W_pl_z)
        N_cr_y = _v.positive("N_cr_y", N_cr_y)
        N_cr_z = _v.positive("N_cr_z", N_cr_z)
        gamma_m1 = _v.positive("gamma_m1", gamma_m1)
        # #6926: tension used to set util_N = 0 and could pass a member far
        # above yield. The screen covers compression only, so refuse it.
        if raw_N < 0:  # A negative Decimal can round to -0.0.
            raise ValueError(
                f"N must be >= 0 (compression positive), got {raw_N!r}; tension is "
                "not covered by this screen, use check_tension_member with the tension "
                "as a positive force"
            )
        for name, curve in (("buckling_curve_y", buckling_curve_y),
                            ("buckling_curve_z", buckling_curve_z)):
            if curve is not None and not isinstance(curve, str):
                raise TypeError(f"{name} must be text (a0, a, b, c or d), got {curve!r}")
        if (buckling_curve_y is None) != (buckling_curve_z is None):
            raise ValueError("give both buckling_curve_y and buckling_curve_z, or neither")
        if interaction is not None:
            if not isinstance(interaction, str):
                raise TypeError(f"interaction must be None or 'annex_b', got {interaction!r}")
            if interaction != "annex_b":
                raise ValueError(f"interaction must be None or 'annex_b', got {interaction!r}")
            if buckling_curve_y is None:
                raise ValueError("interaction='annex_b' needs both buckling curves")
        if not isinstance(section, str):
            raise TypeError(f"section must be 'I' or 'RHS', got {section!r}")
        if section not in _SECTIONS:
            raise ValueError(f"section must be 'I' or 'RHS', got {section!r}")
        C_my = _v.in_range("C_my", C_my, 0.4, 1.0)
        C_mz = _v.in_range("C_mz", C_mz, 0.4, 1.0)
        gamma_m0 = _v.positive("gamma_m0", gamma_m0)
        if interaction is None:
            unused = [name for name, value, default in (
                ("section", section, "I"), ("C_my", C_my, 1.0),
                ("C_mz", C_mz, 1.0), ("gamma_m0", gamma_m0, 1.0))
                if value != default]
            if unused:
                raise ValueError(
                    f"{', '.join(unused)} act only with interaction='annex_b'; "
                    "leave them at their defaults on the other routes")
        fy = _v.positive("material.yield_strength", self.material.yield_strength)

        # Capacities
        N_Rk = area * fy
        M_y_Rk = W_pl_y * fy
        M_z_Rk = W_pl_z * fy

        # Rounding a subnormal resistance upward can turn overload into equality.
        if min(N_Rk, M_y_Rk, M_z_Rk) < float_info.min:
            raise ValueError("characteristic resistance underflow")

        # Reduction factors
        details = {}
        if buckling_curve_y is None:
            chi = min(N_cr_y / N_Rk, N_cr_z / N_Rk, 1.0)
            reference = COMBINED_SCREEN_REFERENCE
        else:
            column = ColumnBucklingAnalyzer(self.material)
            lam_y = (N_Rk / N_cr_y) ** 0.5
            lam_z = (N_Rk / N_cr_z) ** 0.5
            try:
                chi_y = column.reduction_factor(lam_y, str(buckling_curve_y))
                chi_z = column.reduction_factor(lam_z, str(buckling_curve_z))
            except OverflowError as exc:
                raise ValueError("area and N_cr_y or N_cr_z overflow the buckling curve") from exc
            chi = float(min(chi_y, chi_z))
            details = {'lambda_bar_y': lam_y, 'lambda_bar_z': lam_z,
                       'chi_y': float(chi_y), 'chi_z': float(chi_z)}
            reference = COMBINED_CURVE_REFERENCE

        # #6926: a subnormal N_cr or gamma_m1 gave chi = 0 (ZeroDivisionError)
        # or an infinite resistance (utilization 0, PASS).
        N_Rd = _v.positive("design axial resistance chi*N_Rk/gamma_m1", chi * N_Rk / gamma_m1)
        M_y_Rd = _v.positive("design bending resistance M_y_Rk/gamma_m1", M_y_Rk / gamma_m1)
        M_z_Rd = _v.positive("design bending resistance M_z_Rk/gamma_m1", M_z_Rk / gamma_m1)

        if min(N_Rd, M_y_Rd, M_z_Rd) < float_info.min:
            raise ValueError("member design resistance underflow")

        # Interaction check (simplified)
        util_N = N / N_Rd
        # #3311 F2: a hogging (negative) moment subtracted from the
        # utilization; bending capacity is symmetric, so use the magnitude.
        util_My = abs(M_y) / M_y_Rd
        util_Mz = abs(M_z) / M_z_Rd

        # Combined utilization (simplified linear)
        util_combined = util_N + util_My + util_Mz
        mode = "combined"
        if interaction == "annex_b":
            # The weaker axis alone cannot establish that both resistances are finite.
            n_y = N / _v.positive("y buckling resistance", float(chi_y) * N_Rk / gamma_m1)
            n_z = N / _v.positive("z buckling resistance", float(chi_z) * N_Rk / gamma_m1)
            k_yy = C_my * (1 + min(lam_y - 0.2, 0.8) * n_y)
            if section == "I":
                k_zz = C_mz * (1 + min(2 * lam_z - 0.6, 1.4) * n_z)
            else:
                k_zz = C_mz * (1 + min(lam_z - 0.2, 0.8) * n_z)
            eq_61 = n_y + k_yy * util_My + 0.6 * k_zz * util_Mz
            eq_62 = n_z + 0.6 * k_yy * util_My + k_zz * util_Mz
            # Review round 2: with C_m < 1 Eqs. 6.61/6.62 fall below
            # |M|/M_Rd and passed a member at 2.4 M_pl; add the 6.2.1(7)
            # linear cross-section sum with gamma_m0.
            N_pl_Rd = _v.positive("cross-section resistance A*f_y/gamma_m0",
                                  N_Rk / gamma_m0)
            M_pl_y_Rd = _v.positive("cross-section resistance W_pl_y*f_y/gamma_m0",
                                    M_y_Rk / gamma_m0)
            M_pl_z_Rd = _v.positive("cross-section resistance W_pl_z*f_y/gamma_m0",
                                    M_z_Rk / gamma_m0)
            if min(N_pl_Rd, M_pl_y_Rd, M_pl_z_Rd) < float_info.min:
                raise ValueError("cross-section resistance underflow")
            cs_62 = N / N_pl_Rd + abs(M_y) / M_pl_y_Rd + abs(M_z) / M_pl_z_Rd
            # Above the axial limit a negative k can reduce both equations.
            # Keep the independent axial check and preserve the tie order.
            checks = {
                "eq_6_61": _v.finite("Eq. 6.61", eq_61),
                "eq_6_62": _v.finite("Eq. 6.62", eq_62),
                "cross_section_6_2": _v.finite("cross-section utilization", cs_62),
                "axial_buckling": util_N,
            }
            mode = max(checks, key=checks.__getitem__)
            util_combined = checks[mode]
            details.update({'k_yy': k_yy, 'k_zz': k_zz, 'k_yz': 0.6 * k_zz,
                            'k_zy': 0.6 * k_yy, 'eq_6_61': eq_61, 'eq_6_62': eq_62,
                            'cross_section_6_2': cs_62})
            reference = COMBINED_INTERACTION_REFERENCE

        return CapacityResult(
            capacity=N_Rd,
            demand=N,
            utilization=util_combined,
            governing_mode=mode,
            passes=within_limit(util_combined, 1.0),
            details={
                'util_N': util_N,
                'util_My': util_My,
                'util_Mz': util_Mz,
                'chi': chi,
                **details,
            },
            code_reference=reference,
        )
