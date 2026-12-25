"""DNV-ST-F101 wall thickness design code implementation."""

# ABOUTME: DNV-ST-F101 / DNV-OS-F101 (2013-checked) pipeline design code strategy
# ABOUTME: Extracts burst, collapse, propagation, combined loading checks from monolithic analyzer

import math
import logging
import warnings
from typing import Dict, List, Optional, Tuple

from digitalmodel.citations.edition_evidence import EditionLabelWarning
from digitalmodel.code_checks.dnv_os_f101 import (
    PropagationValidityWarning,
    propagation_d_over_t_in_range,
    warn_propagation_d_over_t,
)

from digitalmodel.structural.analysis.wall_thickness import (
    CodeEdition,
    DesignCode,
    DesignFactors,
    DesignLoads,
    PipeGeometry,
    PipeMaterial,
)
from .base import register_code

logger = logging.getLogger(__name__)

# Edition-keyed design parameters for DNV-ST-F101 / DNV-OS-F101.
#
# The factors were checked against DNV-OS-F101 (October 2013) only (#1588):
# Table 5-3 holds both safety class resistance factor rows, one for pressure
# containment and one for the other limit states, and the checks below take
# each limit state's row from DesignFactors (wall_thickness.py). Evidence:
# tests/structural/analysis/wall_thickness_codes/test_low_class_system_pressure_test.py,
# test_collapse_code_values_5141.py and tests/subsea/pipeline/test_pipeline_pressure.py.
# DNV-OS-F101 2007/2010 and DNV-ST-F101 2017/2021 were not checked.
#
# Keys 2007 and 2021 are kept so existing callers keep working; they warn and
# run as the 2013 edition (LEGACY_EDITIONS). Their numbers are unchanged:
#   2007 holds the row for the other limit states of the 2013 Table 5-3 under
#        "gamma_SC"; it is not another edition.
#   2021 holds the pressure-containment row of the same 2013 table.
CHECKED_EDITION = 2013

#: DNV-OS-F101, January 2000, amended October 2005 (#5704). Read from the public
#: copy at rules.dnv.com/docs/pdf/DNVPM/codes/docs/2005-10/OS-F101.pdf, page images:
#: alpha_U Table 5-1 (p. 33); gamma_m Table 5-4 and gamma_SC Table 5-5 (p. 37);
#: containment Eqs. 5.14-5.17 on t1 (p. 38), the same form as 2013; system collapse
#: Sec. 5 D504, Eq. 5.22 (p. 38): p_e <= p_c / (1.1 gamma_m gamma_SC), with p_c on
#: t2 (Eqs. 5.18-5.20; t2 = t - t_corr, C 300 Eq. 5.8, p. 35); ovality f_0 not below
#: 0.005 (Eq. 5.21); propagation Sec. 5 D510 (p. 39): p_e <= p_pr / (gamma_m gamma_SC),
#: the same form as 2013.
EDITION_2005 = 2005

EDITION_FACTORS: Dict[int, Dict] = {
    EDITION_2005: {
        "f_y": 0.96,       # alpha_U, Table 5-1 (normal)
        "f_u": 0.96,
        "f_0": 0.005,      # Eq. 5.21 lower limit
        "gamma_m": 1.15,   # Table 5-4, SLS/ULS/ALS
        "gamma_SC": {      # Table 5-5, pressure containment
            "low": 1.046,
            "medium": 1.138,
            "high": 1.308,
        },
        "gamma_SC_other": {  # Table 5-5, other
            "low": 1.04,
            "medium": 1.14,
            "high": 1.26,
        },
        "collapse_wall": "t2",      # Eqs. 5.18-5.20 on t2
        "collapse_divisor": 1.1,    # D504, Eq. 5.22
    },
    2013: {
        "f_y": 0.96,       # Material strength factor for SMYS
        "f_u": 0.96,       # Material strength factor for SMTS
        "f_0": 0.005,      # Default ovality (D_max-D_min)/D
        "gamma_m": 1.15,   # Material resistance factor
        "gamma_SC": {      # Table 5-3, pressure containment
            "low": 1.046,
            "medium": 1.138,
            "high": 1.308,
        },
        "gamma_SC_other": {  # Table 5-3, other limit states
            "low": 1.04,
            "medium": 1.14,
            "high": 1.26,
        },
    },
    2007: {
        "f_y": 0.96,
        "f_u": 0.96,
        "f_0": 0.005,
        "gamma_m": 1.15,
        "gamma_SC": {
            "low": 1.04,
            "medium": 1.14,
            "high": 1.26,
        },
    },
    2021: {
        "f_y": 0.96,
        "f_u": 0.96,
        "f_0": 0.005,
        "gamma_m": 1.15,
        "gamma_SC": {
            "low": 1.046,
            "medium": 1.138,
            "high": 1.308,
        },
    },
}

#: What each legacy edition key really is. The strategy warns and labels the
#: result with the checked edition.
LEGACY_EDITIONS: Dict[int, str] = {
    2007: (
        "DNV-ST-F101 edition=2007 is not a separate edition: its gamma_SC set "
        "(1.04/1.14/1.26) is the row for the other limit states of DNV-OS-F101 "
        "(October 2013) Table 5-3. The checks use the 2013 factors and are "
        "labelled DNV-OS-F101 (2013); the 2007 edition was not checked."
    ),
    2021: (
        "DNV-ST-F101 edition=2021: the factors were checked against DNV-OS-F101 "
        "(October 2013) only; its gamma_SC set (1.046/1.138/1.308) is the "
        "pressure-containment row of the 2013 Table 5-3. The checks are "
        "labelled DNV-OS-F101 (2013); DNV-ST-F101 (2021) was not checked."
    ),
}

_CHECKED_METADATA = CodeEdition(DesignCode.DNV_ST_F101, CHECKED_EDITION, "DNV-OS-F101")

#: Label metadata by edition key; the legacy keys carry the checked edition.
EDITION_METADATA: Dict[int, CodeEdition] = {
    CHECKED_EDITION: _CHECKED_METADATA,
    EDITION_2005: CodeEdition(DesignCode.DNV_ST_F101, EDITION_2005, "DNV-OS-F101"),
    2007: _CHECKED_METADATA,
    2021: _CHECKED_METADATA,
}

#: Edition used when none is given: the checked edition.
DEFAULT_EDITION = CHECKED_EDITION

#: Latest edition key offered. Kept for existing callers; it is a legacy key
#: (see LEGACY_EDITIONS) and is not the default.
LATEST_EDITION = 2021


@register_code(DesignCode.DNV_ST_F101)
class DnvStF101Strategy:
    """DNV-ST-F101 / DNV-OS-F101 submarine pipeline design checks.

    The factors were checked against DNV-OS-F101 (October 2013) only, and
    results are labelled with that edition. When no edition is given the
    strategy uses 2013.

    Edition keys:
        - 2013: DNV-OS-F101 (October 2013), the checked edition.
        - 2007, 2021: legacy keys, kept working; they warn
          (:class:`~digitalmodel.citations.edition_evidence.EditionLabelWarning`)
          and run as 2013. See :data:`LEGACY_EDITIONS` for what each really is.
    """

    code_name = "DNV-ST-F101"
    check_names = ["pressure_containment", "collapse", "propagation_buckling", "combined_loading"]

    def __init__(self, edition: Optional[int] = None):
        if edition is None:
            edition = DEFAULT_EDITION
        if edition not in EDITION_FACTORS:
            available = sorted(EDITION_FACTORS.keys())
            raise ValueError(
                f"Unknown edition {edition} for DNV-ST-F101. "
                f"Available editions: {available}"
            )
        if edition in LEGACY_EDITIONS:
            warnings.warn(LEGACY_EDITIONS[edition], EditionLabelWarning, stacklevel=2)
        #: Edition key the caller asked for (a legacy key is kept here).
        self.requested_edition = edition
        self.edition_info = EDITION_METADATA[edition]
        #: Edition the factors were checked against and the result names.
        self.edition_year = self.edition_info.edition_year
        self._factors = EDITION_FACTORS[edition]
        logger.info(
            "DnvStF101Strategy: using %s", self.edition_info.display_label
        )

    def get_edition_factors(self) -> Dict:
        """Return the design parameters for the current edition."""
        return dict(self._factors)

    def run_checks(
        self,
        geometry: PipeGeometry,
        material: PipeMaterial,
        loads: DesignLoads,
        factors: DesignFactors,
    ) -> Dict[str, Tuple[float, Dict[str, float]]]:
        results = {}
        results["pressure_containment"] = self._check_pressure_containment(geometry, material, loads, factors)
        results["collapse"] = self._check_collapse(geometry, material, loads, factors)
        results["propagation_buckling"] = self._check_propagation_buckling(geometry, material, loads, factors)
        results["combined_loading"] = self._check_combined_loading(geometry, material, loads, factors)
        return results

    def compute_plastic_moment(self, geometry: PipeGeometry, material: PipeMaterial) -> float:
        D = geometry.outer_diameter
        t2 = geometry.t2
        return material.smys * material.alpha_fab * (D - t2) ** 2 * t2

    def compute_plastic_tension(self, geometry: PipeGeometry, material: PipeMaterial) -> float:
        D = geometry.outer_diameter
        t2 = geometry.t2
        return material.smys * material.alpha_fab * math.pi * (D - t2) * t2

    def _check_pressure_containment(self, geometry, material, loads, factors):
        t1 = geometry.t1
        D = geometry.outer_diameter
        smys = material.smys
        smts = material.smts

        # Material strength factors per DNV-ST-F101 Table 5-4
        f_y = self._factors["f_y"]
        f_u = self._factors["f_u"]

        # Characteristic burst pressure
        f_cb = min(f_y * smys, f_u * smts / 1.15)
        p_b = (2 * t1 / (D - t1)) * (2 / math.sqrt(3)) * f_cb

        # Design pressure resistance
        gamma_sc = factors.gamma_sc_containment
        gamma_m = factors.gamma_m
        gamma_inc = factors.gamma_inc
        p_b_design = p_b / (gamma_sc * gamma_m * gamma_inc)

        # Net pressure demand
        p_net = loads.internal_pressure - loads.external_pressure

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
            "Pressure containment: p_b=%.2f MPa, p_b_design=%.2f MPa, util=%.3f",
            p_b / 1e6, p_b_design / 1e6, utilisation,
        )
        return utilisation, details

    def characteristic_collapse(self, geometry, material, t, f_y=None):
        """Characteristic collapse pressure at wall ``t``, Eqs. 5.11 to 5.13.

        ``f_y`` defaults to SMYS times the material strength factor alpha_U
        (Eq. 5.4 without temperature de-rating; Table 5-4, supplementary
        requirement U not claimed). Clause numbers are those of DNV-OS-F101,
        October 2013. The 2021 text is not held.
        """
        D = geometry.outer_diameter
        if f_y is None:
            f_y = self._factors["f_y"] * material.smys
        f_0 = self._factors["f_0"]
        p_el = 2 * material.youngs_modulus * (t / D) ** 3 / (1 - material.poissons_ratio**2)
        p_p = f_y * material.alpha_fab * 2 * t / D
        p_c = self._solve_collapse_pressure(p_el, p_p, f_0, D, t)
        return {"p_el": p_el, "p_p": p_p, "f_0": f_0, "f_y": f_y, "p_c": p_c}

    def _check_collapse(self, geometry, material, loads, factors):
        """System collapse, Sec. 5 D401, Eq. 5.10, on the minimum wall t1.

        Collapse starts at the weakest point, so the fabrication tolerance is
        deducted (D401 guidance note; C401 and Table 5-6). The wall between t1
        and t2 that the note allows for documented seamless pipe is not taken.
        The minimum internal pressure p_min is zero.

        Edition 2005 (DNV-OS-F101, January 2000, amended October 2005) takes
        Sec. 5 D504, Eq. 5.22 instead: p_c on t2 and the extra divisor 1.1.
        """
        wall_key = self._factors.get("collapse_wall", "t1")
        wall = geometry.t2 if wall_key == "t2" else geometry.t1
        collapse = self.characteristic_collapse(geometry, material, wall)
        p_c = collapse["p_c"]

        gamma_sc = factors.gamma_sc_other
        gamma_m = factors.gamma_m
        gamma_inc = factors.gamma_inc
        divisor = self._factors.get("collapse_divisor", 1.0)
        p_c_design = p_c / (divisor * gamma_sc * gamma_m * gamma_inc)

        p_e = loads.external_pressure

        if p_c_design <= 0:
            utilisation = float("inf") if p_e > 0 else 0.0
        else:
            utilisation = p_e / p_c_design

        details = {
            wall_key: wall,
            **collapse,
            "gamma_sc": gamma_sc,
            "gamma_m": gamma_m,
            **({"t_collapse": wall} if wall_key != "t1" else {}),
            **({"collapse_divisor": divisor} if divisor != 1.0 else {}),
            "p_c_design": p_c_design,
            "p_e": p_e,
            "utilisation": utilisation,
        }

        logger.info(
            "Collapse: p_el=%.2f MPa, p_p=%.2f MPa, p_c=%.2f MPa, util=%.3f",
            collapse["p_el"] / 1e6, collapse["p_p"] / 1e6, p_c / 1e6, utilisation,
        )
        return utilisation, details

    @staticmethod
    def _solve_collapse_pressure(
        p_el: float, p_p: float, f_0: float, D: float, t: float,
        tol: float = 1.0, max_iter: int = 200,
    ) -> float:
        """Solve DNV-ST-F101 Eq 5.9 for characteristic collapse pressure."""
        coeff = p_el * p_p * f_0 * D / t

        def g(pc):
            return (pc - p_el) * (pc**2 - p_p**2) - pc * coeff

        # The physical (smallest positive) root always lies in
        # (0, min(p_el, p_p)) — collapse cannot exceed either the elastic or
        # the plastic limit: g(0) = p_el*p_p^2 > 0 and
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

    def _check_propagation_buckling(self, geometry, material, loads, factors):
        """Propagation buckling, Sec. 5 D501, Eqs. 5.15 and 5.16, on t2."""
        D = geometry.outer_diameter
        t2 = geometry.t2
        f_y = self._factors["f_y"] * material.smys
        alpha_fab = material.alpha_fab

        p_pr = 35 * f_y * alpha_fab * (t2 / D) ** 2.5

        gamma_sc = factors.gamma_sc_other
        gamma_m = factors.gamma_m
        gamma_inc = factors.gamma_inc
        p_pr_design = p_pr / (gamma_sc * gamma_m * gamma_inc)

        p_e = loads.external_pressure

        if p_pr_design <= 0:
            utilisation = float("inf") if p_e > 0 else 0.0
        else:
            utilisation = p_e / p_pr_design

        # Validity (#6356): Eq. 5.16 is stated for 15 < D/t2 < 45 (2013 Sec. 5
        # D500), and p_c > p_init > p_pr (D500 Guidance note 1). Flag, do not
        # refuse: the utilisation is unchanged and rests on an extrapolated p_pr.
        d_over_t2 = D / t2
        in_range = propagation_d_over_t_in_range(D, t2)
        p_c = self.characteristic_collapse(geometry, material, t2)["p_c"]
        above_collapse = p_pr >= p_c
        if not in_range:
            warn_propagation_d_over_t(D, t2)
        if above_collapse:
            warnings.warn(
                f"p_pr = {p_pr:.6g} >= p_c = {p_c:.6g} at D/t2 = {d_over_t2:.4g}; "
                "DNV-OS-F101 requires p_c > p_pr, the propagation pressure is "
                "extrapolated (issue #6356)",
                PropagationValidityWarning,
                stacklevel=3,
            )

        details = {
            "t2": t2,
            "f_y": f_y,
            "gamma_sc": gamma_sc,
            "gamma_m": gamma_m,
            "p_pr": p_pr,
            "p_pr_design": p_pr_design,
            "p_e": p_e,
            "utilisation": utilisation,
            "D_over_t2": d_over_t2,
            "D_over_t2_in_range": in_range,
            "p_c": p_c,
            "p_pr_above_collapse": above_collapse,
        }

        logger.info("Propagation buckling: p_pr=%.2f MPa, util=%.3f", p_pr / 1e6, utilisation)
        return utilisation, details

    def _check_combined_loading(self, geometry, material, loads, factors):
        """Local buckling under combined loads: simplified load-controlled screen.

        Clause numbers are those of DNV-OS-F101 (October 2013), Sec. 5 D600;
        the 2021 text is not held. The screen is the root-sum-square
        sqrt(m^2 + n^2 + q^2), not the full interaction of Eqs. 5.19 and 5.28
        (no alpha_c, alpha_p or coupled axial-bending term).

        m and n carry gamma_m gamma_SC with gamma_SC from the row for the other
        limit states of Table 5-3 (1.04 / 1.14 / 1.26), the local buckling
        factor, not the pressure-containment row.
        """
        D = geometry.outer_diameter
        t2 = geometry.t2
        smys = material.smys
        alpha_fab = material.alpha_fab

        # Eq. 5.28 factors M and S by gamma_SC from the "other" row of
        # Table 5-3, not the pressure-containment row (#6112).
        gamma_sc = factors.gamma_sc_other
        gamma_m = factors.gamma_m

        M_p = smys * alpha_fab * (D - t2) ** 2 * t2
        S_p = smys * alpha_fab * math.pi * (D - t2) * t2

        M_Sd = abs(loads.bending_moment)
        S_Sd = abs(loads.effective_tension)

        # The combined criterion uses the average wall t2 (Sec. 5 C401)
        p_c = self.characteristic_collapse(geometry, material, t2)["p_c"]

        p_e = loads.external_pressure
        p_i = loads.internal_pressure
        # DesignLoads validates on construction but is mutable, and the
        # max() calls below would turn a NaN pressure into a finite result.
        if not (math.isfinite(p_e) and math.isfinite(p_i)):
            raise ValueError(
                "combined loading needs finite pressures, got "
                f"internal_pressure={p_i!r}, external_pressure={p_e!r}"
            )
        # Minimum sustainable internal pressure. DesignLoads.internal_pressure
        # is the local incidental pressure, a maximum, so it is not credited
        # as support; zero, as in the collapse check.
        p_min = 0.0

        # Two pressure terms; the larger governs (signed: + internal, - external).
        # Internal overpressure (Eqs. 5.19, 5.20): (p_i - p_e) / p_c, unfactored.
        # External overpressure (Sec. 5 D607, Eq. 5.28): g (p_e - p_min) / p_c,
        # g = gamma_m gamma_SC (other limit states row, Table 5-3), p_c on t2.
        # The pipe can sit at p_min whatever the incidental pressure, so this
        # term applies whenever p_e > p_min (#5984). With no moment or tension
        # it equals g p_e / p_c(t2); that is the system collapse value only
        # when collapse uses the same wall and the same divisor.
        if p_c > 0:
            q_internal = max(p_i - p_e, 0.0) / p_c
            q_external = gamma_m * gamma_sc * max(p_e - p_min, 0.0) / p_c
            pressure_ratio = q_internal if q_internal > q_external else -q_external
        else:
            pressure_ratio = 0.0

        if M_p > 0 and S_p > 0:
            moment_term = (gamma_sc * gamma_m * M_Sd / M_p) ** 2
            tension_term = (gamma_sc * gamma_m * S_Sd / S_p) ** 2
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
            "p_min": p_min,
            "gamma_sc": gamma_sc,
            "pressure_ratio": pressure_ratio,
            "utilisation": utilisation,
        }

        logger.info("Combined loading: util=%.3f", utilisation)
        return utilisation, details
