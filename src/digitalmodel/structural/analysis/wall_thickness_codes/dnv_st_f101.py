"""DNV-ST-F101 wall thickness design code implementation."""

# ABOUTME: DNV-ST-F101 submarine pipeline design code strategy implementation
# ABOUTME: Extracts burst, collapse, propagation, combined loading checks from monolithic analyzer

import math
import logging
from typing import Dict, List, Optional, Tuple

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

# Edition-keyed design parameters for DNV-ST-F101.
# 2007 = DNV-OS-F101 (2007/2010/2013 editions, same factors)
# 2021 = DNV-ST-F101 (2017/2019/2021, renumbered gamma_SC)
EDITION_FACTORS: Dict[int, Dict] = {
    2007: {
        "f_y": 0.96,       # Material strength factor for SMYS
        "f_u": 0.96,       # Material strength factor for SMTS
        "f_0": 0.005,      # Default ovality (D_max-D_min)/D
        "gamma_m": 1.15,   # Material resistance factor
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

EDITION_METADATA: Dict[int, CodeEdition] = {
    2007: CodeEdition(DesignCode.DNV_ST_F101, 2007, "DNV-OS-F101"),
    2021: CodeEdition(DesignCode.DNV_ST_F101, 2021, "DNV-ST-F101"),
}

LATEST_EDITION = 2021


@register_code(DesignCode.DNV_ST_F101)
class DnvStF101Strategy:
    """DNV-ST-F101 submarine pipeline design checks.

    Supports edition-aware factor lookup. When no edition is specified,
    defaults to the latest edition (2021).

    Available editions:
        - 2007: DNV-OS-F101 (2007/2010/2013)
        - 2021: DNV-ST-F101 (2017/2019/2021)
    """

    code_name = "DNV-ST-F101"
    check_names = ["pressure_containment", "collapse", "propagation_buckling", "combined_loading"]

    def __init__(self, edition: Optional[int] = None):
        if edition is None:
            edition = LATEST_EDITION
        if edition not in EDITION_FACTORS:
            available = sorted(EDITION_FACTORS.keys())
            raise ValueError(
                f"Unknown edition {edition} for DNV-ST-F101. "
                f"Available editions: {available}"
            )
        self.edition_year = edition
        self._factors = EDITION_FACTORS[edition]
        self.edition_info = EDITION_METADATA[edition]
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
        """
        t1 = geometry.t1
        collapse = self.characteristic_collapse(geometry, material, t1)
        p_c = collapse["p_c"]

        gamma_sc = factors.gamma_sc_other
        gamma_m = factors.gamma_m
        gamma_inc = factors.gamma_inc
        p_c_design = p_c / (gamma_sc * gamma_m * gamma_inc)

        p_e = loads.external_pressure

        if p_c_design <= 0:
            utilisation = float("inf") if p_e > 0 else 0.0
        else:
            utilisation = p_e / p_c_design

        details = {
            "t1": t1,
            **collapse,
            "gamma_sc": gamma_sc,
            "gamma_m": gamma_m,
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

        details = {
            "t2": t2,
            "f_y": f_y,
            "gamma_sc": gamma_sc,
            "gamma_m": gamma_m,
            "p_pr": p_pr,
            "p_pr_design": p_pr_design,
            "p_e": p_e,
            "utilisation": utilisation,
        }

        logger.info("Propagation buckling: p_pr=%.2f MPa, util=%.3f", p_pr / 1e6, utilisation)
        return utilisation, details

    def _check_combined_loading(self, geometry, material, loads, factors):
        D = geometry.outer_diameter
        t2 = geometry.t2
        smys = material.smys
        alpha_fab = material.alpha_fab

        gamma_sc = factors.gamma_sc
        gamma_m = factors.gamma_m

        M_p = smys * alpha_fab * (D - t2) ** 2 * t2
        S_p = smys * alpha_fab * math.pi * (D - t2) * t2

        M_Sd = abs(loads.bending_moment)
        S_Sd = abs(loads.effective_tension)

        # The combined criterion uses the average wall t2 (Sec. 5 C401)
        p_c = self.characteristic_collapse(geometry, material, t2)["p_c"]

        p_e = loads.external_pressure
        p_i = loads.internal_pressure

        if p_c > 0:
            pressure_ratio = (p_i - p_e) / p_c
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
            "pressure_ratio": pressure_ratio,
            "utilisation": utilisation,
        }

        logger.info("Combined loading: util=%.3f", utilisation)
        return utilisation, details
