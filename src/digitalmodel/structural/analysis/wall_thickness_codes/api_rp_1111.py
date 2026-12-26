"""API RP 1111 wall thickness design code implementation."""

# ABOUTME: API RP 1111 offshore hydrocarbon pipeline design code strategy implementation
# ABOUTME: Edition-aware factors for 3rd Ed (1999) and 5th Ed (2015), burst/collapse/propagation

import math
import logging
from typing import Dict, List, Optional, Tuple

from digitalmodel.structural.analysis.wall_thickness import (
    CodeEdition,
    DesignCode,
    DesignFactors,
    DesignLoads,
    FabricationType,
    PipeGeometry,
    PipeMaterial,
)
from .base import pressure_difference, register_code, validate_section

logger = logging.getLogger(__name__)

# Edition-keyed design factor tables.
# Keys are edition years; values are dicts of design factors.
# 3rd Edition (July 1999), checked against the edition text (#5704):
#   f_p: 4.3.2.3.2, Eq. (9), printed p. 10 gives 0.80, the same as the later
#        editions. The 0.72 held before #5704 had no source in that text.
#   f_d: the key holds the pipeline product f_d x (design / test pressure) of
#        4.3.1, Eqs. (1a) and (1b), printed p. 8; the burst check itself takes
#        the zone factors of BURST_ZONE_FACTORS. The key is reported, not used.
# 5th Edition (September 2015; docs/standards/subsea-pipelines-inventory.yaml,
# API RP 1111 record): propagation design factor 0.80. Its f_d and f_p are
# unverified against the edition text (#4277 U5). The collapse factor does
# not depend on the edition here; it depends on the manufacturing route.
EDITION_FACTORS: Dict[int, Dict[str, float]] = {
    1999: {"f_d": 0.72, "f_p": 0.80},
    2015: {"f_d": 0.72, "f_p": 0.80},
}

# Collapse factor f_o, API RP 1111, 4th edition (December 2009), Sec. 4.3.2.1:
# 0.7 for seamless or electric resistance welded pipe, 0.6 for cold expanded
# pipe such as double submerged arc welded pipe. The text of the 2015 edition is
# not held; its factor is taken as unchanged. UO and three-roll-bent pipe are
# submerged arc welded and the clause does not name them, so they take the lower
# value. The credit up to 0.7 for controlled heat treatment is not applied.
COLLAPSE_FACTORS: Dict[FabricationType, float] = {
    FabricationType.SEAMLESS: 0.7,
    FabricationType.ERW: 0.7,
    FabricationType.UOE: 0.6,
    FabricationType.UO: 0.6,
    FabricationType.TRB: 0.6,
}


def collapse_factor(fabrication_type: FabricationType) -> float:
    """Collapse factor f_o for a manufacturing route; an unknown one raises."""
    try:
        return COLLAPSE_FACTORS[fabrication_type]
    except (KeyError, TypeError) as exc:
        raise ValueError(
            f"No API RP 1111 collapse factor for fabrication type {fabrication_type!r}"
        ) from exc


EDITION_METADATA: Dict[int, CodeEdition] = {
    1999: CodeEdition(DesignCode.API_RP_1111, 1999, "3rd Edition"),
    2015: CodeEdition(DesignCode.API_RP_1111, 2015, "5th Edition"),
}

LATEST_EDITION = 2015


@register_code(DesignCode.API_RP_1111)
class ApiRp1111Strategy:
    """API RP 1111 offshore hydrocarbon pipeline design checks.

    Supports edition-aware factor lookup. When no edition is specified,
    defaults to the latest edition (5th Ed, 2015).

    Available editions:
        - 1999: 3rd Edition (reaffirmed 2009)
        - 2015: 5th Edition
    """

    code_name = "API-RP-1111"
    check_names = ["burst", "collapse", "propagation"]

    # Burst: Sec. 4.3.1 limits the hydrotest pressure to f_d f_e f_t P_b and
    # the design pressure to 0.80 of the hydrotest pressure, with f_d = 0.90
    # for pipelines and 0.75 for pipeline risers and platform piping. The
    # product is the factor on P_b for the design pressure (#5152).
    BURST_ZONE_FACTORS: Dict[str, Dict[str, float]] = {
        "pipeline": {"f_d": 0.90, "design_to_test": 0.80},
        "riser": {"f_d": 0.75, "design_to_test": 0.80},
    }

    def __init__(self, edition: Optional[int] = None, zone: str = "pipeline"):
        if zone not in self.BURST_ZONE_FACTORS:
            raise ValueError(
                f"Unknown zone {zone!r} for API RP 1111. "
                f"Available zones: {sorted(self.BURST_ZONE_FACTORS)}"
            )
        self.zone = zone
        if edition is None:
            edition = LATEST_EDITION
        if edition not in EDITION_FACTORS:
            available = sorted(EDITION_FACTORS.keys())
            raise ValueError(
                f"Unknown edition {edition} for API RP 1111. "
                f"Available editions: {available}"
            )
        self.edition_year = edition
        self._factors = EDITION_FACTORS[edition]
        self.edition_info = EDITION_METADATA[edition]
        logger.info(
            "ApiRp1111Strategy: using %s", self.edition_info.display_label
        )

    def get_edition_factors(self) -> Dict[str, float]:
        """Return the design factors for the current edition."""
        return dict(self._factors)

    def run_checks(
        self,
        geometry: PipeGeometry,
        material: PipeMaterial,
        loads: DesignLoads,
        factors: DesignFactors,
    ) -> Dict[str, Tuple[float, Dict[str, float]]]:
        validate_section(geometry, material)
        # A section with no remaining wall carries no pressure (#4277 item 18).
        geometry.validate_remaining_wall()
        results = {}
        results["burst"] = self._check_burst(geometry, material, loads)
        results["collapse"] = self._check_collapse(geometry, material, loads)
        results["propagation"] = self._check_propagation(geometry, material, loads)
        return results

    def compute_plastic_moment(self, geometry: PipeGeometry, material: PipeMaterial) -> float:
        D = geometry.outer_diameter
        t = geometry.wall_thickness
        d_i = D - 2 * t
        return material.smys * (D**3 - d_i**3) / 6

    def compute_plastic_tension(self, geometry: PipeGeometry, material: PipeMaterial) -> float:
        D = geometry.outer_diameter
        t = geometry.wall_thickness
        d_i = D - 2 * t
        A = math.pi / 4 * (D**2 - d_i**2)
        return A * material.smys

    def _check_burst(self, geometry, material, loads):
        """API RP 1111 Sec. 4.3.1 burst check on the wall less corrosion allowance.

        Sec. 4.3.1 sets the pressure limit for a wall that does not include
        the corrosion allowance, so ``t`` is ``t_nominal - corrosion_allowance``
        (``geometry.t2``) throughout, including the D/t branch (#5152).
        """
        D = geometry.outer_diameter
        t_nominal = geometry.wall_thickness
        corrosion_allowance = geometry.corrosion_allowance
        t = geometry.t2
        smys = material.smys
        smts = material.smts

        d_over_t = D / t

        if d_over_t <= 15:
            p_b = 0.45 * (smys + smts) * math.log(D / (D - 2 * t))
        else:
            p_b = 0.90 * (smys + smts) * t / (D - t)

        zone_factors = self.BURST_ZONE_FACTORS[self.zone]
        f_d = zone_factors["f_d"] * zone_factors["design_to_test"]
        p_b_design = f_d * p_b

        p_net = pressure_difference(loads)

        if p_b_design <= 0:
            utilisation = float("inf") if p_net > 0 else 0.0
        else:
            utilisation = p_net / p_b_design

        details = {
            "zone": self.zone,
            "t_nominal": t_nominal,
            "corrosion_allowance": corrosion_allowance,
            "t": t,
            "d_over_t": d_over_t,
            "p_b": p_b,
            "f_d_hydrotest": zone_factors["f_d"],
            "design_to_test": zone_factors["design_to_test"],
            "f_d": f_d,
            "p_b_design": p_b_design,
            "p_net": p_net,
            "utilisation": utilisation,
        }

        logger.info(
            "API burst (%s): p_b=%.2f MPa, f_d=%s, util=%.3f",
            self.zone, p_b / 1e6, f_d, utilisation,
        )
        return utilisation, details

    def _check_collapse(self, geometry, material, loads):
        D = geometry.outer_diameter
        t = geometry.wall_thickness
        E = material.youngs_modulus
        nu = material.poissons_ratio
        smys = material.smys

        p_el = 2 * E * (t / D) ** 3 / (1 - nu**2)
        p_y = 2 * smys * t / D

        p_c = p_el * p_y / math.sqrt(p_el**2 + p_y**2)

        f_c = collapse_factor(material.fabrication_type)
        p_c_design = f_c * p_c

        p_e = loads.external_pressure

        if p_c_design <= 0:
            utilisation = float("inf") if p_e > 0 else 0.0
        else:
            utilisation = p_e / p_c_design

        details = {
            "p_el": p_el,
            "p_y": p_y,
            "p_c": p_c,
            "f_c": f_c,
            "p_c_design": p_c_design,
            "p_e": p_e,
            "utilisation": utilisation,
        }

        logger.info(
            "API collapse: p_el=%.2f, p_y=%.2f, p_c=%.2f MPa, util=%.3f",
            p_el / 1e6, p_y / 1e6, p_c / 1e6, utilisation,
        )
        return utilisation, details

    def _check_propagation(self, geometry, material, loads):
        D = geometry.outer_diameter
        t = geometry.wall_thickness
        smys = material.smys

        p_pr = 24 * smys * (t / D) ** 2.4

        f_p = self._factors["f_p"]
        p_pr_design = f_p * p_pr

        p_e = loads.external_pressure

        if p_pr_design <= 0:
            utilisation = float("inf") if p_e > 0 else 0.0
        else:
            utilisation = p_e / p_pr_design

        details = {
            "p_pr": p_pr,
            "f_p": f_p,
            "p_pr_design": p_pr_design,
            "p_e": p_e,
            "utilisation": utilisation,
        }

        logger.info("API propagation: p_pr=%.2f MPa, util=%.3f", p_pr / 1e6, utilisation)
        return utilisation, details
