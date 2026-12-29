"""Tension-tension fatigue curves for mooring chain and steel wire rope.

Two code families, which use different load variables:

- DNVGL-OS-E301 (July 2018), Ch.2 Sec.2 [6.2.1], Table 4: ``N = aD * S**-m``.
  ``S`` is the nominal stress range in MPa, tension range over nominal area.
  The nominal area is two bars (``2 * pi * d**2 / 4``) for chain and
  ``pi * d**2 / 4`` for wire rope [6.1.2].
  The constants were verified against DNV-OS-E301 (October 2008, amended
  October 2009), Ch.2 Sec.2 F201, Table F1, which gives the same values
  (``citations/edition_evidence.yaml``, ``dnv-os-e301-2008-mooring-sn``).
- API RP 2SK (3rd edition, October 2005), 6.2.1, Table 3: ``N = K * R**-m``.
  ``R`` is the tension range over a reference breaking strength. For chain of
  every grade the reference is the breaking strength of ORQ common chain link of
  the same size, not the strength of the chain itself. For wire rope it is the
  strength of the rope, and ``K`` falls with the ratio of mean load to strength.

The curves cover tension-tension fatigue of new components only. Bending at
fairleads and stoppers, loose studs and corrosion are not in them.
"""

from __future__ import annotations

import math
from dataclasses import dataclass

import numpy as np

from digitalmodel.fatigue._deterministic import deterministic_power
from digitalmodel.common import validate

CHAIN = "CHAIN"
STEEL_WIRE = "STEEL-WIRE"
STRESS_RANGE = "stress_range_MPa"
TENSION_RATIO = "tension_ratio"

_E301 = {
    "standard": "DNVGL-OS-E301",
    "edition": "2018-07",
    "clause": "Ch.2 Sec.2 [6.2.1], Table 4",
    "load_variable": STRESS_RANGE,
}
_API_2SK = {
    "standard": "API RP 2SK",
    "edition": "2005-10 (3rd edition)",
    "clause": "6.2.1, Table 3",
    "load_variable": TENSION_RATIO,
}


@dataclass(frozen=True)
class MooringCurve:
    """A design curve ``N = intercept * x**-m`` and where it comes from."""

    curve_id: str
    material: str
    environment: str
    m: float
    standard: str
    edition: str
    clause: str
    load_variable: str
    intercept: float | None = None
    # log10(K) = a - b * Lm for API wire rope, with Lm = mean load / strength.
    log_k_mean_load: tuple[float, float] | None = None

    def at_mean_load(self, mean_load_ratio: float) -> "MooringCurve":
        """Return the curve with ``K`` evaluated at one mean load ratio."""
        if self.log_k_mean_load is None:
            raise ValueError(f"{self.curve_id} has no mean load term")
        try:
            mean_load_ratio = validate.positive("mean_load_ratio", mean_load_ratio)
        except TypeError as exc:
            raise ValueError(str(exc)) from exc
        if mean_load_ratio >= 1:
            raise ValueError("mean_load_ratio must be below 1")
        a, b = self.log_k_mean_load
        values = {**self.__dict__, "log_k_mean_load": None,
                  "intercept": 10.0 ** (a - b * mean_load_ratio)}
        return MooringCurve(**values)

    def cycles(self, load_range) -> np.ndarray:
        """Cycles to failure for each load range; a zero range never fails."""
        if self.intercept is None:
            raise ValueError(f"{self.curve_id} needs a mean load ratio")
        ranges = np.asarray(load_range, dtype=object)
        result = []
        for value in ranges.flat:
            try:
                x = validate.non_negative("load_range", value)
            except TypeError as exc:
                raise ValueError(str(exc)) from exc
            if self.material == STEEL_WIRE and self.load_variable == TENSION_RATIO and x >= 1:
                raise ValueError("wire range must be below breaking strength")
            result.append(self.intercept * deterministic_power(x, -self.m) if x else math.inf)
        return np.asarray(result).reshape(ranges.shape)


MOORING_CURVES: dict[str, MooringCurve] = {
    curve.curve_id: curve
    for curve in (
        # E301 [6.2.3]: chain curves apply in sea water; wire rope curves assume
        # the rope is protected from the corrosive effect of sea water.
        MooringCurve("DNVGL-OS-E301:stud_chain", CHAIN, "seawater", 3.0,
                     intercept=1.2e11, **_E301),
        MooringCurve("DNVGL-OS-E301:studless_chain", CHAIN, "seawater", 3.0,
                     intercept=6.0e10, **_E301),
        MooringCurve("DNVGL-OS-E301:stranded_rope", STEEL_WIRE, "corrosion_protected", 4.0,
                     intercept=3.4e14, **_E301),
        MooringCurve("DNVGL-OS-E301:spiral_rope", STEEL_WIRE, "corrosion_protected", 4.8,
                     intercept=1.7e17, **_E301),
        MooringCurve("API-RP-2SK:stud_chain", CHAIN, "seawater", 3.0,
                     intercept=1000.0, **_API_2SK),
        MooringCurve("API-RP-2SK:studless_chain", CHAIN, "seawater", 3.0,
                     intercept=316.0, **_API_2SK),
        # Baldt and Kenter connecting link, Table 3 (p. 25); R uses the ORQ common
        # chain of the same size, as for chain (6.2.1). E301 has no such curve (#5703).
        MooringCurve("API-RP-2SK:connecting_link", CHAIN, "seawater", 3.0,
                     intercept=178.0, **_API_2SK),
        MooringCurve("API-RP-2SK:stranded_rope", STEEL_WIRE, "corrosion_protected", 4.09,
                     log_k_mean_load=(3.20, 2.79), **_API_2SK),
        MooringCurve("API-RP-2SK:spiral_rope", STEEL_WIRE, "corrosion_protected", 5.05,
                     log_k_mean_load=(3.25, 3.43), **_API_2SK),
    )
}


def orq_breaking_strength_kN(diameter_mm: float) -> float:
    """Breaking strength of ORQ chain in kN, for the API RP 2SK chain curves.

    ``0.0211 * d**2 * (44 - 0.08 * d)`` with ``d`` in mm: API Spec 2F, 6th
    edition (1997), p. 6.
    """
    if isinstance(diameter_mm, bool) or not math.isfinite(diameter_mm) \
            or not 0.0 < diameter_mm < 44.0 / 0.08:
        raise ValueError("chain diameter_mm must be a positive chain size")
    return 0.0211 * diameter_mm**2 * (44.0 - 0.08 * diameter_mm)
