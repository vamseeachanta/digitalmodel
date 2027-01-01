# ABOUTME: Seed-Idriss simplified liquefaction-triggering screening.
# ABOUTME: CSR vs CRR (SPT (N1)60cs) with rd, MSF; per-layer factor of safety.
"""Liquefaction triggering — Seed-Idriss simplified procedure (NCEER / Youd 2001).

Per soil layer, compares the earthquake-induced cyclic stress ratio (CSR) to the
soil's cyclic resistance ratio (CRR) to get a factor of safety against
liquefaction triggering:

    CSR    = 0.65 * (a_max/g) * (sigma_v / sigma_v') * rd
    CRR7.5 = 1/(34 - N) + N/135 + 50/(10 N + 45)^2 - 1/200      [N = (N1)60cs]
    FS     = (CRR7.5 / CSR) * MSF * K_sigma

with the depth stress-reduction factor rd (Liao & Whitman 1986), the magnitude
scaling factor MSF = 10^2.24 / Mw^2.56 (Youd et al. 2001, Eq. 24), and the overburden factor K_sigma
(taken 1.0 for screening). Clean sand with (N1)60cs >= 30 is treated as
non-liquefiable. The layer liquefies when FS < the required factor of safety.

References: Youd et al. (2001) "Liquefaction Resistance of Soils" (NCEER/NSF
workshops), J. Geotech. Geoenviron. Eng.; Seed & Idriss (1971).
"""

from __future__ import annotations

import math
from collections.abc import Mapping, Sequence
from dataclasses import dataclass, field
from numbers import Real

from digitalmodel.common import validate
from digitalmodel.common.limits import within_limit

# (N1)60cs at/above which clean sand is treated as non-liquefiable.
_N_NON_LIQUEFIABLE = 30.0
# CRR assigned to non-liquefiable layers (high, dimensionless cap).
_CRR_CAP = 2.0
# Youd et al. (2001) Eq. 24 numerator, 10^2.24 = 173.780 (F36: was 174, #9689).
_MSF_NUMERATOR = 10.0**2.24
_LAYER_KEYS = ("depth_m", "sigma_v_kpa", "sigma_v_eff_kpa", "N1_60cs")


def _number(name: str, value: object, *, minimum: float | None = None,
            strict: bool = False) -> float:
    """Return a finite float, refusing booleans, text and huge integers (#7103 F35)."""
    if isinstance(value, bool) or not isinstance(value, Real):
        raise ValueError(f"{name} must be a real number, got {value!r}")
    try:
        number = float(value)
    except OverflowError as exc:
        raise ValueError(f"{name} must fit in a float, got an integer of "
                         f"{value.bit_length()} bits") from exc
    if not math.isfinite(number):
        raise ValueError(f"{name} must be finite, got {value!r}")
    if minimum is not None and (number <= minimum if strict else number < minimum):
        sign = ">" if strict else ">="
        raise ValueError(f"{name} must be finite and {sign} {minimum:g}, got {value!r}")
    return number


@dataclass
class LayerResult:
    depth_m: float
    rd: float
    csr: float
    crr75: float
    crr: float
    msf: float
    factor_of_safety: float
    liquefies: bool


@dataclass
class LiquefactionResult:
    standard: str
    pga_g: float
    magnitude: float
    msf: float
    required_factor_of_safety: float
    governing_depth_m: float
    governing_factor_of_safety: float
    screening_status: str
    layers: list[LayerResult] = field(default_factory=list)


def stress_reduction_factor(depth_m: float) -> float:
    """Depth stress-reduction factor rd (Liao & Whitman 1986)."""
    # #5364: refuse NaN and values with no physical meaning; F35: booleans, text.
    depth_m = _number("depth_m", depth_m, minimum=0.0)
    if depth_m <= 9.15:
        return 1.0 - 0.00765 * depth_m
    if depth_m <= 23.0:
        return 1.174 - 0.0267 * depth_m
    if depth_m <= 30.0:
        return 0.744 - 0.008 * depth_m
    return 0.5


def magnitude_scaling_factor(magnitude: float) -> float:
    """MSF = 10^2.24 / Mw^2.56 (Youd et al. 2001, Eq. 24; 0.999639 at Mw 7.5).

    Accepts a finite, positive real Mw (Python or NumPy real, Decimal, Fraction)
    whose power Mw**2.56 and MSF fit in finite positive floats. Invalid
    inputs raise ValueError (#9689).
    """
    try:
        magnitude = validate.positive("magnitude", magnitude)
    except TypeError as exc:  # booleans, text, timedelta64 and other non-reals
        raise ValueError(str(exc)) from exc
    try:
        msf = _MSF_NUMERATOR / magnitude**2.56
    except (OverflowError, ZeroDivisionError) as exc:
        raise ValueError(f"magnitude {magnitude!r} gives an MSF outside the float range") from exc
    if not math.isfinite(msf):
        raise ValueError(f"magnitude {magnitude!r} gives an MSF outside the float range")
    return msf


def cyclic_stress_ratio(
    pga_g: float, sigma_v_kpa: float, sigma_v_eff_kpa: float, rd: float
) -> float:
    """Seed-Idriss cyclic stress ratio CSR = 0.65 (a_max/g)(sv/sv') rd."""
    # #5364: refuse NaN and values with no physical meaning; F35: booleans, text.
    pga_g = _number("pga_g", pga_g, minimum=0.0)
    rd = _number("rd", rd, minimum=0.0, strict=True)
    sigma_v_kpa = _number("sigma_v_kpa", sigma_v_kpa, minimum=0.0, strict=True)
    sigma_v_eff_kpa = _number("sigma_v_eff_kpa", sigma_v_eff_kpa, minimum=0.0, strict=True)
    return 0.65 * pga_g * (sigma_v_kpa / sigma_v_eff_kpa) * rd


def cyclic_resistance_ratio_75(n1_60cs: float) -> float:
    """Clean-sand CRR at Mw 7.5 from (N1)60cs (Youd et al. 2001)."""
    n1_60cs = _number("n1_60cs", n1_60cs, minimum=0.0)
    if n1_60cs >= _N_NON_LIQUEFIABLE:
        return _CRR_CAP
    return (
        1.0 / (34.0 - n1_60cs)
        + n1_60cs / 135.0
        + 50.0 / (10.0 * n1_60cs + 45.0) ** 2
        - 1.0 / 200.0
    )


def assess_liquefaction(
    pga_g: float,
    magnitude: float,
    layers: list[dict],
    required_factor_of_safety: float = 1.2,
    k_sigma: float = 1.0,
) -> LiquefactionResult:
    """Compute a factor of safety for each layer in a nonempty sequence of mappings.

    All numeric inputs are finite real scalars. PGA, magnitude, required factor of
    safety, k_sigma and both stresses must be positive. Depth and N1_60cs
    must be nonnegative. The magnitude power and MSF must fit in floats.
    """
    try:
        k_sigma = validate.positive("k_sigma", k_sigma)
        pga_g = validate.positive("pga_g", pga_g)
        magnitude = validate.positive("magnitude", magnitude)
        required_factor_of_safety = validate.positive(
            "required_factor_of_safety", required_factor_of_safety)
    except TypeError as exc:
        raise ValueError(str(exc)) from exc
    if isinstance(layers, (str, bytes, Mapping)) or not isinstance(layers, Sequence) or not layers:
        raise ValueError("layers must be a non-empty list")

    msf = magnitude_scaling_factor(magnitude)
    results: list[LayerResult] = []
    for index, layer in enumerate(layers):
        if not isinstance(layer, Mapping):
            raise ValueError(f"layer {index} must be a mapping, got {layer!r}")
        missing = [key for key in _LAYER_KEYS if key not in layer]
        if missing:
            raise ValueError(f"layer {index} is missing {', '.join(missing)}")
        try:
            depth = validate.non_negative(f"layer {index} depth_m", layer["depth_m"])
            sigma_v = validate.positive(f"layer {index} sigma_v_kpa", layer["sigma_v_kpa"])
            sigma_v_eff = validate.positive(
                f"layer {index} sigma_v_eff_kpa", layer["sigma_v_eff_kpa"])
            n1_60cs = validate.non_negative(f"layer {index} N1_60cs", layer["N1_60cs"])
        except TypeError as exc:
            raise ValueError(str(exc)) from exc

        rd = stress_reduction_factor(depth)
        csr = cyclic_stress_ratio(pga_g, sigma_v, sigma_v_eff, rd)
        crr75 = cyclic_resistance_ratio_75(n1_60cs)
        crr = crr75  # CRR at the design magnitude is handled via MSF below
        if csr <= 0.0:
            raise ValueError(f"layer at {depth} m produced non-positive CSR")
        fos = (crr / csr) * msf * k_sigma
        results.append(
            LayerResult(
                depth_m=depth,
                rd=rd,
                csr=csr,
                crr75=crr75,
                crr=crr,
                msf=msf,
                factor_of_safety=fos,
                liquefies=not within_limit(required_factor_of_safety, fos),
            )
        )

    governing = min(results, key=lambda r: r.factor_of_safety)
    passes = not any(r.liquefies for r in results)
    return LiquefactionResult(
        standard="Seed-Idriss simplified (Youd et al. 2001 / NCEER)",
        pga_g=pga_g,
        magnitude=magnitude,
        msf=msf,
        required_factor_of_safety=required_factor_of_safety,
        governing_depth_m=governing.depth_m,
        governing_factor_of_safety=governing.factor_of_safety,
        screening_status="pass" if passes else "fail",
        layers=results,
    )
