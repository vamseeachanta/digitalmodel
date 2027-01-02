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
non-liquefiable. Its capped FS is informational. Only susceptible layers
are compared with the required factor of safety: a layer fails when FS falls
below the required factor by more than the 1e-9 relative tolerance in
digitalmodel.common.limits.

Numeric inputs must be finite real scalars that fit in a float, including
NumPy scalars and zero-dimensional numeric arrays. Booleans, masked or missing
values, dates, durations, complex numbers and text raise ValueError.

References: Youd et al. (2001) "Liquefaction Resistance of Soils" (NCEER/NSF
workshops), J. Geotech. Geoenviron. Eng.; Seed & Idriss (1971).
"""

from __future__ import annotations

import math
from collections.abc import Mapping, Sequence
from dataclasses import dataclass, field

from digitalmodel.common import validate
from digitalmodel.common.limits import within_limit

# (N1)60cs at/above which clean sand is treated as non-liquefiable.
_N_NON_LIQUEFIABLE = 30.0
# CRR assigned to non-liquefiable layers (high, dimensionless cap).
_CRR_CAP = 2.0
# Youd et al. (2001) Eq. 24 numerator, 10^2.24 = 173.780 (F36: was 174, #9689).
_MSF_NUMERATOR = 10.0**2.24
_LAYER_KEYS = ("depth_m", "sigma_v_kpa", "sigma_v_eff_kpa", "N1_60cs")


def _number(name: str, value: object, *, positive: bool = False) -> float:
    """Check a nonnegative or positive real scalar and retain the F35 errors."""
    check = validate.positive if positive else validate.non_negative
    try:
        return check(name, value)
    except TypeError as exc:
        raise ValueError(f"{name} must be a real number, got {value!r}") from exc
    except ValueError as exc:
        if isinstance(value, int) and isinstance(exc.__cause__, OverflowError):
            raise ValueError(f"{name} must fit in a float, got an integer of "
                             f"{value.bit_length()} bits") from exc
        raise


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
    """Return rd for a finite, nonnegative real depth in metres."""
    # A wider scalar just above a cutoff can round down to it in binary64.
    # Compare the original input, then use the validated float for arithmetic.
    z = _number("depth_m", depth_m)
    if depth_m <= 9.15:
        return 1.0 - 0.00765 * z
    if depth_m <= 23.0:
        return 1.174 - 0.0267 * z
    if depth_m <= 30.0:
        return 0.744 - 0.008 * z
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
    """Return CSR for finite real inputs.

    PGA in g must be nonnegative. Both vertical stresses in kPa and rd must be
    positive, and sigma_v' cannot exceed sigma_v in saturated soil.
    """
    pga_g = _number("pga_g", pga_g)
    rd = _number("rd", rd, positive=True)
    sigma_v_kpa = _number("sigma_v_kpa", sigma_v_kpa, positive=True)
    sigma_v_eff_kpa = _number("sigma_v_eff_kpa", sigma_v_eff_kpa, positive=True)
    # 18.1 * 3.0 is 54.300000000000004: equal stresses from two routes are accepted.
    if not within_limit(sigma_v_eff_kpa, sigma_v_kpa):
        raise ValueError("sigma_v_eff_kpa cannot exceed sigma_v_kpa in saturated soil")
    return 0.65 * pga_g * (sigma_v_kpa / sigma_v_eff_kpa) * rd


def cyclic_resistance_ratio_75(n1_60cs: float) -> float:
    """Return CRR at Mw 7.5 for a finite, nonnegative real (N1)60cs count."""
    n = _number("n1_60cs", n1_60cs)
    # The rounded float can equal 30 while the original count is below 30.
    if n1_60cs >= _N_NON_LIQUEFIABLE:
        return _CRR_CAP
    return 1.0 / (34.0 - n) + n / 135.0 + 50.0 / (10.0 * n + 45.0) ** 2 - 1.0 / 200.0


def assess_liquefaction(
    pga_g: float,
    magnitude: float,
    layers: list[dict],
    required_factor_of_safety: float = 1.2,
    k_sigma: float = 1.0,
) -> LiquefactionResult:
    """Screen a nonempty sequence of layer mappings against the required FS.

    All numbers must be finite real scalars. PGA in g, Mw, the required FS
    and k_sigma must be positive. Each layer requires nonnegative depth_m
    and N1_60cs and positive sigma_v_kpa and sigma_v_eff_kpa. Effective
    stress must not exceed total stress beyond rounding. Mw**2.56 and
    the MSF must fit in finite positive floats.
    """
    k_sigma = _number("k_sigma", k_sigma, positive=True)
    pga_g = _number("pga_g", pga_g, positive=True)
    magnitude = _number("magnitude", magnitude, positive=True)
    required_factor_of_safety = _number(
        "required_factor_of_safety", required_factor_of_safety, positive=True)
    if isinstance(layers, (str, bytes, Mapping)) or not isinstance(layers, Sequence) or not layers:
        raise ValueError("layers must be a non-empty list")

    msf = magnitude_scaling_factor(magnitude)
    results: list[LayerResult] = []
    susceptible = []
    for index, layer in enumerate(layers):
        if not isinstance(layer, Mapping):
            raise ValueError(f"layer {index} must be a mapping, got {layer!r}")
        missing = [key for key in _LAYER_KEYS if key not in layer]
        if missing:
            raise ValueError(f"layer {index} is missing {', '.join(missing)}")
        depth = layer["depth_m"]
        try:
            rd = stress_reduction_factor(depth)
            csr = cyclic_stress_ratio(pga_g, layer["sigma_v_kpa"], layer["sigma_v_eff_kpa"], rd)
        except ValueError as exc:
            raise ValueError(f"layer {index} {exc}") from exc
        depth = float(depth)
        try:
            crr75 = cyclic_resistance_ratio_75(layer["N1_60cs"])
        except ValueError as exc:
            raise ValueError(f"layer at {depth} m: N1_60cs: {exc}") from exc
        crr = crr75  # CRR at the design magnitude is handled via MSF below
        # Same cutoff test as cyclic_resistance_ratio_75, on the original count
        # (checked there), so the capped layer is the non-susceptible one.
        susceptible_layer = bool(layer["N1_60cs"] < _N_NON_LIQUEFIABLE)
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
                liquefies=(susceptible_layer
                           and not within_limit(required_factor_of_safety, fos)),
            )
        )
        if susceptible_layer:
            susceptible.append(results[-1])

    governing = min(susceptible or results, key=lambda r: r.factor_of_safety)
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
