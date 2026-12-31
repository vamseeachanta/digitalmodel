"""Weld fatigue strength reduction factor on a smooth-bar life (#5621).

The assumed reference from public issue #5621 and the library edition is
ASME BPVC VIII-2 (2021), clause 5.5.3, Tables 5.11 and 5.12. The tables
are unavailable here. The caller supplies the factor and its basis.
Neither the factor nor the smooth-bar curve is verified here.

What this module settles:

* Weld type, surface condition, inspection method and percentage of weld
  length examined are required. No level or factor is inferred from them.
* The factor is applied exactly once. ``stress_includes_weld_notch`` is a
  required statement: True when the stress already contains the weld notch
  (for example a fine-mesh peak stress at the weld toe), in which case the
  factor is not applied again; False for a structural (linearised membrane
  plus bending) stress, where it is applied once.
* The library curves ``ASME-VIII:*`` are refused until their constants,
  amplitude-or-range basis and fit error are checked against the source
  (the "check the library curves first" part of #5621). Pass a curve record
  whose source has been checked instead.
* Every other library curve is refused too. They are welded-joint or
  base-metal design curves, none recorded as a Division 2 smooth-bar curve.
  A welded-joint curve already holds the weld notch, so the factor on top of
  it is counted twice (K = 2 on class D, m = 3, divides life by 8 again).

Life on a power law: a factor K on stress divides life by K**m on one slope
(K = 2, m = 3.5 gives 11.3). The library curves take stress *range* in MPa,
so the stress passed here is a range.
"""

from __future__ import annotations

import math
from dataclasses import asdict, dataclass

import numpy as np

from digitalmodel.fatigue.sn_library import SNCurveRecord, get_catalog

_UNKNOWN = {"", "unknown", "n/a", "na", "none", "not known", "tbd", "default", "nan", "null"}

# Supported descriptions for this screen, independent of any ASME classification.
_CHOICES = {
    "weld_type": (
        "full penetration butt", "partial penetration butt", "full penetration groove",
        "partial penetration groove", "fillet",
    ),
    "surface_condition": ("as-welded", "ground flush", "ground smooth", "machined"),
    "inspection_method": (
        "visual", "ultrasonic", "radiographic", "magnetic particle", "liquid penetrant",
    ),
}

#: Library curves that #5621 requires to be checked against the source first.
UNCHECKED_CURVE_PREFIX = "ASME-VIII:"


class WeldFactorInputError(ValueError):
    """A required weld-quality input is missing, unknown or out of range."""


def _finite(value: object) -> bool:
    if isinstance(value, bool) or not isinstance(value, (float, int)):
        return False
    try:
        return math.isfinite(value)
    except OverflowError:
        return False


@dataclass(frozen=True)
class WeldQuality:
    """One inspection method and its coverage of the weld length in (0, 100]%."""

    weld_type: str
    surface_condition: str
    inspection_method: str
    inspection_extent_percent: float

    def __post_init__(self) -> None:
        for name, choices in _CHOICES.items():
            value = getattr(self, name)
            if not isinstance(value, str) or value not in choices:
                raise WeldFactorInputError(f"{name} must be one of {choices}")
        extent = self.inspection_extent_percent
        if not _finite(extent) or not 0 < extent <= 100:
            raise WeldFactorInputError("inspection_extent_percent must be in (0, 100]")


@dataclass(frozen=True)
class WeldFatigueResult:
    curve_id: str
    stress_range_mpa: float
    stress_includes_weld_notch: bool
    factor: float
    factor_basis: str
    factor_applied_times: int
    effective_stress_range_mpa: float
    allowable_cycles: float
    allowable_cycles_without_factor: float
    life_reduction: float
    weld_type: str
    surface_condition: str
    inspection_method: str
    inspection_extent_percent: float
    quality_level_status: str

    def to_dict(self) -> dict:
        return asdict(self)


def _curve(curve: SNCurveRecord | str) -> SNCurveRecord:
    if not isinstance(curve, (SNCurveRecord, str)):
        raise WeldFactorInputError("curve must be a smooth-bar SNCurveRecord")
    curve_id = curve if isinstance(curve, str) else curve.curve_id
    if not isinstance(curve_id, str) or curve_id.strip().lower() in _UNKNOWN:
        raise WeldFactorInputError("curve_id is required")
    # Checked before the library lookup, which refuses these curves too.
    if curve_id.startswith(UNCHECKED_CURVE_PREFIX):
        raise WeldFactorInputError(
            f"{curve_id}: the ASME VIII-2 library curves are not yet checked "
            "against the source (constants, amplitude or range, fit error); pass a "
            "curve record whose source has been checked (#5621)."
        )
    if curve_id in {c.curve_id for c in get_catalog().curves}:
        raise WeldFactorInputError(
            f"{curve_id}: library curves are welded-joint or base-metal design "
            "curves, none recorded as a Division 2 smooth-bar curve; a welded-joint "
            "curve already holds the weld notch, so the factor would be counted "
            "twice. Pass a checked smooth-bar curve record with its own curve_id "
            "(#5621)."
        )
    if isinstance(curve, str) or curve.curve_class != "smooth-bar":
        raise WeldFactorInputError(
            f"{curve_id}: pass a checked SNCurveRecord with curve_class='smooth-bar' (#5621)"
        )
    for name in ("m1", "m2", "log_a1", "log_a2"):
        value = getattr(curve, name)
        if value is None and name in ("m2", "log_a2"):
            continue
        if not _finite(value) or (name.startswith("m") and value <= 0):
            raise WeldFactorInputError(f"invalid curve {name}")
    if (curve.m2 is None) != (curve.log_a2 is None):
        raise WeldFactorInputError("curve requires both m2 and log_a2 for a second slope")
    if curve.m2 is not None:
        try:
            switch = curve.switch_stress
        except (ArithmeticError, ValueError, TypeError) as exc:
            raise WeldFactorInputError("invalid curve switch stress") from exc
        if switch is None or not _finite(switch) or switch <= 0:
            raise WeldFactorInputError("curve requires a positive, finite switch stress")
    return curve


def weld_fatigue_life(
    stress_range_mpa: float,
    curve: SNCurveRecord | str,
    *,
    quality: WeldQuality,
    factor: float,
    factor_basis: str,
    stress_includes_weld_notch: bool,
) -> WeldFatigueResult:
    """Allowable cycles at a weld with the strength reduction factor applied once.

    Supply the edition, table and page in ``factor_basis`` or identify an
    assumed example. Use a smooth-bar record fitted to full stress range
    in MPa. A design margin is not established by this screen.
    """
    if not isinstance(quality, WeldQuality):
        raise WeldFactorInputError("quality must be a WeldQuality")
    if not _finite(stress_range_mpa) or stress_range_mpa <= 0:
        raise WeldFactorInputError("stress_range_mpa must be positive and finite")
    if not _finite(factor) or factor < 1.0:
        raise WeldFactorInputError("factor must be finite and at least 1.0")
    if not isinstance(factor_basis, str) or factor_basis.strip().lower() in _UNKNOWN:
        raise WeldFactorInputError(
            "factor_basis requires the edition, table and page or a stated assumption"
        )
    if not isinstance(stress_includes_weld_notch, bool):
        raise WeldFactorInputError(
            "stress_includes_weld_notch must be stated as True or False, so that the "
            "factor is neither applied twice nor left out"
        )
    record = _curve(curve)
    applied = 0 if stress_includes_weld_notch else 1
    effective = float(stress_range_mpa) * (float(factor) if applied else 1.0)
    if not math.isfinite(effective):
        raise WeldFactorInputError("effective_stress_range_mpa overflows")
    try:
        with np.errstate(over="raise", under="raise", invalid="raise", divide="raise"):
            n_factor = float(record.cycles(effective))
            n_plain = float(record.cycles(stress_range_mpa))
    except ArithmeticError as exc:
        raise WeldFactorInputError("curve life outside numeric range") from exc
    if not (0 < n_factor <= n_plain and math.isfinite(n_plain / n_factor)):
        raise WeldFactorInputError("curve life must be positive, finite and non-increasing")
    return WeldFatigueResult(
        curve_id=record.curve_id,
        stress_range_mpa=float(stress_range_mpa),
        stress_includes_weld_notch=stress_includes_weld_notch,
        factor=float(factor),
        factor_basis=factor_basis.strip(),
        factor_applied_times=applied,
        effective_stress_range_mpa=effective,
        allowable_cycles=n_factor,
        allowable_cycles_without_factor=n_plain,
        life_reduction=n_plain / n_factor,
        weld_type=quality.weld_type,
        surface_condition=quality.surface_condition,
        inspection_method=quality.inspection_method,
        inspection_extent_percent=float(quality.inspection_extent_percent),
        quality_level_status=(
            "User-supplied factor and curve assumed. Quality level and design life "
            "not established. ASME VIII-2 (2021) §5.5.3, Tables 5.11 and 5.12 "
            "assumed from #5621 and library edition, tables unavailable. "
            "Screening result. Verify with a qualified engineer before use."
        ),
    )
