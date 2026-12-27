"""Weld fatigue strength reduction factor on a smooth-bar life (#5621).

ASME Section VIII Division 2 (elastic stress route, clause 5.5.3) multiplies
the stress at a weld by a fatigue strength reduction factor that depends on
the weld type, the surface condition and the inspection carried out. Those
tables are not held in this repository, so the quality level cannot be
derived here. The caller supplies the factor together with its basis
(edition, table and page of the copy read), and the result says so.

What this module settles:

* Each of weld type, surface condition and inspection is a required input.
  A blank or "unknown" value is refused; there is no default to the best
  quality level.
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

from digitalmodel.fatigue.sn_library import SNCurveRecord, get_catalog

_UNKNOWN = {"", "unknown", "n/a", "na", "none", "not known", "tbd", "default"}

#: Library curves that #5621 requires to be checked against the source first.
UNCHECKED_CURVE_PREFIX = "ASME-VIII:"


class WeldFactorInputError(ValueError):
    """A required weld-quality input is missing, unknown or out of range."""


@dataclass(frozen=True)
class WeldQuality:
    weld_type: str
    surface_condition: str
    inspection: str

    def __post_init__(self) -> None:
        for name in ("weld_type", "surface_condition", "inspection"):
            value = getattr(self, name)
            if not isinstance(value, str) or value.strip().lower() in _UNKNOWN:
                raise WeldFactorInputError(
                    f"{name} is required and must be stated; got {value!r}. "
                    "There is no default quality level (#5621)."
                )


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
    inspection: str
    quality_level_status: str

    def to_dict(self) -> dict:
        return asdict(self)


def _curve(curve: SNCurveRecord | str) -> SNCurveRecord:
    curve_id = curve if isinstance(curve, str) else curve.curve_id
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
    if isinstance(curve, str):
        raise WeldFactorInputError(
            f"{curve_id}: pass a smooth-bar SNCurveRecord whose source has been "
            "checked; a curve id string is not accepted (#5621)."
        )
    for name in ("m1", "m2"):
        slope = getattr(curve, name)
        if slope is not None and (not math.isfinite(slope) or slope <= 0):
            raise WeldFactorInputError(f"{name} must be finite and positive")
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

    ``factor`` and ``factor_basis`` are supplied by the caller from a held
    edition of Division 2; ``factor_basis`` names edition, table and page.
    """
    # bool is an int subclass: True would read as 1 MPa or a factor of 1.0.
    if not (isinstance(stress_range_mpa, (int, float)) and not isinstance(stress_range_mpa, bool)
            and math.isfinite(stress_range_mpa) and stress_range_mpa > 0):
        raise WeldFactorInputError(f"stress_range_mpa must be positive and finite; got {stress_range_mpa!r}")
    if not (isinstance(factor, (int, float)) and not isinstance(factor, bool)
            and math.isfinite(factor) and factor >= 1.0):
        raise WeldFactorInputError(f"factor must be finite and at least 1.0; got {factor!r}")
    if not isinstance(factor_basis, str) or factor_basis.strip().lower() in _UNKNOWN:
        raise WeldFactorInputError(
            "factor_basis is required: name the edition, table and page the factor was read from"
        )
    if not isinstance(stress_includes_weld_notch, bool):
        raise WeldFactorInputError(
            "stress_includes_weld_notch must be stated as True or False, so that the "
            "factor is neither applied twice nor left out"
        )
    record = _curve(curve)
    applied = 0 if stress_includes_weld_notch else 1
    effective = stress_range_mpa * (factor if applied else 1.0)
    n_factor = float(record.cycles(effective))
    n_plain = float(record.cycles(stress_range_mpa))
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
        inspection=quality.inspection,
        quality_level_status=(
            "factor supplied by the user; quality level from the Division 2 tables "
            "not established here (tables not held in this repository)"
        ),
    )
