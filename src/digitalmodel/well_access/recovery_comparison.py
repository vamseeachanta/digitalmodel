# ABOUTME: Dry-tree vs subsea field recovery comparison from BSEE-style cumulative production.
# ABOUTME: Per-well cumulative (or recovery factor when OOIP is given), with confounding caveats.
"""
digitalmodel.well_access.recovery_comparison
============================================

Compare fields of different access architecture (dry tree vs subsea) on
cumulative oil per well, and on recovery factor ``cumulative / OOIP`` where an
OOIP is supplied (#893). All fields shall count wells in the same unit (for
example distinct ``API_WELL_NUMBER`` in BSEE OGOR-A, which counts sidetracks).

The architecture effect is separable only within a play that holds both a
dry-tree and a subsea field. When each architecture sits in a different play
(Mars, Miocene, vs Julia and Stones, Lower Tertiary), the per-well difference
mixes architecture with reservoir quality, and the result says so. A subsea
Miocene analog (Thunder Horse, MC778) gives the Miocene a within-play ratio;
a play that still holds one architecture only is named in a caveat.

"Miocene" groups by epoch, not by chronozone. Mars (MC807) is Upper Miocene
and Pliocene (BSEE 2024 Sands Atlas chronozones MUU, MLU, PL) and Thunder
Horse (MC778) is middle and lower Miocene (chronozones MMM, MML, MLM; BP,
Loveland, AAPG 2017). The two fields share no atlas play, so their Miocene
ratio still mixes chronozone and depth with architecture: it is separable at
the level of the epoch only.

Accepted inputs: ``cumulative_oil_bbl`` finite and >= 0; ``well_count`` a whole
number > 0; ``producing_years`` and ``ooip_bbl`` None or finite and > 0, with
``ooip_bbl`` >= ``cumulative_oil_bbl``; ``name``, ``play`` and
``well_count_unit`` non-empty text; ``access_class`` an ``AccessClass``;
``ooip_lower_bound`` a bool, True only with an ``ooip_bbl``;
``production_scope`` None (not stated) or the text ``"field"`` or ``"lease"``
(case and surrounding blanks ignored).

All fields shall also sum oil and count wells over one scope: a BSEE field
code (Mars, MC807) and a lease (Julia, G20351) cover different areas, so a
field's recovery factor on its atlas OOIP needs the field's cumulative.
``compare_recovery`` refuses a mix of scopes, an unstated one included.

``field_ooip`` sums the per-sand oil in place (column ``OIP``, bbl) of the BSEE
Gulf of America Gas and Oil Sands Atlas for one field, and counts the sands
that report none. Such an OOIP is a lower bound, so the recovery factor built
on it is an upper bound, and ``compare_recovery`` says so.

``recovery_table`` renders a ``RecoveryComparison`` as a Markdown side-by-side
table (oil in MMbbl, recovery factor in percent) with the within-play ratio and
the caveats, for the article and the memo.
"""

from __future__ import annotations

from dataclasses import dataclass
from typing import Optional, Sequence

import numpy as np

from digitalmodel.common.validate import in_range, non_negative, non_negative_values, positive

from .models import AccessClass


@dataclass(frozen=True)
class FieldRecord:
    """Cumulative production of one field, as read from BSEE OGOR-A."""

    name: str
    access_class: AccessClass
    play: str
    cumulative_oil_bbl: float
    well_count: int
    well_count_unit: str
    producing_years: Optional[float] = None
    ooip_bbl: Optional[float] = None
    ooip_lower_bound: bool = False
    production_scope: Optional[str] = None


_SCOPES = ("field", "lease")


def _scope(name: str, value: object) -> Optional[str]:
    if value is None:
        return None
    scope = _text(f"{name} production_scope", value).lower()
    if scope not in _SCOPES:
        raise ValueError(f"{name}: production_scope must be one of {_SCOPES}, got {value!r}")
    return scope


@dataclass(frozen=True)
class FieldOOIP:
    """Oil in place of one field, summed over its atlas sands."""

    field_code: str
    ooip_bbl: float
    reported_sands: int
    unreported_sands: int
    lower_bound: bool


def field_ooip(field_code: str, sand_oip_bbl: object, unreported_sands: object = 0) -> FieldOOIP:
    """Sum the atlas oil in place (bbl) of the sands of one field.

    ``sand_oip_bbl`` holds the ``OIP`` value of each sand that reports one: a
    non-empty 1-D sequence or array, finite and >= 0, with a sum > 0.
    ``unreported_sands`` counts the field's sands with a blank ``OIP``: a whole
    number >= 0. When it is above zero the sum is a lower bound.
    """
    code = _text("field_code", field_code)
    values = non_negative_values(f"{code} sand_oip_bbl", sand_oip_bbl)
    if values.ndim != 1 or values.size == 0:
        raise ValueError(f"{code} sand_oip_bbl must be a non-empty 1-D list of sands")
    total = positive(f"{code} oil in place", values.sum())
    missing = non_negative(f"{code} unreported_sands", unreported_sands)
    if not missing.is_integer():
        raise ValueError(f"{code} unreported_sands must be a whole number, got {unreported_sands!r}")
    return FieldOOIP(code, total, int(values.size), int(missing), missing > 0)


@dataclass(frozen=True)
class RecoveryRow:
    name: str
    access_class: AccessClass
    play: str
    cumulative_oil_bbl: float
    well_count: int
    cum_per_well_bbl: float
    cum_per_well_year_bbl: Optional[float]
    recovery_factor: Optional[float]


@dataclass(frozen=True)
class RecoveryComparison:
    rows: tuple[RecoveryRow, ...]
    well_count_unit: str
    architecture_effect_separable: bool
    within_play_dry_to_subsea_ratio: dict[str, float]
    caveats: tuple[str, ...]
    production_scope: Optional[str] = None


def _is_dry(access_class: AccessClass) -> bool:
    return access_class is not AccessClass.SUBSEA_HUB_SPOKE


def _mixed_plays(rows: Sequence[RecoveryRow]) -> list[str]:
    """Plays that hold both a dry-tree and a subsea row, sorted."""
    return [p for p in sorted({r.play for r in rows})
            if len({_is_dry(r.access_class) for r in rows if r.play == p}) == 2]


def _text(label: str, value: object) -> str:
    if not isinstance(value, str) or not value.strip():
        raise TypeError(f"{label} must be non-empty text, got {value!r}")
    return value.strip()


def _row(f: FieldRecord) -> RecoveryRow:
    name = _text("name", f.name)
    if not isinstance(f.access_class, AccessClass):
        raise TypeError(f"{name}: access_class must be an AccessClass, got {f.access_class!r}")
    cum = non_negative(f"{name} cumulative_oil_bbl", f.cumulative_oil_bbl)
    wells = positive(f"{name} well_count", f.well_count)
    if not wells.is_integer():
        raise ValueError(f"{name} well_count must be a whole number, got {f.well_count!r}")
    per_well = cum / wells
    per_year = None
    if f.producing_years is not None:
        per_year = per_well / positive(f"{name} producing_years", f.producing_years)
    rf = None
    if f.ooip_bbl is not None:
        ooip = positive(f"{name} ooip_bbl", f.ooip_bbl)
        if cum > ooip:
            raise ValueError(f"{name}: cumulative oil {cum} exceeds OOIP {ooip}")
        rf = cum / ooip
    if not isinstance(f.ooip_lower_bound, (bool, np.bool_)):
        raise TypeError(f"{name}: ooip_lower_bound must be a bool, got {f.ooip_lower_bound!r}")
    if f.ooip_lower_bound and rf is None:
        raise ValueError(f"{name}: ooip_lower_bound needs an ooip_bbl")
    return RecoveryRow(name, f.access_class, _text("play", f.play), cum, int(wells),
                       per_well, per_year, rf)


def compare_recovery(fields: Sequence[FieldRecord]) -> RecoveryComparison:
    """Side-by-side recovery comparison of dry-tree and subsea fields.

    Returns one row per field, the dry-to-subsea ratio of pooled cumulative
    per well within each play that holds both architectures, and caveats.
    The ratio is >= 0; a play whose pooled subsea oil per well is zero has no
    ratio (it would be infinite or undefined), but it still holds both
    architectures, so the "no play holds both" caveat does not fire for it.
    Raises ``ValueError`` for an empty input, repeated names, mixed
    well-count units or mixed production scopes (field, lease, not stated).
    """
    if not fields:
        raise ValueError("fields must hold at least one FieldRecord")
    units = {_text("well_count_unit", f.well_count_unit) for f in fields}
    if len(units) != 1:
        raise ValueError(f"all fields shall count wells in one unit, got {sorted(units)}")
    rows = tuple(_row(f) for f in fields)
    scopes = {_scope(r.name, f.production_scope) for r, f in zip(rows, fields)}
    if len(scopes) != 1:
        raise ValueError("all fields shall sum oil and count wells over one scope, got "
                         + ", ".join(sorted(str(s) for s in scopes)))
    if len({r.name for r in rows}) != len(rows):
        raise ValueError("field names must be unique")

    ratios: dict[str, float] = {}
    for play in sorted({r.play for r in rows}):
        pooled = {}
        for dry in (True, False):
            group = [r for r in rows if r.play == play and _is_dry(r.access_class) is dry]
            if group:
                pooled[dry] = (sum(r.cumulative_oil_bbl for r in group)
                               / sum(r.well_count for r in group))
        if len(pooled) == 2 and pooled[False] > 0:
            ratios[play] = pooled[True] / pooled[False]

    caveats = []
    both = len({_is_dry(r.access_class) for r in rows}) == 2
    mixed = _mixed_plays(rows)
    if both and not mixed:
        caveats.append("architecture and play are confounded: no play holds both a "
                       "dry-tree and a subsea field, so the per-well difference mixes "
                       "architecture with reservoir quality")
    elif both:
        single = [p for p in sorted({r.play for r in rows})
                  if len({_is_dry(r.access_class) for r in rows if r.play == p}) == 1]
        if single:
            caveats.append("architecture and play are confounded in " + ", ".join(single)
                           + ": each holds one architecture only, so its per-well "
                           "difference against another play mixes architecture with "
                           "reservoir quality")
    if any(r.recovery_factor is None for r in rows):
        caveats.append("cumulative oil per well is not a recovery factor: OOIP not "
                       "supplied for every field")
    bounded = [f.name.strip() for f in fields if f.ooip_lower_bound]
    if bounded:
        caveats.append("OOIP omits sands that report no oil in place for "
                       + ", ".join(bounded) + ": the recovery factor is an upper bound")
    years = {r.name: f.producing_years for r, f in zip(rows, fields)}
    if None in years.values() or len(set(years.values())) > 1:
        caveats.append("fields differ in producing age (or age not given): "
                       "cumulative per well is not comparable as ultimate recovery")
    return RecoveryComparison(rows, units.pop(), bool(ratios), ratios, tuple(caveats),
                              scopes.pop())


def _cell(label: str, value: object) -> str:
    text = _text(label, value)
    if "|" in text or "\n" in text or "\r" in text:
        raise ValueError(f"{label} must not hold '|' or a line break, got {value!r}")
    return text


def _mmbbl(label: str, value: object) -> str:
    # + 0.0 turns a negative zero, which non_negative accepts, into 0.0.
    return f"{non_negative(label, value) / 1e6 + 0.0:,.2f}"


def _ratios(comparison: RecoveryComparison) -> str:
    given = comparison.within_play_dry_to_subsea_ratio
    if not isinstance(given, dict):
        raise TypeError(f"within_play_dry_to_subsea_ratio must be a dict, got {given!r}")
    cells = {_cell("play", play): f"{non_negative(f'{play} ratio', ratio) + 0.0:.2f}"
             for play, ratio in given.items()}
    for play in _mixed_plays(comparison.rows):
        cells.setdefault(play, "undefined (subsea oil per well is zero)")
    return ", ".join(f"{play}: {cells[play]}" for play in sorted(cells))


def recovery_table(comparison: RecoveryComparison) -> str:
    """Render ``comparison`` as a Markdown side-by-side table with its caveats.

    Oil volumes are in MMbbl (two decimals), the recovery factor in percent
    (one decimal); a value not supplied prints ``n/a``. The caption follows the
    table. A play holding both architectures with no ratio prints
    ``undefined (subsea oil per well is zero)``.

    Accepted input: a ``RecoveryComparison`` whose ``rows`` is a non-empty
    tuple of ``RecoveryRow``; ``cumulative_oil_bbl`` and ``cum_per_well_bbl``
    real, finite and >= 0; ``cum_per_well_year_bbl`` None or so;
    ``recovery_factor`` None or in [0, 1]; ``well_count`` a whole number > 0;
    ``within_play_dry_to_subsea_ratio`` a dict from play text to a ratio
    finite and >= 0; ``caveats`` a tuple of text; text cells non-empty, with
    no ``|`` or line break. Booleans, masked, NaN, None, time and complex
    values are refused (``digitalmodel.common.validate``). Raises
    ``TypeError``/``ValueError`` for anything else.
    """
    if not isinstance(comparison, RecoveryComparison):
        raise TypeError(f"comparison must be a RecoveryComparison, got {comparison!r}")
    unit = _cell("well_count_unit", comparison.well_count_unit)
    if not isinstance(comparison.rows, tuple) or not comparison.rows:
        raise TypeError(f"rows must be a non-empty tuple, got {comparison.rows!r}")
    if not isinstance(comparison.caveats, tuple):
        raise TypeError(f"caveats must be a tuple, got {comparison.caveats!r}")
    lines = [
        f"| Field | Architecture | Play | Cumulative oil (MMbbl) | Wells ({unit}) "
        "| Oil per well (MMbbl) | Oil per well-year (MMbbl/yr) | Recovery factor |",
        "|---|---|---|---:|---:|---:|---:|---:|",
    ]
    for r in comparison.rows:
        if not isinstance(r, RecoveryRow):
            raise TypeError(f"rows must hold RecoveryRow, got {r!r}")
        name = _cell("name", r.name)
        if not isinstance(r.access_class, AccessClass):
            raise TypeError(f"{name}: access_class must be an AccessClass, got {r.access_class!r}")
        wells = positive(f"{name} well_count", r.well_count)
        if not wells.is_integer():
            raise ValueError(f"{name} well_count must be a whole number, got {r.well_count!r}")
        per_year = ("n/a" if r.cum_per_well_year_bbl is None
                    else _mmbbl(f"{name} cum_per_well_year_bbl", r.cum_per_well_year_bbl))
        rf = ("n/a" if r.recovery_factor is None
              else f"{100 * in_range(f'{name} recovery_factor', r.recovery_factor, 0, 1) + 0.0:.1f}%")
        lines.append(
            f"| {name} | {r.access_class.value} | {_cell('play', r.play)} "
            f"| {_mmbbl(f'{name} cumulative_oil_bbl', r.cumulative_oil_bbl)} | {int(wells)} "
            f"| {_mmbbl(f'{name} cum_per_well_bbl', r.cum_per_well_bbl)} | {per_year} | {rf} |"
        )
    scope = comparison.production_scope
    scope = "" if scope is None else f", per {_scope('comparison', scope)}"
    ratios = _ratios(comparison)
    lines += ["", "Table: dry-tree vs subsea recovery comparison, cumulative oil per "
              f"well counted as {unit}{scope}.", "",
              "Within-play dry/subsea ratio of oil per well: "
              + (ratios or "none (no play holds both architectures)")]
    if comparison.caveats:
        lines += ["", "Caveats:"] + [f"- {_cell('caveat', c)}" for c in comparison.caveats]
    return "\n".join(lines) + "\n"
