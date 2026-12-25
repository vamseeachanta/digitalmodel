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
mixes architecture with reservoir quality, and the result says so.

Accepted inputs: ``cumulative_oil_bbl`` finite and >= 0; ``well_count`` a whole
number > 0; ``producing_years`` and ``ooip_bbl`` None or finite and > 0, with
``ooip_bbl`` >= ``cumulative_oil_bbl``; ``name``, ``play`` and
``well_count_unit`` non-empty text; ``access_class`` an ``AccessClass``.

``recovery_table`` renders a ``RecoveryComparison`` as a Markdown side-by-side
table (oil in MMbbl, recovery factor in percent) with the within-play ratio and
the caveats, for the article and the memo.
"""

from __future__ import annotations

from dataclasses import dataclass
from typing import Optional, Sequence

from digitalmodel.common.validate import in_range, non_negative, positive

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


def _is_dry(access_class: AccessClass) -> bool:
    return access_class is not AccessClass.SUBSEA_HUB_SPOKE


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
    return RecoveryRow(name, f.access_class, _text("play", f.play), cum, int(wells),
                       per_well, per_year, rf)


def compare_recovery(fields: Sequence[FieldRecord]) -> RecoveryComparison:
    """Side-by-side recovery comparison of dry-tree and subsea fields.

    Returns one row per field, the dry-to-subsea ratio of pooled cumulative
    per well within each play that holds both architectures, and caveats.
    Raises ``ValueError`` for an empty input, repeated names or mixed
    well-count units.
    """
    if not fields:
        raise ValueError("fields must hold at least one FieldRecord")
    units = {_text("well_count_unit", f.well_count_unit) for f in fields}
    if len(units) != 1:
        raise ValueError(f"all fields shall count wells in one unit, got {sorted(units)}")
    rows = tuple(_row(f) for f in fields)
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
    if both and not ratios:
        caveats.append("architecture and play are confounded: no play holds both a "
                       "dry-tree and a subsea field, so the per-well difference mixes "
                       "architecture with reservoir quality")
    if any(r.recovery_factor is None for r in rows):
        caveats.append("cumulative oil per well is not a recovery factor: OOIP not "
                       "supplied for every field")
    years = {r.name: f.producing_years for r, f in zip(rows, fields)}
    if None in years.values() or len(set(years.values())) > 1:
        caveats.append("fields differ in producing age (or age not given): "
                       "cumulative per well is not comparable as ultimate recovery")
    return RecoveryComparison(rows, units.pop(), bool(ratios), ratios, tuple(caveats))


def _cell(label: str, value: object) -> str:
    text = _text(label, value)
    if "|" in text or "\n" in text or "\r" in text:
        raise ValueError(f"{label} must not hold '|' or a line break, got {value!r}")
    return text


def _mmbbl(label: str, value: object) -> str:
    return f"{non_negative(label, value) / 1e6:,.2f}"


def recovery_table(comparison: RecoveryComparison) -> str:
    """Render ``comparison`` as a Markdown side-by-side table with its caveats.

    Oil volumes are in MMbbl (two decimals), the recovery factor in percent
    (one decimal); a value not supplied prints ``n/a``. The caption follows the
    table. Raises ``TypeError`` when ``comparison`` is not a
    ``RecoveryComparison`` and ``TypeError``/``ValueError`` for a row value
    outside the domain ``compare_recovery`` produces.
    """
    if not isinstance(comparison, RecoveryComparison):
        raise TypeError(f"comparison must be a RecoveryComparison, got {comparison!r}")
    unit = _cell("well_count_unit", comparison.well_count_unit)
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
              else f"{100 * in_range(f'{name} recovery_factor', r.recovery_factor, 0, 1):.1f}%")
        lines.append(
            f"| {name} | {r.access_class.value} | {_cell('play', r.play)} "
            f"| {_mmbbl(f'{name} cumulative_oil_bbl', r.cumulative_oil_bbl)} | {int(wells)} "
            f"| {_mmbbl(f'{name} cum_per_well_bbl', r.cum_per_well_bbl)} | {per_year} | {rf} |"
        )
    ratios = ", ".join(f"{_cell('play', play)}: {positive(f'{play} ratio', ratio):.2f}"
                       for play, ratio in comparison.within_play_dry_to_subsea_ratio.items())
    lines += ["", "Table: dry-tree vs subsea recovery comparison, cumulative oil per "
              f"well counted as {unit}.", "",
              "Within-play dry/subsea ratio of oil per well: "
              + (ratios or "none (no play holds both architectures)")]
    if comparison.caveats:
        lines += ["", "Caveats:"] + [f"- {_cell('caveat', c)}" for c in comparison.caveats]
    return "\n".join(lines) + "\n"
