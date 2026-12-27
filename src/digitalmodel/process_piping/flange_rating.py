"""ASME B16.5 flange pressure-temperature rating from a user-supplied table.

The B16.5 rating tables are copyrighted, so this module ships none. The user
supplies one YAML table per material group (psig at deg F, as in Mandatory
Appendix II of the standard) and the edition it was typed from:

    edition: "ASME B16.5-<year>"
    lowest_row: "-20 to 100 F"      # or "Min. to 100 F"
    group: "1.1"
    source: "Table II-2-1.1, ASME B16.5-<year>"
    classes:
      150: {temperatures_f: [...], pressures_psig: [...]}

Rules applied, as read in ASME B16.5-2013 (the edition held for checking):
- linear interpolation between tabulated temperatures, none between
  classes: para. 2.1, p. 2;
- rating at the shell temperature, and the -20 F lowest-row limit of that
  edition: para. 2.4, p. 2;
- system test at 1.5 x the 100 F rating rounded off to the next higher
  25 psi: para. 2.6, pp. 2-3; shell test of flanged fittings, the same
  rule: para. 8.2.2, p. 14.
The "Min. to 100 F" lowest row of later editions is applied as described
in issue #3844, as read; confirm against the cited edition. Above the
highest tabulated temperature the lookup is refused.
"""

from __future__ import annotations

import math
from dataclasses import dataclass
from pathlib import Path
from typing import Mapping, Optional, Sequence

import yaml

from digitalmodel.citations.schema import Citation

from ._basis import _isfinite, citations, is_real, positive
from .pressure import HydrotestResult, hydrotest_pressure

PSI_TO_PA = 6894.757293168
OLD_LOWEST_ROW = "-20 to 100 F"
MIN_LOWEST_ROW = "Min. to 100 F"
OLD_ROW_MINIMUM_F = -20.0
LOWEST_ROW_TOP_F = 100.0
SHELL_TEST_FACTOR = 1.5
SHELL_TEST_INCREMENT_PSI = 25.0
PIPING_CODE_NOTE = (
    "Minimum temperature is set by the piping code and material rules, "
    "not by the flange table."
)


@dataclass(frozen=True)
class ClassRating:
    temperatures_f: tuple[float, ...]
    pressures_psig: tuple[float, ...]


@dataclass(frozen=True)
class RatingTable:
    """One material group from one edition; user-supplied, not shipped."""

    edition: str
    lowest_row: str
    group: str
    source: str
    classes: Mapping[int, ClassRating]


@dataclass(frozen=True)
class RatingResult:
    pressure_class: int
    group: str
    temperature_f: float
    rated_pressure_psig: float
    edition: str
    source: str
    minimum_design_metal_temperature_f: Optional[float]
    minimum_temperature_basis: Optional[str]
    notes: tuple[str, ...]
    citations: tuple[Citation, ...]


@dataclass(frozen=True)
class ClassCheck:
    pressure_class: int
    rated_pressure_psig: float
    utilisation: float
    passes: bool


@dataclass(frozen=True)
class ClassSelection:
    design_pressure_psig: float
    design_temperature_f: float
    lowest_passing_class: Optional[int]
    checks: tuple[ClassCheck, ...]
    edition: str
    group: str
    notes: tuple[str, ...]


@dataclass(frozen=True)
class ShellTestResult:
    pressure_class: int
    group: str
    rating_100f_psig: float
    unrounded_psig: float
    shell_test_psig: float
    shell_test_pa: float
    edition: str
    citations: tuple[Citation, ...]


def _finite(value, name: str) -> float:
    """A real finite scalar; an integer too large for a float is ValueError (#7112, F8)."""
    if not is_real(value) or not _isfinite(name, value):
        raise ValueError(f"{name} must be a finite number")
    return float(value)


def _pressure_class(raw) -> int:
    """A positive integer class key, as typed: 150, "150" or 150.0 (#7112, F7).

    A fractional, Boolean, zero or negative key is refused, not truncated, so a
    typing error cannot relabel a rating as another class.
    """
    value = raw
    if isinstance(raw, str):
        text = raw.strip()
        value = int(text) if text.isdecimal() else None
    elif is_real(raw) and _isfinite("pressure class", raw) and float(raw).is_integer():
        value = int(raw)
    if type(value) is not int or value <= 0:
        raise ValueError(f"pressure class {raw!r} must be a positive integer such as 150")
    if value not in (150, 300, 400, 600, 900, 1500, 2500):
        raise ValueError(f"pressure class {value} is outside the B16.5 scope")
    return value


def rating_table_from_mapping(data: Mapping) -> RatingTable:
    """Validate a rating-table mapping; refuse a table that cannot be trusted."""
    edition = data.get("edition")
    if not isinstance(edition, str) or not edition.strip():
        raise ValueError("rating table has no edition; state the B16.5 edition it was typed from")
    lowest_row = data.get("lowest_row")
    if lowest_row not in (OLD_LOWEST_ROW, MIN_LOWEST_ROW):
        raise ValueError(
            f"lowest_row must be {OLD_LOWEST_ROW!r} or {MIN_LOWEST_ROW!r}, as printed in the edition"
        )
    group = data.get("group")
    if group is None or not str(group).strip():
        raise ValueError("rating table has no material group")
    source = data.get("source")
    if not isinstance(source, str) or not source.strip():
        raise ValueError("rating table has no source line (table number and edition)")
    raw_classes = data.get("classes")
    if not isinstance(raw_classes, Mapping) or not raw_classes:
        raise ValueError("rating table has no classes")
    classes: dict[int, ClassRating] = {}
    for raw_class, row in raw_classes.items():
        pressure_class = _pressure_class(raw_class)
        if not isinstance(row, Mapping):
            raise ValueError(f"Class {pressure_class} row must be a mapping with temperatures_f and pressures_psig")
        if pressure_class in classes:
            raise ValueError(f"Class {pressure_class} is given twice")
        for key in ("temperatures_f", "pressures_psig"):
            values = row.get(key, [])
            if isinstance(values, (str, bytes, bytearray)) or not isinstance(values, Sequence):
                raise ValueError(f"Class {pressure_class} {key} must be an ordered sequence")
        temps = [_finite(t, f"Class {pressure_class} temperature") for t in row.get("temperatures_f", [])]
        pressures = [_finite(p, f"Class {pressure_class} pressure") for p in row.get("pressures_psig", [])]
        if not temps or len(temps) != len(pressures):
            raise ValueError(
                f"Class {pressure_class}: temperatures and pressures must be non-empty and the same length"
            )
        if any(b <= a for a, b in zip(temps, temps[1:])):
            raise ValueError(f"Class {pressure_class}: temperatures must increase")
        if any(b > a for a, b in zip(pressures, pressures[1:])):
            raise ValueError(f"Class {pressure_class}: rated pressure must not rise with temperature")
        positive(**{f"class_{pressure_class}_pressure_{i}": p for i, p in enumerate(pressures)})
        classes[pressure_class] = ClassRating(tuple(temps), tuple(pressures))
    return RatingTable(edition.strip(), lowest_row, str(group), source.strip(), dict(sorted(classes.items())))


class _RatingLoader(yaml.SafeLoader):
    def construct_mapping(self, node, deep=False):
        mapping = super().construct_mapping(node, deep=deep)
        if len(mapping) != len(node.value):
            raise ValueError("duplicate rating table key")
        return mapping


def load_rating_table(path: str | Path) -> RatingTable:
    """Read and validate a user-supplied YAML rating table."""
    with open(path, encoding="utf-8") as handle:
        data = yaml.load(handle, Loader=_RatingLoader)
    if not isinstance(data, Mapping):
        raise ValueError(f"{path}: rating table must be a mapping")
    return rating_table_from_mapping(data)


def _interpolate(row: ClassRating, temperature_f: float) -> float:
    temps, pressures = row.temperatures_f, row.pressures_psig
    if temperature_f <= temps[0]:
        return pressures[0]
    for (t0, p0), (t1, p1) in zip(zip(temps, pressures), zip(temps[1:], pressures[1:])):
        if temperature_f <= t1:
            return p0 + (p1 - p0) * (temperature_f - t0) / (t1 - t0)
    raise AssertionError("unreachable: upper limit checked by caller")


def rated_pressure(
    table: RatingTable,
    pressure_class: int,
    temperature_f: float,
    *,
    minimum_design_metal_temperature_f: Optional[float] = None,
    minimum_temperature_basis: Optional[str] = None,
) -> RatingResult:
    """Rated pressure, psig, at a shell temperature, deg F.

    Linear interpolation between tabulated points (B16.5-2013 para. 2.1,
    p. 2, as read). Refused above the highest tabulated temperature.
    Lowest row, by the table's edition:
    - "-20 to 100 F": the lowest tabulated rating applies down to -20 F;
      below -20 F is refused.
    - "Min. to 100 F": the lowest tabulated rating applies below 100 F,
      down to a stated minimum design metal temperature whose basis (for
      example B31.3 323.2.2) must be given; the minimum is set by the
      piping code, not the flange table. As read; confirm against the
      cited edition.
    The edition is recorded in the result.
    """
    t = _finite(temperature_f, "temperature_f")
    row = table.classes.get(pressure_class)
    if row is None:
        raise ValueError(
            f"Class {pressure_class} is not in the table for group {table.group} "
            f"(classes {sorted(table.classes)}); interpolation between classes is not permitted"
        )
    top = row.temperatures_f[-1]
    if t > top:
        raise ValueError(
            f"{t:g} F is above the highest tabulated temperature {top:g} F for "
            f"group {table.group} Class {pressure_class} ({table.edition})"
        )
    notes: list[str] = []
    mdmt = None
    basis = None
    if t < row.temperatures_f[0] and row.temperatures_f[0] > LOWEST_ROW_TOP_F:
        raise ValueError(
            f"{t:g} F is below the lowest tabulated temperature {row.temperatures_f[0]:g} F, "
            "and the table has no 100 F row"
        )
    if table.lowest_row == OLD_LOWEST_ROW:
        if t < OLD_ROW_MINIMUM_F:
            raise ValueError(
                f"{t:g} F is below -20 F, the lowest row of {table.edition} "
                f"('{OLD_LOWEST_ROW}'); this table gives no rating there"
            )
    elif t < LOWEST_ROW_TOP_F:
        if minimum_design_metal_temperature_f is None:
            raise ValueError(
                f"{t:g} F is in the '{MIN_LOWEST_ROW}' row of {table.edition}: state the "
                "minimum design metal temperature and its basis (for example the "
                "B31.3 323.2.2 impact-test exemption)"
            )
    if minimum_design_metal_temperature_f is not None:
        mdmt = _finite(minimum_design_metal_temperature_f, "minimum_design_metal_temperature_f")
        if not isinstance(minimum_temperature_basis, str) or not minimum_temperature_basis.strip():
            raise ValueError(
                "state the basis of the minimum design metal temperature "
                "(for example the B31.3 323.2.2 impact-test exemption)"
            )
        basis = minimum_temperature_basis.strip()
        if t < mdmt:
            raise ValueError(
                f"{t:g} F is below the stated minimum design metal temperature {mdmt:g} F ({basis})"
            )
        notes.append(PIPING_CODE_NOTE + f" Stated minimum {mdmt:g} F, basis: {basis}.")
    return RatingResult(
        pressure_class=pressure_class,
        group=table.group,
        temperature_f=t,
        rated_pressure_psig=_interpolate(row, t),
        edition=table.edition,
        source=table.source,
        minimum_design_metal_temperature_f=mdmt,
        minimum_temperature_basis=basis,
        notes=tuple(notes),
        citations=citations("b16_5"),
    )


def select_class(
    table: RatingTable,
    design_pressure_psig: float,
    design_temperature_f: float,
    *,
    minimum_design_metal_temperature_f: Optional[float] = None,
    minimum_temperature_basis: Optional[str] = None,
) -> ClassSelection:
    """Lowest class whose rating >= design pressure, with utilisation per class.

    Utilisation = design pressure / rated pressure; a class passes at
    utilisation <= 1. None is reported when no tabulated class passes.
    """
    positive(design_pressure_psig=design_pressure_psig)
    checks = []
    notes: tuple[str, ...] = ()
    for pressure_class in table.classes:
        rating = rated_pressure(
            table,
            pressure_class,
            design_temperature_f,
            minimum_design_metal_temperature_f=minimum_design_metal_temperature_f,
            minimum_temperature_basis=minimum_temperature_basis,
        )
        notes = rating.notes
        utilisation = design_pressure_psig / rating.rated_pressure_psig
        checks.append(
            ClassCheck(pressure_class, rating.rated_pressure_psig, utilisation,
                       design_pressure_psig <= rating.rated_pressure_psig)
        )
    lowest = next((c.pressure_class for c in checks if c.passes), None)
    return ClassSelection(
        float(design_pressure_psig), float(design_temperature_f), lowest,
        tuple(checks), table.edition, table.group, notes,
    )


def shell_test_pressure(table: RatingTable, pressure_class: int) -> ShellTestResult:
    """1.5 x the 100 F rating, rounded up to the next 25 psi increment.

    B16.5-2013 para. 2.6, pp. 2-3 and para. 8.2.2, p. 14, as read; confirm
    against the cited edition. An exact multiple of 25 psi is kept.
    """
    row = table.classes.get(pressure_class)
    if row is None:
        raise ValueError(f"Class {pressure_class} is not in the table for group {table.group}")
    if not row.temperatures_f[0] <= LOWEST_ROW_TOP_F <= row.temperatures_f[-1]:
        raise ValueError(f"Class {pressure_class}: the table has no 100 F rating")
    rating_100 = _interpolate(row, LOWEST_ROW_TOP_F)
    unrounded = SHELL_TEST_FACTOR * rating_100
    steps = math.ceil(round(unrounded / SHELL_TEST_INCREMENT_PSI, 9))
    test_psig = steps * SHELL_TEST_INCREMENT_PSI
    return ShellTestResult(
        pressure_class, table.group, rating_100, unrounded, test_psig,
        test_psig * PSI_TO_PA, table.edition, citations("b16_5"),
    )


def hydrotest_with_flange_limit(shell: ShellTestResult, **hydrotest_inputs) -> HydrotestResult:
    """Run `pressure.hydrotest_pressure` with the flange shell test as the component limit."""
    return hydrotest_pressure(component_test_limit_pa=shell.shell_test_pa, **hydrotest_inputs)
