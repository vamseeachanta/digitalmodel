"""
Modal input for the DNV-RP-F105 free-span assessment (#3839, first slice).

A free span assessed as practised takes its natural frequencies and modal stresses from an
FE modal analysis of the as-surveyed span. This module accepts them from a plain table, so
there is no solver dependency, and turns each mode into a stress range and an annual damage.

Each mode carries its frequency, its direction (``IL`` in-line or ``CF`` cross-flow) and its
unit-amplitude stress ``A`` [MPa]: the largest bending stress amplitude caused by a modal
deflection equal to one outer diameter (A/D = 1). Stress range per DNV-RP-F105 (2006) Sec. 4:

    in-line:     S_IL = 2 A_IL (A_y / D) psi_alpha,IL gamma_s
    cross-flow:  S_CF = 2 A_CF (A_z / D) R_k gamma_s

The response amplitudes A_y/D and A_z/D come from the facade's F105 response models, which
already apply the damping reduction R_k to the cross-flow amplitude; the facade therefore
passes ``R_k = 1`` here. Damage per mode is f_n x T_year / N(S) on the DNV-RP-C203 curve of
``PipeSpanInput`` (:class:`SpanFatigueDamage`).

**The multi-mode total is an approximation, not the F105 combination.** Each mode's damage
is a full year of cycles at that mode's own maximum stress range, and the modal damages are
added as if independent. F105 (2006) Sec. 4 supports the individual stress-range equations
only. Its Appendix A combination is not implemented: the spatial coincidence of the modal
stress maxima, the reduction of weak (non-dominant) modes, the combined IL and CF stress and
the cycle frequency of the combined response are all left out. With one active mode the sum
is that mode's damage; with two or more it is the independent-mode sum.

Stress-range factors: ``gamma_s`` (F105 2006 Table 2-2 gives 1.3) and the detail SCF are
taken from ``PipeSpanInput`` (``gamma_s``, ``stress_concentration_factor``) unless passed
explicitly, so :func:`modal_fatigue` and ``FreespanVIVFatigue.assess_modes`` apply the same
factors to the same input.

:func:`modal_screening` applies the F105 (2006) Sec. 2.3.3 and 2.3.4 fatigue screens to the
lowest IL and CF mode, with the screen formulae of :mod:`span_allowable_length`, and the
Sec. 2.3.6 rule for a direct wave fatigue analysis.

Limits: one current at a time (``assess_multi_current`` is not modal yet); no wave scatter
and no direct wave loading (Morison).
"""
from __future__ import annotations

import csv
import math
from dataclasses import dataclass
from pathlib import Path
from typing import Any, Iterable, Mapping, Sequence

from digitalmodel.common import validate

from .models import PipeSpanInput, hydrodynamic_diameter
from .span_fatigue_damage import _SECONDS_PER_YEAR, SpanFatigueDamage

DIRECTIONS = ("IL", "CF")

MODAL_METHOD = (
    "S_IL = 2 A_IL (A_y/D) psi_alpha,IL gamma_s SCF; S_CF = 2 A_CF (A_z/D) R_k gamma_s SCF "
    "(DNV-RP-F105 2006 Sec. 4, per mode); D = sum over modes of f_n T_year / N(S), "
    "DNV-RP-C203 S-N curve. Independent-mode approximation: each mode's full-year damage at "
    "its own maximum stress range is added; F105 Appendix A spatial coincidence, weak-mode "
    "reduction, combined IL/CF stress and combined cycle frequency are not applied"
)
_TABLE_COLUMNS = ("frequency_hz", "direction", "unit_stress_mpa")


def _finite(name: str, value: Any, *, positive: bool = False, nonnegative: bool = False) -> float:
    """A real scalar checked by :mod:`digitalmodel.common.validate`; table text is parsed first.

    Booleans (Python or NumPy), None, complex, dates and time spans are refused as ValueError.
    """
    if isinstance(value, str):
        try:
            value = float(value)
        except ValueError:
            raise ValueError(f"{name} must be a finite number, got {value!r}") from None
    check = (validate.positive if positive else validate.non_negative if nonnegative
             else validate.finite)
    try:
        return check(name, value)
    except TypeError as exc:
        raise ValueError(str(exc)) from None


@dataclass(frozen=True)
class SpanMode:
    """One FE mode: frequency [Hz], direction (IL or CF) and unit-amplitude stress A [MPa]."""

    frequency_hz: float
    direction: str
    unit_stress_mpa: float
    label: str = ""

    def __post_init__(self) -> None:
        name = self.label or "mode"
        object.__setattr__(self, "frequency_hz",
                           _finite(f"{name} frequency_hz", self.frequency_hz, positive=True))
        object.__setattr__(self, "unit_stress_mpa",
                           _finite(f"{name} unit_stress_mpa", self.unit_stress_mpa,
                                   nonnegative=True))
        direction = str(self.direction).strip().upper()
        if direction not in DIRECTIONS:
            raise ValueError(f"{name} direction must be IL or CF, got {self.direction!r}")
        object.__setattr__(self, "direction", direction)


def span_modes(rows: Iterable[Mapping[str, Any] | SpanMode]) -> tuple[SpanMode, ...]:
    """Modes from mappings with ``frequency_hz``, ``direction``, ``unit_stress_mpa``.

    An optional ``mode`` or ``label`` names the row. Unknown columns are refused, so a
    misspelt column is not silently ignored. At least one mode is required.
    """
    modes = []
    for index, row in enumerate(rows):
        if isinstance(row, SpanMode):
            modes.append(row)
            continue
        if not isinstance(row, Mapping):
            raise ValueError(f"mode row {index} must be a mapping")
        unknown = set(row) - set(_TABLE_COLUMNS) - {"mode", "label"}
        if unknown:
            raise ValueError(f"mode row {index}: unknown column(s) {sorted(unknown)}")
        missing = [c for c in _TABLE_COLUMNS if row.get(c) in (None, "")]
        if missing:
            raise ValueError(f"mode row {index}: missing {', '.join(missing)}")
        label = str(row.get("mode", row.get("label", f"mode {index + 1}")))
        modes.append(SpanMode(row["frequency_hz"], row["direction"], row["unit_stress_mpa"],
                              label=label))
    if not modes:
        raise ValueError("at least one span mode is required")
    return tuple(modes)


class RepeatedModeFieldError(ValueError):
    """A mode table names the same field twice, so the value to use is ambiguous."""


def _repeated(names: Iterable[Any]) -> list[Any]:
    seen: set = set()
    repeated = []
    for name in names:
        if name in seen and name not in repeated:
            repeated.append(name)
        seen.add(name)
    return repeated


class ModeTableMergeKeyError(RepeatedModeFieldError):
    """A YAML mode table uses a ``<<`` merge key, which these flat tables do not accept.

    PyYAML flattens a merged mapping without checking it for repeated keys, and repeated
    or overlapping merges silently pick one value (#5740 review r3).
    """


_MERGE_TAG = "tag:yaml.org,2002:merge"


def _unique_key_loader():
    """A SafeLoader that refuses a repeated key and any ``<<`` merge key.

    ``yaml.safe_load`` keeps the last of two equal keys, so a repeated
    ``unit_stress_mpa`` would silently replace the first stress (#5740 review). A merge
    key is refused outright: the mode table is flat, and a merged mapping is flattened
    by PyYAML without passing through this check (#5740 review r3).
    """
    import yaml

    class UniqueKeyLoader(yaml.SafeLoader):
        pass

    def construct(loader, node, deep=False):
        if any(key.tag == _MERGE_TAG for key, _ in node.value):
            raise ModeTableMergeKeyError(
                f"merge key '<<' is not accepted in a mode table; write each field out "
                f"(line {node.start_mark.line + 1})")
        keys = [loader.construct_object(key, deep=True) for key, _ in node.value]
        repeated = _repeated(keys)
        if repeated:
            raise RepeatedModeFieldError(
                f"repeated key(s) {repeated} in one mapping (line {node.start_mark.line + 1})")
        return loader.construct_mapping(node, deep=deep)

    UniqueKeyLoader.add_constructor(yaml.resolver.BaseResolver.DEFAULT_MAPPING_TAG, construct)
    return UniqueKeyLoader


def load_span_modes(path: str | Path) -> tuple[SpanMode, ...]:
    """Read a mode table exported from any FE tool: CSV, or YAML (a list or ``modes:``).

    A CSV header or a YAML mapping that names a field twice is refused with
    :class:`RepeatedModeFieldError`: both readers would otherwise keep the last value.
    A YAML ``<<`` merge key is refused with :class:`ModeTableMergeKeyError`.
    CSV is parsed strictly: a csv parser error (for example an unclosed quote) is
    refused with the file and the physical line the parser reached, rather than
    folding later rows into one field.
    """
    path = Path(path)
    suffix = path.suffix.lower()
    if suffix == ".csv":
        with path.open(newline="", encoding="utf-8") as stream:
            # strict: an unclosed quote would otherwise swallow the following rows.
            reader = csv.DictReader(stream, strict=True)
            try:
                rows = list(reader)
                repeated = _repeated(reader.fieldnames or [])
            except csv.Error as exc:
                # reader.reader.line_num: physical lines the parser has read; the
                # DictReader's own line_num still holds the last good row.
                line = reader.reader.line_num
                raise ValueError(f"{path.name}: line {line}: {exc}") from None
        if repeated:
            raise RepeatedModeFieldError(f"{path.name}: repeated column(s) {repeated} in header")
        return span_modes(rows)
    if suffix in (".yml", ".yaml"):
        import yaml

        try:
            data = yaml.load(path.read_text(encoding="utf-8"), Loader=_unique_key_loader())
        except RepeatedModeFieldError as exc:
            raise type(exc)(f"{path.name}: {exc}") from None
        if isinstance(data, Mapping):
            data = data.get("modes")
        if not isinstance(data, list):
            raise ValueError(f"{path.name}: expected a list of modes or a 'modes:' list")
        return span_modes(data)
    raise ValueError(f"{path.name}: mode table must be .csv, .yml or .yaml")


def modal_stress_range(
    mode: SpanMode,
    A_over_D: float,
    *,
    R_k: float = 1.0,
    psi_alpha_IL: float = 1.0,
    gamma_s: float = 1.0,
    scf: float = 1.0,
) -> float:
    """Stress range [MPa] of one mode, DNV-RP-F105 (2006) Sec. 4, times a detail SCF.

    IL: ``2 A (A_y/D) psi_alpha,IL gamma_s SCF``; CF: ``2 A (A_z/D) R_k gamma_s SCF``.
    This low-level function has no input record: ``gamma_s`` and ``scf`` are applied only
    as passed (default 1.0 each).
    """
    a = _finite("A_over_D", A_over_D, nonnegative=True)
    factor = (_finite("R_k", R_k, nonnegative=True) if mode.direction == "CF"
              else _finite("psi_alpha_IL", psi_alpha_IL, nonnegative=True))
    return (2.0 * mode.unit_stress_mpa * a * factor * _finite("gamma_s", gamma_s, positive=True)
            * _finite("scf", scf, positive=True))


@dataclass(frozen=True)
class ModeFatigue:
    """Stress range and annual damage of one mode."""

    mode: SpanMode
    A_over_D: float
    stress_range_mpa: float
    allowable_cycles: float
    cycles_per_year: float
    damage_per_year: float


@dataclass(frozen=True)
class ModalFatigueResult:
    """Palmgren-Miner sum over the modes; ``governing_mode`` has the largest damage."""

    modes: tuple[ModeFatigue, ...]
    damage_per_year: float
    fatigue_life_years: float
    governing_mode: str
    gamma_s: float = 1.0
    scf: float = 1.0
    active_modes: int = 0
    method: str = MODAL_METHOD


def modal_fatigue(
    inp: PipeSpanInput,
    modes: Sequence[SpanMode],
    amplitudes_over_D: Sequence[float],
    *,
    R_k: float = 1.0,
    psi_alpha_IL: float = 1.0,
    gamma_s: float | None = None,
    scf: float | None = None,
) -> ModalFatigueResult:
    """Annual damage of each mode at its response amplitude, and their independent sum.

    ``amplitudes_over_D[i]`` is the response amplitude A/D of ``modes[i]`` in its direction.
    ``gamma_s`` and ``scf`` default to ``inp.gamma_s`` and ``inp.stress_concentration_factor``;
    a value passed here replaces the input's value for that factor only. The total is the
    independent-mode approximation described in the module docstring, not F105 Appendix A.
    """
    gamma_s = inp.gamma_s if gamma_s is None else gamma_s
    scf = inp.stress_concentration_factor if scf is None else scf
    modes = tuple(modes)
    if not modes:
        raise ValueError("at least one span mode is required")
    if len(amplitudes_over_D) != len(modes):
        raise ValueError("one response amplitude is required for each mode")
    rows = []
    for mode, a in zip(modes, amplitudes_over_D):
        stress = modal_stress_range(mode, a, R_k=R_k, psi_alpha_IL=psi_alpha_IL,
                                    gamma_s=gamma_s, scf=scf)
        fatigue = SpanFatigueDamage(inp, mode.frequency_hz, stress)
        rows.append(ModeFatigue(
            mode=mode, A_over_D=float(a), stress_range_mpa=stress,
            allowable_cycles=fatigue.allowable_cycles(stress),
            cycles_per_year=mode.frequency_hz * _SECONDS_PER_YEAR,
            damage_per_year=fatigue.damage_per_year()))
    total = math.fsum(r.damage_per_year for r in rows)
    governing = max(rows, key=lambda r: r.damage_per_year)
    return ModalFatigueResult(
        modes=tuple(rows), damage_per_year=total,
        fatigue_life_years=1.0 / total if total > 0.0 else math.inf,
        governing_mode=governing.mode.label or governing.mode.direction,
        gamma_s=float(gamma_s), scf=float(scf),
        active_modes=sum(1 for r in rows if r.damage_per_year > 0.0))


# F105 (2006) Sec. 2.3.3: minimum value of alpha = Uc / (Uc + Uw).
_ALPHA_MIN: float = 0.6


@dataclass(frozen=True)
class ModalScreeningResult:
    """F105 (2006) Sec. 2.3.3 and 2.3.4 screens on the lowest IL and CF mode.

    A screen passes when fn > the required frequency [Hz] (gamma times the demand).
    ``governing`` names the screen with the smaller fn / required ratio.
    ``wave_fatigue_check_required`` follows Sec. 2.3.6: True unless alpha > 2/3 and the
    in-line screen passes.
    """

    fn_IL_hz: float
    fn_CF_hz: float
    in_line_required_hz: float
    cross_flow_required_hz: float
    in_line_pass: bool
    cross_flow_pass: bool
    governing: str
    wave_fatigue_check_required: bool

    @property
    def passed(self) -> bool:
        return self.in_line_pass and self.cross_flow_pass


def modal_screening(inp: PipeSpanInput, modes: Iterable[Mapping[str, Any] | SpanMode]
                    ) -> ModalScreeningResult:
    """Fatigue screens of DNV-RP-F105 (2006) Sec. 2.3 at the span ``inp.span_length_m``.

    in-line:    fn_IL / gamma_IL > (Uc / alpha) / (VR_onset_IL D) x (1 - (L/D)/250)
    cross-flow: fn_CF / gamma_CF > (Uc + Uw) / (VR_onset_CF D)

    alpha = Uc / (Uc + Uw) with the Sec. 2.3.3 minimum of 0.6, so Uc / alpha is
    min(Uc + Uw, Uc / 0.6). Sec. 2.3.6: a direct wave fatigue analysis is required
    (``wave_fatigue_check_required``) unless alpha > 2/3 and the in-line screen passes.

    ``inp.current_velocity_ms`` is the 100 year current Uc and ``inp.wave_velocity_ms`` the
    1 year wave velocity Uw (None means no waves; a sea state needs Uw resolved first, as
    ``FreespanVIVFatigue.screen_modes`` does). fn is the lowest frequency of each direction,
    and the table needs at least one IL and one CF mode. The demand terms are those of
    :class:`SpanAllowableLength`. D in both terms is the coated diameter
    ``hydrodynamic_diameter(inp)`` (Sec. 2.3.3). Accepted domain: inp as in
    :class:`SpanAllowableLength` (Uc, Uw and e finite and >= 0; D, L and the gamma
    factors finite and > 0; booleans, time spans and text refused); mode values as
    for :class:`SpanMode`.
    """
    from .span_allowable_length import (
        _LD_DIVISOR, CRITERION_CROSS_FLOW, CRITERION_IN_LINE, CRITERION_NONE,
        SpanAllowableLength, _cross_flow_demand, _in_line_demand)

    # Checks inp, and refuses a sea state without wave_velocity_ms; validate then refuses
    # the booleans that the module's own finite check lets through.
    screen = SpanAllowableLength(inp, 0.0)
    for name in ("od_m", "span_length_m", "gamma_IL", "gamma_CF", "gamma_on_IL",
                 "gamma_on_CF"):
        validate.positive(name, getattr(inp, name))
    for name in ("current_velocity_ms", "seabed_gap_m"):
        validate.non_negative(name, getattr(inp, name))
    if inp.wave_velocity_ms is not None:
        validate.non_negative("wave_velocity_ms", inp.wave_velocity_ms)
    modes = span_modes(modes)
    lowest = {}
    for direction in DIRECTIONS:
        found = [m.frequency_hz for m in modes if m.direction == direction]
        if not found:
            raise ValueError(f"the F105 screens need at least one {direction} mode")
        lowest[direction] = min(found)
    velocity = inp.current_velocity_ms + (inp.wave_velocity_ms or 0.0)
    # Sec. 2.3.3: Uc / alpha with alpha floored at 0.6 is min(Uc + Uw, Uc / 0.6).
    # _in_line_demand takes this velocity in place of the Uc + Uw its docstring names.
    velocity_il = min(velocity, inp.current_velocity_ms / _ALPHA_MIN)
    # L/D with D including coating, F105 (2006) Sec. 2.3.3 (p. 15).
    length_factor = max(
        0.0, 1.0 - inp.span_length_m / (_LD_DIVISOR * hydrodynamic_diameter(inp)))
    required_il = inp.gamma_IL * _in_line_demand(inp, velocity_il) * length_factor
    required_cf = inp.gamma_CF * _cross_flow_demand(inp, velocity)
    ratio_il = lowest["IL"] / required_il if required_il > 0.0 else math.inf
    ratio_cf = lowest["CF"] / required_cf if required_cf > 0.0 else math.inf
    if math.isinf(ratio_il) and math.isinf(ratio_cf):
        governing = CRITERION_NONE
    else:
        governing = CRITERION_IN_LINE if ratio_il < ratio_cf else CRITERION_CROSS_FLOW
    in_line_pass = lowest["IL"] > required_il
    return ModalScreeningResult(
        fn_IL_hz=lowest["IL"], fn_CF_hz=lowest["CF"],
        in_line_required_hz=required_il, cross_flow_required_hz=required_cf,
        in_line_pass=in_line_pass, cross_flow_pass=lowest["CF"] > required_cf,
        governing=governing,
        # Sec. 2.3.6 waives the wave analysis only if alpha > 2/3 AND the IL screen holds.
        wave_fatigue_check_required=screen.wave_fatigue_check_required or not in_line_pass)
