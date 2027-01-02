# ABOUTME: Long-term free-span VIV damage over a current and wave-scatter table (#3839 item 4).
# ABOUTME: Joint or independent (Uc, Hs, Tp) states; probability-weighted Miner sum per year.
"""Long-term VIV fatigue damage of a free span over current and wave states.

DNV-RP-F105 (February 2006) Sec. 2.6.2 sums fatigue damage over the
environmental states, each weighted by its probability of occurrence ``P_i``
(the form already cited by :func:`span_cases.fatigue_screen_case`). This module
applies that sum to the existing single-state facade
:meth:`FreespanVIVFatigue.assess`:

    D_year = sum_i P_i * D_i        D_i = D_IL + D_CF at state i (full-year)
    life   = 1 / D_year

A state is one current speed ``Uc`` with one sea state (``Hs``, ``Tp``). Each
state resolves its own Uw, Tu, KC = Uw Tu / OD and alpha = Uc / (Uc + Uw) with
the existing wave calculator (JONSWAP, linear wave theory) at the pipe centre.

Two ways to give the states:

* ``joint``: a caller table of (Uc, Hs, Tp, P) whose probabilities sum to 1.
  This is the joint current-wave distribution where one is held.
* ``independent``: a current distribution and a wave scatter, each summing to
  1, combined as P = P(Uc) * P(Hs, Tp). Independence of current and waves is a
  caller assumption; it is recorded in the result, not established here.

FE modes: with ``modes`` given, ``D_i`` is the
:meth:`FreespanVIVFatigue.assess_modes` damage at state ``i`` in place of the
beam-formula ``assess`` damage. Each state then resolves its own Uw, alpha and
KC, and each mode its own response amplitude at that state, so the same FE
table (frequency, direction, unit stress) is summed over the long-term states.
The per-state modal total keeps the independent-mode approximation of
:mod:`span_modes`; it is not the F105 Appendix A combination.

Not included (still open on #3839): direction (each Uc is the pipe-normal
component the caller supplies, and sea-state direction is not an input),
direct wave loading (F105 Sec. 5) and the Appendix A multi-mode combination.
Zero ``Hs`` is refused because the wave calculator needs Hs > 0; a calm
fraction must be given as a sea state the caller defines, not as Hs = 0.
"""

from __future__ import annotations

import math
from dataclasses import dataclass, replace
from typing import Any, Mapping, Sequence

STANDARD = "DNV-RP-F105 (February 2006)"
PROBABILITY_TOLERANCE = 1e-9
_LABEL_KEYS = ("scatter_case", "current_case", "basis", "hours")
_JOINT_KEYS = ("current_ms", "hs_m", "tp_s", "probability")


@dataclass(frozen=True)
class LongTermStateDamage:
    """One environmental state: inputs, full-year damage and its weighted share."""

    current_ms: float
    hs_m: float
    tp_s: float
    probability: float
    damage_per_year: float  # D_IL + D_CF if this state lasted the whole year
    weighted_damage_per_year: float  # probability * damage_per_year
    labels: tuple[tuple[str, Any], ...] = ()
    governing_mode: str | None = None  # modal sums only: mode with the largest damage here


@dataclass(frozen=True)
class LongTermDamageResult:
    """Probability-weighted annual damage over all states, with the governing state."""

    damage_per_year: float
    fatigue_life_years: float
    combination: str  # "joint" or "independent"
    governing_index: int | None  # largest weighted share; None when all are zero
    states: tuple[LongTermStateDamage, ...]
    method: str

    @property
    def governing(self) -> LongTermStateDamage | None:
        if self.governing_index is None:
            return None
        return self.states[self.governing_index]

    def governing_share(self) -> float:
        """Fraction of the annual damage from the governing state (0 when no damage)."""
        if self.governing is None or self.damage_per_year == 0.0:
            return 0.0
        return self.governing.weighted_damage_per_year / self.damage_per_year


def _number(name: str, value: Any, *, positive: bool) -> float:
    if isinstance(value, bool) or not isinstance(value, (int, float)):
        raise ValueError(f"{name} must be a real number")
    value = float(value)
    if not math.isfinite(value):
        raise ValueError(f"{name} must be finite")
    if positive and value <= 0.0:
        raise ValueError(f"{name} must be > 0")
    if not positive and value < 0.0:
        raise ValueError(f"{name} must be >= 0")
    return value


def _probability(name: str, value: Any) -> float:
    value = _number(name, value, positive=False)
    if value > 1.0:
        raise ValueError(f"{name} must be <= 1")
    return value


def _check_total(name: str, probabilities: Sequence[float]) -> None:
    total = math.fsum(probabilities)
    if not math.isclose(total, 1.0, rel_tol=0.0, abs_tol=PROBABILITY_TOLERANCE):
        raise ValueError(
            f"{name} probabilities sum to {total:.12g}, not 1: give a full-year "
            "distribution (bins left out by a probability floor must be restored "
            "or the table renormalised by the caller)"
        )


def _labels(state: Mapping[str, Any], name: str, required: Sequence[str]
            ) -> tuple[tuple[str, Any], ...]:
    out = []
    for key in _LABEL_KEYS:
        if key in state:
            out.append((key, state[key]))
    unknown = sorted(set(state) - set(required) - set(_LABEL_KEYS))
    if unknown:
        raise ValueError(f"{name}: unknown key {unknown[0]!r}")
    return tuple(out)


def joint_states(states: Sequence[Mapping[str, Any]]) -> list[dict[str, Any]]:
    """Validate a joint table of ``{current_ms, hs_m, tp_s, probability}`` states."""
    if not isinstance(states, (list, tuple)) or not states:
        raise ValueError("states must be a non-empty list of mappings")
    clean = []
    for i, state in enumerate(states):
        name = f"states[{i}]"
        if not isinstance(state, Mapping):
            raise ValueError(f"{name} must be a mapping")
        for key in _JOINT_KEYS:
            if key not in state:
                raise ValueError(f"{name} needs {key!r}")
        clean.append({
            "current_ms": _number(f"{name}.current_ms", state["current_ms"], positive=False),
            "hs_m": _number(f"{name}.hs_m", state["hs_m"], positive=True),
            "tp_s": _number(f"{name}.tp_s", state["tp_s"], positive=True),
            "probability": _probability(f"{name}.probability", state["probability"]),
            "labels": _labels(state, name, _JOINT_KEYS),
        })
    _check_total("states", [s["probability"] for s in clean])
    return clean


def independent_states(
    current_bins: Sequence[tuple[float, float]],
    sea_states: Sequence[Mapping[str, Any]],
) -> list[dict[str, Any]]:
    """Product table P(Uc) * P(Hs, Tp) from a current distribution and a wave scatter.

    ``current_bins`` are (speed m/s, probability) pairs, as for
    ``assess_multi_current``. ``sea_states`` are mappings with ``hs_m``,
    ``tp_s`` and ``probability`` (the output of ``span_cases.scatter_sea_states``
    is accepted as is). Each marginal must sum to 1.
    """
    if not isinstance(current_bins, (list, tuple)) or not current_bins:
        raise ValueError("current_bins must be a non-empty list of speed/probability pairs")
    if not isinstance(sea_states, (list, tuple)) or not sea_states:
        raise ValueError("sea_states must be a non-empty list of mappings")
    currents = []
    for i, pair in enumerate(current_bins):
        if not isinstance(pair, (list, tuple)) or len(pair) != 2:
            raise ValueError(f"current_bins[{i}] must contain speed and probability")
        currents.append((
            _number(f"current_bins[{i}].speed", pair[0], positive=False),
            _probability(f"current_bins[{i}].probability", pair[1]),
        ))
    _check_total("current_bins", [p for _, p in currents])
    waves = []
    for j, state in enumerate(sea_states):
        name = f"sea_states[{j}]"
        if not isinstance(state, Mapping):
            raise ValueError(f"{name} must be a mapping")
        for key in ("hs_m", "tp_s", "probability"):
            if key not in state:
                raise ValueError(f"{name} needs {key!r}")
        waves.append((
            _number(f"{name}.hs_m", state["hs_m"], positive=True),
            _number(f"{name}.tp_s", state["tp_s"], positive=True),
            _probability(f"{name}.probability", state["probability"]),
            _labels(state, name, ("hs_m", "tp_s", "probability")),
        ))
    _check_total("sea_states", [w[2] for w in waves])
    return [
        {"current_ms": uc, "hs_m": hs, "tp_s": tp, "probability": pc * pw,
         "labels": labels + (("current_bin", i),)}
        for i, (uc, pc) in enumerate(currents)
        for hs, tp, pw, labels in waves
    ]


def long_term_damage(
    facade: Any,
    states: list[dict[str, Any]],
    combination: str,
    *,
    modes: Sequence[Any] | None = None,
    gamma_s: float | None = None,
    psi_alpha_IL: float = 1.0,
) -> LongTermDamageResult:
    """Sum ``P_i * D_i`` over validated states with the facade's pipe and options.

    With ``modes`` (a FE mode table, see :func:`span_modes.span_modes`), ``D_i`` is
    ``assess_modes(modes, gamma_s=..., psi_alpha_IL=...)`` at each state; without
    it, ``D_i`` is the beam-formula ``assess`` damage and ``gamma_s`` and
    ``psi_alpha_IL`` must be left at their defaults.
    """
    from . import FreespanVIVFatigue
    from .span_modes import span_modes

    base = facade._inp
    if facade._alpha is not None or facade._KC is not None:
        raise ValueError("alpha and KC overrides fix one sea state; omit them for a long-term sum")
    if base.water_depth_m is None:
        raise ValueError("water_depth_m is needed to resolve Uw for each sea state")
    if modes is None:
        if gamma_s is not None or psi_alpha_IL != 1.0:
            raise ValueError("gamma_s and psi_alpha_IL apply to a modal sum; give modes")
    else:
        if facade._external_fn is not None:
            raise ValueError(
                "natural_frequencies and modes both set the span frequencies; give one")
        modes = span_modes(modes)
    results = []
    cache: dict[tuple[float, float, float], tuple[float, str | None]] = {}
    for state in states:
        key = (state["current_ms"], state["hs_m"], state["tp_s"])
        if state["probability"] == 0.0:
            damage, mode_name = 0.0, None
        elif key in cache:
            damage, mode_name = cache[key]
        else:
            inp = replace(base, current_velocity_ms=key[0], Hs_m=key[1], Tp_s=key[2],
                          wave_velocity_ms=None)
            engine = FreespanVIVFatigue(
                inp, facade._W_sub, natural_frequencies=facade._external_fn)
            if modes is None:
                damage, mode_name = engine.assess().damage_per_year, None
            else:
                modal = engine.assess_modes(modes, gamma_s=gamma_s, psi_alpha_IL=psi_alpha_IL)
                damage = modal.damage_per_year
                mode_name = modal.governing_mode if damage > 0.0 else None
            cache[key] = (damage, mode_name)
        results.append(LongTermStateDamage(
            current_ms=key[0], hs_m=key[1], tp_s=key[2],
            probability=state["probability"], damage_per_year=damage,
            weighted_damage_per_year=state["probability"] * damage,
            labels=state["labels"], governing_mode=mode_name,
        ))
    total = math.fsum(r.weighted_damage_per_year for r in results)
    governing = None
    if total > 0.0:
        governing = max(range(len(results)), key=lambda i: results[i].weighted_damage_per_year)
    assumption = ("current and waves independent (caller assumption)"
                  if combination == "independent" else "caller joint distribution")
    if modes is None:
        per_state = ("D_i = D_IL + D_CF of FreespanVIVFatigue.assess per state; direction, "
                     "direct wave loading (Sec. 5) and Appendix A multi-mode combination "
                     "not included")
    else:
        per_state = (f"D_i = FreespanVIVFatigue.assess_modes damage of {len(modes)} FE "
                     "mode(s) per state (independent-mode sum, not the Appendix A "
                     "combination); direction and direct wave loading (Sec. 5) not included")
    return LongTermDamageResult(
        damage_per_year=total,
        fatigue_life_years=1.0 / total if total > 0.0 else math.inf,
        combination=combination,
        governing_index=governing,
        states=tuple(results),
        method=(f"{STANDARD} Sec. 2.6.2 probability-weighted Miner sum over "
                f"{len(results)} (Uc, Hs, Tp) states, {assumption}; {per_state}"),
    )
