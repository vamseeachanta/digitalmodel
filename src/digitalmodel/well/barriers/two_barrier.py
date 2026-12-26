"""Barrier-envelope count per well state against a caller-supplied number (#3831).

Each well state (drilling, tripping, production, shut-in and so on) lists its
barrier envelopes; each envelope lists its elements and whether each element
is verified (tested or otherwise accepted by the caller). The caller supplies
the required number of envelopes per state and names its basis; no standard
value is embedded, although two is the common principle.

An element name stands for one physical element within a state, so an
element counts as verified only when every occurrence of that name in the
state is verified; one unverified occurrence rejects every envelope that
names it. An envelope qualifies when every element in it counts as verified.
A state passes when it holds at least the required number of qualified
envelopes that share no element name (any such set, searched in input
order; extra qualified envelopes that overlap them do not fail the state).
Defects: ``envelope_count`` (too few qualified envelopes) and
``shared_element`` (enough envelopes qualify, but no set of the required
size is element-disjoint, so they are not independent). Element names are
compared exactly. Element acceptance criteria, leak paths and the physical
position of each element are not assessed; see ``leak_path`` and
``permanent``.
"""

from __future__ import annotations

from dataclasses import dataclass
from typing import Sequence

import numpy as np

from digitalmodel.common.validate import positive

__all__ = [
    "BarrierElement", "BarrierEnvelope", "TwoBarrierCriteria", "WellState",
    "WellStateResult", "TwoBarrierResult", "assess_well_states",
]


def _name(field: str, value: object) -> None:
    if not isinstance(value, str) or not value.strip():
        raise ValueError(f"{field} must be a nonempty string")


def _unique(field: str, items: object, kind: type) -> tuple:
    """Return a nonempty tuple of ``kind`` with unique ``name`` attributes."""
    out = tuple(items) if isinstance(items, (tuple, list)) else ()
    if not out or not all(isinstance(i, kind) for i in out):
        raise ValueError(f"{field} must be a nonempty sequence of {kind.__name__}")
    if len({i.name for i in out}) != len(out):
        raise ValueError(f"duplicate name in {field}")
    return out


@dataclass(frozen=True)
class TwoBarrierCriteria:
    """Required qualified envelopes per state (integer >= 1) and its basis."""

    required_envelopes: int
    basis: str

    def __post_init__(self) -> None:
        if not isinstance(self.required_envelopes, (int, np.integer)):
            raise TypeError("required_envelopes must be an integer")
        positive("required_envelopes", self.required_envelopes)
        _name("basis", self.basis)


@dataclass(frozen=True)
class BarrierElement:
    """One element; ``verified`` is a bool (NumPy bool accepted)."""

    name: str
    verified: bool

    def __post_init__(self) -> None:
        _name("element name", self.name)
        if not isinstance(self.verified, (bool, np.bool_)):
            raise ValueError("verified must be a boolean")


@dataclass(frozen=True)
class BarrierEnvelope:
    """A named envelope of one or more uniquely named elements."""

    name: str
    elements: tuple[BarrierElement, ...]

    def __post_init__(self) -> None:
        _name("envelope name", self.name)
        object.__setattr__(self, "elements", _unique("elements", self.elements, BarrierElement))


@dataclass(frozen=True)
class WellState:
    """A named well state with one or more uniquely named envelopes."""

    name: str
    envelopes: tuple[BarrierEnvelope, ...]

    def __post_init__(self) -> None:
        _name("state name", self.name)
        items = _unique("envelopes", self.envelopes, BarrierEnvelope)
        object.__setattr__(self, "envelopes", items)


@dataclass(frozen=True)
class WellStateResult:
    """Per state result.

    ``rejected_envelopes`` pairs an envelope with its elements that do not count
    as verified in this state. ``shared_elements`` lists names that appear in
    more than one qualified envelope (reported even when the state passes).
    ``independent_envelopes`` is the first element-disjoint set of the required
    size, in input order, or ``()`` when there is none.
    """

    state: str
    passes: bool
    qualified_envelopes: tuple[str, ...]
    rejected_envelopes: tuple[tuple[str, tuple[str, ...]], ...]
    shared_elements: tuple[str, ...]
    defects: tuple[str, ...]
    independent_envelopes: tuple[str, ...] = ()


@dataclass(frozen=True)
class TwoBarrierResult:
    passes: bool
    states: tuple[WellStateResult, ...]
    failed_states: tuple[str, ...]
    criteria: TwoBarrierCriteria


def _disjoint_set(envelopes: list, required: int) -> tuple:
    """First set of ``required`` envelopes, in input order, sharing no element.

    Depth-first search that prunes on overlap; returns ``()`` when none exists.
    """
    sets = [frozenset(e.name for e in env.elements) for env in envelopes]

    def search(start: int, used: frozenset, chosen: tuple) -> tuple:
        if len(chosen) == required:
            return chosen
        for i in range(start, len(envelopes) - (required - len(chosen)) + 1):
            if not sets[i] & used:
                found = search(i + 1, used | sets[i], chosen + (envelopes[i],))
                if found:
                    return found
        return ()

    return search(0, frozenset(), ())


def assess_well_states(
    states: Sequence[WellState], criteria: TwoBarrierCriteria,
) -> TwoBarrierResult:
    """Check every state; the result passes only when every state passes.

    Accepted input: a list or tuple of uniquely named ``WellState`` objects and a
    ``TwoBarrierCriteria``.
    """
    if not isinstance(criteria, TwoBarrierCriteria):
        raise TypeError("criteria must be a TwoBarrierCriteria")
    states = _unique("states", states, WellState)
    required = int(criteria.required_envelopes)
    results = []
    for state in states:
        # An element name is one physical element: unverified anywhere in the
        # state means unverified everywhere in the state.
        unverified = {e.name for env in state.envelopes for e in env.elements
                      if not e.verified}
        qualified, rejected = [], []
        for envelope in state.envelopes:
            failed = tuple(e.name for e in envelope.elements if e.name in unverified)
            if failed:
                rejected.append((envelope.name, failed))
            else:
                qualified.append(envelope)
        seen: set[str] = set()
        shared: set[str] = set()
        for envelope in qualified:
            names = {e.name for e in envelope.elements}
            shared |= seen & names
            seen |= names
        independent = (_disjoint_set(qualified, required)
                       if len(qualified) >= required else ())
        defects = tuple(name for name, found in (
            ("envelope_count", len(qualified) < required),
            ("shared_element", len(qualified) >= required and not independent),
        ) if found)
        results.append(WellStateResult(
            state.name, not defects, tuple(e.name for e in qualified),
            tuple(rejected), tuple(sorted(shared)), defects,
            tuple(e.name for e in independent),
        ))
    return TwoBarrierResult(
        all(r.passes for r in results), tuple(results),
        tuple(r.state for r in results if not r.passes), criteria,
    )
