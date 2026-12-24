"""Barrier-envelope count per well state against a caller-supplied number (#3831).

Each well state (drilling, tripping, production, shut-in and so on) lists its
barrier envelopes; each envelope lists its elements and whether each element
is verified (tested or otherwise accepted by the caller). The caller supplies
the required number of envelopes per state and names its basis; no standard
value is embedded, although two is the common principle.

An envelope qualifies when every element in it is verified. A state passes
when at least the required number of envelopes qualify and no element name
appears in more than one qualified envelope. Defects: ``envelope_count``
(too few qualified envelopes) and ``shared_element`` (qualified envelopes
share an element, so they are not independent). Element names are compared
exactly. Element acceptance criteria, leak paths and the physical position
of each element are not assessed; see ``leak_path`` and ``permanent``.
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
        items = tuple(self.elements) if isinstance(self.elements, (tuple, list)) else ()
        if not items or not all(isinstance(e, BarrierElement) for e in items):
            raise ValueError("elements must be a nonempty sequence of BarrierElement")
        if len({e.name for e in items}) != len(items):
            raise ValueError("duplicate element name in envelope")
        object.__setattr__(self, "elements", items)


@dataclass(frozen=True)
class WellState:
    """A named well state with one or more uniquely named envelopes."""

    name: str
    envelopes: tuple[BarrierEnvelope, ...]

    def __post_init__(self) -> None:
        _name("state name", self.name)
        items = tuple(self.envelopes) if isinstance(self.envelopes, (tuple, list)) else ()
        if not items or not all(isinstance(e, BarrierEnvelope) for e in items):
            raise ValueError("envelopes must be a nonempty sequence of BarrierEnvelope")
        if len({e.name for e in items}) != len(items):
            raise ValueError("duplicate envelope name in state")
        object.__setattr__(self, "envelopes", items)


@dataclass(frozen=True)
class WellStateResult:
    """Per state; ``rejected_envelopes`` pairs an envelope with its unverified elements."""

    state: str
    passes: bool
    qualified_envelopes: tuple[str, ...]
    rejected_envelopes: tuple[tuple[str, tuple[str, ...]], ...]
    shared_elements: tuple[str, ...]
    defects: tuple[str, ...]


@dataclass(frozen=True)
class TwoBarrierResult:
    passes: bool
    states: tuple[WellStateResult, ...]
    failed_states: tuple[str, ...]
    criteria: TwoBarrierCriteria


def assess_well_states(
    states: Sequence[WellState], criteria: TwoBarrierCriteria,
) -> TwoBarrierResult:
    """Check every state; the result passes only when every state passes.

    Accepted input: one or more uniquely named ``WellState`` objects and a
    ``TwoBarrierCriteria``.
    """
    if not isinstance(criteria, TwoBarrierCriteria):
        raise TypeError("criteria must be a TwoBarrierCriteria")
    states = tuple(states)
    if not states or not all(isinstance(s, WellState) for s in states):
        raise ValueError("states must be a nonempty sequence of WellState")
    if len({s.name for s in states}) != len(states):
        raise ValueError("duplicate state name")
    required = int(criteria.required_envelopes)
    results = []
    for state in states:
        qualified, rejected = [], []
        for envelope in state.envelopes:
            failed = tuple(e.name for e in envelope.elements if not e.verified)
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
        defects = tuple(name for name, found in (
            ("envelope_count", len(qualified) < required),
            ("shared_element", bool(shared)),
        ) if found)
        results.append(WellStateResult(
            state.name, not defects, tuple(e.name for e in qualified),
            tuple(rejected), tuple(sorted(shared)), defects,
        ))
    return TwoBarrierResult(
        all(r.passes for r in results), tuple(results),
        tuple(r.state for r in results if not r.passes), criteria,
    )
