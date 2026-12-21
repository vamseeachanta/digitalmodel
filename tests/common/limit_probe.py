"""Find the exact limit of a check through its own arithmetic.

A probe is ``(module, run, passing, failing)``. ``run(x)`` performs the check and
returns its verdict; ``passing`` and ``failing`` are inputs on either side of one
limit. The probe records the operands the module hands to ``within_limit``, so the
utilisation carries the rounding of the real calculation.
"""

from __future__ import annotations

import importlib
from contextlib import contextmanager
from typing import Callable, NamedTuple

from digitalmodel.common import limits

BEYOND = 1e-6


class Probe(NamedTuple):
    module: str  #: dotted name below ``digitalmodel``
    run: Callable[[float], object]  #: input -> verdict (compared by equality)
    passing: float  #: input well inside the limit
    failing: float  #: input well beyond the limit
    id: str = ""
    call: int = 0  #: which of the comparisons that change is the one under test


@contextmanager
def _recorded(module, calls):
    def spy(value, limit):
        result = limits.within_limit(value, limit)
        calls.append((float(value), float(limit), result))
        return result

    original = module.within_limit
    module.within_limit = spy
    try:
        yield
    finally:
        module.within_limit = original


def _bisect(inside: float, outside: float, beyond: Callable[[float], bool]) -> float:
    """First float from ``inside`` towards ``outside`` where ``beyond`` holds."""
    assert not beyond(inside) and beyond(outside)
    while True:
        middle = inside + (outside - inside) / 2
        if middle in (inside, outside):
            return outside
        if beyond(middle):
            outside = middle
        else:
            inside = middle


def assert_exact_limit(probe: Probe) -> None:
    """One rounding unit over the limit passes; one part per million over it fails."""
    module = importlib.import_module(f"digitalmodel.{probe.module}")

    def evaluate(x):
        calls: list = []
        with _recorded(module, calls):
            verdict = probe.run(x)
        return verdict, calls

    good, inside = evaluate(probe.passing)
    bad, outside = evaluate(probe.failing)
    assert good != bad, "the two inputs give the same verdict"
    changed = [i for i, (a, b) in enumerate(zip(inside, outside)) if a[2] != b[2]]
    assert changed, "no comparison through within_limit separates the two inputs"
    index = changed[probe.call]

    def excess(x):
        value, limit, _ = evaluate(x)[1][index]
        if inside[index][2]:
            over = value - limit
        else:  # the call holds on the failing side: a strict limit or a trigger
            over = limit - value
        return over / max(abs(value), abs(limit))

    strict = not inside[index][2]
    # Strict limits: the last input on the good side still has to be refused at equality.
    at = _bisect(probe.passing, probe.failing, lambda x: excess(x) >= 0 if strict else excess(x) > 0)
    assert abs(excess(at)) < 1e-12, "the operands jump at the limit; they may be rounded"
    assert evaluate(at)[0] == (bad if strict else good)
    far = _bisect(probe.passing, probe.failing, lambda x: excess(x) >= BEYOND)
    assert excess(far) < 1.01 * BEYOND
    assert evaluate(far)[0] == bad
    if strict:
        near = _bisect(probe.failing, probe.passing, lambda x: excess(x) <= -BEYOND)
        assert evaluate(near)[0] == good
