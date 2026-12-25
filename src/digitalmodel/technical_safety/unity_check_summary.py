"""Governing members and joints from damaged-state unity checks.

#3840 item 4, governing-member step: from the member or joint unity checks
(UCs) of a damaged-state or collapse analysis, report the governing item, any
ties, and every item over the limit, highest first.

A unity check passes when UC <= limit. The limit is 1.0 unless the caller
gives another value. The UCs are taken as the solver computed them, with
whatever code, safety factors and damaged-state allowances the solver
applied; this summary applies no code factor of its own and makes no
acceptance beyond the comparison UC <= limit.

Accepted input: a mapping of id to UC, or a sequence of (id, UC) pairs. Ids
are non-empty strings and must be unique. UCs are finite real numbers of zero
or more. bool, None, NaN, inf, str and negative values are refused. An empty
set is refused, because a summary of nothing would read as a pass.
"""

from __future__ import annotations

from collections.abc import Iterable, Mapping
from dataclasses import dataclass

from digitalmodel.common._screening import require_non_negative, require_positive

KINDS = ("member", "joint")


@dataclass(frozen=True)
class UnityCheckSummary:
    kind: str  # "member" or "joint"
    governing_id: str  # first of governing_ids in input order
    governing_uc: float
    governing_ids: tuple[str, ...]  # every id at the governing UC, input order
    n_checked: int
    over_limit_ids: tuple[str, ...]  # UC > limit, highest first, ties in input order
    n_over_limit: int
    limit: float
    margin: float  # limit - governing_uc; negative when the limit is exceeded
    status: str  # "within_limit" or "exceeds_limit"
    note: str


def _pairs(items: Mapping[str, object] | Iterable[tuple[str, object]]) -> list[tuple[str, float]]:
    raw = list(items.items()) if isinstance(items, Mapping) else list(items)
    if not raw:
        raise ValueError("unity checks are empty: nothing to summarise")
    seen: set[str] = set()
    pairs: list[tuple[str, float]] = []
    for i, pair in enumerate(raw):
        if not isinstance(pair, tuple) or len(pair) != 2:
            raise ValueError(f"unity check {i} must be an (id, UC) pair, got {pair!r}")
        item_id, uc = pair
        if not isinstance(item_id, str) or not item_id.strip():
            raise ValueError(f"unity check {i} id must be a non-empty string, got {item_id!r}")
        if item_id in seen:
            raise ValueError(f"unity check id {item_id!r} is repeated")
        seen.add(item_id)
        pairs.append((item_id, require_non_negative(f"UC of {item_id}", uc)))
    return pairs


def summarise_unity_checks(
    items: Mapping[str, object] | Iterable[tuple[str, object]],
    *,
    kind: str,
    limit: float = 1.0,
) -> UnityCheckSummary:
    """Governing item and items over the limit from a set of unity checks.

    items: id to UC, as a mapping or as (id, UC) pairs.
    kind: "member" or "joint".
    limit: the UC limit, finite and above zero (default 1.0). UC == limit
    is within the limit.
    """
    if kind not in KINDS:
        raise ValueError(f"kind must be one of {KINDS}, got {kind!r}")
    lim = require_positive("limit", limit)
    pairs = _pairs(items)

    top = max(uc for _, uc in pairs)
    governing = tuple(i for i, uc in pairs if uc == top)
    order = {item_id: n for n, (item_id, _) in enumerate(pairs)}
    over = tuple(
        item_id
        for item_id, _ in sorted(
            (p for p in pairs if p[1] > lim), key=lambda p: (-p[1], order[p[0]])
        )
    )
    exceeds = top > lim
    status = "exceeds_limit" if exceeds else "within_limit"
    tie = f" (tied with {', '.join(governing[1:])})" if len(governing) > 1 else ""
    if exceeds:
        note = (
            f"{len(over)} of {len(pairs)} {kind} checks exceed UC {lim:g}; "
            f"{kind} {governing[0]}{tie} governs at UC {top:.4g} > {lim:g}."
        )
    else:
        note = (
            f"All {len(pairs)} {kind} checks are within UC {lim:g}; "
            f"{kind} {governing[0]}{tie} governs at UC {top:.4g} <= {lim:g}."
        )
    return UnityCheckSummary(
        kind=kind,
        governing_id=governing[0],
        governing_uc=top,
        governing_ids=governing,
        n_checked=len(pairs),
        over_limit_ids=over,
        n_over_limit=len(over),
        limit=lim,
        margin=lim - top,
        status=status,
        note=note,
    )
