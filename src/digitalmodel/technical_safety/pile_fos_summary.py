"""Pile axial factor of safety from damaged-state pile loads.

#3840 item 4, pile-FOS step: from the pile axial compression loads of a
damaged-state or collapse analysis and the axial capacity of each pile from
``geotechnical.pile_capacity``, report the factor of safety of every pile,
the governing (lowest) pile, any ties, and every pile below the required FOS,
lowest first.

FOS = axial compression capacity / axial compression load. A pile passes when
FOS >= required FOS. The required FOS has no default: the caller gives the
value and its source (the governing code, edition, clause and load case),
because the value depends on the code and on whether the condition is
operating, extreme or damaged. The loads are taken as the solver computed
them; this summary applies no load or resistance factor of its own.

Tension piles: ``summarise_pile_tension_fos`` gives FOS = tension capacity /
tension load, both in kN. The tension capacity is one of:

- a caller value in kN;
- a ``PileCapacityResult`` (``geotechnical.pile_capacity``) or an
  ``AxialCapacityResult`` (``geotechnical.piles.axial_capacity``), of which
  only the shaft friction Qf is taken, with no end bearing. The pullout
  clause of API RP 2A-WSD 21st ed. (locator assumed, not read from a licensed
  copy) states that the pullout capacity should not exceed Qf, so the value is the upper bound of that clause. This is the rule of the
  tension cases of ``geotechnical.pile_axial_cases`` (#7316);
- a tension case result of ``geotechnical.pile_axial_cases.evaluate_case``
  (``load_direction`` "tension"); a compression case result is refused.

For the two capacity results the unit shaft friction is the compression value,
and the submerged pile and plug weight are not added; both are listed in the
row's ``not_established``, with the API RP 2GEO (2011) clause locator of the
pullout limit, which is not established. ``summarise_pile_fos`` still refuses
a negative load.

Not established here: a reduction of unit shaft friction in tension, the pile
and plug weight in the pullout capacity, lateral pile response, group effects
and cyclic degradation of capacity.

Accepted input (checked with ``digitalmodel.common.validate``): loads as a
mapping of pile id to load [kN] or an iterable of (id, load) tuples;
capacities as a mapping of the same ids to a ``PileCapacityResult`` (or, in
tension, an ``AxialCapacityResult`` or a tension case result) or to a capacity
in kN. Ids are non-empty strings, unique, and the two sets of ids must match.
Loads, capacities and the required FOS are real scalars above zero
(``validate.positive``): a Python int, float, Fraction or Decimal, a NumPy
integer or float, or a 0-d numeric array. Refused, always with ValueError:
loads of None or not iterable, an empty set (a summary of nothing would read
as a pass), bool and NumPy bool, None, NaN, inf, zero and negative values,
masked entries, complex numbers, ``timedelta``, ``datetime``,
``np.timedelta64``, ``np.datetime64`` and text such as "1000".

The note rounds the governing FOS to 4 significant digits, unless the
rounding would put it on or across the printed required FOS; then it prints
the FOS in full, so a FOS of 1.49996 reads "FOS 1.49996 < 1.5", never
"FOS 1.5 < 1.5".
"""

from __future__ import annotations

import math
from collections.abc import Iterable, Mapping
from dataclasses import dataclass

from digitalmodel.common import validate
from digitalmodel.common._screening import compared_texts
from digitalmodel.geotechnical.pile_axial_cases import TENSION_GAPS, TENSION_SOURCE
from digitalmodel.geotechnical.pile_capacity import PileCapacityResult
from digitalmodel.geotechnical.piles import AxialCapacityResult


@dataclass(frozen=True)
class PileFOSRow:
    pile_id: str
    axial_load_kn: float  # compression, positive
    capacity_kn: float  # axial compression capacity
    capacity_basis: str  # the PileCapacityResult standard, or "caller value [kN]"
    fos: float  # capacity_kn / axial_load_kn
    not_established: tuple[str, ...] = ()  # gaps of a derived tension capacity


@dataclass(frozen=True)
class PileFOSSummary:
    rows: tuple[PileFOSRow, ...]  # input order
    governing_id: str  # first of governing_ids in input order
    governing_fos: float  # lowest FOS
    governing_ids: tuple[str, ...]  # every id at the lowest FOS, input order
    n_checked: int
    below_required_ids: tuple[str, ...]  # FOS < required, lowest first, ties in input order
    n_below_required: int
    required_fos: float
    required_fos_source: str
    margin: float  # governing_fos - required_fos; negative when below
    status: str  # "meets_required" or "below_required"
    note: str
    loading: str = "compression"  # or "tension"


def _loads(loads: Mapping[str, object] | Iterable[tuple[str, object]]) -> list[tuple[str, float]]:
    if isinstance(loads, Mapping):
        raw = list(loads.items())
    elif isinstance(loads, (str, bytes)) or not isinstance(loads, Iterable):
        raise ValueError(f"pile loads must be a mapping or (id, load) pairs, got {loads!r}")
    else:
        raw = list(loads)
    if not raw:
        raise ValueError("pile loads are empty: nothing to summarise")
    seen: set[str] = set()
    pairs: list[tuple[str, float]] = []
    for i, pair in enumerate(raw):
        if not isinstance(pair, tuple) or len(pair) != 2:
            raise ValueError(f"pile load {i} must be an (id, load) pair, got {pair!r}")
        pile_id, load = pair
        if not isinstance(pile_id, str) or not pile_id.strip():
            raise ValueError(f"pile load {i} id must be a non-empty string, got {pile_id!r}")
        if pile_id in seen:
            raise ValueError(f"pile id {pile_id!r} is repeated")
        seen.add(pile_id)
        if validate.finite(f"axial load of {pile_id}", load) < 0:
            raise ValueError(
                f"axial load of {pile_id} is {load!r}: tension pile FOS is not "
                "established (pile_capacity gives compression capacity)"
            )
        pairs.append((pile_id, validate.positive(f"axial load of {pile_id}", load)))
    return pairs


def _capacity(pile_id: str, value: object) -> tuple[float, str]:
    if isinstance(value, PileCapacityResult):
        total = validate.positive(f"capacity of {pile_id}", value.total_capacity_kn)
        shaft = validate.non_negative(f"shaft friction of {pile_id}", value.skin_friction_kn)
        tip = validate.non_negative(f"end bearing of {pile_id}", value.end_bearing_kn)
        if not math.isclose(total, shaft + tip, rel_tol=1e-12):
            raise ValueError(f"capacity of {pile_id} must equal shaft friction plus end bearing")
        return total, value.standard
    return validate.positive(f"capacity of {pile_id}", value), "caller value [kN]"


def summarise_pile_fos(
    loads: Mapping[str, object] | Iterable[tuple[str, object]],
    capacities: Mapping[str, object],
    *,
    required_fos: float,
    required_fos_source: str,
) -> PileFOSSummary:
    """Pile FOS, governing pile and piles below the required FOS.

    loads: pile id to axial compression load [kN], as a mapping or pairs.
    capacities: pile id to ``PileCapacityResult`` or capacity [kN].
    required_fos: finite and above zero; FOS == required passes.
    required_fos_source: non-empty text naming where the value comes from.
    """
    return _summarise(loads, capacities, _capacity, "compression",
                      required_fos=required_fos, required_fos_source=required_fos_source)


def _tension_capacity(pile_id: str, value: object) -> tuple[float, str, tuple[str, ...]]:
    if isinstance(value, (PileCapacityResult, AxialCapacityResult)):
        # API RP 2A-WSD 21st ed., pullout clause (locator assumed): not above Qf.
        # The end bearing of the compression result is discarded.
        qf = validate.positive(f"shaft friction of {pile_id}", value.skin_friction_kn)
        return (qf, f"shaft friction Qf of {value.standard}, no end bearing; {TENSION_SOURCE}",
                TENSION_GAPS)
    if isinstance(value, Mapping) and "load_direction" in value:
        if value["load_direction"] != "tension":
            raise ValueError(
                f"tension capacity of {pile_id}: the pile_axial_cases result is a "
                f"{value['load_direction']!r} case; evaluate a static_axial_tension case"
            )
        if validate.finite(f"end bearing of {pile_id}", value.get("end_bearing_kn")) != 0.0:
            raise ValueError(f"tension capacity of {pile_id} carries end bearing")
        cap = validate.positive(f"tension capacity of {pile_id}", value.get("total_capacity_kn"))
        shaft = validate.positive(f"shaft friction of {pile_id}", value.get("skin_friction_kn"))
        if cap != shaft:
            raise ValueError(f"tension capacity of {pile_id} must equal shaft friction")
        sources = value.get("sources") or [TENSION_SOURCE]
        return (cap, f"pile_axial_cases tension case {value.get('case_id')!r}; "
                + "; ".join(str(x) for x in sources),
                tuple(value.get("not_established") or TENSION_GAPS))
    return (validate.positive(f"tension capacity of {pile_id}", value),
            "caller tension capacity [kN]", ())


def summarise_pile_tension_fos(
    loads: Mapping[str, object] | Iterable[tuple[str, object]],
    capacities: Mapping[str, object],
    *,
    required_fos: float,
    required_fos_source: str,
) -> PileFOSSummary:
    """Tension pile FOS, governing pile and piles below the required FOS.

    loads: pile id to axial tension load [kN] as a positive magnitude.
    capacities: pile id to tension capacity [kN], to a ``PileCapacityResult`` or
        ``AxialCapacityResult`` (shaft friction Qf only, no end bearing), or to
        a tension case result of ``pile_axial_cases.evaluate_case``.
    required_fos: finite and above zero; FOS == required passes. It may differ
        from the compression value; no default is applied.
    required_fos_source: non-empty text naming where the value comes from.
    """
    return _summarise(loads, capacities, _tension_capacity, "tension",
                      required_fos=required_fos, required_fos_source=required_fos_source)


def _summarise(loads, capacities, capacity, loading: str, *, required_fos: float,
               required_fos_source: str) -> PileFOSSummary:
    try:
        return _summarise_checked(loads, capacities, capacity, loading,
                                  required_fos=required_fos,
                                  required_fos_source=required_fos_source)
    except TypeError as exc:  # validate refuses a non-number with TypeError
        raise ValueError(str(exc)) from exc


def _summarise_checked(loads, capacities, capacity, loading: str, *, required_fos: float,
                       required_fos_source: str) -> PileFOSSummary:
    req = validate.positive("required_fos", required_fos)
    if not isinstance(required_fos_source, str) or not required_fos_source.strip():
        raise ValueError("required_fos_source must name the code, clause and load case")
    pairs = _loads(loads)
    if not isinstance(capacities, Mapping):
        raise ValueError("capacities must be a mapping of pile id to capacity")
    ids = [p for p, _ in pairs]
    missing = [p for p in ids if p not in capacities]
    extra = [p for p in capacities if p not in set(ids)]
    if missing or extra:
        raise ValueError(
            f"pile ids of loads and capacities differ: no capacity for {missing}, "
            f"no load for {extra}"
        )
    rows = []
    for pile_id, load in pairs:
        cap, basis, *gaps = capacity(pile_id, capacities[pile_id])
        fos = cap / load
        if fos != fos or fos == float("inf"):
            raise ValueError(f"FOS of {pile_id} is outside the float range")
        rows.append(PileFOSRow(pile_id, load, cap, basis, fos, tuple(gaps[0]) if gaps else ()))

    low = min(r.fos for r in rows)
    governing = tuple(r.pile_id for r in rows if r.fos == low)
    order = {r.pile_id: n for n, r in enumerate(rows)}
    below = tuple(
        r.pile_id
        for r in sorted((r for r in rows if r.fos < req), key=lambda r: (r.fos, order[r.pile_id]))
    )
    fails = low < req
    tie = f" (tied with {', '.join(governing[1:])})" if len(governing) > 1 else ""
    piles = "piles" if loading == "compression" else "piles in tension"
    low_text, req_text = compared_texts(low, req)
    if fails:
        note = (
            f"{len(below)} of {len(rows)} {piles} are below FOS {req_text}; "
            f"pile {governing[0]}{tie} governs at FOS {low_text} < {req_text}."
        )
    else:
        note = (
            f"All {len(rows)} {piles} meet FOS {req_text}; "
            f"pile {governing[0]}{tie} governs at FOS {low_text} >= {req_text}."
        )
    return PileFOSSummary(
        rows=tuple(rows),
        governing_id=governing[0],
        governing_fos=low,
        governing_ids=governing,
        n_checked=len(rows),
        below_required_ids=below,
        n_below_required=len(below),
        required_fos=req,
        required_fos_source=required_fos_source,
        margin=low - req,
        status="below_required" if fails else "meets_required",
        note=note,
        loading=loading,
    )
