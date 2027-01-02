"""Critical power capacity and redundancy screen for data-center power paths.

Engine of the Deckhand MCP tool ``critical_power_capacity_screen``
(issue #8057, part of #8069). Screening only: the result is a capacity and
topology check by hand-checkable arithmetic, not a design or a certification.

Method
------
- Usable rating of each path or module is its rating times the product of the
  user's derating factors (each in (0, 1]). The example 0.8 = 1/1.25 is an
  assumed equipment derating, applied only if supplied. It models 125 %
  continuous-load sizing for equipment not listed for 100 % continuous
  operation. The assumed feeder clauses in NEC (NFPA 70, 2020) are
  215.2(A)(1) and 215.3. Their wording and applicability to equipment
  ratings have not been verified.
- Topologies (Uptime Institute Tier concepts, cited by concept only:
  concurrent maintainability and fault tolerance):

  ``"N"`` and ``"N+k"``: modules on one shared (parallel) output bus. Load
  shares in proportion to usable rating. Usable capacity is the sum.
  ``"2N"``: two independent paths, A and B. Dual-corded load splits equally;
  either path shall carry the whole load alone, so usable capacity is the
  smaller path.
  ``"block_redundant"``: active blocks plus one reserve block (the last
  rating). Each active block carries an equal share; when an active block is
  lost its share transfers to the reserve. Usable capacity is the largest
  equal-share load: n_active x min(usable rating of each live active block,
  reserve rating / blocks lost), and 0 when the reserve is out while a block
  is lost.

- Worst single failure: each path, module or block is taken out in turn; the
  shortfall is the load not carried. Concurrent maintainability (capacity view)
  passes when every single removal leaves no shortfall. Fault tolerance
  (capacity view) passes when that holds and ``single_points_of_failure`` is
  empty, so the flag and the list come from one rule. The shared output bus
  of N and N+k and the transfer switch of each active block of a block
  redundant design are always listed, so only 2N can pass. Decimal inputs are compared exactly, so the worst
  unit is the true largest shortfall whatever the order of the ratings; a
  shortfall within one float step of roundoff counts as zero (see
  ``_carries_load``).
- ``maintenance_mode=True``: the unit whose removal leaves the worst further
  single failure is taken out first (planned maintenance); the result then
  describes that state and the worst further failure. At least two units.
- ``path_load_kw`` is the load on each unit in the evaluated state (0 for a
  unit out) and ``utilisation`` the highest load-to-usable ratio among them.
- ``power_path_availability``: capacity-outage probability table built by
  adding one two-state unit at a time (Billinton and Allan, Reliability
  Evaluation of Power Systems, 1996, Chapter 2 "Generating capacity - basic
  probability methods", pp. 18-82, by its Crossref record; the edition and
  the table clause are assumed); loss-of-load probability is the probability that the
  available capacity is below the load.

Not established by this module: failure and forced-outage data (IEEE 493
values are not held; the user supplies them with their own source); switchgear,
transfer switches, controls, cables and the distribution below the paths;
transfer times and ride-through; generator start reliability and fuel; common
cause failures. Dependencies can change availability in either direction.
"""

from __future__ import annotations

import math
import re
from fractions import Fraction
from numbers import Integral, Real
from typing import Any, Mapping, Sequence

from digitalmodel.common import validate

__all__ = [
    "HOURS_PER_YEAR",
    "TOPOLOGIES",
    "critical_power_capacity_screen",
    "capacity_outage_table",
    "power_path_availability",
]

HOURS_PER_YEAR = 8760.0
TOPOLOGIES = ("N", "N+k", "2N", "block_redundant")

NOTICE = (
    "Screening result: capacity and topology arithmetic only. It is not a design, "
    "a tier certification or a code-compliance check."
)

REFERENCES = [
    "Uptime Institute Tier Standard: Topology, concepts of concurrent maintainability "
    "and fault tolerance (assumed topology, edition and clause not established)",
    "NEC (NFPA 70), 2020 edition, assumed feeder clauses 215.2(A)(1) and 215.3. "
    "Wording and applicability unverified (assumed equipment derating "
    "0.8 = 1/1.25 for 125 % continuous-load sizing). "
    "Article 645 (information technology equipment) "
    "and Article 708 (critical operations power systems) cited by article only",
    "Billinton and Allan, Reliability Evaluation of Power Systems (Springer US, 1996), "
    "Chapter 2, Generating capacity - basic probability methods, pp. 18-82, "
    "doi:10.1007/978-1-4899-1860-4_2: capacity outage probability table and "
    "loss-of-load probability (assumed: 2nd edition and table clause not confirmed)",
    "Capacity-outage check: pwsyseng revision 459d869f, lesson 18, sections 1–3, "
    "cells 18_adequacy-004 and 18_adequacy-008 (WSCC9 teaching case)",
    "Unit unavailability assumed from user inputs. IEEE Std 493-2007 failure-rate "
    "ranges and applicable data clause not established.",
]

_PLUS = re.compile(r"^N\+([1-9][0-9]*)$")


def _output(name: str, value: Real) -> float:
    """Reject overflow and nonzero quantities too small to report."""
    try:
        x = float(value)
    except OverflowError:
        raise ValueError(f"{name} exceeds the numeric range") from None
    if not math.isfinite(x) or (x == 0 and value != 0):
        raise ValueError(f"{name} outside the numeric range")
    return x


def _finite(
    name: str, value: Any, *, positive: bool = True, high: float | None = None
) -> Fraction:
    """Compare decimal inputs exactly, including equality at a load boundary.

    Domain: a real scalar (Python or NumPy integer or float, Decimal,
    Fraction), finite and > 0 (``positive``) or >= 0, and <= ``high`` when
    given. ``digitalmodel.common.validate`` refuses booleans, NumPy booleans,
    masked values, NaN, infinities, None, timedelta, datetime, complex and
    text; every refusal is raised as ValueError.
    """
    try:
        if high is not None:
            validate.in_range(name, value, 0, high, low_inclusive=not positive)
        elif positive:
            validate.positive(name, value)
        else:
            validate.non_negative(name, value)
    except TypeError as exc:
        raise ValueError(str(exc)) from exc
    exact = Fraction(str(value))
    # validate compares float(value); a Decimal or Fraction just above
    # ``high`` rounds to it, so check the exact value too.
    if high is not None and exact > Fraction(str(high)):
        raise ValueError(f"{name} must be in {'(0' if positive else '[0'}, {high}], got {value}")
    return exact


def _sequence(name: str, values: Sequence[float]) -> None:
    """Domain: a nonempty list or tuple of finite real numbers (checked by
    ``validate.finite_values``; each entry is then checked as a scalar)."""
    if not isinstance(values, Sequence) or isinstance(values, (str, bytes, bytearray)) or not values:
        raise ValueError(f"{name} must be a nonempty sequence of numbers")
    validate.finite_values(name, values)


def _topology(topology: Any) -> tuple[str, int]:
    """Return (kind, k) with kind in parallel, 2N, block."""
    if not isinstance(topology, str):
        raise ValueError("topology must be a topology label")
    label = topology.strip().upper().replace(" ", "")
    if label == "N":
        return "parallel", 0
    m = _PLUS.match(label)
    if m:
        return "parallel", int(m.group(1))
    if label == "2N":
        return "2N", 0
    if label.replace("-", "_") in ("BLOCK_REDUNDANT", "BLOCK", "CATCHER"):
        return "block", 0
    raise ValueError("topology must be 'N', 'N+k' (k >= 1), '2N' or 'block_redundant'")


def _derating(derating_factors: Mapping[str, float] | float) -> Fraction:
    if isinstance(derating_factors, Mapping):
        items = list(derating_factors.items())
    else:
        items = [("derating", derating_factors)]
    product = Fraction(1)
    for name, value in items:
        product *= _finite(f"derating factor {name}", value, high=1)
    return product


def _deficit(available: Fraction, need: Fraction) -> Fraction:
    """``need`` minus ``available``, zero when ``_carries_load`` holds."""
    return Fraction(0) if _carries_load(available, need) else need - available


def _shortfall(kind: str, usable: Sequence[Fraction], out: set[int], load: Fraction) -> Fraction:
    """Load not carried with the units in ``out`` removed.

    Each comparison allows the one float step of ``_carries_load``, as
    ``power_path_availability`` does, so caller-derated ratings get one verdict.
    """
    n = len(usable)
    if kind == "parallel":
        return _deficit(sum(u for i, u in enumerate(usable) if i not in out), load)
    if kind == "2N":
        live = [usable[i] for i in range(n) if i not in out]
        if not live:
            return load
        if len(live) == 1:
            return _deficit(live[0], load)
        return sum(_deficit(u, load / 2) for u in live)
    # block redundant: actives 0..n-2, reserve n-1
    reserve = n - 1
    share = load / (n - 1)
    short = 0
    transferred = 0
    for i in range(n - 1):
        if i in out:
            transferred += share
        else:
            short += _deficit(usable[i], share)
    if transferred:
        cover = usable[reserve] if reserve not in out else Fraction(0)
        short += _deficit(cover, transferred)
    return short


def _block_capacity(usable: Sequence[Fraction], out: set[int]) -> Fraction:
    """Largest load that equal sharing over the active blocks carries."""
    reserve = len(usable) - 1
    limits = [usable[i] for i in range(reserve) if i not in out]
    lost = reserve - len(limits)
    if lost:
        if reserve in out:
            return Fraction(0)  # a lost block's share has nowhere to go
        limits.append(usable[reserve] / lost)
    return reserve * min(limits)


def _remaining(kind: str, usable: Sequence[Fraction], out: set[int]) -> Fraction:
    if kind == "block":
        return _block_capacity(usable, out)
    live = [u for i, u in enumerate(usable) if i not in out]
    if kind == "2N":
        return min(live) if len(live) == 2 else (live[0] if live else 0)
    return sum(live)


def _usable_capacity(kind: str, usable: Sequence[Fraction], out: set[int]) -> Fraction:
    return _remaining(kind, usable, out)


def _path_loads(
    kind: str, usable: Sequence[Fraction], out: set[int], load: Fraction
) -> list[Fraction]:
    """Load on each unit in the state with ``out`` removed (0 for a removed unit)."""
    n = len(usable)
    live = [i for i in range(n) if i not in out]
    loads = [Fraction(0)] * n
    if kind == "parallel":
        total = sum(usable[i] for i in live)
        for i in live:
            loads[i] = load * usable[i] / total
    elif kind == "2N":
        for i in live:
            loads[i] = load / len(live)
    else:
        reserve = n - 1
        share = load / (n - 1)
        for i in range(reserve):
            if i not in out:
                loads[i] = share
        lost = sum(1 for i in range(reserve) if i in out)
        if lost and reserve not in out:
            loads[reserve] = share * lost
    return loads


def _worst(kind, usable, base_out, load):
    worst_i, worst_s = None, -1.0
    for i in range(len(usable)):
        if i in base_out:
            continue
        s = _shortfall(kind, usable, base_out | {i}, load)
        if s > worst_s:
            worst_i, worst_s = i, s
    return worst_i, max(worst_s, 0)


def critical_power_capacity_screen(
    design_it_load_kw: float,
    topology: str,
    path_ratings_kw: Sequence[float],
    derating_factors: Mapping[str, float] | float = 1.0,
    maintenance_mode: bool = False,
) -> dict[str, Any]:
    """Usable capacity, worst single failure and redundancy flags of a power topology.

    ``design_it_load_kw`` is the critical IT load the topology shall carry [kW].
    ``path_ratings_kw`` gives the rating of each module (``"N"``, ``"N+k"``),
    each path A and B (``"2N"``) or each block with the reserve block last
    (``"block_redundant"``) [kW]. ``derating_factors`` maps a name to a factor
    in (0, 1] (ambient, altitude, continuous load and so on), applied to every
    path. Omission assumes a factor of 1. ``usable_kw`` is the load the
    in-service units carry; ``installed_kw`` is the sum of their usable ratings.
    See the module docstring for limits.

    Accepted domain: ``design_it_load_kw`` a finite real > 0; ``topology`` one
    of the labels in ``TOPOLOGIES``; ``path_ratings_kw`` a nonempty list or
    tuple of finite reals > 0; ``derating_factors`` one real in (0, 1] or a
    mapping of such reals; ``maintenance_mode`` a Python bool. Numbers are
    checked with ``digitalmodel.common.validate``. Shortfalls, the declared
    N+k check and the single points of failure allow the one float step of
    roundoff that ``power_path_availability`` allows (see ``_carries_load``).
    """
    load = _finite("design_it_load_kw", design_it_load_kw)
    kind, k = _topology(topology)
    if not isinstance(maintenance_mode, bool):
        raise ValueError("maintenance_mode must be a boolean")
    _sequence("path_ratings_kw", path_ratings_kw)
    ratings = [_finite(f"path_ratings_kw[{i}]", r) for i, r in enumerate(path_ratings_kw)]
    if k >= len(ratings):
        raise ValueError("topology must leave at least one module after k losses")
    if kind == "2N" and len(ratings) != 2:
        raise ValueError("2N takes exactly two path ratings (A and B)")
    if kind == "block" and len(ratings) < 2:
        raise ValueError("block_redundant takes at least one active block and the reserve block")
    factor = _derating(derating_factors)
    usable = [r * factor for r in ratings]
    label = {"parallel": "module", "2N": "path", "block": "block"}[kind]
    names = (
        ["path A", "path B"]
        if kind == "2N"
        else [f"{label} {i + 1}" for i in range(len(usable))]
    )
    if kind == "block":
        names[-1] = f"block {len(usable)} (reserve)"

    if maintenance_mode and len(usable) < 2:
        raise ValueError("maintenance_mode needs at least two paths, modules or blocks")
    warnings: list[str] = []
    out: set[int] = set()
    maint_unit = None
    if maintenance_mode:
        best_i, best_losses = None, (-1, -1)
        for m in range(len(usable)):
            _, further = _worst(kind, usable, {m}, load)
            planned = _shortfall(kind, usable, {m}, load)
            # A tie after a second loss must not hide a planned-work deficit.
            losses = (max(further, planned), planned)
            if losses > best_losses:
                best_i, best_losses = m, losses
        maint_unit = best_i
        out = {best_i}
        warnings.append(
            f"maintenance mode: {names[best_i]} is out for planned work; the result "
            "describes that state"
        )

    normal_short = _shortfall(kind, usable, out, load)
    if normal_short > 0:
        warnings.append(
            f"design IT load exceeds usable capacity: {float(normal_short):g} kW not carried "
            "with every in-service unit running"
        )
    wi, ws = _worst(kind, usable, out, load)
    spofs: list[str] = []
    for i in range(len(usable)):
        if i in out:
            continue
        s = _shortfall(kind, usable, out | {i}, load)
        if s > normal_short or (s > 0 and len(usable) - len(out) == 1):
            spofs.append(f"{names[i]}: its loss leaves {float(s):g} kW of load not carried")
    if kind == "parallel":
        spofs.append(
            "parallel bus: the common output bus of the paralleled modules is shared by "
            "all of them (assumed from the topology; not modelled)"
        )
    if kind == "block":
        spofs.append(
            "transfer switch of each active block: its failure drops that block's load "
            "(assumed from the topology; not modelled)"
        )
    if kind == "2N":
        warnings.append(
            "2N assumes dual-corded loads; single-corded loads need a transfer switch, "
            "which is then a single point of failure for those loads"
        )

    maintainable = ws == 0 and normal_short == 0
    # One rule: no single listed failure may drop critical load.
    fault_tolerant = maintainable and not spofs
    if kind == "parallel" and k:
        firm = sum(sorted(usable)[:-k])
        if not _carries_load(firm, load):
            warnings.append(
                f"declared N+{k} fails: loss of the {k} largest modules leaves "
                f"{float(load - firm):g} kW unserved"
            )
    warnings.append(
        "capacity view only: switchgear, transfer switches, cables, controls, "
        "transfer time and ride-through are not checked"
    )

    loads = _path_loads(kind, usable, out, load)
    util = max(pl / u for pl, u in zip(loads, usable) if pl > 0)

    return {
        "design_it_load_kw": float(load),
        "topology": str(topology),
        "derating_product": _output("derating_factors", factor),
        "usable_kw_per_path": [_output("path_ratings_kw", u) for u in usable],
        "usable_kw": _output("path_ratings_kw", _usable_capacity(kind, usable, out)),
        "installed_kw": _output(
            "path_ratings_kw", sum(u for i, u in enumerate(usable) if i not in out)
        ),
        "path_load_kw": [_output("path_load_kw", pl) for pl in loads],
        "utilisation": _output("utilisation", util),
        "normal_shortfall_kw": _output("normal_shortfall_kw", normal_short),
        "maintenance_unit": None if maint_unit is None else names[maint_unit],
        "worst_single_failure": {
            "unit": names[wi],
            "remaining_kw": _output("remaining_kw", _remaining(kind, usable, out | {wi})),
            "shortfall_kw": _output("shortfall_kw", ws),
        },
        "concurrently_maintainable": maintainable,
        "fault_tolerant": fault_tolerant,
        "single_points_of_failure": spofs,
        "warnings": warnings,
        "notice": NOTICE,
        "review": [],
        "references": list(REFERENCES),
    }


def capacity_outage_table(
    unit_ratings: Sequence[float], forced_outage_rates: Sequence[float]
) -> list[dict[str, float]]:
    """Exact capacity-outage probability table of independent two-state units.

    Units are added one at a time; ``forced_outage_rates`` are the unit
    unavailabilities (0 <= q <= 1). Rows ascend in capacity out (same units as
    the ratings), with the probability of exactly that outage and the cumulative
    probability of that outage or more.

    Accepted domain: ``unit_ratings`` a nonempty list or tuple of finite reals
    > 0; ``forced_outage_rates`` one real in [0, 1] per unit. Checked with
    ``digitalmodel.common.validate``.
    """
    units = _units(unit_ratings, forced_outage_rates)
    return _rows(_outages(units))


def _units(unit_ratings, forced_outage_rates) -> list[tuple[Fraction, Fraction]]:
    _sequence("unit_ratings", unit_ratings)
    _sequence("forced_outage_rates", forced_outage_rates)
    if len(unit_ratings) != len(forced_outage_rates):
        raise ValueError("forced_outage_rates must have one entry per unit_ratings entry")
    units = []
    for i, (rating, rate) in enumerate(zip(unit_ratings, forced_outage_rates)):
        c = _finite(f"unit_ratings[{i}]", rating)
        q = _finite(f"forced_outage_rates[{i}]", rate, positive=False, high=1)
        units.append((c, q))
    _output("unit_ratings", sum(c for c, _ in units))
    return units


def _outages(units: list[tuple[Fraction, Fraction]]) -> dict[Fraction, Fraction]:
    # Keep distinct capacities separate until after the load comparison.
    table = {Fraction(0): Fraction(1)}
    for c, q in units:
        new: dict[Fraction, Fraction] = {}
        for out, p in table.items():
            new[out] = new.get(out, 0) + p * (1 - q)
            new[out + c] = new.get(out + c, 0) + p * q
        table = new
    return table


def _rows(table: dict[Fraction, Fraction]) -> list[dict[str, float]]:
    rows = []
    cumulative = Fraction(0)
    for out in sorted(table, reverse=True):
        cumulative += table[out]
        if rows and float(out) == rows[-1]["capacity_out"]:
            raise ValueError("unit_ratings produce indistinguishable output capacities")
        rows.append(
            {
                "capacity_out": float(out),
                "probability": _output("probability", table[out]),
                "cumulative_probability": float(cumulative),
            }
        )
    return rows[::-1]


def _carries_load(available: Fraction, load: Fraction) -> bool:
    """Allow one float step of roundoff in caller-derated capacity."""
    if available >= load:
        return True
    # A product such as 700 * 0.7 can land one float below its decimal
    # rating. Limit credit to one float step and require the capacity at
    # binary64's 15 significant decimal digits to cover the unrounded load.
    kw = float(available)
    return math.nextafter(kw, math.inf) >= float(load) and Fraction(format(kw, ".15g")) >= load


class _Omitted:
    """Distinguish omission of the optional reserve check from an invalid null."""


_OMITTED = _Omitted()


def power_path_availability(
    unit_ratings: Sequence[float],
    forced_outage_rates: Sequence[float],
    load_kw: float,
    n_plus_k: int | _Omitted = _OMITTED,
) -> dict[str, Any]:
    """Loss-of-load probability and availability of paralleled power units.

    Availability here is the probability that the available capacity carries
    ``load_kw`` (1 - LOLP). ``loss_of_load_h_per_yr`` is LOLP times 8,760 h.
    N is the smallest count of units that carries the load whichever units
    they are (the smallest ratings first). Both checks allow up to one float
    step of roundoff if capacity at 15 significant digits covers the load.
    ``meets_n_plus_k`` compares the serviceable count with N + k. Units with
    q = 1 are always out. Omit ``n_plus_k`` to skip the reserve check.
    An annual failure frequency is not a dimensionless forced outage probability.

    Accepted domain: ``unit_ratings`` a nonempty list or tuple of finite reals
    > 0; ``forced_outage_rates`` one real in [0, 1] per unit; ``load_kw`` a
    finite real > 0; ``n_plus_k`` a Python or NumPy integer >= 0 (not a bool
    or np.timedelta64), or omitted. Checked with ``digitalmodel.common.validate``.
    """
    load = _finite("load_kw", load_kw)
    if n_plus_k is not _OMITTED:
        # validate refuses np.timedelta64, which is a NumPy integer.
        try:
            validate.non_negative("n_plus_k", n_plus_k)
        except (TypeError, ValueError) as exc:
            raise ValueError("n_plus_k must be a whole number >= 0") from exc
        if not isinstance(n_plus_k, Integral):
            raise ValueError("n_plus_k must be a whole number >= 0")
    units = _units(unit_ratings, forced_outage_rates)
    table = _outages(units)
    installed_cap = sum(c for c, _ in units)
    lolp = sum(p for out, p in table.items() if not _carries_load(installed_cap - out, load))
    serviceable = sorted(c for c, q in units if q < 1)
    running, n_req = Fraction(0), None
    for i, u in enumerate(serviceable, start=1):
        running += u
        if _carries_load(running, load):
            n_req = i
            break
    result: dict[str, Any] = {
        "load_kw": float(load),
        "installed_kw": float(installed_cap),
        "units_installed": len(unit_ratings),
        "units_required_n": n_req,
        "capacity_outage_table": _rows(table),
        "loss_of_load_probability": _output("loss_of_load_probability", lolp),
        "availability": _output("availability", 1 - lolp),
        "loss_of_load_h_per_yr": float(lolp) * HOURS_PER_YEAR,
        "notice": NOTICE,
        "review": [],
        "references": list(REFERENCES[2:]),
        "warnings": [
            "Independent two-state units assumed. Common-cause failure, repair crews "
            "and switching are outside this capacity screen. Dependencies can change "
            "availability in either direction."
        ],
    }
    if n_plus_k is not _OMITTED:
        result["meets_n_plus_k"] = n_req is not None and len(serviceable) >= n_req + int(n_plus_k)
    if len(serviceable) < len(units):
        result["warnings"].append("Units with outage probability 1 cannot supply load or reserve.")
    if lolp and result["availability"] == 1:
        result["warnings"].append("Availability rounds to 1 despite nonzero loss probability.")
    if n_req is None:
        result["warnings"].append("The serviceable units together cannot carry the load.")
    return result
