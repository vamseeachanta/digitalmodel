"""Critical power capacity and redundancy screen for data-center power paths.

Engine of the planned Deckhand MCP tool ``critical_power_capacity_screen``
(issue #8057, part of #8069). Screening only: the result is a capacity and
topology check by hand-checkable arithmetic, not a design or a certification.

Method
------
- Usable rating of each path or module is its rating times the product of the
  user's derating factors (each in (0, 1]). A 0.8 factor is how a user would
  apply the 125 % continuous-load sizing of NEC (NFPA 70, 2020) 215.2(A)(1)
  and 215.3 to equipment not listed for 100 % continuous operation; the
  module does not apply it by itself.
- Topologies (Uptime Institute Tier concepts, cited by concept only:
  concurrent maintainability and fault tolerance):

  ``"N"`` and ``"N+k"``: modules on one shared (parallel) output bus. Load
  shares in proportion to usable rating. Usable capacity is the sum.
  ``"2N"``: two independent paths, A and B. Dual-corded load splits equally;
  either path shall carry the whole load alone, so usable capacity is the
  smaller path.
  ``"block_redundant"``: active blocks plus one reserve block (the last
  rating). Each active block carries an equal share; when an active block is
  lost its share transfers to the reserve. Usable capacity is the sum of the
  active blocks.

- Worst single failure: each path, module or block is taken out in turn; the
  shortfall is the load not carried. Concurrent maintainability (capacity view)
  passes when every single removal leaves no shortfall. Fault tolerance
  (capacity view) passes when that holds and no shared output bus exists
  (2N, block redundant).
- ``maintenance_mode=True``: the unit whose removal leaves the worst further
  single failure is taken out first (planned maintenance); the result then
  describes that state and the worst further failure. At least two units.
- ``path_load_kw`` is the load on each unit in the evaluated state (0 for a
  unit out) and ``utilisation`` the highest load-to-usable ratio among them.
- ``power_path_availability``: capacity-outage probability table built by
  adding one two-state unit at a time (Billinton and Allan, Reliability
  Evaluation of Power Systems, 2nd ed., 1996, Chapter 2, capacity outage
  probability table); loss-of-load probability is the probability that the
  available capacity is below the load.

Not established by this module: failure and forced-outage data (IEEE 493
values are not held; the user supplies them with their own source); switchgear,
transfer switches, controls, cables and the distribution below the paths;
transfer times and ride-through; generator start reliability and fuel; common
cause failures. Each of these lowers the true capacity or availability.
"""

from __future__ import annotations

import math
import re
from typing import Any, Mapping, Sequence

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
    "and fault tolerance (cited by concept; no text reproduced)",
    "NEC (NFPA 70), 2020 edition, 215.2(A)(1) and 215.3: continuous load at 125 % "
    "(a user derating factor of 0.8); Article 645 (information technology equipment) "
    "and Article 708 (critical operations power systems) cited by article only",
    "Billinton and Allan, Reliability Evaluation of Power Systems, 2nd ed. (1996), "
    "Chapter 2: capacity outage probability table and loss-of-load probability",
    "Forced-outage and failure-rate data: user supplied (IEEE 493 values not held "
    "here: not established)",
]

_PLUS = re.compile(r"^N\+(\d+)$")
_TOL = 1e-9


def _finite(name: str, value: Any, *, positive: bool = True) -> float:
    if isinstance(value, bool):
        raise ValueError(f"{name} must be a number")
    try:
        x = float(value)
    except (TypeError, ValueError):
        raise ValueError(f"{name} must be a number") from None
    if not math.isfinite(x) or (positive and x <= 0) or (not positive and x < 0):
        raise ValueError(f"{name} must be a finite number {'> 0' if positive else '>= 0'}")
    return x


def _topology(topology: Any) -> tuple[str, int]:
    """Return (kind, k) with kind in parallel, 2N, block."""
    label = str(topology).strip().upper().replace(" ", "")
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


def _derating(derating_factors: Mapping[str, float] | float | None) -> float:
    if derating_factors is None:
        return 1.0
    if isinstance(derating_factors, Mapping):
        items = list(derating_factors.items())
    else:
        items = [("derating", derating_factors)]
    product = 1.0
    for name, value in items:
        f = _finite(f"derating factor {name}", value)
        if f > 1.0:
            raise ValueError(f"derating factor {name} must be in (0, 1]")
        product *= f
    return product


def _shortfall(kind: str, usable: Sequence[float], out: set[int], load: float) -> float:
    """Load not carried with the units in ``out`` removed."""
    n = len(usable)
    if kind == "parallel":
        return max(0.0, load - sum(u for i, u in enumerate(usable) if i not in out))
    if kind == "2N":
        live = [usable[i] for i in range(n) if i not in out]
        if not live:
            return load
        if len(live) == 1:
            return max(0.0, load - live[0])
        return sum(max(0.0, load / 2.0 - u) for u in live)
    # block redundant: actives 0..n-2, reserve n-1
    reserve = n - 1
    share = load / (n - 1)
    short = 0.0
    transferred = 0.0
    for i in range(n - 1):
        if i in out:
            transferred += share
        else:
            short += max(0.0, share - usable[i])
    if transferred:
        cover = usable[reserve] if reserve not in out else 0.0
        short += max(0.0, transferred - cover)
    return short


def _remaining(kind: str, usable: Sequence[float], out: set[int]) -> float:
    live = [u for i, u in enumerate(usable) if i not in out]
    if kind == "2N":
        return min(live) if len(live) == 2 else (live[0] if live else 0.0)
    return sum(live)


def _usable_capacity(kind: str, usable: Sequence[float], out: set[int]) -> float:
    if kind == "parallel":
        return sum(u for i, u in enumerate(usable) if i not in out)
    if kind == "2N":
        return _remaining(kind, usable, out)
    reserve = len(usable) - 1
    actives = [i for i in range(reserve) if i not in out]
    total = sum(usable[i] for i in actives)
    if reserve not in out and len(actives) < reserve:
        total += usable[reserve]  # reserve stands in for one removed block
    return total


def _path_loads(kind: str, usable: Sequence[float], out: set[int], load: float) -> list[float]:
    """Load on each unit in the state with ``out`` removed (0 for a removed unit)."""
    n = len(usable)
    live = [i for i in range(n) if i not in out]
    loads = [0.0] * n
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
        if s > worst_s + _TOL:
            worst_i, worst_s = i, s
    return worst_i, max(worst_s, 0.0)


def critical_power_capacity_screen(
    design_it_load_kw: float,
    topology: str,
    path_ratings_kw: Sequence[float],
    derating_factors: Mapping[str, float] | float | None = None,
    maintenance_mode: bool = False,
) -> dict[str, Any]:
    """Usable capacity, worst single failure and redundancy flags of a power topology.

    ``design_it_load_kw`` is the critical IT load the topology shall carry [kW].
    ``path_ratings_kw`` gives the rating of each module (``"N"``, ``"N+k"``),
    each path A and B (``"2N"``) or each block with the reserve block last
    (``"block_redundant"``) [kW]. ``derating_factors`` maps a name to a factor
    in (0, 1] (ambient, altitude, continuous load and so on), applied to every
    path. See the module docstring for the method and its limits.
    """
    load = _finite("design_it_load_kw", design_it_load_kw)
    kind, k = _topology(topology)
    if isinstance(path_ratings_kw, (str, bytes)) or not isinstance(path_ratings_kw, Sequence):
        raise ValueError("path_ratings_kw must be a list of ratings")
    ratings = [_finite(f"path_ratings_kw[{i}]", r) for i, r in enumerate(path_ratings_kw)]
    if not ratings:
        raise ValueError("give at least one path rating")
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
        best_i, best_s = None, -1.0
        for m in range(len(usable)):
            _, s = _worst(kind, usable, {m}, load)
            s = max(s, _shortfall(kind, usable, {m}, load))
            if s > best_s + _TOL:
                best_i, best_s = m, s
        maint_unit = best_i
        out = {best_i}
        warnings.append(
            f"maintenance mode: {names[best_i]} is out for planned work; the result "
            "describes that state"
        )

    normal_short = _shortfall(kind, usable, out, load)
    if normal_short > _TOL:
        warnings.append(
            f"design IT load exceeds usable capacity: {normal_short:.1f} kW not carried "
            "with every in-service unit running"
        )
    wi, ws = _worst(kind, usable, out, load)
    spofs: list[str] = []
    for i in range(len(usable)):
        if i in out:
            continue
        s = _shortfall(kind, usable, out | {i}, load)
        if s > normal_short + _TOL or (s > _TOL and len(usable) - len(out) == 1):
            spofs.append(f"{names[i]}: its loss leaves {s:.1f} kW of load not carried")
    if kind == "parallel" and len(usable) > 0:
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

    maintainable = ws <= _TOL and normal_short <= _TOL
    fault_tolerant = maintainable and kind in ("2N", "block")
    if kind == "parallel" and k:
        installed = len(usable)
        largest = max(usable)
        n_needed = math.ceil(load / largest - _TOL) if load > 0 else 0
        if installed < n_needed + k:
            warnings.append(
                f"declared N+{k} but {installed} modules installed against "
                f"{n_needed} needed at the largest usable rating"
            )
    warnings.append(
        "capacity view only: switchgear, transfer switches, cables, controls, "
        "transfer time and ride-through are not checked"
    )

    loads = _path_loads(kind, usable, out, load)
    util = max(pl / u for pl, u in zip(loads, usable) if pl > 0)

    return {
        "design_it_load_kw": load,
        "topology": str(topology),
        "derating_product": factor,
        "usable_kw_per_path": usable,
        "usable_kw": _usable_capacity(kind, usable, out),
        "path_load_kw": loads,
        "utilisation": util,
        "normal_shortfall_kw": normal_short,
        "maintenance_unit": None if maint_unit is None else names[maint_unit],
        "worst_single_failure": {
            "unit": None if wi is None else names[wi],
            "remaining_kw": None if wi is None else _remaining(kind, usable, out | {wi}),
            "shortfall_kw": ws,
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
    """
    if len(unit_ratings) != len(forced_outage_rates):
        raise ValueError("give one forced outage rate per unit rating")
    if not unit_ratings:
        raise ValueError("give at least one unit")
    table: dict[float, float] = {0.0: 1.0}
    for i, (c, q) in enumerate(zip(unit_ratings, forced_outage_rates)):
        c = _finite(f"unit_ratings[{i}]", c)
        q = _finite(f"forced_outage_rates[{i}]", q, positive=False)
        if q > 1.0:
            raise ValueError(f"forced_outage_rates[{i}] must be in [0, 1]")
        new: dict[float, float] = {}
        for out, p in table.items():
            new[out] = new.get(out, 0.0) + p * (1.0 - q)
            key = round(out + c, 9)
            new[key] = new.get(key, 0.0) + p * q
        table = new
    rows = []
    cumulative = 1.0
    for out in sorted(table):
        rows.append(
            {"capacity_out": out, "probability": table[out], "cumulative_probability": cumulative}
        )
        cumulative -= table[out]
    return rows


def power_path_availability(
    unit_ratings: Sequence[float],
    forced_outage_rates: Sequence[float],
    load_kw: float,
    n_plus_k: int | None = None,
) -> dict[str, Any]:
    """Loss-of-load probability and availability of paralleled power units.

    Availability here is the probability that the available capacity carries
    ``load_kw`` (1 - LOLP). ``loss_of_load_h_per_yr`` is LOLP times 8,760 h.
    N is the smallest count of units that carries the load whichever units
    they are (the smallest ratings first); ``meets_n_plus_k`` compares the
    installed count with N + k.
    """
    load = _finite("load_kw", load_kw)
    table = capacity_outage_table(unit_ratings, forced_outage_rates)
    installed_cap = sum(float(u) for u in unit_ratings)
    lolp = sum(r["probability"] for r in table if installed_cap - r["capacity_out"] < load - _TOL)
    lolp = min(max(lolp, 0.0), 1.0)
    running, n_req = 0.0, None
    for i, u in enumerate(sorted(float(u) for u in unit_ratings), start=1):
        running += u
        if running >= load - _TOL:
            n_req = i
            break
    result: dict[str, Any] = {
        "load_kw": load,
        "installed_kw": installed_cap,
        "units_installed": len(unit_ratings),
        "units_required_n": n_req,
        "capacity_outage_table": table,
        "loss_of_load_probability": lolp,
        "availability": 1.0 - lolp,
        "loss_of_load_h_per_yr": lolp * HOURS_PER_YEAR,
        "notice": NOTICE,
        "review": [],
        "references": list(REFERENCES[2:]),
        "warnings": [
            "independent two-state units; common-cause failure, repair crews and "
            "switching are not modelled, so the true availability is lower"
        ],
    }
    if n_plus_k is not None:
        if isinstance(n_plus_k, bool) or int(n_plus_k) != n_plus_k or n_plus_k < 0:
            raise ValueError("n_plus_k must be a whole number >= 0")
        result["meets_n_plus_k"] = n_req is not None and len(unit_ratings) >= n_req + int(n_plus_k)
    if n_req is None:
        result["warnings"].append("installed capacity does not carry the load with every unit running")
    return result
