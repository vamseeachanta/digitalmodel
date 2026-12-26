"""Cooling redundancy and availability screen for data-center plant (screening).

Engine of the planned Deckhand MCP tool ``cooling_redundancy_screen``
(issue #8044, part of #8042).

Method
------
- Unit steady-state availability ``A = MTBF / (MTBF + MTTR)``, with MTBF the mean
  up time between failures and MTTR the mean time to restore. Exponential
  failure and repair times, each unit with its own repair (independent units).
- k-out-of-n (koon) subsystem of identical independent units: the number of
  units up is binomial (n, A), so
  ``A_s = sum_{i=k}^{n} C(n, i) A^i (1 - A)^(n - i)``
  (Rausand, System Reliability Theory, Chapter 4 slides, NTNU RAMS Group,
  version 0.1, slide 12; with independent repair the unit availability takes
  the place of the unit reliability).
- Non-repairable koon MTTF ``(1 / lambda) sum_{x=k}^{n} 1 / x``
  (same source, slide 32; 2oo3 gives 5 / (6 lambda), slide 29). Reported as a
  check of the structure, not as a plant figure.
- Repairable koon failure frequency (steady state): the subsystem goes down
  from a state with exactly k units up when one of them fails,
  ``w = C(n, k) A^k (1 - A)^(n - k) k / MTBF``. This is the frequency balance of
  the binomial state probabilities. The up time per failure ``A_s / w`` equals
  the repairable koon MTBF of Kuo and Zuo, Optimal Reliability Modeling (Wiley,
  2003), eq. (7.131), with ``n - k + 1`` repair facilities; ``koon_mtbf`` gives
  that MTBF directly. (Kuo and Zuo's availability, eq. (7.130), truncates the
  binomial at ``k - 1`` units up; the truncation cancels in the MTBF.)
- 2N is two independent trains, each of N units all needed:
  ``A_s = 1 - (1 - A^N)^2``. Mixing units between trains (k-out-of-2N) is a
  different configuration; give it as ``{"n": 2N, "k": N}``.
- Subsystems in the cooling path (chillers, pumps, CDUs, towers, header) are in
  series: plant availability is the product.
- Block-diagram helpers: ``series_availability`` (product, TM 5-698-1 Eq. 2-9
  and Eq. 4-1) and ``parallel_availability`` (``1 - prod(1 - A_i)``, Eq. 2-10
  and Eq. 4-4) reduce a diagram of independent blocks. The koon binomial above
  is TM 5-698-1 Eq. 4-2 (m of n). The tests pin the manual's printed worked
  cases (Eqs. 2-9, 2-10 and 4-1 to 4-5). A parallel block assumes perfect
  switching; TM 5-698-1 para 4-5a(7) notes that a pure OR inflates the
  availability when the switching (valves, controls, operator) can fail.

Configuration labels: ``"N"``, ``"N+1"``, ``"N+2"``, ``"2N"``, or
``{"n": n, "k": k}`` for distributed redundancy (k of n units carry the load).
N is ``ceil(load / unit capacity)``.

Concurrent maintainability (one unit or one header segment out for planned work
without loss of cooling): a koon subsystem passes when ``n - 1 >= k``; 2N passes
(one train out, the other carries the load). A single header fails the check; a
looped or ring header passes on the stated assumption that isolation valves let
any one segment be taken out. Valve arrangement is not checked here.

Not established by this module: failure-rate data. IEEE 493 (Gold Book) tables
are not held; the user supplies MTBF and MTTR with their own source.
``digitalmodel.thermal.cooling_reliability_data`` holds chiller, cooling-tower
and pump rows from US Army TM 5-698-5 (2006) appendix B with page locators,
which a caller may pass as that source. Without them availability is reported ``None`` ("not established") and
only unit counts and capacity are given. Common-cause failures, controls and
power supply, standby start failures and shared repair crews are not modelled;
each makes the true availability lower than this figure.
"""

from __future__ import annotations

import math
import re
from typing import Any, Mapping, Sequence

from digitalmodel.common import validate

__all__ = [
    "HOURS_PER_YEAR",
    "CONFIGURATIONS",
    "unit_availability",
    "koon_availability",
    "koon_mttf",
    "koon_failure_frequency",
    "koon_mtbf",
    "series_availability",
    "parallel_availability",
    "units_for_configuration",
    "cooling_redundancy_screen",
]

HOURS_PER_YEAR = 8760.0
CONFIGURATIONS = ("N", "N+1", "N+2", "2N")

REFERENCES = [
    "Rausand, System Reliability Theory, Chapter 4 slides (NTNU RAMS Group, v0.1): "
    "slide 12 k-out-of-n binomial; slides 29 and 32 koon MTTF",
    "Kuo and Zuo, Optimal Reliability Modeling: Principles and Applications "
    "(Wiley, 2003), Section 7.4.2, eq. (7.131): repairable koon MTBF",
    "US Army TM 5-698-1 (19 Jan 2007, public release): Eq. 4-2 m of n "
    "availability; Eqs. 2-9 and 2-10 series and parallel availability (page 2-9); "
    "worked cases Eqs. 4-1 and 4-3 to 4-5 (pages 4-8 to 4-10)",
    "Steady-state unit availability A = MTBF / (MTBF + MTTR), exponential failure "
    "and repair, independent repair per unit",
    "Failure-rate data: user supplied (IEEE 493 values not held here: not established)",
]

_PLUS = re.compile(r"^N\+(\d+)$")


def _positive(name: str, value: float) -> float:
    if value is None or not math.isfinite(value) or value <= 0:
        raise ValueError(f"{name} must be a finite number > 0")
    return float(value)


def unit_availability(mtbf_h: float, mttr_h: float) -> float:
    """Steady-state availability of one repairable unit."""
    _positive("mtbf_h", mtbf_h)
    _positive("mttr_h", mttr_h)
    return mtbf_h / (mtbf_h + mttr_h)


def _check_koon(n: int, k: int) -> None:
    if int(n) != n or int(k) != k or k < 1 or n < k:
        raise ValueError("need integers 1 <= k <= n")


def koon_availability(n: int, k: int, a: float) -> float:
    """Probability that at least ``k`` of ``n`` independent units are up."""
    _check_koon(n, k)
    if not 0.0 <= a <= 1.0:
        raise ValueError("unit availability must be in [0, 1]")
    return sum(math.comb(n, i) * a**i * (1.0 - a) ** (n - i) for i in range(k, n + 1))


def koon_mttf(n: int, k: int, failure_rate_per_h: float) -> float:
    """Non-repairable MTTF of a koon structure of identical units [h]."""
    _check_koon(n, k)
    lam = _positive("failure_rate_per_h", failure_rate_per_h)
    return sum(1.0 / x for x in range(k, n + 1)) / lam


def koon_failure_frequency(n: int, k: int, mtbf_h: float, mttr_h: float) -> float:
    """Steady-state failure frequency of a repairable koon subsystem [1/h]."""
    _check_koon(n, k)
    a = unit_availability(mtbf_h, mttr_h)
    return math.comb(n, k) * a**k * (1.0 - a) ** (n - k) * k / mtbf_h


def koon_mtbf(n: int, k: int, mtbf_h: float, mttr_h: float) -> float:
    """Steady-state MTBF of a repairable koon subsystem [h] (up time per failure).

    Kuo and Zuo (2003) eq. (7.131), identical independent units, exponential
    failure and repair, ``n - k + 1`` repair facilities:
    ``sum_{j=0}^{n-k} C(n, j) g^j / (k lambda C(n, k) g^(n-k))``,
    ``lambda = 1 / mtbf_h``, ``g = mttr_h / mtbf_h``.

    Accepted inputs: ``n`` and ``k`` whole real numbers with ``1 <= k <= n``
    (NumPy integers allowed); ``mtbf_h`` and ``mttr_h`` real, finite and > 0.
    Booleans, NaN, None, complex values and text are refused.
    """
    counts = []
    for name, value in (("n", n), ("k", k)):
        number = validate.positive(name, value)
        if not number.is_integer():
            raise ValueError(f"{name} must be a whole number, got {value!r}")
        counts.append(int(number))
    n_i, k_i = counts
    if k_i > n_i:
        raise ValueError("need integers 1 <= k <= n")
    mtbf = validate.positive("mtbf_h", mtbf_h)
    mttr = validate.positive("mttr_h", mttr_h)
    g = mttr / mtbf
    up = sum(math.comb(n_i, j) * g**j for j in range(n_i - k_i + 1))
    down = k_i * math.comb(n_i, k_i) * g ** (n_i - k_i)
    result = up * mtbf / down if down > 0 else math.inf
    if not math.isfinite(result):
        raise ValueError("koon MTBF exceeds the float range for these inputs")
    return result


def _availabilities(values: Sequence[float]) -> list[float]:
    if values is None or isinstance(values, (str, bytes, Mapping)) or len(values) == 0:
        raise ValueError("give a non-empty list of block availabilities")
    out = []
    for i, a in enumerate(values):
        if isinstance(a, bool) or not isinstance(a, (int, float)) or not math.isfinite(a) \
                or not 0.0 <= a <= 1.0:
            raise ValueError(f"availability [{i}] must be a number in [0, 1], got {a!r}")
        out.append(float(a))
    return out


def series_availability(values: Sequence[float]) -> float:
    """Availability of independent blocks in series: the product (TM 5-698-1 Eq. 2-9)."""
    return math.prod(_availabilities(values))


def parallel_availability(values: Sequence[float]) -> float:
    """Availability of independent parallel paths, any one sufficient.

    ``1 - prod(1 - A_i)`` (TM 5-698-1 Eq. 2-10). Switching between paths is
    taken as perfect; a switching element can be put in series with a path.
    """
    return 1.0 - math.prod(1.0 - a for a in _availabilities(values))


def units_for_configuration(
    load_kw: float, unit_capacity_kw: float, configuration: Any
) -> tuple[int, int, int]:
    """Return (units installed, units needed for the load, trains)."""
    _positive("load_kw", load_kw)
    _positive("unit_capacity_kw", unit_capacity_kw)
    n_req = math.ceil(load_kw / unit_capacity_kw - 1e-12)
    if isinstance(configuration, Mapping):
        n, k = configuration.get("n"), configuration.get("k")
        if k is None:
            k = n_req
        _check_koon(n, k)
        if k < n_req:
            raise ValueError(f"k = {k} units cannot carry the load; at least {n_req} needed")
        return int(n), int(k), 1
    label = str(configuration).strip().upper().replace(" ", "")
    if label == "N":
        return n_req, n_req, 1
    if label == "2N":
        return 2 * n_req, n_req, 2
    m = _PLUS.match(label)
    if m:
        return n_req + int(m.group(1)), n_req, 1
    raise ValueError(f"unknown configuration {configuration!r}; use N, N+1, N+2, 2N or {{'n','k'}}")


def _config_label(configuration: Any) -> str:
    if isinstance(configuration, Mapping):
        return f"{configuration.get('k', 'N')}-of-{configuration.get('n')}"
    return str(configuration).strip().upper().replace(" ", "")


def _evaluate(load_kw, cap_kw, configuration, mtbf, mttr) -> dict[str, Any]:
    n, k, trains = units_for_configuration(load_kw, cap_kw, configuration)
    have_data = mtbf is not None and mttr is not None
    a_unit = unit_availability(mtbf, mttr) if have_data else None
    freq = None
    if trains == 2:
        avail = 1.0 - (1.0 - a_unit**k) ** 2 if have_data else None
        maintainable = True
    else:
        avail = koon_availability(n, k, a_unit) if have_data else None
        if have_data:
            freq = koon_failure_frequency(n, k, mtbf, mttr) * HOURS_PER_YEAR
        maintainable = n - 1 >= k
    installed = n * cap_kw
    return {
        "configuration": _config_label(configuration),
        "units_installed": n,
        "units_required": k,
        "trains": trains,
        "installed_capacity_kw": installed,
        "spare_capacity_kw": installed - load_kw if trains == 1 else installed / 2 - load_kw,
        "unit_availability": a_unit,
        "availability": avail,
        "downtime_h_per_yr": None if avail is None else (1.0 - avail) * HOURS_PER_YEAR,
        "failures_per_yr": freq,
        "concurrently_maintainable": maintainable,
    }


def cooling_redundancy_screen(
    it_load_kw: float,
    subsystems: Sequence[Mapping[str, Any]],
    header: str = "single",
    header_mtbf_h: float | None = None,
    header_mttr_h: float | None = None,
) -> dict[str, Any]:
    """Compare cooling redundancy configurations on availability and units.

    ``it_load_kw`` is the cooling load the plant shall carry [kW]. Each
    subsystem is a mapping with ``name``, ``unit_capacity_kw``,
    ``configuration`` and optional ``mtbf_h`` and ``mttr_h`` [h] from the
    user's reliability source. ``header`` is ``"single"`` or ``"looped"``
    (looped or ring). Header MTBF and MTTR, when given, add the header as a
    series element (a looped header as two independent paths, a screening
    assumption).
    """
    load = _positive("it_load_kw", it_load_kw)
    if not subsystems:
        raise ValueError("give at least one subsystem")
    header = str(header).strip().lower()
    if header in ("ring", "loop"):
        header = "looped"
    if header not in ("single", "looped"):
        raise ValueError("header must be 'single' or 'looped'")

    warnings: list[str] = []
    spof: list[str] = []
    results = []
    plant_a: float | None = 1.0
    for sub in subsystems:
        name = str(sub.get("name", "subsystem"))
        cap = _positive(f"{name} unit_capacity_kw", sub.get("unit_capacity_kw"))
        mtbf, mttr = sub.get("mtbf_h"), sub.get("mttr_h")
        if (mtbf is None) != (mttr is None):
            raise ValueError(f"{name}: give both mtbf_h and mttr_h, or neither")
        row = _evaluate(load, cap, sub.get("configuration", "N"), mtbf, mttr)
        row["name"] = name
        row["comparison"] = [_evaluate(load, cap, c, mtbf, mttr) for c in CONFIGURATIONS]
        if row["availability"] is None:
            warnings.append(
                f"{name}: availability not established; MTBF and MTTR not given "
                "(failure-rate data are not held here)"
            )
            plant_a = None
        elif plant_a is not None:
            plant_a *= row["availability"]
        if row["trains"] == 1 and row["units_installed"] == row["units_required"]:
            spof.append(f"{name}: no redundant unit (configuration {row['configuration']})")
        if not row["concurrently_maintainable"]:
            warnings.append(f"{name}: a unit cannot be taken out for maintenance without loss of cooling")
        results.append(row)

    header_a = None
    if header == "single":
        spof.append("header: single distribution header (no alternate path)")
    if (header_mtbf_h is None) != (header_mttr_h is None):
        raise ValueError("give both header_mtbf_h and header_mttr_h, or neither")
    if header_mtbf_h is not None:
        a_h = unit_availability(header_mtbf_h, header_mttr_h)
        header_a = a_h if header == "single" else 1.0 - (1.0 - a_h) ** 2
        if header == "looped":
            warnings.append("looped header modelled as two independent paths (screening assumption)")
        if plant_a is not None:
            plant_a *= header_a
    else:
        warnings.append("header availability not established (no header MTBF and MTTR); header omitted from the product")

    maintainable = all(r["concurrently_maintainable"] for r in results) and header == "looped"
    if header == "looped":
        warnings.append("looped header assumed to have isolation valves for each segment; valves not checked")
    warnings.append(
        "common-cause failures, controls, power supply and shared repair crews are not "
        "modelled; the true availability is lower"
    )
    return {
        "it_load_kw": load,
        "header": header,
        "subsystems": results,
        "header_availability": header_a,
        "availability": plant_a,
        "downtime_h_per_yr": None if plant_a is None else (1.0 - plant_a) * HOURS_PER_YEAR,
        "single_points_of_failure": spof,
        "concurrently_maintainable": maintainable,
        "warnings": warnings,
        "references": list(REFERENCES),
    }
