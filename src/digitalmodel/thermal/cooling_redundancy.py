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
  ``w = C(n, k) A^k (1 - A)^(n - k) k / MTBF``, in log space when a power
  underflows. This is the frequency balance of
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
N is ``ceil(load / unit capacity)``. A load one float step above its
15-significant-digit value or a capacity one step below its rating is treated
as roundoff from applying a load margin or derating. Sizing and reported
spare capacity use the same corrected values.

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
power supply, standby start failures and shared repair crews are not modelled.
Omitted effects can reduce availability. The direction of error depends on the failure model.
"""

from __future__ import annotations

import math
import re
import sys
from fractions import Fraction
from typing import Any, Mapping, Sequence

from scipy.special import betainc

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
    "RePyability v0.21, docs/guide/repairable.md, Blocks of identical units "
    "and Junctions (repairable 2-of-3 worked examples)",
    "Steady-state unit availability A = MTBF / (MTBF + MTTR), exponential failure "
    "and repair, independent repair per unit",
    "Failure-rate data: user supplied (IEEE 493 values not held here: not established)",
]

_PLUS = re.compile(r"^N\+(\d+)$")


# Bound work for caller-supplied counts and keep all binomial coefficients
# representable in binary64 (C(n, i) < 2**n). This is a computational limit.
_MAX_UNITS = 1024


def _unit_probabilities(mtbf_h: float, mttr_h: float) -> tuple[float, float]:
    mtbf = validate.positive("mtbf_h", mtbf_h)
    mttr = validate.positive("mttr_h", mttr_h)
    if math.isinf(mtbf + mttr):
        mtbf, mttr = mtbf / 2, mttr / 2
    cycle = mtbf + mttr
    up, down = mtbf / cycle, mttr / cycle
    if not (0 < up < 1 and 0 < down < 1):
        raise ValueError("mtbf_h and mttr_h give probabilities outside float precision")
    return up, down


def unit_availability(mtbf_h: float, mttr_h: float) -> float:
    """Steady-state availability of one repairable unit."""
    return _unit_probabilities(mtbf_h, mttr_h)[0]


def _check_koon(n: int, k: int) -> tuple[int, int]:
    n = validate.in_range("n", n, 1, _MAX_UNITS)
    k = validate.in_range("k", k, 1, n)
    if not n.is_integer() or not k.is_integer():
        raise ValueError("need integers 1 <= k <= n")
    return int(n), int(k)


def koon_availability(n: int, k: int, a: float) -> float:
    """Probability that at least k of n independent units are up (1 <= k <= n <= 1024)."""
    n, k = _check_koon(n, k)
    a = validate.in_range("unit availability", a, 0, 1)
    # TM 5-698-1 Eq. 4-2 as a binomial tail. Avoid large intermediate powers.
    return float(betainc(k, n - k + 1, a))


def koon_mttf(n: int, k: int, failure_rate_per_h: float) -> float:
    """Non-repairable MTTF of a koon structure of identical units [h]."""
    n, k = _check_koon(n, k)
    lam = validate.positive("failure_rate_per_h", failure_rate_per_h)
    return validate.positive("MTTF", sum(1.0 / x for x in range(k, n + 1)) / lam)


def koon_failure_frequency(n: int, k: int, mtbf_h: float, mttr_h: float) -> float:
    """Steady-state failure frequency of a repairable koon subsystem [1/h].

    ``w = C(n, k) A^k (1 - A)^(n - k) k / MTBF``. When ``A^k`` or
    ``(1 - A)^(n - k)`` falls below the normal float range (``q**64`` for
    256 units with k = 192), the product is evaluated in log space, so the
    power does not underflow before it meets the binomial coefficient.

    Accepted inputs: ``n`` and ``k`` whole real numbers with ``1 <= k <= n <= 1024``
    (NumPy integers allowed); ``mtbf_h`` and ``mttr_h`` real, finite and > 0.
    Booleans, NumPy booleans, masked entries, NaN, None, timedelta, datetime,
    complex values and text are refused (``digitalmodel.common.validate``).
    A frequency below the smallest positive float is refused.
    """
    n, k = _check_koon(n, k)
    mtbf = validate.positive("mtbf_h", mtbf_h)
    a, q = _unit_probabilities(mtbf, mttr_h)
    up_power, down_power = a**k, q ** (n - k)
    if min(up_power, down_power) >= sys.float_info.min:
        # Both powers are normal floats, so the direct product keeps full precision.
        frequency = math.comb(n, k) * up_power * down_power * k / mtbf
    else:
        log_frequency = (
            math.log(math.comb(n, k)) + k * math.log(a) + (n - k) * math.log(q)
            + math.log(k) - math.log(mtbf)
        )
        frequency = math.exp(log_frequency)
        if frequency == 0.0:
            raise ValueError(
                f"failure frequency exp({log_frequency}) per hour is below the float range"
            )
    return validate.positive("failure frequency", frequency)


def koon_mtbf(n: int, k: int, mtbf_h: float, mttr_h: float) -> float:
    """Steady-state MTBF of a repairable koon subsystem [h] (up time per failure).

    Kuo and Zuo (2003) eq. (7.131), identical independent units, exponential
    failure and repair, ``n - k + 1`` repair facilities:
    ``sum_{j=0}^{n-k} C(n, j) g^j / (k lambda C(n, k) g^(n-k))``,
    ``lambda = 1 / mtbf_h``, ``g = mttr_h / mtbf_h``.

    Accepted inputs: ``n`` and ``k`` whole real numbers with ``1 <= k <= n <= 1024``
    (NumPy integers allowed); ``mtbf_h`` and ``mttr_h`` real, finite and > 0.
    Booleans, NaN, None, complex values and text are refused.
    """
    n_i, k_i = _check_koon(n, k)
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


def _rated_kw(name: str, value: float, *, toward: float) -> float:
    """Correct a one-step load excess or capacity shortfall in kW."""
    kw = validate.positive(name, value)
    # A margin can put 700 * 1.1 one step above 770, just as derating
    # can put 700 * 0.7 one step below 490. Binary64 preserves 15 digits.
    rating = float(format(kw, ".15g"))
    if math.isfinite(rating) and rating == math.nextafter(kw, toward):
        return rating
    return kw


def units_for_configuration(
    load_kw: float, unit_capacity_kw: float, configuration: Any
) -> tuple[int, int, int]:
    """Return (units installed, units needed for the load, trains)."""
    load_kw = _rated_kw("load_kw", load_kw, toward=0.0)
    unit_capacity_kw = _rated_kw("unit_capacity_kw", unit_capacity_kw, toward=math.inf)
    # Compare the corrected decimal kW values without an epsilon that could
    # silently discard an overload or turn a small positive load into zero.
    n_req = math.ceil(Fraction(str(load_kw)) / Fraction(str(unit_capacity_kw)))
    validate.in_range("required units", n_req, 1, _MAX_UNITS)
    if isinstance(configuration, Mapping):
        n, k = _check_koon(configuration.get("n"), configuration.get("k", n_req))
        if k < n_req:
            raise ValueError(f"k = {k} units cannot carry the load; at least {n_req} needed")
        return n, k, 1
    label = str(configuration).strip().upper().replace(" ", "")
    if label == "N":
        return n_req, n_req, 1
    if label == "2N":
        return 2 * n_req, n_req, 2
    m = _PLUS.match(label)
    if m:
        n, k = _check_koon(n_req + int(m.group(1)), n_req)
        return n, k, 1
    raise ValueError(f"unknown configuration {configuration!r}; use N, N+1, N+2, 2N or {{'n','k'}}")


def _config_label(configuration: Any) -> str:
    if isinstance(configuration, Mapping):
        return f"{configuration.get('k', 'N')}-of-{configuration.get('n')}"
    return str(configuration).strip().upper().replace(" ", "")


def _evaluate(load_kw, cap_kw, configuration, mtbf, mttr) -> dict[str, Any]:
    n, k, trains = units_for_configuration(load_kw, cap_kw, configuration)
    a_unit = avail = downtime = freq = None
    if mtbf is not None:
        a_unit, q_unit = _unit_probabilities(mtbf, mttr)
        # Evaluate the down states directly. Subtracting a rounded availability
        # from one can erase small but nonzero annual outages.
        if trains == 2:
            train_up = a_unit**k
            avail = train_up * (2 - train_up)
            down = koon_availability(k, 1, q_unit) ** 2
        else:
            avail = koon_availability(n, k, a_unit)
            down = koon_availability(n, n - k + 1, q_unit)
            freq = validate.positive(
                "failures_per_yr", koon_failure_frequency(n, k, mtbf, mttr) * HOURS_PER_YEAR
            )
        downtime = validate.positive("downtime_h_per_yr", down * HOURS_PER_YEAR)
    installed = validate.positive("installed_capacity_kw", n * cap_kw)
    return {
        "configuration": _config_label(configuration),
        "units_installed": n,
        "units_required": k,
        "trains": trains,
        "installed_capacity_kw": installed,
        "spare_capacity_kw": installed - load_kw,
        "unit_availability": a_unit,
        "availability": avail,
        "downtime_h_per_yr": downtime,
        "failures_per_yr": freq,
        "concurrently_maintainable": trains == 2 or n - 1 >= k,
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
    assumption). Omit both subsystem time keys for a capacity-only screen.
    Each k-of-n block is limited to 1024 units, including the N+2 comparison.
    Downtime is evaluated independently when availability rounds to one.
    """
    load = _rated_kw("it_load_kw", it_load_kw, toward=0.0)
    if not isinstance(subsystems, Sequence) or not subsystems or not all(
        isinstance(sub, Mapping) for sub in subsystems
    ):
        raise ValueError("give a non-empty sequence of subsystem mappings")
    header = str(header).strip().lower()
    if header in ("ring", "loop"):
        header = "looped"
    if header not in ("single", "looped"):
        raise ValueError("header must be 'single' or 'looped'")

    warnings: list[str] = []
    spof: list[str] = []
    results = []
    plant_a: float | None = 1.0
    plant_downtime = 0.0
    for sub in subsystems:
        name = str(sub.get("name", "subsystem"))
        cap = _rated_kw(
            f"{name} unit_capacity_kw", sub.get("unit_capacity_kw"), toward=math.inf
        )
        mtbf, mttr = sub.get("mtbf_h"), sub.get("mttr_h")
        if ("mtbf_h" in sub or "mttr_h" in sub) and (mtbf is None or mttr is None):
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
            # Series union of outages: add only while earlier stages are up.
            plant_downtime += plant_a * row["downtime_h_per_yr"]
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
        a_h, q_h = _unit_probabilities(header_mtbf_h, header_mttr_h)
        header_a = a_h if header == "single" else a_h * (2 - a_h)
        if header == "looped":
            warnings.append("looped header modelled as two independent paths (screening assumption)")
        if plant_a is not None:
            header_down = q_h if header == "single" else q_h**2
            plant_downtime += plant_a * header_down * HOURS_PER_YEAR
            plant_a *= header_a
    else:
        warnings.append("header availability not established (no header MTBF and MTTR); header omitted from the product")

    if plant_a == 1.0 and plant_downtime > 0:
        warnings.append("availability rounds to one, but expected downtime is positive")
    maintainable = all(r["concurrently_maintainable"] for r in results) and header == "looped"
    if header == "looped":
        warnings.append("looped header assumed to have isolation valves for each segment; valves not checked")
    warnings.append(
        "common-cause failures, controls, power supply and shared repair crews are not "
        "modelled. Omitted effects can reduce availability. The direction of error "
        "depends on the failure model."
    )
    return {
        "it_load_kw": load,
        "header": header,
        "subsystems": results,
        "header_availability": header_a,
        "availability": plant_a,
        "downtime_h_per_yr": None if plant_a is None else plant_downtime,
        "single_points_of_failure": spof,
        "concurrently_maintainable": maintainable,
        "warnings": warnings,
        "references": list(REFERENCES),
    }
